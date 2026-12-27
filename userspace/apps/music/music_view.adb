------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG & CuBit.UI.Boxes view implementation for CuBit Amp
--  (music.app, APP-010.11).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Audio_Codecs;
with CVIF.Codec;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Status_Lines;
with CuBit.UI.Stock_Icons;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Music_View is
   package UI      renames CuBit.UI;
   package A11y    renames CuBit.UI.Accessibility;
   package BR      renames CuBit.UI.Boxes.Render;
   package Catalog renames CuBit.UI.Icon_Catalogs;
   package Codec   renames CVIF.Codec;
   package State   renames CuBit.UI.State;
   package Ctrls   renames CuBit.UI.Controls;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package Icons   renames CuBit.UI.Icons;
   package Menus   renames CuBit.UI.Menus;
   package MD      renames CuBit.UI.Message_Dialogs;
   package Widgets renames CuBit.UI.Widgets;
   package Tables  renames CuBit.UI.Tables;
   package SL      renames CuBit.UI.Status_Lines;
   package Stock   renames CuBit.UI.Stock_Icons;
   package TT      renames CuBit.UI.Tooltips;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package MM      renames Music_Model;
   package AC      renames CuBit.Audio_Codecs;

   Stock_Art : Catalog.Context (1);

   use type Keys.Key, Codec.Decode_Status;
   use type MM.Play_Status, MM.Source_Tab, AC.Audio_Format;

   --  Control & Widget IDs (strictly disjoint; Combo reserves +0..+66, Menus +0..+72)
   ID_LCD_BLK       : constant B.Widget_Id      := 1;
   ID_SEEK_SLIDER   : constant Ctrls.Control_ID := 10;
   ID_BTN_PREV      : constant Ctrls.Control_ID := 11;
   ID_BTN_PLAY      : constant Ctrls.Control_ID := 12;
   ID_BTN_STOP      : constant Ctrls.Control_ID := 13;
   ID_BTN_NEXT      : constant Ctrls.Control_ID := 14;
   ID_BTN_SHUFFLE   : constant Ctrls.Control_ID := 15;
   ID_BTN_REPEAT    : constant Ctrls.Control_ID := 16;
   ID_VOL_SLIDER    : constant Ctrls.Control_ID := 19;
   ID_BAL_SLIDER    : constant Ctrls.Control_ID := 20;
   ID_VOL_LABEL     : constant B.Widget_Id      := 29;
   ID_BTN_MINI      : constant Ctrls.Control_ID := 22;
   ID_BTN_MUTE      : constant Ctrls.Control_ID := 23;
   ID_HELP_AUDIO    : constant Ctrls.Control_ID := 24;
   ID_HELP_LIBRARY  : constant Ctrls.Control_ID := 26;
   ID_STATUS_BAR    : constant B.Widget_Id      := 28;

   ID_SPLIT_LOWER   : constant Ctrls.Control_ID := 30;
   ID_EQ_ON         : constant Ctrls.Control_ID := 31;
   ID_EQ_AUTO       : constant Ctrls.Control_ID := 32;
   ID_EQ_RESET      : constant Ctrls.Control_ID := 33;
   ID_EQ_PREAMP     : constant Ctrls.Control_ID := 34;
   ID_EQ_PRESET_BLK : constant B.Widget_Id      := 35;
   ID_EQ_WELL_BLK   : constant B.Widget_Id      := 36;
   ID_EQ_BAND_BASE  : constant Ctrls.Control_ID := 40; -- 40..49

   ID_SRC_SEG_BASE  : constant Ctrls.Control_ID := 60; -- 60..61
   ID_SRC_LIST_BLK  : constant B.Widget_Id      := 63;
   ID_SRC_SCROLL    : constant Ctrls.Control_ID := 64;
   ID_SRC_SURF      : constant Ctrls.Control_ID := 65;
   ID_BTN_STA_ADD   : constant Ctrls.Control_ID := 66;
   ID_BTN_STA_IMP   : constant Ctrls.Control_ID := 67;
   ID_BTN_STA_DEL   : constant Ctrls.Control_ID := 68;
   ID_BTN_STA_RST   : constant Ctrls.Control_ID := 69;
   ID_BTN_OPEN_DIR  : constant Ctrls.Control_ID := 75;
   ID_BTN_OPEN_FILE : constant Ctrls.Control_ID := 76;
   ID_BTN_PL_DIR    : constant Ctrls.Control_ID := 77;
   ID_BTN_PL_FILE   : constant Ctrls.Control_ID := 78;

   ID_FILTER_EDIT   : constant Ctrls.Control_ID := 70;
   ID_BTN_M3U       : constant Ctrls.Control_ID := 71;
   ID_BTN_CLEAR     : constant Ctrls.Control_ID := 72;
   ID_LEFT_SCROLL   : constant B.Widget_Id      := 74;

   ID_PL_TBL_BLK    : constant B.Widget_Id      := 83;
   ID_PL_SCROLL     : constant Ctrls.Control_ID := 84;
   ID_PL_SURF       : constant Ctrls.Control_ID := 85;
   ID_PL_COLS       : constant Ctrls.Control_ID := 100; -- 100..115

   ID_ADD_NAME      : constant Ctrls.Control_ID := 120;
   ID_ADD_GENRE     : constant Ctrls.Control_ID := 121;
   ID_ADD_URL       : constant Ctrls.Control_ID := 122;
   ID_ADD_SAVE      : constant Ctrls.Control_ID := 123;
   ID_ADD_CANCEL    : constant Ctrls.Control_ID := 124;

   ID_PRESET_COMBO  : constant Combo.ID_Base    := 200; -- 200..266
   ID_MENU_BASE     : constant Menus.ID_Base    := 500; -- 500..572

   MENU_HEIGHT     : constant Positive := 24;
   CMD_ADD_STA     : constant Natural := 3;
   CMD_IMP_STA     : constant Natural := 4;
   CMD_OPEN_DIR    : constant Natural := 5;
   CMD_OPEN_FILE   : constant Natural := 6;
   CMD_SAVE_M3U    : constant Natural := 1;
   CMD_CLOSE       : constant Natural := 2;
   CMD_PLAY_PAUSE  : constant Natural := 10;
   CMD_STOP        : constant Natural := 11;
   CMD_PREV        : constant Natural := 12;
   CMD_NEXT        : constant Natural := 13;
   CMD_SHUFFLE     : constant Natural := 14;
   CMD_REPEAT      : constant Natural := 15;
   CMD_TOG_EQ      : constant Natural := 20;
   CMD_TOG_RADIO   : constant Natural := 21;
   CMD_TOG_PL      : constant Natural := 22;
   CMD_TOG_MINI    : constant Natural := 23;

   M_FILE_TXT      : aliased constant String := "File";
   M_PLAY_TXT      : aliased constant String := "Playback";
   M_VIEW_TXT      : aliased constant String := "View";
   MI_OPEN_DIR_TXT : aliased constant String := "Open Music Folder...";
   MI_OPEN_FIL_TXT : aliased constant String := "Open Audio File...";
   MI_ADD_STA_TXT  : aliased constant String := "Add Radio Station...";
   MI_IMP_STA_TXT  : aliased constant String := "Import Stations (.ccl/.m3u/.pls)...";
   MI_SAVE_TXT     : aliased constant String := "Save Playlist (.m3u)";
   MI_CLOSE_TXT    : aliased constant String := "Close";
   MI_PLAY_TXT     : aliased constant String := "Play / Pause";
   MI_STOP_TXT     : aliased constant String := "Stop";
   MI_PREV_TXT     : aliased constant String := "Previous Track";
   MI_NEXT_TXT     : aliased constant String := "Next Track";
   MI_SHUF_TXT     : aliased constant String := "Shuffle";
   MI_REP_TXT      : aliased constant String := "Repeat";
   MI_EQ_TXT       : aliased constant String := "10-Band Equalizer";
   MI_PL_TXT       : aliased constant String := "Playlist";
   MI_MINI_TXT     : aliased constant String := "Mini Player";
   MI_RAD_TXT      : aliased constant String := "Internet Radio";
   CHORD_CLOSE     : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);
   CHORD_OPEN_FILE : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.O);
   CHORD_OPEN_DIR  : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, Keys.Shift => True, others => False],
      Pressed   => Keys.O);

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
   begin
      if V.Icons_Loaded then
         return;
      end if;
      V.Icons_Loaded := True;
      Load_Small (Icon_Music,        Stock.Music);
      Load_Small (Icon_Mixer,        Stock.Audio_Mixer);
      Load_Small (Icon_Volume,       Stock.Volume);
      Load_Small (Icon_Volume_Muted, Stock.Volume_Muted);
      Load_Small (Icon_Radio,        Stock.Radio);
      Load_Small (Icon_Files,        Stock.Files);
      Load_Small (Icon_Reset,        Stock.Reset);
      Load_Small (Icon_Save,         Stock.Save);
      Load_Small (Icon_Spectrum,     Stock.Spectrum);
      Load_Small (Icon_Media_Prev,   Stock.Media_Prev);
      Load_Small (Icon_Media_Play,   Stock.Media_Play);
      Load_Small (Icon_Media_Pause,  Stock.Media_Pause);
      Load_Small (Icon_Media_Stop,   Stock.Media_Stop);
      Load_Small (Icon_Media_Next,   Stock.Media_Next);
      Load_Hero  (Hero_Music,        Stock.Music);
      Load_Hero  (Hero_Radio,        Stock.Radio);
      Load_Hero  (Hero_Files,        Stock.Files);
   end Ensure_Icons_Loaded;

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_PLAY_TXT'Access, Mnemonic => 'P');
      Mdl.Menus (3) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 16;
      Mdl.Items (1) := (Parent => 1, Caption => MI_OPEN_DIR_TXT'Access, Hint => CHORD_OPEN_DIR, Mnemonic => 'O', Command => CMD_OPEN_DIR, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_OPEN_FIL_TXT'Access, Hint => CHORD_OPEN_FILE, Mnemonic => 'F', Command => CMD_OPEN_FILE, Separator => True, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_ADD_STA_TXT'Access, Mnemonic => 'A', Command => CMD_ADD_STA, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_IMP_STA_TXT'Access, Mnemonic => 'I', Command => CMD_IMP_STA, Separator => True, others => <>);
      Mdl.Items (5) := (Parent => 1, Caption => MI_SAVE_TXT'Access, Mnemonic => 'S', Command => CMD_SAVE_M3U, Separator => True, others => <>);
      Mdl.Items (6) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_PLAY_TXT'Access, Hint => Keys."+" (Keys.Space), Mnemonic => 'P', Command => CMD_PLAY_PAUSE, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => MI_STOP_TXT'Access, Hint => Keys."+" (Keys.V), Mnemonic => 'S', Command => CMD_STOP, others => <>);
      Mdl.Items (9) := (Parent => 2, Caption => MI_PREV_TXT'Access, Hint => Keys."+" (Keys.Z), Mnemonic => 'r', Command => CMD_PREV, others => <>);
      Mdl.Items (10) := (Parent => 2, Caption => MI_NEXT_TXT'Access, Hint => Keys."+" (Keys.B), Mnemonic => 'N', Command => CMD_NEXT, Separator => True, others => <>);
      Mdl.Items (11) := (Parent => 2, Caption => MI_SHUF_TXT'Access, Hint => Keys."+" (Keys.S), Mnemonic => 'h', Command => CMD_SHUFFLE, Checked => V.Model.Shuffle, others => <>);
      Mdl.Items (12) := (Parent => 2, Caption => MI_REP_TXT'Access, Hint => Keys."+" (Keys.R), Mnemonic => 'e', Command => CMD_REPEAT, Checked => V.Model.Repeat, others => <>);
      Mdl.Items (13) := (Parent => 3, Caption => MI_EQ_TXT'Access, Hint => Keys."+" (Keys.E), Mnemonic => 'E', Command => CMD_TOG_EQ, Checked => V.Model.Show_EQ, others => <>);
      Mdl.Items (14) := (Parent => 3, Caption => MI_PL_TXT'Access, Hint => Keys."+" (Keys.P), Mnemonic => 'P', Command => CMD_TOG_PL, Checked => V.Model.Show_Playlist, others => <>);
      Mdl.Items (15) := (Parent => 3, Caption => MI_MINI_TXT'Access, Hint => Keys."+" (Keys.W), Mnemonic => 'M', Command => CMD_TOG_MINI, Checked => (not V.Model.Show_EQ and then not V.Model.Show_Playlist), Separator => True, others => <>);
      Mdl.Items (16) := (Parent => 3, Caption => MI_RAD_TXT'Access, Mnemonic => 'R', Command => CMD_TOG_RADIO, Checked => (V.Model.Show_EQ and then V.Model.Active_Tab = MM.Tab_Internet_Radio), others => <>);
      return Mdl;
   end Build_Menu_Model;

   --  Static combo captions
   P_Flat : aliased constant String := "Flat";
   P_Rock : aliased constant String := "Rock";
   P_Elec : aliased constant String := "Electronic";
   P_Jazz : aliased constant String := "Jazz";
   P_Clas : aliased constant String := "Classical";
   P_Bass : aliased constant String := "Bass Boost";

   function Preset_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 6;
      Def.Choices (1) := (Caption => P_Flat'Access, Enabled => True);
      Def.Choices (2) := (Caption => P_Rock'Access, Enabled => True);
      Def.Choices (3) := (Caption => P_Elec'Access, Enabled => True);
      Def.Choices (4) := (Caption => P_Jazz'Access, Enabled => True);
      Def.Choices (5) := (Caption => P_Clas'Access, Enabled => True);
      Def.Choices (6) := (Caption => P_Bass'Access, Enabled => True);
      return Def;
   end Preset_Model;

   --  Raised 3D keycaps for quiet status bar
   Chord_Space : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Space);
   Chord_Z     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Z);
   Chord_B     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.B);
   Chord_E     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.E);
   Chord_P     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.P);
   Chord_W     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.W);
   Chord_M     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.M);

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

   procedure Clear_Status (V : in out View_State) is
   begin
      V.Status_Len := 0;
   end Clear_Status;

   procedure Set_Stream_Error (V : in out View_State; Msg : String) is
      L : constant Natural := Natural'Min (Msg'Length, V.Stream_Error'Length);
   begin
      V.Stream_Error := [others => ' '];
      if L > 0 then
         V.Stream_Error (1 .. L) := Msg (Msg'First .. Msg'First + L - 1);
      end if;
      V.Stream_Error_Len := L;
   end Set_Stream_Error;

   procedure Clear_Stream_Error (V : in out View_State) is
   begin
      V.Stream_Error_Len := 0;
   end Clear_Stream_Error;

   procedure Set_Cover_Art
     (V      : in out View_State;
      Pixels : Cover_Pixel_Array;
      W, H   : Positive)
   is
      Count : constant Natural := W * H;
   begin
      if W > Cover_Max_Side or else H > Cover_Max_Side or else Pixels'Length < Count then
         V.Has_Cover := False;
         V.Cover_W := 0;
         V.Cover_H := 0;
         return;
      end if;
      for I in 0 .. Count - 1 loop
         V.Cover_Pixels (I) := Pixels (Pixels'First + I);
      end loop;
      V.Cover_W := W;
      V.Cover_H := H;
      V.Has_Cover := True;
   end Set_Cover_Art;

   procedure Clear_Cover_Art (V : in out View_State) is
   begin
      V.Has_Cover := False;
      V.Cover_W := 0;
      V.Cover_H := 0;
   end Clear_Cover_Art;

   procedure Set_Add_Err (V : in out View_State; Msg : String) is
      L : constant Natural := Natural'Min (V.Add_Err'Length, Msg'Length);
   begin
      V.Add_Err := [others => ' '];
      if L > 0 then
         V.Add_Err (1 .. L) := Msg (Msg'First .. Msg'First + L - 1);
      end if;
      V.Add_Err_Len := L;
   end Set_Add_Err;

   procedure Open_Add_Modal (V : in out View_State) is
      Acc : Boolean := False;
   begin
      V.Add_Open := True;
      V.Add_Focus := Field_Name;
      V.Filter_Focus := False;
      Name_Edits.Initialize (V.Add_Name, "", Acc);
      Name_Edits.Initialize (V.Add_Genre, "", Acc);
      URL_Edits.Initialize (V.Add_URL, "https://", Acc);
      pragma Unreferenced (Acc);
      Set_Add_Err (V, "");
   end Open_Add_Modal;

   procedure Submit_Add_Modal (V : in out View_State; Action : out Host_Action) is
      Added : Boolean := False;
      URL_S : constant String := URL_Edits.Content (V.Add_URL);
      Nm_S  : constant String := Name_Edits.Content (V.Add_Name);
      Gn_S  : constant String := Name_Edits.Content (V.Add_Genre);
   begin
      Action := Action_None;
      MM.Add_Custom_Station (V.Model, Nm_S, Gn_S, URL_S, Added);
      if Added then
         V.Add_Open := False;
         V.Model.Active_Tab := MM.Tab_Internet_Radio;
         Set_Add_Err (V, "");
         Set_Status (V, "Added station: " & (if Nm_S'Length > 0 then Nm_S else URL_S));
         Action := Action_Stations_Changed;
      elsif V.Model.Station_Count >= MM.Max_Stations then
         Set_Add_Err (V, "Station list full (32 max). Remove one first.");
      elsif URL_S'Length < 10 or else URL_S (URL_S'First .. URL_S'First + 7) /= "https://" then
         Set_Add_Err (V, "Enter a valid https:// FLAC or MP3 stream URL.");
      else
         Set_Add_Err (V, "That stream URL is already in your station list.");
      end if;
   end Submit_Add_Modal;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True) is
      Acc : Boolean := False;
   begin
      MM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      Ensure_Icons_Loaded (V);
      TT.Clear (V.Tips);
      MD.Close (V.Help_Dialog);
      V.Activate_Help_ID := Ctrls.NO_CONTROL;
      V.Split_Pos := 0;
      V.Split_Sized := False;
      Combo.Set_Selection (V.Preset_Combo, Preset_Model, AC.EQ_Preset'Pos (V.Model.EQ.Preset) + 1);
      Filter_Edits.Initialize (V.Filter_Edit, "", Acc);
      Name_Edits.Initialize (V.Add_Name, "", Acc);
      Name_Edits.Initialize (V.Add_Genre, "", Acc);
      URL_Edits.Initialize (V.Add_URL, "https://", Acc);
      pragma Unreferenced (Acc);
      V.Filter_Focus := False;
      V.Hovered_Row := 0;
      V.Hovered_Sta := 0;
      V.Station_Top := 0;
      V.Station_Rect := (0, 0, 0, 0);
      V.Playlist_Top := 0;
      V.Playlist_Rect := (0, 0, 0, 0);
      V.Left_Scroll_Y := 0;
      V.Add_Open := False;
      V.Add_Focus := Field_Name;
      V.Add_Err_Len := 0;
      V.Status_Len := 0;
      V.Stream_Error_Len := 0;

      V.PL_Cols := (others => <>);
      V.PL_Cols.Count := 4;
      V.PL_Cols.Flexible := 2;
      V.PL_Cols.Cell_Padding := 7;
      V.PL_Cols.Width (1) := 34;
      V.PL_Cols.Width (2) := 300;
      V.PL_Cols.Width (3) := 74;
      V.PL_Cols.Width (4) := 64;
      V.PL_Cols.Minimum (1) := 30;
      V.PL_Cols.Minimum (2) := 120;
      V.PL_Cols.Minimum (3) := 72;
      V.PL_Cols.Minimum (4) := 62;
   end Initialize;

   ----------------------------------------------------------------------------
   --  Crisp 7-Segment Phosphor-Mint LCD Digit Renderer (WinAmp classic!)
   ----------------------------------------------------------------------------
   procedure Draw_LCD_Digit
     (C     : UI.Canvas;
      X, Y  : Natural;
      Ch    : Character;
      Lit   : UI.Color;
      Dim   : UI.Color)
   is
      Mask : constant Unsigned_8 :=
        (case Ch is
            when '0' => 2#0111111#,
            when '1' => 2#0000110#,
            when '2' => 2#1011011#,
            when '3' => 2#1001111#,
            when '4' => 2#1100110#,
            when '5' => 2#1101101#,
            when '6' => 2#1111101#,
            when '7' => 2#0000111#,
            when '8' => 2#1111111#,
            when '9' => 2#1101111#,
            when others => 0);
      function Seg_Col (Bit : Natural) return UI.Color is
        (if (Shift_Right (Mask, Bit) and 1) = 1 then Lit else Dim);
   begin
      if Ch = ':' then
         UI.Fill_Rect (C, (X + 2, Y + 8, 3, 3), Lit);
         UI.Fill_Rect (C, (X + 2, Y + 21, 3, 3), Lit);
         return;
      end if;
      UI.Fill_Rect (C, (X + 3, Y,      11, 3), Seg_Col (0));
      UI.Fill_Rect (C, (X + 3, Y + 14, 11, 3), Seg_Col (6));
      UI.Fill_Rect (C, (X + 3, Y + 28, 11, 3), Seg_Col (3));
      UI.Fill_Rect (C, (X,      Y + 3,  3, 11), Seg_Col (5));
      UI.Fill_Rect (C, (X + 14, Y + 3,  3, 11), Seg_Col (1));
      UI.Fill_Rect (C, (X,      Y + 17, 3, 11), Seg_Col (4));
      UI.Fill_Rect (C, (X + 14, Y + 17, 3, 11), Seg_Col (2));
   end Draw_LCD_Digit;

   procedure Draw_LCD_Time (C : UI.Canvas; X, Y : Natural; MMSS : String) is
      CX  : Natural := X;
      Lit : constant UI.Color := UI.Color (16#FF7C_F3A0#);
      Dim : constant UI.Color := UI.Color (16#FF1B_2A2B#);
   begin
      for Ch of MMSS loop
         Draw_LCD_Digit (C, CX, Y, Ch, Lit, Dim);
         CX := CX + (if Ch = ':' then 9 else 21);
      end loop;
   end Draw_LCD_Time;

   ----------------------------------------------------------------------------
   --  Clean Retro Synthwave / Vinyl Album Cover Art (zero pill clutter)
   ----------------------------------------------------------------------------
   procedure Draw_Cover_Art
     (C      : UI.Canvas;
      R      : UI.Rect;
      Style  : Positive;
      Colors : UI.Theme)
   is
      InR : constant UI.Rect :=
        (R.x + 3, R.y + 3,
         (if R.w > 6 then R.w - 6 else 0),
         (if R.h > 6 then R.h - 6 else 0));
      Mid : constant Natural := InR.y + (InR.h * 58) / 100;
   begin
      UI.Draw_Raised_Box (C, R, Colors);
      if InR.w < 20 or else InR.h < 20 then
         return;
      end if;

      for Y in 0 .. InR.h - 1 loop
         declare
            SY  : constant Natural := InR.y + Y;
            Col : UI.Color;
         begin
            if SY < Mid then
               declare
                  T : constant Natural := (Y * 100) / Natural'Max (1, Mid - InR.y);
               begin
                  case Style is
                     when 1 =>
                        Col := UI.Color (16#FF00_0000#
                                         or Shift_Left (Unsigned_32 (42 + (T * 185) / 100), 16)
                                         or Shift_Left (Unsigned_32 (34 + (T * 64) / 100), 8)
                                         or Unsigned_32 (96 + (T * 38) / 100));
                     when 2 =>
                        Col := UI.Color (16#FF00_0000#
                                         or Shift_Left (Unsigned_32 (18 + (T * 40) / 100), 16)
                                         or Shift_Left (Unsigned_32 (62 + (T * 115) / 100), 8)
                                         or Unsigned_32 (92 + (T * 96) / 100));
                     when 3 =>
                        Col := UI.Color (16#FF00_0000#
                                         or Shift_Left (Unsigned_32 (52 + (T * 180) / 100), 16)
                                         or Shift_Left (Unsigned_32 (36 + (T * 120) / 100), 8)
                                         or Unsigned_32 (28 + (T * 32) / 100));
                     when others =>
                        Col := UI.Color (16#FF00_0000#
                                         or Shift_Left (Unsigned_32 (16 + (T * 36) / 100), 16)
                                         or Shift_Left (Unsigned_32 (28 + (T * 74) / 100), 8)
                                         or Unsigned_32 (64 + (T * 118) / 100));
                  end case;
               end;
            else
               Col := UI.Color (16#FF16_1B2B#);
            end if;
            UI.Fill_Rect (C, (InR.x, SY, InR.w, 1), Col);
         end;
      end loop;

      declare
         CX  : constant Integer := Integer (InR.x + InR.w / 2);
         CY  : constant Integer := Integer (Mid) - 10;
         Rad : constant Integer := Integer'Min (22, Integer (InR.w / 4));
      begin
         for DY in -Rad .. Rad loop
            if CY + DY < Integer (Mid) and then not (DY > 2 and then (DY mod 4) = 0) then
               for DX in -Rad .. Rad loop
                  if DX * DX + DY * DY <= Rad * Rad then
                     declare
                        T : constant Natural := Natural (DY + Rad) * 100 / Natural'Max (1, 2 * Rad);
                        G : constant Unsigned_32 := Unsigned_32 (226 - (T * 128) / 100);
                     begin
                        UI.Set_Pixel
                          (C, Natural (CX + DX), Natural (CY + DY),
                           UI.Color (16#FFFF_0000# or Shift_Left (G, 8) or 16#56#));
                     end;
                  end if;
               end loop;
            end if;
         end loop;
      end;

      UI.Fill_Rect (C, (InR.x, Mid, InR.w, 1), UI.Color (16#FF68_D4E8#));
      for Gy in 1 .. 4 loop
         declare
            Y : constant Natural := Mid + Gy * Gy * 2;
         begin
            exit when Y >= InR.y + InR.h;
            UI.Fill_Rect (C, (InR.x, Y, InR.w, 1), UI.Color (16#FF2E_5872#));
         end;
      end loop;

      UI.Stroke_Rect (C, InR, Colors.edge, Colors.edge);
   end Draw_Cover_Art;

   type Transport_Glyph is (Glyph_Collapse, Glyph_Expand);

   procedure Draw_Transport_Glyph
     (C     : UI.Canvas;
      R     : UI.Rect;
      Kind  : Transport_Glyph;
      Color : UI.Color)
   is
      CX : constant Natural := R.x + R.w / 2;
      CY : constant Natural := R.y + R.h / 2;
   begin
      case Kind is
         when Glyph_Collapse =>
            UI.Fill_Rect (C, (CX - 5, CY - 5, 11, 2), Color);
            for Row in 0 .. 4 loop
               UI.Fill_Rect (C, (CX - Row, CY - 1 + Row, Row * 2 + 1, 1), Color);
            end loop;
         when Glyph_Expand =>
            for Row in 0 .. 4 loop
               UI.Fill_Rect (C, (CX - (4 - Row), CY - 4 + Row, (4 - Row) * 2 + 1, 1), Color);
            end loop;
            UI.Fill_Rect (C, (CX - 5, CY + 3, 11, 2), Color);
      end case;
   end Draw_Transport_Glyph;

   --  3D beveled transport glyph button with full accessible name & tooltip
   procedure Draw_Glyph_Button
     (C               : UI.Canvas;
      UI_St           : in out State.UI_State;
      Map             : in out Ctrls.Control_Map;
      Tips            : in out TT.Tip_Table;
      ID              : Ctrls.Control_ID;
      R               : UI.Rect;
      Damage          : UI.Rect;
      Colors          : UI.Theme;
      Kind            : Transport_Glyph;
      Glyph_Col       : UI.Color;
      Accessible_Name : String;
      Tip_Chord       : Keys.Chord := Keys.No_Chord;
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
      Draw_Transport_Glyph (C, R, Kind, Glyph_Col);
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
   end Draw_Glyph_Button;

   --  3D beveled vertical slider (exact toolkit Draw_Vertical_Slider + named A11y)
   procedure Named_Vertical_Slider
     (C               : UI.Canvas;
      UI_St           : in out State.UI_State;
      Map             : in out Ctrls.Control_Map;
      ID              : Ctrls.Control_ID;
      Bounds          : UI.Rect;
      Damage          : UI.Rect;
      Colors          : UI.Theme;
      Min_V, Max_V    : Natural;
      Value           : in out Natural;
      Accessible_Name : String)
   is
      Full_Dmg : constant UI.Rect := UI.Union_Rect (Damage, Bounds);
      Res      : UI.Widget_Result;
   begin
      Ctrls.Add (Map, ID, Bounds, Full_Dmg, continuousAction => True);
      Res := State.Vertical_Slider
        (UI_St, Ctrls.Bounds (Map, ID), Value, Min_V, Max_V, State.Widget_ID (ID));
      UI.Draw_Vertical_Slider
        (C, Bounds, Colors, Min_V, Max_V, Value, Res.hot, Res.active, transparentBg => True);
      Ctrls.Record_Semantic
        (Map, ID, A11y.Role_Slider, Bounds, Accessible_Name,
         hasNumeric => True, numericMin => Min_V, numericVal => Value, numericMax => Max_V);
   end Named_Vertical_Slider;

   procedure Draw_Line_Glow
     (C      : UI.Canvas;
      X0, Y0 : Integer;
      X1, Y1 : Integer;
      Col    : UI.Color)
   is
      DX    : constant Integer := abs (X1 - X0);
      DY    : constant Integer := abs (Y1 - Y0);
      Steps : constant Natural := Natural'Max (1, Natural'Max (DX, DY));
   begin
      for S in 0 .. Steps loop
         declare
            PX : constant Integer := X0 + ((X1 - X0) * Integer (S)) / Integer (Steps);
            PY : constant Integer := Y0 + ((Y1 - Y0) * Integer (S)) / Integer (Steps);
         begin
            if PX >= 0 and then PY >= 0 then
               UI.Fill_Rect (C, (Natural (PX), Natural (PY), 2, 2), Col);
            end if;
         end;
      end loop;
   end Draw_Line_Glow;

   ----------------------------------------------------------------------------
   --  Custom Block 1: Phosphor LCD Display + Live Spectrum + Album Art
   ----------------------------------------------------------------------------
   procedure Draw_LCD_Deck_Block
     (V      : View_State;
      C      : UI.Canvas;
      Area   : UI.Rect;
      Colors : UI.Theme)
   is
      Has_T   : constant Boolean := MM.Has_Active (V.Model);
      Elap_S  : constant Natural := V.Model.Position_Ms / 1000;
      Is_Live : constant Boolean :=
        Has_T and then V.Model.Tracks (V.Model.Active_Track).Is_Stream;
      Art_S   : constant Natural := Natural'Min (92, Area.h);
      LCD_R   : constant UI.Rect :=
        (Area.x, Area.y,
         (if Area.w > Art_S + Metrics.Space_M then Area.w - Art_S - Metrics.Space_M else Area.w),
         Area.h);
      Art_R   : constant UI.Rect :=
        (LCD_R.x + LCD_R.w + Metrics.Space_M, Area.y + (Area.h - Art_S) / 2, Art_S, Art_S);
   begin
      if UI.Is_Empty (Area) then
         return;
      end if;

      --  Recessed dark-slate phosphor LCD bezel
      UI.Fill_Rect (C, LCD_R, UI.Color (16#FF12_1920#));
      UI.Stroke_Rect (C, LCD_R, Colors.edge, Colors.highlight);
      if LCD_R.w > 4 and then LCD_R.h > 4 then
         UI.Stroke_Rect
           (C, (LCD_R.x + 1, LCD_R.y + 1, LCD_R.w - 2, LCD_R.h - 2),
            UI.Color (16#FF0A_0F14#), UI.Color (16#FF2A_3946#));
      end if;

      --  7-segment glowing elapsed timer on top-left of LCD
      Draw_LCD_Time (C, LCD_R.x + 14, LCD_R.y + 10, MM.Format_MMSS (Elap_S));

      --  Live 16-band LED Spectrum Analyzer directly below timer
      declare
         Spec_X   : constant Natural := LCD_R.x + 14;
         Spec_Y   : constant Natural := LCD_R.y + 47;
         Spec_H   : constant Natural := 38;
         Bar_W    : constant Natural := 8;
         Bar_G    : constant Natural := 3;
         Seg_H    : constant Natural := 3;
         Seg_G    : constant Natural := 1;
         Step_Y   : constant Natural := Seg_H + Seg_G;
         Max_Segs : constant Natural := Spec_H / Step_Y;
      begin
         for Band in AC.Spec_Band_Index loop
            declare
               BX   : constant Natural := Spec_X + (Band - 1) * (Bar_W + Bar_G);
               Lvl  : constant Natural := V.Model.Spectrum.Bars (Band);
               Pk   : constant Natural := V.Model.Spectrum.Peaks (Band);
               LitN : constant Natural := (Lvl * Max_Segs + 50) / 100;
               Pk_S : constant Natural := (Pk * Max_Segs + 50) / 100;
            begin
               for S in 1 .. Max_Segs loop
                  declare
                     SY  : constant Natural := Spec_Y + Spec_H - S * Step_Y;
                     Col : UI.Color;
                  begin
                     if S <= LitN then
                        if S >= Max_Segs - 1 then
                           Col := UI.Color (16#FFEF_4444#);
                        elsif S >= Max_Segs - 4 then
                           Col := UI.Color (16#FFF5_9E0B#);
                        else
                           Col := UI.Color (16#FF3D_D68C#);
                        end if;
                     elsif S = Pk_S and then Pk > 4 then
                        Col := UI.Color (16#FFD6_F8E2#);
                     else
                        Col := UI.Color (16#FF1A_252E#);
                     end if;
                     UI.Fill_Rect (C, (BX, SY, Bar_W, Seg_H), Col);
                  end;
               end loop;
            end;
         end loop;
      end;

      --  Clean track metadata on right of spectrum (NO noisy healthy-state pills!)
      declare
         Info_X : constant Natural := LCD_R.x + 202;
         Room   : constant Natural :=
           (if LCD_R.x + LCD_R.w > Info_X + 12 then LCD_R.x + LCD_R.w - Info_X - 12 else 0);
         Clip   : constant UI.Canvas :=
           UI.With_Clip (C, (Info_X, LCD_R.y + 6, Room, UI.Sub_Clamp (LCD_R.h, 12)));
         Title_S : constant String :=
           (if Has_T
            then AC.Image (V.Model.Tracks (V.Model.Active_Track).Artist) & " - "
                 & AC.Image (V.Model.Tracks (V.Model.Active_Track).Title)
            else "CuBit Amp");
         Sub_S   : constant String :=
           (if not Has_T then ""
            elsif Is_Live then
              (if V.Model.Tracks (V.Model.Active_Track).Album.Len > 0
               then AC.Image (V.Model.Tracks (V.Model.Active_Track).Album) & " · "
               else "")
              & AC.Format_Tag (V.Model.Tracks (V.Model.Active_Track).Format) & " · "
              & Trim_Nat (V.Model.Tracks (V.Model.Active_Track).Bitrate_Kbps) & " kbps · "
              & Trim_Nat (V.Model.Tracks (V.Model.Active_Track).Sample_Rate / 1000) & "."
              & Trim_Nat ((V.Model.Tracks (V.Model.Active_Track).Sample_Rate mod 1000) / 100)
              & " kHz · Live"
            else
              AC.Image (V.Model.Tracks (V.Model.Active_Track).Album) & " · "
              & AC.Format_Tag (V.Model.Tracks (V.Model.Active_Track).Format) & " · "
              & Trim_Nat (V.Model.Tracks (V.Model.Active_Track).Bitrate_Kbps) & " kbps · "
              & Trim_Nat (V.Model.Tracks (V.Model.Active_Track).Sample_Rate / 1000) & "."
              & Trim_Nat ((V.Model.Tracks (V.Model.Active_Track).Sample_Rate mod 1000) / 100)
              & " kHz");
         State_Base : constant String :=
           (case V.Model.Status is
              when MM.State_Playing => (if Is_Live and then not V.Model.Stream_Live
                                        then "Buffering live stream"
                                        else "Playing"),
              when MM.State_Paused  => "Paused",
              when MM.State_Stopped => "Stopped");
         Mode_S : constant String :=
           State_Base
           & (if V.Model.EQ.Enabled and then not V.Model.Show_EQ
              then " · EQ " & AC.Preset_Name (V.Model.EQ.Preset) else "")
           & (if V.Model.Shuffle then " · Shuffle" else "")
           & (if V.Model.Repeat then " · Repeat" else "");
      begin
         if Room > 24 then
            UI.Draw_Emphasis_Text_Transparent
              (Clip, Info_X, LCD_R.y + 13, Title_S, UI.Color (16#FFD8_F8E4#));
            UI.Draw_UI_Text_Transparent
              (Clip, Info_X, LCD_R.y + 39, Sub_S, UI.Color (16#FF7E_B8C6#));
            UI.Draw_UI_Text_Transparent
              (Clip, Info_X, LCD_R.y + 62, Mode_S, UI.Color (16#FF8E_A6B8#));
         end if;
      end;

      if Area.w > Art_S + Metrics.Space_M then
         if V.Has_Cover and then V.Cover_W > 0 and then V.Cover_H > 0 then
            UI.Draw_Raised_Box (C, Art_R, Colors);
            declare
               InR : constant UI.Rect :=
                 (Art_R.x + 3, Art_R.y + 3,
                  (if Art_R.w > 6 then Art_R.w - 6 else 0),
                  (if Art_R.h > 6 then Art_R.h - 6 else 0));
            begin
               if InR.w > 0 and then InR.h > 0 then
                  for Y in 0 .. InR.h - 1 loop
                     declare
                        SY : constant Natural := (Y * V.Cover_H) / InR.h;
                     begin
                        for X in 0 .. InR.w - 1 loop
                           declare
                              SX : constant Natural := (X * V.Cover_W) / InR.w;
                              Px : constant Unsigned_32 := V.Cover_Pixels (SY * V.Cover_W + SX);
                           begin
                              UI.Set_Pixel (C, InR.x + X, InR.y + Y, UI.Color (Px or 16#FF00_0000#));
                           end;
                        end loop;
                     end;
                  end loop;
               end if;
            end;
         else
            Draw_Cover_Art
              (C, Art_R,
               (if Has_T then V.Model.Tracks (V.Model.Active_Track).Cover_Style else 1),
               Colors);
         end if;
      end if;
   end Draw_LCD_Deck_Block;

   ----------------------------------------------------------------------------
   --  Custom Block 2: 10-Band Graphic Equalizer Well (Preamp + 10 Vertical Sliders)
   ----------------------------------------------------------------------------
   procedure Draw_EQ_Well_Block
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out State.UI_State;
      Map    : in out Ctrls.Control_Map;
      RR     : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme)
   is
      Scale_W : constant Natural := (if RR.w >= 350 then 46 else 30);
      Top_P   : constant Natural := 8;
      Bot_L   : constant Natural := 22;
      Sl_H    : constant Natural := (if RR.h > Top_P + Bot_L then RR.h - Top_P - Bot_L else 40);
      Sl_Y    : constant Natural := RR.y + Top_P;
      Zero_Y  : constant Natural := Sl_Y + Sl_H / 2;
      Pre_X   : constant Natural := RR.x + Scale_W + 4;
      Band0_X : constant Natural := Pre_X + 24;
      Avail_W : constant Natural :=
        (if RR.x + RR.w > Band0_X + 6 then RR.x + RR.w - Band0_X - 6 else 200);
      Col_W   : constant Natural := Natural'Max (20, Avail_W / 10);
      Pre_Val : Natural := V.Model.EQ.Preamp;
      Pts_X   : array (AC.EQ_Band_Index) of Integer;
      Pts_Y   : array (AC.EQ_Band_Index) of Integer;
      Clip    : constant UI.Canvas := UI.With_Clip (C, RR);
   begin
      if UI.Is_Empty (RR) then
         return;
      end if;
      UI.Fill_Rect (C, RR, UI.Color (16#FF12_1920#));
      UI.Stroke_Rect (C, RR, Colors.edge, Colors.highlight);
      UI.Fill_Rect
        (C, (RR.x + Scale_W, Zero_Y, UI.Sub_Clamp (RR.w, Scale_W + 6), 1),
         UI.Color (16#FF24_3442#));

      --  +12 / 0 / -12 dB labels (adapt compactly at narrow width)
      if Scale_W >= 46 then
         UI.Draw_UI_Text_Transparent (Clip, RR.x + 5,  Sl_Y,            "+12 dB", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (Clip, RR.x + 12, Zero_Y - 6,      "0 dB",   UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (Clip, RR.x + 6,  Sl_Y + Sl_H - 13, "-12 dB", UI.Color (16#FF7E_96AA#));
      else
         UI.Draw_UI_Text_Transparent (Clip, RR.x + 3, Sl_Y,            "+12", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (Clip, RR.x + 9, Zero_Y - 6,      "0",   UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (Clip, RR.x + 3, Sl_Y + Sl_H - 13, "-12", UI.Color (16#FF7E_96AA#));
      end if;

      --  Glowing EQ curve spline behind sliders
      for Band in AC.EQ_Band_Index loop
         declare
            BX : constant Natural := Band0_X + (Band - 1) * Col_W;
            SR : constant UI.Rect := (BX, Sl_Y, Col_W, Sl_H);
            LY : constant UI.Vertical_Slider_Layout :=
              UI.Layout_Vertical_Slider (SR, 0, 24, V.Model.EQ.Bands (Band));
         begin
            Pts_X (Band) := Integer (LY.thumb.x + LY.thumb.w / 2);
            Pts_Y (Band) := Integer (LY.thumb.y + LY.thumb.h / 2);
         end;
      end loop;
      for Band in 1 .. AC.EQ_Band_Count - 1 loop
         Draw_Line_Glow
           (Clip, Pts_X (Band), Pts_Y (Band), Pts_X (Band + 1), Pts_Y (Band + 1),
            (if V.Model.EQ.Enabled then UI.Color (16#FF52_E0A4#) else UI.Color (16#FF3A_4B59#)));
      end loop;

      --  Preamp Vertical_Slider
      Named_Vertical_Slider
        (C, UI_St, Map, ID_EQ_PREAMP, (Pre_X, Sl_Y, 22, Sl_H), Damage, Colors,
         0, 24, Pre_Val, "Equalizer preamp");
      if Pre_Val /= V.Model.EQ.Preamp then
         V.Model.EQ.Preamp := Pre_Val;
      end if;
      UI.Draw_UI_Text_Transparent
        (Clip, Pre_X + 1, Sl_Y + Sl_H + 3, "Pre", UI.Color (16#FF94_A8BA#));

      --  10 Frequency Band Vertical_Sliders (60 Hz .. 16K Hz)
      for Band in AC.EQ_Band_Index loop
         declare
            BX  : constant Natural := Band0_X + (Band - 1) * Col_W;
            Val : Natural := V.Model.EQ.Bands (Band);
            Lbl : constant String := AC.Band_Label (Band);
            LW  : constant Natural := UI.UI_Text_Width (Lbl);
         begin
            Named_Vertical_Slider
              (C, UI_St, Map, ID_EQ_BAND_BASE + Ctrls.Control_ID (Band - 1),
               (BX, Sl_Y, Col_W, Sl_H), Damage, Colors, 0, 24, Val,
               "Equalizer " & Lbl & " Hz");
            if Val /= V.Model.EQ.Bands (Band) then
               V.Model.EQ.Bands (Band) := Val;
            end if;
            if Col_W >= 29 or else (Band mod 2) = 1 then
               UI.Draw_UI_Text_Transparent
                 (Clip, BX + (if Col_W > LW then (Col_W - LW) / 2 else 0),
                  Sl_Y + Sl_H + 3, Lbl, UI.Color (16#FF94_A8BA#));
            end if;
         end;
      end loop;
   end Draw_EQ_Well_Block;

   ----------------------------------------------------------------------------
   --  Custom Block 3: Internet Radio Station List (CuBit Isometric icons, zero badges)
   ----------------------------------------------------------------------------
   procedure Draw_Stations_Block
     (V          : in out View_State;
      C          : UI.Canvas;
      UI_St      : in out State.UI_State;
      Map        : in out Ctrls.Control_Map;
      List_R     : UI.Rect;
      Damage     : UI.Rect;
      Colors     : UI.Theme;
      Popup_Open : Boolean;
      Action     : in out Host_Action)
   is
      Row_H     : constant Positive := Metrics.Compact_Row_Height;
      Vis_N     : constant Natural := (if List_R.h > 2 then (List_R.h - 2) / Row_H else 0);
      Need_SB   : constant Boolean := V.Model.Station_Count > Vis_N and then Vis_N > 0 and then List_R.w > 24;
      View_R    : constant UI.Rect :=
        (List_R.x + 1, List_R.y + 1,
         (if Need_SB then List_R.w - 16 else UI.Sub_Clamp (List_R.w, 2)),
         UI.Sub_Clamp (List_R.h, 2));
      SB_R      : constant UI.Rect :=
        (if Need_SB then (List_R.x + List_R.w - 15, List_R.y + 1, 14, UI.Sub_Clamp (List_R.h, 2))
         else (0, 0, 0, 0));
      Max_Top   : constant Natural :=
        (if V.Model.Station_Count > Vis_N then V.Model.Station_Count - Vis_N else 0);
      SB_Res    : UI.Widget_Result;
      pragma Warnings (Off, SB_Res);
   begin
      V.Station_Rect := List_R;
      if UI.Is_Empty (List_R) then
         return;
      end if;

      if V.Station_Top > Max_Top then
         V.Station_Top := Max_Top;
      end if;

      UI.Draw_Sunken_Box (C, List_R, Colors.field, Colors);

      if Need_SB then
         Widgets.Vertical_Scrollbar
           (C, UI_St, Map, ID_SRC_SCROLL, SB_R, Damage, Colors,
            0, V.Model.Station_Count - 1, V.Station_Top, SB_Res,
            pageSize => Positive'Max (1, Vis_N), wheelArea => List_R);
         if V.Station_Top > Max_Top then
            V.Station_Top := Max_Top;
         end if;
      end if;

      Ctrls.Add_Surface (Map, ID_SRC_SURF, View_R);
      V.Hovered_Sta := 0;

      if V.Model.Station_Count = 0 then
         declare
            Icon_X : constant Natural := View_R.x + (if View_R.w > 32 then (View_R.w - 32) / 2 else 0);
            Icon_Y : constant Natural := View_R.y + 10;
            Msg    : constant String := "No radio stations saved. Click Add or Import.";
            Msg_W  : constant Natural := UI.UI_Text_Width (Msg);
            Msg_X  : constant Natural := View_R.x + (if View_R.w > Msg_W then (View_R.w - Msg_W) / 2 else 6);
         begin
            if View_R.h >= 62 then
               Icons.Draw_Icon (C, (Icon_X, Icon_Y, 32, 32), V.Hero_Icons (Hero_Radio));
               UI.Draw_UI_Text_Transparent
                 (UI.With_Clip (C, View_R), Msg_X, Icon_Y + 38, Msg, Colors.muted);
            else
               UI.Draw_UI_Text_Transparent
                 (UI.With_Clip (C, View_R), View_R.x + 8, View_R.y + 8, Msg, Colors.muted);
            end if;
         end;
         return;
      end if;

      for Row_Off in 0 .. Natural'Max (1, Vis_N) - 1 loop
         declare
            I : constant Positive := V.Station_Top + Row_Off + 1;
         begin
            exit when I > V.Model.Station_Count;
            exit when Row_Off * Row_H + Row_H > View_R.h;
            declare
               S     : MM.Radio_Station renames V.Model.Stations (I);
               RB    : constant UI.Rect := (View_R.x, View_R.y + Row_Off * Row_H, View_R.w, Row_H);
               Sel   : constant Boolean := (I = V.Model.Active_Station and then V.Model.ICY_Connected);
               Hot   : constant Boolean :=
                 not Popup_Open and then UI_St.pointer.enabled
                 and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, RB);
               Fmt_S : constant String :=
                 (if S.Format = AC.Fmt_FLAC then "FLAC"
                  else Trim_Nat (S.Bitrate_Kbps) & "k " & AC.Format_Tag (S.Format));
               Fmt_W : constant Natural := UI.UI_Text_Width (Fmt_S);
               Name_W : constant Natural :=
                 (if RB.w > Fmt_W + 38 then RB.w - Fmt_W - 38 else 40);
               TY    : constant Natural :=
                 RB.y + (if RB.h > UI.UI_Text_Height then (RB.h - UI.UI_Text_Height) / 2 else 0);
            begin
               if Hot then
                  V.Hovered_Sta := I;
               end if;
               if Sel then
                  UI.Fill_Rect (C, RB, Colors.selection);
               elsif Hot then
                  UI.Fill_Rect (C, RB, Colors.panel);
               end if;

               --  Cached 16px CuBit Isometric radio icon
               Icons.Draw_Icon
                 (C, (RB.x + 6, RB.y + (Row_H - 16) / 2, 16, 16), V.Small_Icons (Icon_Radio));

               --  Station name (clipped cleanly; zero truncation audit noise)
               if Sel then
                  UI.Draw_Emphasis_Text_Transparent
                    (UI.With_Clip (C, (RB.x + 26, RB.y, Name_W, RB.h)),
                     RB.x + 26, TY, AC.Image (S.Name), Colors.selectionText);
               else
                  UI.Draw_UI_Text_Transparent
                    (UI.With_Clip (C, (RB.x + 26, RB.y, Name_W, RB.h)),
                     RB.x + 26, TY, AC.Image (S.Name), Colors.text);
               end if;

               --  Calm right-aligned codec text (NO badge pills on static formats!)
               UI.Draw_UI_Text_Transparent
                 (UI.With_Clip (C, RB),
                  RB.x + UI.Sub_Clamp (RB.w, Fmt_W + 8), TY, Fmt_S,
                  (if Sel then Colors.selectionText else Colors.muted));

               if not Popup_Open and then Hot and then UI_St.pointer.pressed then
                  MM.Tune_Station (V.Model, I);
                  Clear_Stream_Error (V);
                  Set_Status (V, "Tuning " & AC.Image (S.Name) & "...");
                  Action := Action_Now_Playing_Changed;
               end if;
            end;
         end;
      end loop;
   end Draw_Stations_Block;

   ----------------------------------------------------------------------------
   --  Custom Block 4: Sunken Playlist Table with Scrollbar & Empty State
   ----------------------------------------------------------------------------
   procedure Draw_Playlist_Block
     (V          : in out View_State;
      C          : UI.Canvas;
      UI_St      : in out State.UI_State;
      Map        : in out Ctrls.Control_Map;
      TR         : UI.Rect;
      Damage     : UI.Rect;
      Colors     : UI.Theme;
      Popup_Open : Boolean;
      Action     : in out Host_Action)
   is
      HeaderH : constant Positive := Metrics.Compact_Row_Height;
      Row_H   : constant Positive := Metrics.Compact_Row_Height;
      H_Rect  : constant UI.Rect := (TR.x + 1, TR.y + 1, UI.Sub_Clamp (TR.w, 2), Natural'Min (HeaderH, UI.Sub_Clamp (TR.h, 2)));
      R_Area  : constant UI.Rect :=
        (TR.x + 1, TR.y + 1 + H_Rect.h,
         UI.Sub_Clamp (TR.w, 2),
         (if TR.h > H_Rect.h + 2 then TR.h - H_Rect.h - 2 else 0));
      Vis_N   : constant Natural := R_Area.h / Row_H;
      Need_SB : constant Boolean := V.Model.Visible_Count > Vis_N and then Vis_N > 0 and then R_Area.w > 24;
      R_View  : constant UI.Rect :=
        (R_Area.x, R_Area.y,
         (if Need_SB then R_Area.w - 15 else R_Area.w),
         R_Area.h);
      SB_R    : constant UI.Rect :=
        (if Need_SB then (R_Area.x + R_Area.w - 14, R_Area.y, 14, R_Area.h) else (0, 0, 0, 0));
      Max_Top : constant Natural :=
        (if V.Model.Visible_Count > Vis_N then V.Model.Visible_Count - Vis_N else 0);
      Right_F : constant Tables.Column_Flags := [4 => True, others => False];
      Hover_S : Boolean := False;
      SB_Res  : UI.Widget_Result;
      pragma Warnings (Off, SB_Res);

      function Col_Title (Col : Tables.Column_Index) return String is
        (case Col is
            when 1 => "#",
            when 2 => "Track & Artist",
            when 3 => "Format",
            when others => "Time");
      procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
   begin
      V.Playlist_Rect := R_Area;
      if UI.Is_Empty (TR) then
         return;
      end if;

      if V.Playlist_Top > Max_Top then
         V.Playlist_Top := Max_Top;
      end if;

      UI.Draw_Sunken_Box (C, TR, Colors.field, Colors);
      Draw_Hdr (C, UI_St, Map, ID_PL_COLS, H_Rect, Damage, Colors,
                V.PL_Cols, Right_Aligned => Right_F);

      if Need_SB then
         Widgets.Vertical_Scrollbar
           (C, UI_St, Map, ID_PL_SCROLL, SB_R, Damage, Colors,
            0, V.Model.Visible_Count - 1, V.Playlist_Top, SB_Res,
            pageSize => Positive'Max (1, Vis_N), wheelArea => R_Area);
         if V.Playlist_Top > Max_Top then
            V.Playlist_Top := Max_Top;
         end if;
      end if;

      Ctrls.Add_Surface (Map, ID_PL_SURF, R_View);

      if V.Model.Visible_Count = 0 then
         declare
            Icon_X : constant Natural := R_View.x + (if R_View.w > 32 then (R_View.w - 32) / 2 else 0);
            Icon_Y : constant Natural := R_View.y + 18;
            Msg    : constant String :=
              (if Filter_Edits.Content (V.Filter_Edit)'Length > 0
               then "No tracks match the current filter."
               else "Playlist is empty. Tune a radio station or open local tracks.");
            Msg_W  : constant Natural := UI.UI_Text_Width (Msg);
            Msg_X  : constant Natural := R_View.x + (if R_View.w > Msg_W then (R_View.w - Msg_W) / 2 else 8);
         begin
            if R_View.h >= 72 then
               Icons.Draw_Icon (C, (Icon_X, Icon_Y, 32, 32), V.Hero_Icons (Hero_Music));
               UI.Draw_UI_Text_Transparent
                 (UI.With_Clip (C, R_View), Msg_X, Icon_Y + 40, Msg, Colors.muted);
            else
               UI.Draw_UI_Text_Transparent
                 (UI.With_Clip (C, R_View), R_View.x + 8, R_View.y + 8, Msg, Colors.muted);
            end if;
         end;
         return;
      end if;

      Hover_S := not Popup_Open and then UI_St.pointer.enabled
                 and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R_View);
      V.Hovered_Row := 0;
      if Hover_S and then R_View.h > 0 and then UI_St.pointer.y >= R_View.y then
         declare
            Idx : constant Natural := V.Playlist_Top + ((UI_St.pointer.y - R_View.y) / Row_H) + 1;
         begin
            if Idx >= 1 and then Idx <= V.Model.Visible_Count then
               V.Hovered_Row := Idx;
               if not Popup_Open and then UI_St.pointer.pressed then
                  MM.Select_Track (V.Model, V.Model.Visible (Idx), Auto_Play => True);
                  Clear_Status (V);
                  Clear_Stream_Error (V);
                  Action := Action_Now_Playing_Changed;
               end if;
            end if;
         end;
      end if;

      for Row_Off in 0 .. Natural'Max (1, Vis_N) - 1 loop
         declare
            V_I : constant Positive := V.Playlist_Top + Row_Off + 1;
         begin
            exit when V_I > V.Model.Visible_Count;
            exit when Row_Off * Row_H + Row_H > R_View.h;
            declare
               T_Idx : constant Positive := V.Model.Visible (V_I);
               T     : MM.Track_Entry renames V.Model.Tracks (T_Idx);
               RBox  : constant UI.Rect := (R_View.x, R_View.y + Row_Off * Row_H, R_View.w, Row_H);
               Sel   : constant Boolean := (T_Idx = V.Model.Active_Track);
               Num_S : constant String := (if V_I < 10 then "0" else "") & Trim_Nat (V_I);

               function Cell (Col : Tables.Column_Index) return String is
                 (case Col is
                     when 1 => Num_S,
                     when 2 => AC.Image (T.Artist) & " - " & AC.Image (T.Title),
                     when 3 => AC.Format_Tag (T.Format),
                     when others => (if T.Is_Stream then "Live" else MM.Format_MMSS (T.Duration_Sec)));

               function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                 (if Sel then Default
                  elsif Col = 1 or else Col = 3 then Colors.muted
                  elsif Col = 4 and then T.Is_Stream then Colors.accent
                  else Default);

               procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
            begin
               Draw_Row (UI.With_Clip (C, R_View), RBox, Colors, V.PL_Cols,
                         Sel, V_I = V.Hovered_Row, Right_Aligned => Right_F);
            end;
         end;
      end loop;
   end Draw_Playlist_Block;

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
      P_Def      : constant Combo.Model := Preset_Model;
      Has_T      : constant Boolean := MM.Has_Active (V.Model);
      Elap_S     : constant Natural := V.Model.Position_Ms / 1000;
      Dur_S      : constant Natural :=
        (if Has_T then V.Model.Tracks (V.Model.Active_Track).Duration_Sec else 0);
      Is_Live    : constant Boolean :=
        Has_T and then V.Model.Tracks (V.Model.Active_Track).Is_Stream;
      Is_Mini    : constant Boolean := not V.Model.Show_EQ and then not V.Model.Show_Playlist;
      Buffering  : constant Boolean :=
        Is_Live and then V.Model.Status = MM.State_Playing and then not V.Model.Stream_Live;
      Help_Open  : constant Boolean := MD.Is_Open (V.Help_Dialog);
      Popup_Open : constant Boolean :=
        V.Add_Open or else Help_Open
        or else Combo.Is_Open (V.Preset_Combo)
        or else Menus.Is_Open (V.Menu_State);
      Max_S      : constant Natural := (if Dur_S > 0 then Dur_S else 100);
      Cur_S      : constant Natural := (if Is_Live then 100 else Natural'Min (Max_S, Elap_S));
      Vol_V      : constant Natural := (if V.Model.Muted then 0 else V.Model.Volume_Pct);
      Bal_V      : constant Natural := V.Model.Balance;
      Bal_Str    : constant String :=
        (if Bal_V < 45 then "L" elsif Bal_V > 55 then "R" else "C");
      Vol_Str    : constant String :=
        (if V.Model.Muted then "Mute" else Trim_Nat (Vol_V) & "%");
      Shuf_W     : constant Natural := Widgets.Toggle_Button_Width ("Shuf");
      Rep_W      : constant Natural := Widgets.Toggle_Button_Width ("Rep");
      PL_Title   : constant String :=
        "Playlist - " & Trim_Nat (V.Model.Visible_Count) & " tracks ("
        & MM.Format_MMSS (MM.Total_Playlist_Sec (V.Model)) & ")";
      Show_Lower : constant Boolean :=
        (V.Model.Show_EQ or else V.Model.Show_Playlist) and then Shell_Rect.h >= 340;
      F_Str      : constant String := Filter_Edits.Content (V.Filter_Edit);
      Ignored    : Boolean;
   begin
      Action := Action_None;
      Ensure_Icons_Loaded (V);
      TT.Clear (V.Tips);
      UI.Fill_Rect (C, Full, Colors.face);

      if not V.Split_Sized and then Shell_Rect.w > 600 then
         V.Split_Pos := (Shell_Rect.w * 42) / 100;
         V.Split_Sized := True;
      end if;

      -------------------------------------------------------------------------
      --  1. Build Canonical CuBit.UI.Boxes Layout Tree
      -------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell
        (V.Layout,
         Margin  => (if Is_Mini then Metrics.Space_S else Metrics.Space_M),
         Spacing => Metrics.Space_S);

         --  1A. Now Playing / Transport Deck (borderless tight stack in Mini Mode)
         if Is_Mini then
            B.Begin_Column
              (V.Layout,
               Spacing       => Metrics.Space_XS,
               Width_Growth  => B.Fill,
               Height_Growth => B.From_Content);
         else
            B.Begin_Section
              (V.Layout, "Now Playing",
               Padding       => Metrics.Space_S,
               Spacing       => Metrics.Space_S,
               Width_Growth  => B.Fill,
               Height_Growth => B.From_Content);
         end if;

            --  LCD Display + 16-Band Spectrum + Cover Art Canvas
            B.Add_Block
              (V.Layout, ID_LCD_BLK,
               B.Expand_Hint (Minimum => 300),
               B.Fixed_Hint (92));

            --  Seek Scrubber + Duration + Exception-Only Badges
            B.Begin_Row
              (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
               Width_Growth => B.Fill);
               B.Add_Slider
                 (V.Layout, Cur_S, 0, Max_S, B.Widget_Id (ID_SEEK_SLIDER),
                  Enabled         => not Is_Live,
                  Min_Width       => 140,
                  Pref_Width      => 400,
                  Fill            => True,
                  Accessible_Name => "Playback position");
               B.Add_Label
                 (V.Layout,
                  (if Is_Live then "Live" else MM.Format_MMSS (Dur_S)),
                  (if Is_Live then B.Heading_Text else B.Muted_Text));
               if V.Model.Muted then
                  B.Add_Badge (V.Layout, "Muted", B.Badge_Danger);
               end if;
               if Buffering then
                  B.Add_Badge (V.Layout, "Buffering", B.Badge_Danger);
               end if;
               if V.Stream_Error_Len > 0 then
                  B.Add_Badge (V.Layout, "Stream Error", B.Badge_Danger);
               end if;
            B.End_Box (V.Layout);

            --  Transport, Mode Toggles & Volume/Balance Flow Row (wraps cleanly on narrow widths)
            B.Begin_Flow_Row
              (V.Layout,
               Spacing      => Metrics.Space_XS,
               Row_Spacing  => Metrics.Space_XS,
               Align        => B.Align_Center,
               Width_Growth => B.Fill);

               --  Transport button cluster (3D beveled cached CVIF stock icon buttons)
               B.Begin_Row (V.Layout, Spacing => Metrics.Space_XS, Align => B.Align_Center);
                  BR.Add_Icon_Button
                    (V.Layout, "", B.Widget_Id (ID_BTN_PREV),
                     Icon_Slot       => Small_Slot (Icon_Media_Prev),
                     Icon_Size       => 16,
                     Accessible_Name => "Previous track");
                  BR.Add_Icon_Button
                    (V.Layout, "", B.Widget_Id (ID_BTN_PLAY),
                     Icon_Slot       => Small_Slot
                       (if V.Model.Status = MM.State_Playing
                        then Icon_Media_Pause else Icon_Media_Play),
                     Icon_Size       => 16,
                     Selected        => V.Model.Status = MM.State_Playing,
                     Accessible_Name => (if V.Model.Status = MM.State_Playing
                                         then "Pause" else "Play"));
                  BR.Add_Icon_Button
                    (V.Layout, "", B.Widget_Id (ID_BTN_STOP),
                     Icon_Slot       => Small_Slot (Icon_Media_Stop),
                     Icon_Size       => 16,
                     Accessible_Name => "Stop");
                  BR.Add_Icon_Button
                    (V.Layout, "", B.Widget_Id (ID_BTN_NEXT),
                     Icon_Slot       => Small_Slot (Icon_Media_Next),
                     Icon_Size       => 16,
                     Accessible_Name => "Next track");
               B.End_Box (V.Layout);

               --  Mode toggles: Shuf, Rep (Toggle_Button), Mini (EQ/PL/Radio live in View menu + hotkeys)
               B.Begin_Row (V.Layout, Spacing => Metrics.Space_XS, Align => B.Align_Center);
                  B.Add_Block (V.Layout, B.Widget_Id (ID_BTN_SHUFFLE), B.Fixed_Hint (Shuf_W), B.Fixed_Hint (Metrics.Control_Height));
                  B.Add_Block (V.Layout, B.Widget_Id (ID_BTN_REPEAT),  B.Fixed_Hint (Rep_W),  B.Fixed_Hint (Metrics.Control_Height));
                  B.Add_Block (V.Layout, B.Widget_Id (ID_BTN_MINI), B.Fixed_Hint (30), B.Fixed_Hint (Metrics.Control_Height));
               B.End_Box (V.Layout);

               --  Volume, Mute, Balance & Contextual Help
               B.Begin_Row (V.Layout, Spacing => Metrics.Space_XS, Align => B.Align_Center);
                  BR.Add_Icon_Button
                    (V.Layout, "", B.Widget_Id (ID_BTN_MUTE),
                     Icon_Slot       => (if V.Model.Muted
                                         then Small_Slot (Icon_Volume_Muted)
                                         else Small_Slot (Icon_Volume)),
                     Icon_Size       => 16,
                     Tone            => (if V.Model.Muted then B.Button_Normal else B.Button_Quiet),
                     Accessible_Name => (if V.Model.Muted then "Unmute audio" else "Mute audio"));
                  B.Add_Slider
                    (V.Layout, Vol_V, 0, 100, B.Widget_Id (ID_VOL_SLIDER),
                     Min_Width       => 54,
                     Pref_Width      => 68,
                     Accessible_Name => "Volume");
                  B.Add_Block
                    (V.Layout, ID_VOL_LABEL,
                     B.Fixed_Hint
                       (Natural'Max (UI.UI_Text_Width ("100%"), UI.UI_Text_Width ("Mute")) + 2),
                     B.Fixed_Hint (Metrics.Control_Height));
                  B.Add_Slider
                    (V.Layout, Bal_V, 0, 100, B.Widget_Id (ID_BAL_SLIDER),
                     Min_Width       => 36,
                     Pref_Width      => 44,
                     Accessible_Name => "Stereo balance");
                  B.Add_Label (V.Layout, Bal_Str, B.Muted_Text);
                  B.Add_Context_Help
                    (V.Layout, B.Widget_Id (ID_HELP_AUDIO),
                     Title => "Audio Pipeline & Mixer",
                     Text  => "Lossless 48 kHz stereo playback routed to mixer.svc." & ASCII.LF
                              & "Local FLAC, MP3, Ogg Vorbis, and WAV files plus HTTPS Internet Radio "
                              & "streams pass through the 10-band graphic equalizer before mixing. "
                              & "Use Space to play/pause, M to mute, and W for Mini Player mode.");
               B.End_Box (V.Layout);
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         --  1B. Lower Workspace: Resizable Split (EQ + Sources | Playlist) or Single Pane
         if Show_Lower then
            if V.Model.Show_EQ and then V.Model.Show_Playlist then
               B.Begin_Split
                 (V.Layout, B.Widget_Id (ID_SPLIT_LOWER),
                  Position     => V.Split_Pos,
                  Vertical     => True,
                  Min_First    => 280,
                  Min_Second   => 280,
                  Divider_Size => 7);
            end if;

            if V.Model.Show_EQ then
               B.Begin_Scroll
                 (V.Layout, ID_LEFT_SCROLL,
                  Scroll_Y      => V.Left_Scroll_Y,
                  Min_Height    => 160,
                  Padding       => 0,
                  Spacing       => Metrics.Space_S,
                  Sunken        => False,
                  Width_Growth  => B.Fill,
                  Height_Growth => B.Fill);

                  --  10-Band Graphic Equalizer Section
                  B.Begin_Section
                    (V.Layout, "10-Band Equalizer",
                     Padding       => Metrics.Space_S,
                     Spacing       => Metrics.Space_S,
                     Width_Growth  => B.Fill,
                     Height_Growth => B.From_Content);
                     B.Begin_Flow_Row
                       (V.Layout,
                        Spacing      => Metrics.Space_XS,
                        Row_Spacing  => Metrics.Space_XS,
                        Align        => B.Align_Center,
                        Width_Growth => B.Fill);
                        B.Add_Checkbox (V.Layout, "On",   V.Model.EQ.Enabled, B.Widget_Id (ID_EQ_ON));
                        B.Add_Checkbox (V.Layout, "Auto", V.Model.EQ_Auto,    B.Widget_Id (ID_EQ_AUTO));
                        B.Add_Block
                          (V.Layout, ID_EQ_PRESET_BLK,
                           B.Fixed_Hint (108),
                           B.Fixed_Hint (Metrics.Control_Height));
                        BR.Add_Icon_Button
                          (V.Layout, "Reset", B.Widget_Id (ID_EQ_RESET),
                           Icon_Slot => Small_Slot (Icon_Reset),
                           Icon_Size => 16);
                     B.End_Box (V.Layout);

                     B.Add_Block
                       (V.Layout, ID_EQ_WELL_BLK,
                        B.Expand_Hint (Minimum => 220),
                        B.Fixed_Hint (108));
                  B.End_Box (V.Layout);

                  --  Sources & Internet Radio Section
                  B.Begin_Section
                    (V.Layout, "Sources & Internet Radio",
                     Padding       => Metrics.Space_S,
                     Spacing       => Metrics.Space_S,
                     Width_Growth  => B.Fill,
                     Height_Growth => B.Fill);

                     B.Begin_Row (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                        B.Add_Segmented
                          (V.Layout, "Local Library|Internet Radio",
                           MM.Source_Tab'Pos (V.Model.Active_Tab),
                           B.Widget_Id (ID_SRC_SEG_BASE));
                        B.Add_Glue (V.Layout);
                        B.Add_Context_Help
                          (V.Layout, B.Widget_Id (ID_HELP_LIBRARY),
                           Title => "Sources & Internet Radio",
                           Text  => "Play local tracks from @home/Music/ or HTTPS radio streams." & ASCII.LF
                                    & "Supports lossless FLAC, MP3, Ogg Vorbis, and WAV files, plus "
                                    & "HTTPS Ogg-FLAC and MP3/ICY streams saved in Config. Click any "
                                    & "station to tune immediately or import .ccl/.m3u/.pls lists.");
                     B.End_Box (V.Layout);

                     if V.Model.Active_Tab = MM.Tab_Internet_Radio then
                        B.Add_Block
                          (V.Layout, ID_SRC_LIST_BLK,
                           B.Expand_Hint (Minimum => 220),
                           B.Expand_Hint (Minimum => 104),
                           Scrolls => True);

                        B.Begin_Flow_Row
                          (V.Layout,
                           Spacing      => Metrics.Space_XS,
                           Row_Spacing  => Metrics.Space_XS,
                           Align        => B.Align_Center,
                           Width_Growth => B.Fill);
                           B.Add_Button (V.Layout, "Add", B.Widget_Id (ID_BTN_STA_ADD));
                           BR.Add_Icon_Button
                             (V.Layout, "Import", B.Widget_Id (ID_BTN_STA_IMP),
                              Icon_Slot => Small_Slot (Icon_Files),
                              Icon_Size => 16);
                           if V.Model.Active_Station in 1 .. V.Model.Station_Count then
                              B.Add_Button
                                (V.Layout, "Remove", B.Widget_Id (ID_BTN_STA_DEL),
                                 Tone => B.Button_Danger);
                           end if;
                           BR.Add_Icon_Button
                             (V.Layout, "Reset", B.Widget_Id (ID_BTN_STA_RST),
                              Icon_Slot => Small_Slot (Icon_Reset),
                              Icon_Size => 16);
                        B.End_Box (V.Layout);
                     else
                        B.Begin_Panel
                          (V.Layout, Sunken => True,
                           Padding => Metrics.Space_S,
                           Spacing => Metrics.Space_S,
                           Width_Growth => B.Fill,
                           Height_Growth => B.Fill);
                           B.Begin_Row (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                              B.Add_Icon (V.Layout, Hero_Slot (Hero_Files), Edge => 32);
                              B.Add_Label (V.Layout, MM.Library_Folder (V.Model), B.Heading_Text);
                           B.End_Box (V.Layout);
                           B.Begin_Flow_Row
                             (V.Layout,
                              Spacing      => Metrics.Space_XS,
                              Row_Spacing  => Metrics.Space_XS,
                              Align        => B.Align_Center,
                              Width_Growth => B.Fill);
                              BR.Add_Icon_Button
                                (V.Layout, "Open Folder...", B.Widget_Id (ID_BTN_OPEN_DIR),
                                 Icon_Slot => Small_Slot (Icon_Files),
                                 Icon_Size => 16,
                                 Tone      => B.Button_Accent);
                              BR.Add_Icon_Button
                                (V.Layout, "Open File...", B.Widget_Id (ID_BTN_OPEN_FILE),
                                 Icon_Slot => Small_Slot (Icon_Music),
                                 Icon_Size => 16);
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);
                     end if;
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            end if;

            if V.Model.Show_Playlist then
               B.Begin_Section
                 (V.Layout, PL_Title,
                  Padding       => Metrics.Space_S,
                  Spacing       => Metrics.Space_S,
                  Width_Growth  => B.Fill,
                  Height_Growth => B.Fill);

                  B.Begin_Flow_Row
                    (V.Layout,
                     Spacing      => Metrics.Space_XS,
                     Row_Spacing  => Metrics.Space_XS,
                     Align        => B.Align_Center,
                     Width_Growth => B.Fill);
                     B.Add_Block
                       (V.Layout, B.Widget_Id (ID_FILTER_EDIT),
                        B.Expand_Hint (Minimum => 100, Preferred => 180),
                        B.Fixed_Hint (Metrics.Control_Height));
                     BR.Add_Icon_Button
                       (V.Layout, "Folder...", B.Widget_Id (ID_BTN_PL_DIR),
                        Icon_Slot => Small_Slot (Icon_Files),
                        Icon_Size => 16);
                     BR.Add_Icon_Button
                       (V.Layout, "File...", B.Widget_Id (ID_BTN_PL_FILE),
                        Icon_Slot => Small_Slot (Icon_Music),
                        Icon_Size => 16);
                     B.Add_Button (V.Layout, "Clear", B.Widget_Id (ID_BTN_CLEAR));
                     BR.Add_Icon_Button
                       (V.Layout, "Save .m3u", B.Widget_Id (ID_BTN_M3U),
                        Icon_Slot => Small_Slot (Icon_Save),
                        Icon_Size => 16);
                  B.End_Box (V.Layout);

                  B.Add_Block
                    (V.Layout, ID_PL_TBL_BLK,
                     B.Expand_Hint (Minimum => 220),
                     B.Expand_Hint (Minimum => 80),
                     Scrolls => True);
               B.End_Box (V.Layout);
            end if;

            if V.Model.Show_EQ and then V.Model.Show_Playlist then
               B.End_Box (V.Layout);
            end if;
         else
            B.Add_Glue (V.Layout);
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

      --  Sync left-pane scroll offset if active
      if Show_Lower and then V.Model.Show_EQ then
         V.Left_Scroll_Y := BR.Scroll_Value_Of (V.Layout, ID_LEFT_SCROLL);
      end if;

      --  Interactive split sash drag
      if Show_Lower and then V.Model.Show_EQ and then V.Model.Show_Playlist and then not Popup_Open then
         declare
            Div : UI.Rect;
            Origin, Pos, Min_P, Max_P : Natural;
            Vert : Boolean;
            Div_Res : UI.Widget_Result;
            pragma Warnings (Off, Div_Res);
         begin
            B.Split_Info (V.Layout, B.Widget_Id (ID_SPLIT_LOWER), Div, Origin, Pos, Min_P, Max_P, Vert);
            if not UI.Is_Empty (Div) and then Max_P > Min_P then
               Div_Res := State.Button (UI_St, Div, State.Widget_ID (ID_SPLIT_LOWER));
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

      --  Transport tooltips + seek, volume, balance, and Boxes button activations
      TT.Set (V.Tips, ID_BTN_PREV, "Previous track", Hint => Chord_Z);
      TT.Set
        (V.Tips, ID_BTN_PLAY,
         (if V.Model.Status = MM.State_Playing then "Pause" else "Play"),
         Hint => Chord_Space);
      TT.Set (V.Tips, ID_BTN_STOP, "Stop", Hint => Keys."+" (Keys.V));
      TT.Set (V.Tips, ID_BTN_NEXT, "Next track", Hint => Chord_B);

      if not Popup_Open then
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_PREV)) then
            MM.Prev_Track (V.Model);
            Clear_Status (V);
            Clear_Stream_Error (V);
            Action := Action_Now_Playing_Changed;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_PLAY)) then
            MM.Toggle_Play (V.Model);
            Clear_Status (V);
            Action := Action_Now_Playing_Changed;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_STOP)) then
            MM.Stop (V.Model);
            Clear_Status (V);
            Clear_Stream_Error (V);
            Action := Action_Now_Playing_Changed;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_NEXT)) then
            MM.Next_Track (V.Model);
            Clear_Status (V);
            Clear_Stream_Error (V);
            Action := Action_Now_Playing_Changed;
         end if;
         if not Is_Live and then BR.Activated (V.Layout, B.Widget_Id (ID_SEEK_SLIDER)) then
            MM.Seek_To_Sec (V.Model, BR.Value_Of (V.Layout, B.Widget_Id (ID_SEEK_SLIDER)));
            Action := Action_Seek;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_VOL_SLIDER)) then
            declare
               New_Vol : constant Natural := BR.Value_Of (V.Layout, B.Widget_Id (ID_VOL_SLIDER));
            begin
               V.Model.Volume_Pct := Natural'Min (100, New_Vol);
               V.Model.Muted := (V.Model.Volume_Pct = 0);
               Action := Action_Now_Playing_Changed;
            end;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BAL_SLIDER)) then
            V.Model.Balance := Natural'Min (100, BR.Value_Of (V.Layout, B.Widget_Id (ID_BAL_SLIDER)));
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_MUTE)) then
            V.Model.Muted := not V.Model.Muted;
            Action := Action_Now_Playing_Changed;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_EQ_ON)) then
            V.Model.EQ.Enabled := not V.Model.EQ.Enabled;
            Action := Action_Now_Playing_Changed;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_EQ_AUTO)) then
            V.Model.EQ_Auto := not V.Model.EQ_Auto;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_EQ_RESET)) then
            AC.Reset_EQ (V.Model.EQ);
            Combo.Set_Selection (V.Preset_Combo, P_Def, 1);
            Set_Status (V, "Equalizer reset to Flat");
            Action := Action_Now_Playing_Changed;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_SRC_SEG_BASE)) then
            declare
               Sel : constant Natural := BR.Value_Of (V.Layout, B.Widget_Id (ID_SRC_SEG_BASE));
            begin
               if Sel <= 1 then
                  V.Model.Active_Tab := MM.Source_Tab'Val (Sel);
               end if;
            end;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_STA_ADD)) then
            Open_Add_Modal (V);
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_STA_IMP)) then
            Action := Action_Import_Stations;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_STA_DEL))
           and then V.Model.Active_Station in 1 .. V.Model.Station_Count
         then
            declare
               Rem_OK : Boolean := False;
            begin
               MM.Remove_Station (V.Model, V.Model.Active_Station, Rem_OK);
               if Rem_OK then
                  Set_Status (V, "Removed station & updated Config");
                  Action := Action_Stations_Changed;
               end if;
            end;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_STA_RST)) then
            Action := Action_Reset_Stations;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_OPEN_DIR))
           or else BR.Activated (V.Layout, B.Widget_Id (ID_BTN_PL_DIR))
         then
            Action := Action_Open_Folder;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_OPEN_FILE))
           or else BR.Activated (V.Layout, B.Widget_Id (ID_BTN_PL_FILE))
         then
            Action := Action_Open_File;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_M3U)) then
            Action := Action_Export_M3U;
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_CLEAR)) then
            MM.Clear_Playlist (V.Model);
            Set_Status (V, "Playlist cleared");
            Action := Action_Now_Playing_Changed;
         end if;
      end if;

      -------------------------------------------------------------------------
      --  3. Draw Custom Blocks (LCD Deck, Transport/Toggle Buttons, EQ, Lists)
      -------------------------------------------------------------------------
      Draw_LCD_Deck_Block (V, C, B.Bounds (V.Layout, ID_LCD_BLK), Colors);
      declare
         VR : constant UI.Rect := B.Bounds (V.Layout, ID_VOL_LABEL);
      begin
         if not UI.Is_Empty (VR) then
            declare
               TW : constant Natural := UI.UI_Text_Width (Vol_Str);
               TX : constant Natural :=
                 VR.x + (if VR.w > TW then VR.w - TW else 0);
               TY : constant Natural :=
                 VR.y + (if VR.h > UI.UI_Text_Height then (VR.h - UI.UI_Text_Height) / 2 else 0);
            begin
               UI.Draw_UI_Text_Transparent
                 (UI.With_Clip (C, VR), TX, TY, Vol_Str,
                  (if V.Model.Muted then Colors.danger else Colors.text));
            end;
         end if;
      end;

      --  Shuf/Rep Toggle_Buttons + Mini collapse/expand button
      declare
         Idle_St : State.UI_State;
         Act_Btn : Boolean := False;
         Btn_R   : UI.Widget_Result;
      begin
         if Popup_Open then
            Widgets.Toggle_Button
              (C, Idle_St, Map, ID_BTN_SHUFFLE, B.Bounds (V.Layout, B.Widget_Id (ID_BTN_SHUFFLE)),
               Damage, Colors, "Shuf", V.Model.Shuffle, Btn_R);
            Widgets.Toggle_Button
              (C, Idle_St, Map, ID_BTN_REPEAT, B.Bounds (V.Layout, B.Widget_Id (ID_BTN_REPEAT)),
               Damage, Colors, "Rep", V.Model.Repeat, Btn_R);
            Draw_Glyph_Button (C, Idle_St, Map, V.Tips, ID_BTN_MINI, B.Bounds (V.Layout, B.Widget_Id (ID_BTN_MINI)),
                               Damage, Colors, (if Is_Mini then Glyph_Expand else Glyph_Collapse),
                               (if Is_Mini then Colors.accent else Colors.text),
                               (if Is_Mini then "Expand player" else "Mini player"), Chord_W, Act_Btn);
         else
            Widgets.Toggle_Button
              (C, UI_St, Map, ID_BTN_SHUFFLE, B.Bounds (V.Layout, B.Widget_Id (ID_BTN_SHUFFLE)),
               Damage, Colors, "Shuf", V.Model.Shuffle, Btn_R);
            if Btn_R.activated then
               V.Model.Shuffle := not V.Model.Shuffle;
               Set_Status (V, (if V.Model.Shuffle then "Shuffle enabled" else "Shuffle disabled"));
            end if;

            Widgets.Toggle_Button
              (C, UI_St, Map, ID_BTN_REPEAT, B.Bounds (V.Layout, B.Widget_Id (ID_BTN_REPEAT)),
               Damage, Colors, "Rep", V.Model.Repeat, Btn_R);
            if Btn_R.activated then
               V.Model.Repeat := not V.Model.Repeat;
               Set_Status (V, (if V.Model.Repeat then "Repeat enabled" else "Repeat disabled"));
            end if;

            Draw_Glyph_Button (C, UI_St, Map, V.Tips, ID_BTN_MINI, B.Bounds (V.Layout, B.Widget_Id (ID_BTN_MINI)),
                               Damage, Colors, (if Is_Mini then Glyph_Expand else Glyph_Collapse),
                               (if Is_Mini then Colors.accent else Colors.text),
                               (if Is_Mini then "Expand player" else "Mini player"), Chord_W, Act_Btn);
            if Act_Btn then
               if Is_Mini then
                  V.Model.Show_EQ := True;
                  V.Model.Show_Playlist := True;
                  Clear_Status (V);
               else
                  V.Model.Show_EQ := False;
                  V.Model.Show_Playlist := False;
                  Set_Status (V, "Mini Player (press W to expand)");
               end if;
               Action := Action_Layout_Changed;
            end if;
         end if;
      end;

      --  Lower custom blocks: EQ sliders, Radio stations, Playlist filter + table
      if Show_Lower then
         if V.Model.Show_EQ then
            declare
               EQ_C  : constant UI.Canvas := BR.Clipped_Canvas (C, V.Layout, ID_EQ_WELL_BLK);
               EQ_R  : constant UI.Rect   := B.Bounds (V.Layout, ID_EQ_WELL_BLK);
               Sta_C : constant UI.Canvas := BR.Clipped_Canvas (C, V.Layout, ID_SRC_LIST_BLK);
               Sta_R : constant UI.Rect   := B.Bounds (V.Layout, ID_SRC_LIST_BLK);
            begin
               if not UI.Is_Empty (EQ_R) then
                  if Popup_Open then
                     declare
                        Idle_St : State.UI_State;
                     begin
                        Draw_EQ_Well_Block (V, EQ_C, Idle_St, Map, EQ_R, Damage, Colors);
                     end;
                  else
                     Draw_EQ_Well_Block (V, EQ_C, UI_St, Map, EQ_R, Damage, Colors);
                  end if;
               end if;

               if V.Model.Active_Tab = MM.Tab_Internet_Radio and then not UI.Is_Empty (Sta_R) then
                  Draw_Stations_Block
                    (V, Sta_C, UI_St, Map, Sta_R, Damage, Colors, Popup_Open, Action);
               end if;
            end;
         end if;

         if V.Model.Show_Playlist then
            --  Filter text edit field
            declare
               FR : constant UI.Rect := B.Bounds (V.Layout, B.Widget_Id (ID_FILTER_EDIT));
            begin
               if not UI.Is_Empty (FR) then
                  Ctrls.Add (Map, ID_FILTER_EDIT, FR, Damage, UI.Pointer_Text);
                  Ctrls.Record_Semantic
                    (Map, ID_FILTER_EDIT, A11y.Role_Text_Field, FR, "Filter playlist",
                     value => F_Str,
                     state => (Focused => V.Filter_Focus, others => False));
                  UI.Draw_Text_Edit_Field
                    (C, FR, Colors, F_Str,
                     Filter_Edits.Cursor (V.Filter_Edit) - 1,
                     Filter_Edits.Selection_First (V.Filter_Edit) - 1,
                     Filter_Edits.Selection_Last (V.Filter_Edit) - 1,
                     focused     => V.Filter_Focus,
                     hot         => (not Popup_Open and then UI_St.pointer.enabled
                                     and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, FR)),
                     placeholder => "Filter playlist (/)");
                  if not Popup_Open and then UI_St.pointer.pressed then
                     if UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, FR) then
                        V.Filter_Focus := True;
                     else
                        V.Filter_Focus := False;
                     end if;
                  end if;
               end if;
            end;

            Draw_Playlist_Block
              (V, C, UI_St, Map, B.Bounds (V.Layout, ID_PL_TBL_BLK),
               Damage, Colors, Popup_Open, Action);
         end if;
      end if;

      -------------------------------------------------------------------------
      --  4. Quiet Bottom Status Bar (Keycaps + App Identity; transient Lead only)
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
         Lead : constant String :=
           (if V.Stream_Error_Len > 0 then V.Stream_Error (1 .. V.Stream_Error_Len)
            elsif V.Status_Len > 0 then V.Status_Text (1 .. V.Status_Len)
            else "");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Space, "play");
         SL.Add_Hint (Line, Chord_Z, "prev");
         SL.Add_Hint (Line, Chord_B, "next");
         SL.Add_Hint (Line, Chord_E, "eq");
         SL.Add_Hint (Line, Chord_P, "pl");
         SL.Add_Hint (Line, Chord_W, "mini");
         SL.Add_Hint (Line, Chord_M, "mute");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead, Line, "CuBit Amp");
      end;

      -------------------------------------------------------------------------
      --  5. Top-Layer Overlays (EQ Preset Combo, Menu Bar, Add Station Modal, Help)
      -------------------------------------------------------------------------
      if Show_Lower and then V.Model.Show_EQ then
         declare
            Preset_R : constant UI.Rect := B.Bounds (V.Layout, ID_EQ_PRESET_BLK);
         begin
            if not UI.Is_Empty (Preset_R) then
               Combo.Sync_Selection
                 (V.Preset_Combo, P_Def, AC.EQ_Preset'Pos (V.Model.EQ.Preset) + 1);
               Combo.Draw
                 (C, Map, V.Preset_Combo, P_Def, ID_PRESET_COMBO, Preset_R, Colors,
                  Focused => False, Enabled => not Help_Open and then not V.Add_Open);
            end if;
         end;
      end if;
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      --  Auto-sized Add Radio Station Modal (clears Map so background never overlaps)
      if V.Add_Open then
         declare
            Modal_Box : UI.Rect;
            Nm_S      : constant String := Name_Edits.Content (V.Add_Name);
            Gn_S      : constant String := Name_Edits.Content (V.Add_Genre);
            Ur_S      : constant String := URL_Edits.Content (V.Add_URL);
         begin
            Ctrls.Clear (Map);
            B.Clear (V.Modal_Layout);
            B.Begin_Modal
              (V.Modal_Layout, "Add Internet Radio Station",
               Padding   => Metrics.Space_L,
               Spacing   => Metrics.Space_M,
               Min_Width => 460);
               B.Begin_Form (V.Modal_Layout, Row_Spacing => Metrics.Space_S);
                  B.Begin_Form_Row (V.Modal_Layout, "Name");
                     B.Add_Block
                       (V.Modal_Layout, B.Widget_Id (ID_ADD_NAME),
                        B.Expand_Hint (Minimum => 240, Preferred => 320),
                        B.Fixed_Hint (Metrics.Control_Height));
                  B.End_Box (V.Modal_Layout);
                  B.Begin_Form_Row (V.Modal_Layout, "Genre");
                     B.Add_Block
                       (V.Modal_Layout, B.Widget_Id (ID_ADD_GENRE),
                        B.Expand_Hint (Minimum => 240, Preferred => 320),
                        B.Fixed_Hint (Metrics.Control_Height));
                  B.End_Box (V.Modal_Layout);
                  B.Begin_Form_Row (V.Modal_Layout, "Stream URL");
                     B.Add_Block
                       (V.Modal_Layout, B.Widget_Id (ID_ADD_URL),
                        B.Expand_Hint (Minimum => 240, Preferred => 320),
                        B.Fixed_Hint (Metrics.Control_Height));
                  B.End_Box (V.Modal_Layout);
               B.End_Box (V.Modal_Layout);

               if V.Add_Err_Len > 0 then
                  B.Add_Badge
                    (V.Modal_Layout, V.Add_Err (1 .. V.Add_Err_Len), B.Badge_Danger);
               else
                  B.Add_Wrapping_Label
                    (V.Modal_Layout,
                     "Supports HTTPS Ogg-FLAC and MP3/ICY streams (saved to Config).",
                     B.Muted_Text);
               end if;

               B.Begin_Action_Bar (V.Modal_Layout, Spacing => Metrics.Space_S);
                  BR.Add_Button
                    (V.Modal_Layout, "Cancel", B.Widget_Id (ID_ADD_CANCEL),
                     Shortcut => Keys."+" (Keys.Escape));
                  BR.Add_Button
                    (V.Modal_Layout, "Add Station", B.Widget_Id (ID_ADD_SAVE),
                     Tone     => B.Button_Accent,
                     Shortcut => Keys."+" (Keys.Enter));
               B.End_Box (V.Modal_Layout);
            B.End_Box (V.Modal_Layout);

            B.Arrange_Modal (V.Modal_Layout, Full, Modal_Box);
            pragma Unreferenced (Modal_Box);

            BR.Draw (C, UI_St, Map, V.Modal_Layout, Colors, Damage, Retained_Input => False);

            --  Render the 3 modal Line_Edits with real cursors, placeholders & A11y names
            declare
               R1 : constant UI.Rect := B.Bounds (V.Modal_Layout, B.Widget_Id (ID_ADD_NAME));
               R2 : constant UI.Rect := B.Bounds (V.Modal_Layout, B.Widget_Id (ID_ADD_GENRE));
               R3 : constant UI.Rect := B.Bounds (V.Modal_Layout, B.Widget_Id (ID_ADD_URL));
            begin
               Ctrls.Add (Map, ID_ADD_NAME, R1, Damage, UI.Pointer_Text);
               Ctrls.Record_Semantic
                 (Map, ID_ADD_NAME, A11y.Role_Text_Field, R1, "Station name", value => Nm_S,
                  state => (Focused => V.Add_Focus = Field_Name, others => False));
               UI.Draw_Text_Edit_Field
                 (C, R1, Colors, Nm_S,
                  Name_Edits.Cursor (V.Add_Name) - 1,
                  Name_Edits.Selection_First (V.Add_Name) - 1,
                  Name_Edits.Selection_Last (V.Add_Name) - 1,
                  focused     => V.Add_Focus = Field_Name,
                  hot         => UI_St.pointer.enabled and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R1),
                  placeholder => "e.g. SomaFM - Lush");
               if UI_St.pointer.pressed and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R1) then
                  V.Add_Focus := Field_Name;
               end if;

               Ctrls.Add (Map, ID_ADD_GENRE, R2, Damage, UI.Pointer_Text);
               Ctrls.Record_Semantic
                 (Map, ID_ADD_GENRE, A11y.Role_Text_Field, R2, "Station genre", value => Gn_S,
                  state => (Focused => V.Add_Focus = Field_Genre, others => False));
               UI.Draw_Text_Edit_Field
                 (C, R2, Colors, Gn_S,
                  Name_Edits.Cursor (V.Add_Genre) - 1,
                  Name_Edits.Selection_First (V.Add_Genre) - 1,
                  Name_Edits.Selection_Last (V.Add_Genre) - 1,
                  focused     => V.Add_Focus = Field_Genre,
                  hot         => UI_St.pointer.enabled and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R2),
                  placeholder => "e.g. Electronic / Ambient");
               if UI_St.pointer.pressed and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R2) then
                  V.Add_Focus := Field_Genre;
               end if;

               Ctrls.Add (Map, ID_ADD_URL, R3, Damage, UI.Pointer_Text);
               Ctrls.Record_Semantic
                 (Map, ID_ADD_URL, A11y.Role_Text_Field, R3, "Stream URL", value => Ur_S,
                  state => (Focused => V.Add_Focus = Field_URL, others => False));
               UI.Draw_Text_Edit_Field
                 (C, R3, Colors, Ur_S,
                  URL_Edits.Cursor (V.Add_URL) - 1,
                  URL_Edits.Selection_First (V.Add_URL) - 1,
                  URL_Edits.Selection_Last (V.Add_URL) - 1,
                  focused     => V.Add_Focus = Field_URL,
                  hot         => UI_St.pointer.enabled and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R3),
                  placeholder => "https://...");
               if UI_St.pointer.pressed and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R3) then
                  V.Add_Focus := Field_URL;
               end if;
            end;

            if BR.Activated (V.Modal_Layout, B.Widget_Id (ID_ADD_SAVE)) then
               Submit_Add_Modal (V, Action);
            elsif BR.Activated (V.Modal_Layout, B.Widget_Id (ID_ADD_CANCEL)) then
               V.Add_Open := False;
               Set_Add_Err (V, "");
            end if;
         end;
      end if;

      if Help_Open then
         MD.Draw (C, V.Help_Dialog, Full, Colors, UI_St.pointer.x, UI_St.pointer.y);
      elsif not V.Add_Open then
         TT.Draw (C, V.Tip, V.Tips, Full, Colors);
      end if;
      pragma Unreferenced (Ignored);
   end Render;

   procedure Handle_Pointer
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      Target  : CuBit.UI.Controls.Control_ID;
      PAction : CuBit.UI.Controls.Pointer_Action;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      P_Def : constant Combo.Model := Preset_Model;
      Chg   : Boolean := False;
      Hnd   : Boolean := False;
   begin
      Handled := False;
      Action := Action_None;

      if V.Add_Open or else MD.Is_Open (V.Help_Dialog) then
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
                  when CMD_OPEN_DIR   => Action := Action_Open_Folder;
                  when CMD_OPEN_FILE  => Action := Action_Open_File;
                  when CMD_ADD_STA    => Open_Add_Modal (V);
                  when CMD_IMP_STA    => Action := Action_Import_Stations;
                  when CMD_SAVE_M3U   => Action := Action_Export_M3U;
                  when CMD_CLOSE      => Action := Action_Close;
                  when CMD_PLAY_PAUSE => MM.Toggle_Play (V.Model); Clear_Status (V); Action := Action_Now_Playing_Changed;
                  when CMD_STOP       => MM.Stop (V.Model); Clear_Status (V); Clear_Stream_Error (V); Action := Action_Now_Playing_Changed;
                  when CMD_PREV       => MM.Prev_Track (V.Model); Clear_Status (V); Clear_Stream_Error (V); Action := Action_Now_Playing_Changed;
                  when CMD_NEXT       => MM.Next_Track (V.Model); Clear_Status (V); Clear_Stream_Error (V); Action := Action_Now_Playing_Changed;
                  when CMD_SHUFFLE    => V.Model.Shuffle := not V.Model.Shuffle;
                  when CMD_REPEAT     => V.Model.Repeat := not V.Model.Repeat;
                  when CMD_TOG_EQ     => V.Model.Show_EQ := not V.Model.Show_EQ; Action := Action_Layout_Changed;
                  when CMD_TOG_PL     => V.Model.Show_Playlist := not V.Model.Show_Playlist; Action := Action_Layout_Changed;
                  when CMD_TOG_MINI   =>
                     if V.Model.Show_EQ or else V.Model.Show_Playlist then
                        V.Model.Show_EQ := False;
                        V.Model.Show_Playlist := False;
                     else
                        V.Model.Show_EQ := True;
                        V.Model.Show_Playlist := True;
                     end if;
                     Action := Action_Layout_Changed;
                  when CMD_TOG_RADIO  =>
                     V.Model.Show_EQ := True;
                     V.Model.Active_Tab :=
                       (if V.Model.Active_Tab = MM.Tab_Internet_Radio then MM.Tab_Local_Library else MM.Tab_Internet_Radio);
                     Action := Action_Layout_Changed;
                  when others         => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if V.Model.Show_EQ
        and then (Combo.Is_Open (V.Preset_Combo) or else Combo.Is_Combo_Control (ID_PRESET_COMBO, Target))
      then
         Combo.Handle_Pointer (V.Preset_Combo, P_Def, Map, ID_PRESET_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            declare
               Sel : constant Natural := Combo.Selection (V.Preset_Combo);
            begin
               if Sel >= 1 and then Sel <= 6 then
                  AC.Load_Preset (V.Model.EQ, AC.EQ_Preset'Val (Sel - 1));
                  Clear_Status (V);
                  Action := Action_Now_Playing_Changed;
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

      if V.Add_Open then
         if Key = Keys.Escape then
            V.Add_Open := False;
            Set_Add_Err (V, "");
            Handled := True;
            return;
         elsif Key = Keys.Tab then
            V.Add_Focus :=
              (case V.Add_Focus is
                  when Field_Name  => Field_Genre,
                  when Field_Genre => Field_URL,
                  when Field_URL   => Field_Name);
            Handled := True;
            return;
         elsif Key = Keys.Enter then
            Submit_Add_Modal (V, Action);
            Handled := True;
            return;
         elsif Key = Keys.Backspace or else Key = Keys.Delete then
            declare
               Mod_E : Boolean := False;
            begin
               case V.Add_Focus is
                  when Field_Name =>
                     if Key = Keys.Backspace then Name_Edits.Backspace (V.Add_Name, Mod_E);
                     else Name_Edits.Delete_Forward (V.Add_Name, Mod_E); end if;
                  when Field_Genre =>
                     if Key = Keys.Backspace then Name_Edits.Backspace (V.Add_Genre, Mod_E);
                     else Name_Edits.Delete_Forward (V.Add_Genre, Mod_E); end if;
                  when Field_URL =>
                     if Key = Keys.Backspace then URL_Edits.Backspace (V.Add_URL, Mod_E);
                     else URL_Edits.Delete_Forward (V.Add_URL, Mod_E); end if;
               end case;
               if Mod_E then
                  Set_Add_Err (V, "");
               end if;
            end;
            Handled := True;
            return;
         else
            Handled := True;
            return;
         end if;
      end if;

      if V.Filter_Focus then
         if Key = Keys.Escape then
            declare
               Acc : Boolean := False;
            begin
               V.Filter_Focus := False;
               Filter_Edits.Initialize (V.Filter_Edit, "", Acc);
               pragma Unreferenced (Acc);
            end;
            MM.Set_Search (V.Model, "");
            V.Playlist_Top := 0;
            Handled := True;
            return;
         elsif Key = Keys.Enter then
            V.Filter_Focus := False;
            Handled := True;
            return;
         elsif Key = Keys.Backspace then
            declare
               Mod_E : Boolean := False;
            begin
               Filter_Edits.Backspace (V.Filter_Edit, Mod_E);
               if Mod_E then
                  MM.Set_Search (V.Model, Filter_Edits.Content (V.Filter_Edit));
                  V.Playlist_Top := 0;
               end if;
            end;
            Handled := True;
            return;
         elsif Key = Keys.Delete then
            declare
               Mod_E : Boolean := False;
            begin
               Filter_Edits.Delete_Forward (V.Filter_Edit, Mod_E);
               if Mod_E then
                  MM.Set_Search (V.Model, Filter_Edits.Content (V.Filter_Edit));
                  V.Playlist_Top := 0;
               end if;
            end;
            Handled := True;
            return;
         else
            Handled := True;
            return;
         end if;
      end if;

      if not V.Filter_Focus then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => Key, Modifiers => Mods), Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_OPEN_DIR   => Action := Action_Open_Folder;
                  when CMD_OPEN_FILE  => Action := Action_Open_File;
                  when CMD_ADD_STA    => Open_Add_Modal (V);
                  when CMD_IMP_STA    => Action := Action_Import_Stations;
                  when CMD_SAVE_M3U   => Action := Action_Export_M3U;
                  when CMD_CLOSE      => Action := Action_Close;
                  when CMD_PLAY_PAUSE => MM.Toggle_Play (V.Model); Clear_Status (V); Action := Action_Now_Playing_Changed;
                  when CMD_STOP       => MM.Stop (V.Model); Clear_Status (V); Clear_Stream_Error (V); Action := Action_Now_Playing_Changed;
                  when CMD_PREV       => MM.Prev_Track (V.Model); Clear_Status (V); Clear_Stream_Error (V); Action := Action_Now_Playing_Changed;
                  when CMD_NEXT       => MM.Next_Track (V.Model); Clear_Status (V); Clear_Stream_Error (V); Action := Action_Now_Playing_Changed;
                  when CMD_SHUFFLE    => V.Model.Shuffle := not V.Model.Shuffle;
                  when CMD_REPEAT     => V.Model.Repeat := not V.Model.Repeat;
                  when CMD_TOG_EQ     => V.Model.Show_EQ := not V.Model.Show_EQ; Action := Action_Layout_Changed;
                  when CMD_TOG_PL     => V.Model.Show_Playlist := not V.Model.Show_Playlist; Action := Action_Layout_Changed;
                  when CMD_TOG_MINI   =>
                     if V.Model.Show_EQ or else V.Model.Show_Playlist then
                        V.Model.Show_EQ := False;
                        V.Model.Show_Playlist := False;
                     else
                        V.Model.Show_EQ := True;
                        V.Model.Show_Playlist := True;
                     end if;
                     Action := Action_Layout_Changed;
                  when CMD_TOG_RADIO  =>
                     V.Model.Show_EQ := True;
                     V.Model.Active_Tab :=
                       (if V.Model.Active_Tab = MM.Tab_Internet_Radio then MM.Tab_Local_Library else MM.Tab_Internet_Radio);
                     Action := Action_Layout_Changed;
                  when others         => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      --  Classic WinAmp shortcuts: Z prev, X play, C pause, V stop, B next, Space play/pause
      if Key = Keys.Slash and then not Ctrl then
         V.Filter_Focus := True; Handled := True;
      elsif Key = Keys.Space and then not Ctrl then
         MM.Toggle_Play (V.Model); Clear_Status (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.Z and then not Ctrl then
         MM.Prev_Track (V.Model); Clear_Status (V); Clear_Stream_Error (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.X and then not Ctrl then
         MM.Play (V.Model); Clear_Status (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.C and then not Ctrl then
         MM.Pause (V.Model); Clear_Status (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.V and then not Ctrl then
         MM.Stop (V.Model); Clear_Status (V); Clear_Stream_Error (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.B and then not Ctrl then
         MM.Next_Track (V.Model); Clear_Status (V); Clear_Stream_Error (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.S and then not Ctrl then
         V.Model.Shuffle := not V.Model.Shuffle;
         Set_Status (V, (if V.Model.Shuffle then "Shuffle enabled" else "Shuffle disabled"));
         Handled := True;
      elsif Key = Keys.R and then not Ctrl then
         V.Model.Repeat := not V.Model.Repeat;
         Set_Status (V, (if V.Model.Repeat then "Repeat enabled" else "Repeat disabled"));
         Handled := True;
      elsif Key = Keys.E and then not Ctrl then
         V.Model.Show_EQ := not V.Model.Show_EQ;
         Handled := True; Action := Action_Layout_Changed;
      elsif Key = Keys.P and then not Ctrl then
         V.Model.Show_Playlist := not V.Model.Show_Playlist;
         Handled := True; Action := Action_Layout_Changed;
      elsif Key = Keys.W and then not Ctrl then
         if V.Model.Show_EQ or else V.Model.Show_Playlist then
            V.Model.Show_EQ := False;
            V.Model.Show_Playlist := False;
            Set_Status (V, "Mini Player (press W to expand)");
         else
            V.Model.Show_EQ := True;
            V.Model.Show_Playlist := True;
            Clear_Status (V);
         end if;
         Handled := True; Action := Action_Layout_Changed;
      elsif Key = Keys.M and then not Ctrl then
         V.Model.Muted := not V.Model.Muted;
         Handled := True; Action := Action_Now_Playing_Changed;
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
      if V.Add_Open and then Text'Length > 0 then
         case V.Add_Focus is
            when Field_Name  => Name_Edits.Insert (V.Add_Name, Text, Mod_E);
            when Field_Genre => Name_Edits.Insert (V.Add_Genre, Text, Mod_E);
            when Field_URL   => URL_Edits.Insert (V.Add_URL, Text, Mod_E);
         end case;
         if Mod_E then
            Set_Add_Err (V, "");
         end if;
         Handled := True;
         return;
      end if;
      if V.Filter_Focus and then Text'Length > 0 then
         Filter_Edits.Insert (V.Filter_Edit, Text, Mod_E);
         if Mod_E then
            MM.Set_Search (V.Model, Filter_Edits.Content (V.Filter_Edit));
            V.Playlist_Top := 0;
         end if;
         Handled := True;
      end if;
   end Handle_Text;

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean)
   is
   begin
      Handled := False;
      if V.Add_Open or else MD.Is_Open (V.Help_Dialog) then
         return;
      end if;

      if V.Model.Show_EQ
        and then V.Model.Active_Tab = MM.Tab_Internet_Radio
        and then UI.Point_In_Rect (X, Y, V.Station_Rect)
      then
         if Delta_Y > 0 and then V.Station_Top > 0 then
            V.Station_Top := V.Station_Top - 1;
            Handled := True;
         elsif Delta_Y < 0 and then V.Station_Top + 1 < V.Model.Station_Count then
            V.Station_Top := V.Station_Top + 1;
            Handled := True;
         end if;
      elsif V.Model.Show_Playlist and then UI.Point_In_Rect (X, Y, V.Playlist_Rect) then
         if Delta_Y > 0 and then V.Playlist_Top > 0 then
            V.Playlist_Top := V.Playlist_Top - 1;
            Handled := True;
         elsif Delta_Y < 0 and then V.Playlist_Top + 1 < V.Model.Visible_Count then
            V.Playlist_Top := V.Playlist_Top + 1;
            Handled := True;
         end if;
      elsif V.Model.Show_EQ then
         declare
            VP, SB : UI.Rect;
            CH, Max_S, Clamped : Natural;
            Need_SB : Boolean;
            Step : constant Natural := 3 * Metrics.Default_Row_Height;
         begin
            B.Scroll_Info (V.Layout, ID_LEFT_SCROLL, VP, SB, CH, Max_S, Clamped, Need_SB);
            if Need_SB and then UI.Point_In_Rect (X, Y, VP) then
               if Delta_Y > 0 then
                  V.Left_Scroll_Y := (if V.Left_Scroll_Y > Step then V.Left_Scroll_Y - Step else 0);
                  Handled := True;
               elsif Delta_Y < 0 then
                  V.Left_Scroll_Y := Natural'Min (Max_S, V.Left_Scroll_Y + Step);
                  Handled := True;
               end if;
            end if;
         end;
      end if;
   end Handle_Wheel;

   function Has_Open_Help (V : View_State) return Boolean is
     (MD.Is_Open (V.Help_Dialog));

   procedure Handle_Help_Key
     (V       : in out View_State;
      Chord   : CuBit.Keys.Chord;
      Handled : out Boolean)
   is
      Ans : MD.Answer;
      pragma Warnings (Off, Ans);
   begin
      if MD.Is_Open (V.Help_Dialog) then
         MD.Handle_Key (V.Help_Dialog, Chord, Ans);
         Handled := True;
      else
         Handled := False;
      end if;
   end Handle_Help_Key;

   procedure Handle_Help_Pointer
     (V       : in out View_State;
      PAction : CuBit.UI.Controls.Pointer_Action;
      X, Y    : Natural;
      Handled : out Boolean)
   is
      Ans : MD.Answer;
      pragma Warnings (Off, Ans);
   begin
      if MD.Is_Open (V.Help_Dialog) then
         MD.Handle_Pointer (V.Help_Dialog, PAction, X, Y, Ans);
         Handled := True;
      else
         Handled := False;
      end if;
   end Handle_Help_Pointer;

   procedure Update_Tooltip_Pointer
     (V      : in out View_State;
      Map    : CuBit.UI.Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect)
   is
   begin
      TT.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Damage);
   end Update_Tooltip_Pointer;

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
end Music_View;
