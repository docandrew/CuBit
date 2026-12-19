------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View implementation for CuBit Amp (music.app, APP-010.11).
--  Strictly composed from 3D-beveled CuBit.UI widgets including our new
--  CuBit.UI.Widgets.Vertical_Slider for the 10-band WinAmp Graphic Equalizer!
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Audio_Codecs;
with CuBit.UI.Widgets;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI_Metrics;

package body Music_View is
   package UI      renames CuBit.UI;
   package State   renames CuBit.UI.State;
   package Ctrls   renames CuBit.UI.Controls;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package Menus   renames CuBit.UI.Menus;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package Tables  renames CuBit.UI.Tables;
   package SL      renames CuBit.UI.Status_Lines;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package MM      renames Music_Model;
   package AC      renames CuBit.Audio_Codecs;

   use type Keys.Key;
   use type MM.Play_Status, MM.Source_Tab, AC.Audio_Format;
   use type State.Widget_ID;

   --  Control IDs (non-overlapping; Combo_Boxes reserves Base .. Base+66)
   ID_SEEK_SLIDER  : constant Ctrls.Control_ID := 10;
   ID_BTN_PREV     : constant Ctrls.Control_ID := 11;
   ID_BTN_PLAY     : constant Ctrls.Control_ID := 12;
   ID_BTN_STOP     : constant Ctrls.Control_ID := 13;
   ID_BTN_NEXT     : constant Ctrls.Control_ID := 14;
   ID_BTN_SHUFFLE  : constant Ctrls.Control_ID := 15;
   ID_BTN_REPEAT   : constant Ctrls.Control_ID := 16;
   ID_BTN_EQ_TOG   : constant Ctrls.Control_ID := 17;
   ID_BTN_RADIO    : constant Ctrls.Control_ID := 18;
   ID_VOL_SLIDER   : constant Ctrls.Control_ID := 19;
   ID_BAL_SLIDER   : constant Ctrls.Control_ID := 20;
   ID_BTN_PL_TOG   : constant Ctrls.Control_ID := 21;
   ID_BTN_MINI     : constant Ctrls.Control_ID := 22;

   ID_SPLIT_LOWER  : constant Ctrls.Control_ID := 30;
   ID_EQ_ON        : constant Ctrls.Control_ID := 31;
   ID_EQ_AUTO      : constant Ctrls.Control_ID := 32;
   ID_EQ_RESET     : constant Ctrls.Control_ID := 33;
   ID_EQ_PREAMP    : constant Ctrls.Control_ID := 34;
   ID_EQ_BAND_BASE : constant Ctrls.Control_ID := 40; -- 40..49

   ID_SRC_TABS     : constant Ctrls.Control_ID := 60; -- 60..61
   ID_SRC_SURF     : constant Ctrls.Control_ID := 65;
   ID_BTN_STA_ADD  : constant Ctrls.Control_ID := 66;
   ID_BTN_STA_IMP  : constant Ctrls.Control_ID := 67;
   ID_BTN_STA_DEL  : constant Ctrls.Control_ID := 68;
   ID_BTN_STA_RST  : constant Ctrls.Control_ID := 69;

   ID_FILTER_EDIT  : constant Ctrls.Control_ID := 70;
   ID_ADD_NAME     : constant Ctrls.Control_ID := 120;
   ID_ADD_GENRE    : constant Ctrls.Control_ID := 121;
   ID_ADD_URL      : constant Ctrls.Control_ID := 122;
   ID_ADD_SAVE     : constant Ctrls.Control_ID := 123;
   ID_ADD_CANCEL   : constant Ctrls.Control_ID := 124;
   ID_MENU_BASE    : constant Menus.ID_Base    := 500; -- 500..572

   MENU_HEIGHT     : constant Positive := 24;
   CMD_ADD_STA     : constant Natural := 3;
   CMD_IMP_STA     : constant Natural := 4;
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

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_PLAY_TXT'Access, Mnemonic => 'P');
      Mdl.Menus (3) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 14;
      Mdl.Items (1) := (Parent => 1, Caption => MI_ADD_STA_TXT'Access, Mnemonic => 'A', Command => CMD_ADD_STA, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_IMP_STA_TXT'Access, Mnemonic => 'I', Command => CMD_IMP_STA, Separator => True, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_SAVE_TXT'Access, Mnemonic => 'S', Command => CMD_SAVE_M3U, Separator => True, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_PLAY_TXT'Access, Hint => Keys."+" (Keys.Space), Mnemonic => 'P', Command => CMD_PLAY_PAUSE, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_STOP_TXT'Access, Hint => Keys."+" (Keys.V), Mnemonic => 'S', Command => CMD_STOP, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_PREV_TXT'Access, Hint => Keys."+" (Keys.Z), Mnemonic => 'r', Command => CMD_PREV, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => MI_NEXT_TXT'Access, Hint => Keys."+" (Keys.B), Mnemonic => 'N', Command => CMD_NEXT, Separator => True, others => <>);
      Mdl.Items (9) := (Parent => 2, Caption => MI_SHUF_TXT'Access, Hint => Keys."+" (Keys.S), Mnemonic => 'h', Command => CMD_SHUFFLE, Checked => V.Model.Shuffle, others => <>);
      Mdl.Items (10) := (Parent => 2, Caption => MI_REP_TXT'Access, Hint => Keys."+" (Keys.R), Mnemonic => 'e', Command => CMD_REPEAT, Checked => V.Model.Repeat, others => <>);
      Mdl.Items (11) := (Parent => 3, Caption => MI_EQ_TXT'Access, Hint => Keys."+" (Keys.E), Mnemonic => 'E', Command => CMD_TOG_EQ, Checked => V.Model.Show_EQ, others => <>);
      Mdl.Items (12) := (Parent => 3, Caption => MI_PL_TXT'Access, Hint => Keys."+" (Keys.P), Mnemonic => 'P', Command => CMD_TOG_PL, Checked => V.Model.Show_Playlist, others => <>);
      Mdl.Items (13) := (Parent => 3, Caption => MI_MINI_TXT'Access, Hint => Keys."+" (Keys.W), Mnemonic => 'M', Command => CMD_TOG_MINI, Checked => (not V.Model.Show_EQ and then not V.Model.Show_Playlist), Separator => True, others => <>);
      Mdl.Items (14) := (Parent => 3, Caption => MI_RAD_TXT'Access, Mnemonic => 'R', Command => CMD_TOG_RADIO, Checked => (V.Model.Show_EQ and then V.Model.Active_Tab = MM.Tab_Internet_Radio), others => <>);
      return Mdl;
   end Build_Menu_Model;
   ID_BTN_M3U      : constant Ctrls.Control_ID := 71;
   ID_BTN_CLEAR    : constant Ctrls.Control_ID := 72;
   ID_PL_COLS      : constant Ctrls.Control_ID := 100; -- 100..115
   ID_PL_SURF      : constant Ctrls.Control_ID := 85;

   ID_PRESET_COMBO : constant Combo.ID_Base    := 200; -- 200..266

   --  Static combo & tab captions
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

   Tab_Loc : aliased constant String := "Local Library";
   Tab_Rad : aliased constant String := "Internet Radio";
   Src_Tab_Titles : constant Widgets.Tab_Title_List (1 .. 2) :=
     [Tab_Loc'Access, Tab_Rad'Access];

   --  Raised 3D keycaps (classic WinAmp shortcuts!)
   Chord_Space : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Space);
   Chord_Z     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Z);
   Chord_B     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.B);
   Chord_S     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.S);
   Chord_R     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.R);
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

   procedure Refresh_Default_Status (V : in out View_State) is
   begin
      if MM.Has_Active (V.Model) then
         declare
            T : MM.Track_Entry renames V.Model.Tracks (V.Model.Active_Track);
         begin
            Set_Status
              (V,
               (if T.Is_Stream then "Live Radio Stream" else AC.Format_Tag (T.Format) & " Audio")
               & "  |  EQ: " & (if V.Model.EQ.Enabled then AC.Preset_Name (V.Model.EQ.Preset) else "Off"));
         end;
      else
         Set_Status (V, "Stopped  |  Ready");
      end if;
   end Refresh_Default_Status;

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
         Set_Status (V, "Added station & saved to Config: " &
                     (if Nm_S'Length > 0 then Nm_S else URL_S));
         Action := Action_Stations_Changed;
      elsif V.Model.Station_Count >= MM.Max_Stations then
         Set_Add_Err (V, "Station list full (32 max). Remove one first.");
      elsif URL_S'Length < 10 or else URL_S (URL_S'First .. URL_S'First + 7) /= "https://" then
         Set_Add_Err (V, "Enter a valid https:// FLAC or MP3 stream URL.");
      else
         Set_Add_Err (V, "That stream URL is already in your station list.");
      end if;
   end Submit_Add_Modal;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := True) is
      Acc : Boolean := False;
   begin
      MM.Initialize (V.Model, Seed_Demo => Seed_Demo);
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
      V.Add_Open := False;
      V.Add_Focus := Field_Name;
      V.Add_Err_Len := 0;

      V.PL_Cols := (others => <>);
      V.PL_Cols.Count := 4;
      V.PL_Cols.Flexible := 2;
      V.PL_Cols.Cell_Padding := 7;
      V.PL_Cols.Width (1) := 34;
      V.PL_Cols.Width (2) := 352;
      V.PL_Cols.Width (3) := 68;
      V.PL_Cols.Width (4) := 58;
      V.PL_Cols.Minimum (1) := 30;
      V.PL_Cols.Minimum (2) := 180;
      V.PL_Cols.Minimum (3) := 62;
      V.PL_Cols.Minimum (4) := 48;

      Refresh_Default_Status (V);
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
      --  Segments: A(top), B(tr), C(br), D(bot), E(bl), F(tl), G(mid)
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
      --  A (top), D (bot), G (mid)
      UI.Fill_Rect (C, (X + 3, Y,      11, 3), Seg_Col (0));
      UI.Fill_Rect (C, (X + 3, Y + 14, 11, 3), Seg_Col (6));
      UI.Fill_Rect (C, (X + 3, Y + 28, 11, 3), Seg_Col (3));
      --  F (tl), B (tr), E (bl), C (br)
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
   --  Retro Synthwave / Vinyl Album Cover Art Renderer (zero assets needed)
   ----------------------------------------------------------------------------
   procedure Draw_Cover_Art
     (C       : UI.Canvas;
      R       : UI.Rect;
      Style   : Positive;
      Fmt_Tag : String;
      Colors  : UI.Theme)
   is
      InR : constant UI.Rect := (R.x + 3, R.y + 3, (if R.w > 6 then R.w - 6 else 0), (if R.h > 6 then R.h - 6 else 0));
      Mid : constant Natural := InR.y + (InR.h * 58) / 100;
   begin
      UI.Draw_Raised_Box (C, R, Colors);
      if InR.w < 20 or else InR.h < 20 then return; end if;

      --  Sky + grid ground palette by album style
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
                     when 1 => -- Synthwave violet -> coral sunset
                        Col := UI.Color (16#FF00_0000#
                                         or Shift_Left (Unsigned_32 (42 + (T * 185) / 100), 16)
                                         or Shift_Left (Unsigned_32 (34 + (T * 64) / 100), 8)
                                         or Unsigned_32 (96 + (T * 38) / 100));
                     when 2 => -- Deep teal -> seafoam aurora
                        Col := UI.Color (16#FF00_0000#
                                         or Shift_Left (Unsigned_32 (18 + (T * 40) / 100), 16)
                                         or Shift_Left (Unsigned_32 (62 + (T * 115) / 100), 8)
                                         or Unsigned_32 (92 + (T * 96) / 100));
                     when 3 => -- Amber industrial gold
                        Col := UI.Color (16#FF00_0000#
                                         or Shift_Left (Unsigned_32 (52 + (T * 180) / 100), 16)
                                         or Shift_Left (Unsigned_32 (36 + (T * 120) / 100), 8)
                                         or Unsigned_32 (28 + (T * 32) / 100));
                     when others => -- Deep midnight radio cobalt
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

      --  Glowing retro sun disc with horizontal scanline stripes
      declare
         CX : constant Integer := Integer (InR.x + InR.w / 2);
         CY : constant Integer := Integer (Mid) - 10;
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

      --  Neon horizon & perspective grid lines
      UI.Fill_Rect (C, (InR.x, Mid, InR.w, 1), UI.Color (16#FF68_D4E8#));
      for Gy in 1 .. 4 loop
         declare
            Y : constant Natural := Mid + Gy * Gy * 2;
         begin
            exit when Y >= InR.y + InR.h;
            UI.Fill_Rect (C, (InR.x, Y, InR.w, 1), UI.Color (16#FF2E_5872#));
         end;
      end loop;

      --  Bottom-right format pill (FLAC / MP3 / OGG / LIVE)
      declare
         PW : constant Natural := UI.UI_Text_Width (Fmt_Tag) + 10;
         PH : constant Natural := UI.UI_Text_Height + 2;
         PR : constant UI.Rect := (InR.x + InR.w - PW - 4, InR.y + InR.h - PH - 4, PW, PH);
      begin
         UI.Fill_Rect (C, PR, (if Fmt_Tag = "LIVE" then UI.Color (16#FFB9_1C1C#) else UI.Color (16#FF11_1827#)));
         UI.Stroke_Rect (C, PR, UI.Color (16#FF64_748B#), UI.Color (16#FF33_4155#));
         UI.Draw_UI_Text_Transparent (C, PR.x + 5, PR.y + 1, Fmt_Tag, UI.Color (16#FFF8_FAFC#));
      end;
      UI.Stroke_Rect (C, InR, Colors.edge, Colors.edge);
   end Draw_Cover_Art;

   type Transport_Glyph is
     (Glyph_Prev, Glyph_Play, Glyph_Pause, Glyph_Stop, Glyph_Next,
      Glyph_Collapse, Glyph_Expand);

   procedure Draw_Toggle_LED (C : UI.Canvas; R : UI.Rect; Active : Boolean) is
   begin
      if R.w >= 14 and then R.h >= 12 then
         UI.Fill_Rect
           (C, (R.x + 3, R.y + 3, 3, 3),
            (if Active then UI.Color (16#FF22_C55E#) else UI.Color (16#FF94_A3B8#)));
      end if;
   end Draw_Toggle_LED;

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
         when Glyph_Play =>
            --  Crisp right-pointing 11px tall play triangle
            for Row in -5 .. 5 loop
               declare
                  W : constant Natural := Natural (11 - abs (Row) * 2 + 1) / 2 + 2;
               begin
                  UI.Fill_Rect (C, (CX - 3, Natural (Integer (CY) + Row), W, 1), Color);
               end;
            end loop;
         when Glyph_Pause =>
            --  Twin crisp 3x11 pause bars
            UI.Fill_Rect (C, (CX - 4, CY - 5, 3, 11), Color);
            UI.Fill_Rect (C, (CX + 2, CY - 5, 3, 11), Color);
         when Glyph_Stop =>
            --  Crisp 9x9 stop square
            UI.Fill_Rect (C, (CX - 4, CY - 4, 9, 9), Color);
         when Glyph_Prev =>
            --  Left bar + left-pointing triangle
            UI.Fill_Rect (C, (CX - 5, CY - 5, 2, 11), Color);
            for Row in -5 .. 5 loop
               declare
                  W : constant Natural := Natural (10 - abs (Row) * 2) / 2 + 2;
               begin
                  UI.Fill_Rect (C, (CX + 5 - W, Natural (Integer (CY) + Row), W, 1), Color);
               end;
            end loop;
         when Glyph_Next =>
            --  Right-pointing triangle + right bar
            for Row in -5 .. 5 loop
               declare
                  W : constant Natural := Natural (10 - abs (Row) * 2) / 2 + 2;
               begin
                  UI.Fill_Rect (C, (CX - 5, Natural (Integer (CY) + Row), W, 1), Color);
               end;
            end loop;
            UI.Fill_Rect (C, (CX + 3, CY - 5, 2, 11), Color);
         when Glyph_Collapse =>
            --  WinAmp windowshade collapse: top bar + crisp upward chevron
            UI.Fill_Rect (C, (CX - 5, CY - 5, 11, 2), Color);
            for Row in 0 .. 4 loop
               UI.Fill_Rect
                 (C, (CX - Row, CY - 1 + Row, Row * 2 + 1, 1), Color);
            end loop;
         when Glyph_Expand =>
            --  WinAmp windowshade expand: downward chevron + bottom bar
            for Row in 0 .. 4 loop
               UI.Fill_Rect
                 (C, (CX - (4 - Row), CY - 4 + Row, (4 - Row) * 2 + 1, 1), Color);
            end loop;
            UI.Fill_Rect (C, (CX - 5, CY + 3, 11, 2), Color);
      end case;
   end Draw_Transport_Glyph;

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
      Status_H : constant Natural := 24;
      Status_R : constant UI.Rect :=
        (Full.x,
         (if Full.h > Status_H then Full.y + Full.h - Status_H else Full.y),
         Full.w,
         Natural'Min (Status_H, Full.h));
      Menu_Rect : constant UI.Rect := (Full.x, Full.y, Full.w, Natural'Min (MENU_HEIGHT, Full.h));
      Work_R   : constant UI.Rect :=
        (Full.x + Pad, Full.y + Menu_Rect.h + Metrics.Space_S,
         (if Full.w > 2 * Pad then Full.w - 2 * Pad else 0),
         (if Full.h > Status_H + Menu_Rect.h + 2 * Metrics.Space_S
          then Full.h - Status_H - Menu_Rect.h - 2 * Metrics.Space_S else 0));
      Root_V   : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Work_R), Gap => Metrics.Space_M);
      Menu_Def : constant Menus.Model := Build_Menu_Model (V);

      Deck_Box  : Stacks.Box;
      Lower_Box : Stacks.Box;
      Deck_In   : UI.Rect;
      Left_Pane, Right_Pane : UI.Rect;

      Preset_R   : UI.Rect := (0, 0, 0, 0);
      P_Def      : constant Combo.Model := Preset_Model;
      Popup_Open : constant Boolean :=
        V.Add_Open or else Combo.Is_Open (V.Preset_Combo) or else Menus.Is_Open (V.Menu_State);
      Btn_R      : UI.Widget_Result;
   begin
      Action := Action_None;
      UI.Fill_Rect (C, Full, Colors.face);

      -------------------------------------------------------------------------
      --  1. TOP DECK: Classic WinAmp Main Player Rack
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, 206, Deck_Box);
      Widgets.Group_Box
        (C, Stacks.To_Rect (Deck_Box), Colors, "CuBit Amp Deck", Deck_In, padding => 10);
      declare
         DV     : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Deck_In), Gap => 8);
         LCD_B  : Stacks.Box;
         Seek_B : Stacks.Box;
         Ctrl_B : Stacks.Box;
         Has_T  : constant Boolean := MM.Has_Active (V.Model);
         Elap_S : constant Natural := V.Model.Position_Ms / 1000;
         Dur_S  : constant Natural :=
           (if Has_T then V.Model.Tracks (V.Model.Active_Track).Duration_Sec else 0);
         Is_Live : constant Boolean :=
           (Has_T and then V.Model.Tracks (V.Model.Active_Track).Is_Stream);
      begin
         --  1A. LCD Display + 3D Album Art Cover
         Stacks.Take_Top (DV, 96, LCD_B);
         declare
            Row_R : constant UI.Rect := Stacks.To_Rect (LCD_B);
            Art_S : constant Natural := 94;
            LCD_R : constant UI.Rect :=
              (Row_R.x, Row_R.y,
               (if Row_R.w > Art_S + 10 then Row_R.w - Art_S - 10 else Row_R.w),
               Row_R.h);
            Art_R : constant UI.Rect :=
              (LCD_R.x + LCD_R.w + 10, Row_R.y + 1, Art_S, Art_S);
         begin
            --  Recessed dark-slate phosphor LCD bezel
            UI.Fill_Rect (C, LCD_R, UI.Color (16#FF12_1920#));
            UI.Stroke_Rect (C, LCD_R, Colors.edge, Colors.highlight);
            UI.Stroke_Rect (C, (LCD_R.x + 1, LCD_R.y + 1, UI.Sub_Clamp (LCD_R.w, 2), UI.Sub_Clamp (LCD_R.h, 2)),
                            UI.Color (16#FF0A_0F14#), UI.Color (16#FF2A_3946#));

            --  7-segment glowing elapsed timer on top-left of LCD
            Draw_LCD_Time (C, LCD_R.x + 14, LCD_R.y + 10, MM.Format_MMSS (Elap_S));

            --  Live 16-band LED Spectrum Analyzer directly below timer
            declare
               Spec_X : constant Natural := LCD_R.x + 14;
               Spec_Y : constant Natural := LCD_R.y + 48;
               Spec_H : constant Natural := 38;
               Bar_W  : constant Natural := 8;
               Bar_G  : constant Natural := 3;
               Seg_H  : constant Natural := 3;
               Seg_G  : constant Natural := 1;
               Step_Y : constant Natural := Seg_H + Seg_G;
               Max_Segs : constant Natural := Spec_H / Step_Y;
            begin
               for B in AC.Spec_Band_Index loop
                  declare
                     BX   : constant Natural := Spec_X + (B - 1) * (Bar_W + Bar_G);
                     Lvl  : constant Natural := V.Model.Spectrum.Bars (B);
                     Pk   : constant Natural := V.Model.Spectrum.Peaks (B);
                     LitN : constant Natural := (Lvl * Max_Segs + 50) / 100;
                     Pk_S : constant Natural := (Pk * Max_Segs + 50) / 100;
                  begin
                     for S in 1 .. Max_Segs loop
                        declare
                           SY : constant Natural := Spec_Y + Spec_H - S * Step_Y;
                           Col : UI.Color;
                        begin
                           if S <= LitN then
                              if S >= Max_Segs - 1 then
                                 Col := UI.Color (16#FFEF_4444#); -- coral peak
                              elsif S >= Max_Segs - 4 then
                                 Col := UI.Color (16#FFF5_9E0B#); -- warm amber
                              else
                                 Col := UI.Color (16#FF3D_D68C#); -- phosphor mint
                              end if;
                           elsif S = Pk_S and then Pk > 4 then
                              Col := UI.Color (16#FFD6_F8E2#); -- peak-hold cap
                           else
                              Col := UI.Color (16#FF1A_252E#); -- dim unlit LED
                           end if;
                           UI.Fill_Rect (C, (BX, SY, Bar_W, Seg_H), Col);
                        end;
                     end loop;
                  end;
               end loop;
            end;

            --  Right side of LCD: Track Title ticker, codec stats & glowing status pills
            declare
               Info_X : constant Natural := LCD_R.x + 204;
               Room   : constant Natural :=
                 (if LCD_R.x + LCD_R.w > Info_X + 14 then LCD_R.x + LCD_R.w - Info_X - 14 else 100);
               Title_S : constant String :=
                 (if Has_T
                  then AC.Image (V.Model.Tracks (V.Model.Active_Track).Artist) & " - "
                       & AC.Image (V.Model.Tracks (V.Model.Active_Track).Title)
                  else "CuBit Amp Ready - Drop FLAC, MP3, OGG, WAV or Radio");
               Meta_S  : constant String :=
                 (if Has_T
                  then "[" & AC.Format_Tag (V.Model.Tracks (V.Model.Active_Track).Format) & " "
                       & Trim_Nat (V.Model.Tracks (V.Model.Active_Track).Bitrate_Kbps) & " kbps  |  "
                       & Trim_Nat (V.Model.Tracks (V.Model.Active_Track).Sample_Rate / 1000) & "."
                       & Trim_Nat ((V.Model.Tracks (V.Model.Active_Track).Sample_Rate mod 1000) / 100)
                       & " kHz  |  Stereo]"
                  else "[48.0 kHz  |  Stereo Ready]");
               Pill_X : Natural := Info_X;
               Pill_Y : constant Natural := LCD_R.y + 62;

               procedure Draw_LCD_Pill (Lbl : String; Active : Boolean; Accent_Col : UI.Color) is
                  PW : constant Natural := UI.UI_Text_Width (Lbl) + 12;
                  PH : constant Natural := UI.UI_Text_Height + 4;
               begin
                  UI.Fill_Rect
                    (C, (Pill_X, Pill_Y, PW, PH),
                     (if Active then Accent_Col else UI.Color (16#FF1B_252F#)));
                  UI.Stroke_Rect
                    (C, (Pill_X, Pill_Y, PW, PH),
                     UI.Color (16#FF2E_3F4E#), UI.Color (16#FF2E_3F4E#));
                  UI.Draw_UI_Text_Transparent
                    (C, Pill_X + 6, Pill_Y + 2, Lbl,
                     (if Active then UI.Color (16#FFF4_FAF6#) else UI.Color (16#FF5F_7385#)));
                  Pill_X := Pill_X + PW + 6;
               end Draw_LCD_Pill;
            begin
               UI.Draw_Emphasis_Text_Transparent
                 (C, Info_X, LCD_R.y + 13, UI.Fit_UI_Text (Title_S, Room),
                  UI.Color (16#FFD8_F8E4#));
               UI.Draw_UI_Text_Transparent
                 (C, Info_X, LCD_R.y + 36, UI.Fit_UI_Text (Meta_S, Room),
                  UI.Color (16#FF7E_B8C6#));
               Draw_LCD_Pill ((if V.Model.Status = MM.State_Playing then "PLAY"
                               elsif V.Model.Status = MM.State_Paused then "PAUSE" else "STOP"),
                              V.Model.Status = MM.State_Playing, UI.Color (16#FF1E_6B52#));
               Draw_LCD_Pill ("STEREO", True, UI.Color (16#FF25_6E80#));
               Draw_LCD_Pill ((if V.Model.EQ.Enabled then "EQ ON" else "EQ OFF"),
                              V.Model.EQ.Enabled, UI.Color (16#FF25_6E80#));
               Draw_LCD_Pill ("PL", V.Model.Show_Playlist, UI.Color (16#FF2D_4759#));
               if Is_Live then
                  if V.Model.Status = MM.State_Playing and then not V.Model.Stream_Live then
                     Draw_LCD_Pill ("BUFFERING", True, UI.Color (16#FFD9_7706#));
                  else
                     Draw_LCD_Pill
                       ("LIVE " & (if Has_T
                                   then AC.Format_Tag (V.Model.Tracks (V.Model.Active_Track).Format)
                                   else "STREAM"),
                        True, UI.Color (16#FFB9_1C1C#));
                  end if;
               elsif not V.Model.Show_EQ and then not V.Model.Show_Playlist then
                  Draw_LCD_Pill ("MINI", True, UI.Color (16#FF1E_6B52#));
               end if;
            end;

            --  3D-framed album art cover on right
            Draw_Cover_Art
              (C, Art_R,
               (if Has_T then V.Model.Tracks (V.Model.Active_Track).Cover_Style else 1),
               (if Is_Live then "LIVE"
                elsif Has_T then AC.Format_Tag (V.Model.Tracks (V.Model.Active_Track).Format)
                else "AMP"),
               Colors);
         end;

         --  1B. Full-width 3D Seek Scrubber Row
         Stacks.Take_Top (DV, 22, Seek_B);
         declare
            SR   : constant UI.Rect := Stacks.To_Rect (Seek_B);
            L_S  : constant String := MM.Format_MMSS (Elap_S);
            R_S  : constant String := (if Is_Live then "LIVE" else MM.Format_MMSS (Dur_S));
            TW   : constant Natural := 44;
            BarR : constant UI.Rect :=
              (SR.x + TW, SR.y + 2,
               (if SR.w > 2 * TW then SR.w - 2 * TW else 20), 18);
            Max_S : constant Natural := (if Dur_S > 0 then Dur_S else 100);
            Cur_S : Natural := (if Is_Live then 100 else Natural'Min (Max_S, Elap_S));
            Old_S : constant Natural := Cur_S;
         begin
            UI.Draw_UI_Text_Transparent (C, SR.x, SR.y + 3, L_S, Colors.text);
            Widgets.Horizontal_Slider
              (C, UI_St, Map, ID_SEEK_SLIDER, BarR, Damage, Colors, 0, Max_S, Cur_S, Btn_R);
            if not Is_Live and then Cur_S /= Old_S then
               MM.Seek_To_Sec (V.Model, Cur_S);
               Action := Action_Now_Playing_Changed;
            end if;
            UI.Draw_UI_Text_Transparent
              (C, SR.x + UI.Sub_Clamp (SR.w, UI.UI_Text_Width (R_S)), SR.y + 3, R_S,
               (if Is_Live then Colors.danger else Colors.muted));
         end;

         --  1C. Classic WinAmp Transport & Volume/Balance Control Row
         Stacks.Take_Top (DV, 28, Ctrl_B);
         declare
            CR   : constant UI.Rect := Stacks.To_Rect (Ctrl_B);
            RowH : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (CR), Gap => 6);
            Slot : Stacks.Box;
            Shuf_W : constant Natural := Widgets.Button_Width ("Shuf");
            Rep_W  : constant Natural := Widgets.Button_Width ("Rep");
            EQ_W   : constant Natural := Widgets.Button_Width ("EQ");
            PL_W   : constant Natural := Widgets.Button_Width ("PL");
            Rad_W  : constant Natural := Widgets.Button_Width ("Radio");
            Is_Mini : constant Boolean := not V.Model.Show_EQ and then not V.Model.Show_Playlist;
            Vol_V  : Natural := (if V.Model.Muted then 0 else V.Model.Volume_Pct);
            Old_V  : constant Natural := Vol_V;
            Bal_V  : Natural := V.Model.Balance;
            Old_B  : constant Natural := Bal_V;
         begin
            --  Transport icon buttons: Prev |<, Play/Pause >/||, Stop [], Next >|
            Stacks.Take_Left (RowH, 38, Slot);
            declare
               R : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Button (C, UI_St, Map, ID_BTN_PREV, R, Damage, Colors, "", Btn_R);
               Draw_Transport_Glyph (C, R, Glyph_Prev, Colors.text);
            end;
            if Btn_R.activated then
               MM.Prev_Track (V.Model);
               Refresh_Default_Status (V);
               Action := Action_Now_Playing_Changed;
            end if;

            Stacks.Take_Left (RowH, 46, Slot);
            declare
               R : constant UI.Rect := Stacks.To_Rect (Slot);
               Playing : constant Boolean := V.Model.Status = MM.State_Playing;
            begin
               Widgets.Button (C, UI_St, Map, ID_BTN_PLAY, R, Damage, Colors, "", Btn_R);
               Draw_Transport_Glyph
                 (C, R, (if Playing then Glyph_Pause else Glyph_Play),
                  (if Playing then Colors.accent else UI.Color (16#FF16_7968#)));
            end;
            if Btn_R.activated then
               MM.Toggle_Play (V.Model);
               Refresh_Default_Status (V);
               Action := Action_Now_Playing_Changed;
            end if;

            Stacks.Take_Left (RowH, 38, Slot);
            declare
               R : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Button (C, UI_St, Map, ID_BTN_STOP, R, Damage, Colors, "", Btn_R);
               Draw_Transport_Glyph (C, R, Glyph_Stop, Colors.text);
            end;
            if Btn_R.activated then
               MM.Stop (V.Model);
               Refresh_Default_Status (V);
               Action := Action_Now_Playing_Changed;
            end if;

            Stacks.Take_Left (RowH, 38, Slot);
            declare
               R : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Button (C, UI_St, Map, ID_BTN_NEXT, R, Damage, Colors, "", Btn_R);
               Draw_Transport_Glyph (C, R, Glyph_Next, Colors.text);
            end;
            if Btn_R.activated then
               MM.Next_Track (V.Model);
               Refresh_Default_Status (V);
               Action := Action_Now_Playing_Changed;
            end if;

            Stacks.Take_Left (RowH, 10, Slot); -- subtle visual divider space

            --  WinAmp Mode Toggles: Shuf, Rep, EQ, PL, Radio, Mini (keycaps in status line)
            Stacks.Take_Left (RowH, Stacks.Layout_Coord (Shuf_W), Slot);
            declare
               R : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Button (C, UI_St, Map, ID_BTN_SHUFFLE, R, Damage, Colors,
                               "Shuf", Btn_R);
               Draw_Toggle_LED (C, R, V.Model.Shuffle);
            end;
            if Btn_R.activated then
               V.Model.Shuffle := not V.Model.Shuffle;
               Set_Status (V, (if V.Model.Shuffle then "Shuffle ON" else "Shuffle OFF"));
            end if;

            Stacks.Take_Left (RowH, Stacks.Layout_Coord (Rep_W), Slot);
            declare
               R : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Button (C, UI_St, Map, ID_BTN_REPEAT, R, Damage, Colors,
                               "Rep", Btn_R);
               Draw_Toggle_LED (C, R, V.Model.Repeat);
            end;
            if Btn_R.activated then
               V.Model.Repeat := not V.Model.Repeat;
               Set_Status (V, (if V.Model.Repeat then "Repeat ON" else "Repeat OFF"));
            end if;

            Stacks.Take_Left (RowH, Stacks.Layout_Coord (EQ_W), Slot);
            declare
               R : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Button (C, UI_St, Map, ID_BTN_EQ_TOG, R, Damage, Colors,
                               "EQ", Btn_R);
               Draw_Toggle_LED (C, R, V.Model.Show_EQ);
            end;
            if Btn_R.activated then
               V.Model.Show_EQ := not V.Model.Show_EQ;
               Action := Action_Layout_Changed;
            end if;

            Stacks.Take_Left (RowH, Stacks.Layout_Coord (PL_W), Slot);
            declare
               R : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Button (C, UI_St, Map, ID_BTN_PL_TOG, R, Damage, Colors,
                               "PL", Btn_R);
               Draw_Toggle_LED (C, R, V.Model.Show_Playlist);
            end;
            if Btn_R.activated then
               V.Model.Show_Playlist := not V.Model.Show_Playlist;
               Action := Action_Layout_Changed;
            end if;

            Stacks.Take_Left (RowH, Stacks.Layout_Coord (Rad_W), Slot);
            Widgets.Button (C, UI_St, Map, ID_BTN_RADIO, Stacks.To_Rect (Slot), Damage, Colors,
                            "Radio", Btn_R);
            if Btn_R.activated then
               V.Model.Show_EQ := True;
               V.Model.Active_Tab := MM.Tab_Internet_Radio;
               Action := Action_Layout_Changed;
            end if;

            --  WinAmp Windowshade / Mini-Player toggle chevron (collapse/expand both EQ & PL)
            Stacks.Take_Left (RowH, 30, Slot);
            declare
               R : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Button (C, UI_St, Map, ID_BTN_MINI, R, Damage, Colors, "", Btn_R);
               Draw_Transport_Glyph
                 (C, R, (if Is_Mini then Glyph_Expand else Glyph_Collapse),
                  (if Is_Mini then Colors.accent else Colors.text));
            end;
            if Btn_R.activated then
               if Is_Mini then
                  V.Model.Show_EQ := True;
                  V.Model.Show_Playlist := True;
                  Set_Status (V, "Expanded full CuBit Amp deck");
               else
                  V.Model.Show_EQ := False;
                  V.Model.Show_Playlist := False;
                  Set_Status (V, "Mini Player mode  (press W, E, or P to expand)");
               end if;
               Action := Action_Layout_Changed;
            end if;

            --  Right side: Balance slider + Volume slider
            Stacks.Take_Right (RowH, 20, Slot);
            declare
               BL : constant UI.Rect := Stacks.To_Rect (Slot);
               BS : constant String :=
                 (if Bal_V < 45 then "L" elsif Bal_V > 55 then "R" else "C");
            begin
               UI.Draw_UI_Text_Transparent (C, BL.x + 4, BL.y + 6, BS, Colors.muted);
            end;

            Stacks.Take_Right (RowH, 58, Slot);
            declare
               BR : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Horizontal_Slider
                 (C, UI_St, Map, ID_BAL_SLIDER, (BR.x, BR.y + 5, BR.w, 18), Damage, Colors,
                  0, 100, Bal_V, Btn_R);
               if Bal_V /= Old_B then
                  V.Model.Balance := Bal_V;
               end if;
            end;

            Stacks.Take_Right (RowH, 34, Slot);
            declare
               VL : constant UI.Rect := Stacks.To_Rect (Slot);
               VS : constant String := (if V.Model.Muted then "Mute" else Trim_Nat (Vol_V) & "%");
            begin
               UI.Draw_UI_Text_Transparent (C, VL.x + 2, VL.y + 6, VS, Colors.text);
            end;

            Stacks.Take_Right (RowH, 86, Slot);
            declare
               VR : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Horizontal_Slider
                 (C, UI_St, Map, ID_VOL_SLIDER, (VR.x, VR.y + 5, VR.w, 18), Damage, Colors,
                  0, 100, Vol_V, Btn_R);
               if Vol_V /= Old_V then
                  V.Model.Volume_Pct := Vol_V;
                  V.Model.Muted := (Vol_V = 0);
                  Action := Action_Now_Playing_Changed;
               end if;
            end;

            Stacks.Take_Right (RowH, 26, Slot);
            declare
               VR : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               UI.Draw_UI_Text_Transparent (C, VR.x + 2, VR.y + 6, "Vol", Colors.muted);
            end;
         end;
      end;

      -------------------------------------------------------------------------
      --  2. LOWER WORKSPACE: Left (10-Band EQ + Internet Radio) | Right (Playlist)
      --     Collapses completely in WinAmp Mini Player mode!
      -------------------------------------------------------------------------
      Lower_Box := Stacks.Remaining_V (Root_V);
      declare
         Lower_R : constant UI.Rect := Stacks.To_Rect (Lower_Box);
      begin
         if V.Model.Show_EQ and then V.Model.Show_Playlist and then Lower_R.h >= 120 then
            if not V.Split_Sized and then Lower_R.w > 420 then
               V.Split_Pos := (Lower_R.w * 42) / 100;
               V.Split_Sized := True;
            end if;
            Widgets.Split_Pane
              (C, UI_St, Map, ID_SPLIT_LOWER, Lower_R, Damage, Colors,
               vertical => True, position => V.Split_Pos,
               first => Left_Pane, second => Right_Pane, minFirst => 380, minSecond => 420);
         elsif V.Model.Show_EQ and then Lower_R.h >= 120 then
            Left_Pane  := Lower_R;
            Right_Pane := (0, 0, 0, 0);
         elsif V.Model.Show_Playlist and then Lower_R.h >= 80 then
            Left_Pane  := (0, 0, 0, 0);
            Right_Pane := Lower_R;
         else
            Left_Pane  := (0, 0, 0, 0);
            Right_Pane := (0, 0, 0, 0);
         end if;
      end;

      -------------------------------------------------------------------------
      --  2A. Left Pane: 10-Band Graphic Equalizer + Sources & Internet Radio
      -------------------------------------------------------------------------
      if V.Model.Show_EQ and then Left_Pane.w >= 300 and then Left_Pane.h >= 120 then
         declare
            LV      : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Left_Pane), Gap => Metrics.Space_M);
            EQ_Box  : Stacks.Box;
            Src_Box : Stacks.Box;
            EQ_In   : UI.Rect;
            Src_In  : UI.Rect;
         begin
            --  10-Band Graphic Equalizer (using CuBit.UI.Widgets.Vertical_Slider!)
            Stacks.Take_Top (LV, 224, EQ_Box);
            Widgets.Group_Box
              (C, Stacks.To_Rect (EQ_Box), Colors, "10-Band Graphic Equalizer", EQ_In, padding => 8);
            declare
               EV     : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (EQ_In), Gap => 6);
               Bar_B  : Stacks.Box;
               Rack_B : Stacks.Box;
            begin
               Stacks.Take_Top (EV, 26, Bar_B);
               declare
                  BR    : constant UI.Rect := Stacks.To_Rect (Bar_B);
                  RH    : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (BR), Gap => 8);
                  Slot  : Stacks.Box;
                  EQ_On : Boolean := V.Model.EQ.Enabled;
                  EQ_Au : Boolean := V.Model.EQ_Auto;
                  Res_W : constant Natural := Widgets.Button_Width ("Reset");
               begin
                  Stacks.Take_Left (RH, 50, Slot);
                  Widgets.Checkbox (C, UI_St, Map, ID_EQ_ON, Stacks.To_Rect (Slot), Damage, Colors,
                                    EQ_On, Btn_R, label => "On");
                  if EQ_On /= V.Model.EQ.Enabled then
                     V.Model.EQ.Enabled := EQ_On;
                     Refresh_Default_Status (V);
                     Action := Action_Now_Playing_Changed;
                  end if;

                  Stacks.Take_Left (RH, 68, Slot);
                  Widgets.Checkbox (C, UI_St, Map, ID_EQ_AUTO, Stacks.To_Rect (Slot), Damage, Colors,
                                    EQ_Au, Btn_R, label => "Auto");
                  V.Model.EQ_Auto := EQ_Au;

                  Stacks.Take_Left (RH, 114, Slot);
                  Preset_R := Stacks.To_Rect (Slot);

                  Stacks.Take_Right (RH, Stacks.Layout_Coord (Res_W), Slot);
                  Widgets.Button (C, UI_St, Map, ID_EQ_RESET, Stacks.To_Rect (Slot), Damage, Colors,
                                  "Reset", Btn_R);
                  if Btn_R.activated then
                     AC.Reset_EQ (V.Model.EQ);
                     Combo.Set_Selection (V.Preset_Combo, P_Def, 1);
                     Refresh_Default_Status (V);
                     Action := Action_Now_Playing_Changed;
                  end if;
               end;

               --  Recessed dark-slate EQ well with Preamp + 10 Vertical_Sliders!
               Rack_B := Stacks.Remaining_V (EV);
               declare
                  RR    : constant UI.Rect := Stacks.To_Rect (Rack_B);
                  Scale_W : constant Natural := 48;
                  Top_P : constant Natural := 8;
                  Bot_L : constant Natural := 24;
                  Sl_H  : constant Natural := (if RR.h > Top_P + Bot_L then RR.h - Top_P - Bot_L else 40);
                  Sl_Y  : constant Natural := RR.y + Top_P;
                  Zero_Y : constant Natural := Sl_Y + Sl_H / 2;
                  Pre_X : constant Natural := RR.x + Scale_W + 4;
                  Band0_X : constant Natural := Pre_X + 30;
                  Avail_W : constant Natural :=
                    (if RR.x + RR.w > Band0_X + 8 then RR.x + RR.w - Band0_X - 8 else 200);
                  Col_W : constant Natural := Natural'Max (20, Avail_W / 10);
                  Pre_Val : Natural := V.Model.EQ.Preamp;
                  Pts_X : array (AC.EQ_Band_Index) of Integer;
                  Pts_Y : array (AC.EQ_Band_Index) of Integer;
               begin
                  UI.Fill_Rect (C, RR, UI.Color (16#FF12_1920#));
                  UI.Stroke_Rect (C, RR, Colors.edge, Colors.highlight);
                  --  Subtle 0 dB center reference line
                  UI.Fill_Rect (C, (RR.x + Scale_W, Zero_Y, UI.Sub_Clamp (RR.w, Scale_W + 6), 1), UI.Color (16#FF24_3442#));

                  --  +12 / 0 / -12 dB labels
                  UI.Draw_UI_Text_Transparent (C, RR.x + 5, Sl_Y, "+12 dB", UI.Color (16#FF7E_96AA#));
                  UI.Draw_UI_Text_Transparent (C, RR.x + 12, Zero_Y - 6, "0 dB", UI.Color (16#FF7E_96AA#));
                  UI.Draw_UI_Text_Transparent (C, RR.x + 6, Sl_Y + Sl_H - 13, "-12 dB", UI.Color (16#FF7E_96AA#));

                  --  Precompute EQ curve points and draw glowing spline behind sliders
                  for B in AC.EQ_Band_Index loop
                     declare
                        BX : constant Natural := Band0_X + (B - 1) * Col_W;
                        SR : constant UI.Rect := (BX, Sl_Y, Col_W, Sl_H);
                        LY : constant UI.Vertical_Slider_Layout :=
                          UI.Layout_Vertical_Slider (SR, 0, 24, V.Model.EQ.Bands (B));
                     begin
                        Pts_X (B) := Integer (LY.thumb.x + LY.thumb.w / 2);
                        Pts_Y (B) := Integer (LY.thumb.y + LY.thumb.h / 2);
                     end;
                  end loop;
                  for B in 1 .. AC.EQ_Band_Count - 1 loop
                     Draw_Line_Glow
                       (C, Pts_X (B), Pts_Y (B), Pts_X (B + 1), Pts_Y (B + 1),
                        (if V.Model.EQ.Enabled then UI.Color (16#FF52_E0A4#) else UI.Color (16#FF3A_4B59#)));
                  end loop;

                  --  Preamp Vertical_Slider
                  Widgets.Vertical_Slider
                    (C, UI_St, Map, ID_EQ_PREAMP, (Pre_X, Sl_Y, 22, Sl_H), Damage, Colors,
                     0, 24, Pre_Val, Btn_R, transparentBg => True);
                  if Pre_Val /= V.Model.EQ.Preamp then
                     V.Model.EQ.Preamp := Pre_Val;
                  end if;
                  UI.Draw_UI_Text_Transparent (C, Pre_X + 1, Sl_Y + Sl_H + 3, "Pre", UI.Color (16#FF94_A8BA#));

                  --  10 Frequency Band Vertical_Sliders (60 Hz .. 16K Hz)
                  for B in AC.EQ_Band_Index loop
                     declare
                        BX   : constant Natural := Band0_X + (B - 1) * Col_W;
                        Val  : Natural := V.Model.EQ.Bands (B);
                        Lbl  : constant String := AC.Band_Label (B);
                        LW   : constant Natural := UI.UI_Text_Width (Lbl);
                     begin
                        Widgets.Vertical_Slider
                          (C, UI_St, Map, ID_EQ_BAND_BASE + Ctrls.Control_ID (B - 1),
                           (BX, Sl_Y, Col_W, Sl_H), Damage, Colors, 0, 24, Val, Btn_R,
                           transparentBg => True);
                        if Val /= V.Model.EQ.Bands (B) then
                           V.Model.EQ.Bands (B) := Val;
                        end if;
                        UI.Draw_UI_Text_Transparent
                          (C, BX + (if Col_W > LW then (Col_W - LW) / 2 else 0),
                           Sl_Y + Sl_H + 3, Lbl, UI.Color (16#FF94_A8BA#));
                     end;
                  end loop;
               end;
            end;

            --  Bottom Left Group_Box: Sources & Internet Radio (Tab_Panel)
            Src_Box := Stacks.Remaining_V (LV);
            Widgets.Group_Box
              (C, Stacks.To_Rect (Src_Box), Colors, "Sources & Internet Radio", Src_In, padding => 8);
            declare
               Tab_I   : Natural := MM.Source_Tab'Pos (V.Model.Active_Tab) + 1;
               Tab_Chg : Boolean := False;
               Page_R  : UI.Rect;
            begin
               Widgets.Tab_Panel
                 (C, UI_St, Map, ID_SRC_TABS, Src_In, Damage, Colors,
                  Src_Tab_Titles, Tab_I, Page_R, Tab_Chg);
               if Tab_Chg and then Tab_I in 1 .. 2 then
                  V.Model.Active_Tab := MM.Source_Tab'Val (Tab_I - 1);
               end if;

               declare
                  Bar_H  : constant Natural := (if V.Model.Active_Tab = MM.Tab_Internet_Radio then 32 else 0);
                  List_H : constant Natural :=
                    (if Page_R.h > 12 + Bar_H then Page_R.h - 12 - Bar_H else 0);
                  List_R : constant UI.Rect :=
                    (Page_R.x + 6, Page_R.y + 6,
                     (if Page_R.w > 12 then Page_R.w - 12 else 0),
                     List_H);
                  Row_H  : constant Natural := 26;
                  Vis_N  : constant Natural := (if List_R.h > 2 then (List_R.h - 2) / Row_H else 0);
               begin
                  V.Station_Rect := List_R;
                  if V.Model.Station_Count <= Vis_N then
                     V.Station_Top := 0;
                  elsif V.Station_Top > V.Model.Station_Count - Vis_N then
                     V.Station_Top := V.Model.Station_Count - Vis_N;
                  end if;

                  UI.Fill_Rect (C, List_R, Colors.field);
                  UI.Stroke_Rect (C, List_R, Colors.edge, Colors.highlight);
                  Ctrls.Add_Surface (Map, ID_SRC_SURF, List_R);

                  if V.Model.Active_Tab = MM.Tab_Internet_Radio then
                     V.Hovered_Sta := 0;
                     if V.Model.Station_Count = 0 then
                        UI.Draw_UI_Text_Transparent
                          (C, List_R.x + 10, List_R.y + 10,
                           "No stations yet. Click + Add or Import.", Colors.muted);
                     else
                        for Row_Off in 0 .. Natural'Max (1, Vis_N) - 1 loop
                           declare
                              I : constant Positive := V.Station_Top + Row_Off + 1;
                           begin
                              exit when I > V.Model.Station_Count;
                              exit when Row_Off * Row_H + Row_H > List_R.h - 2;
                              declare
                                 S   : MM.Radio_Station renames V.Model.Stations (I);
                                 RB  : constant UI.Rect := (List_R.x + 1, List_R.y + 1 + Row_Off * Row_H,
                                                            (if List_R.w > 2 then List_R.w - 2 else 0), Row_H);
                                 Sel : constant Boolean := (I = V.Model.Active_Station and then V.Model.ICY_Connected);
                                 Hot : constant Boolean := UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, RB);
                                 Badge_S : constant String :=
                                   (if S.Format = AC.Fmt_FLAC then "FLAC"
                                    else Trim_Nat (S.Bitrate_Kbps) & "k " & AC.Format_Tag (S.Format));
                                 BW : constant Natural := Widgets.Badge_Width (Badge_S);
                              begin
                                 if Hot then V.Hovered_Sta := I; end if;
                                 if Sel then
                                    UI.Fill_Rect (C, RB, Colors.selection);
                                 elsif Hot then
                                    UI.Fill_Rect (C, RB, Colors.panel);
                                 end if;
                                 UI.Fill_Rect (C, (RB.x + 8, RB.y + 9, 7, 7),
                                               (if Sel then UI.Color (16#FF52_E0A4#) else Colors.accent));
                                 UI.Draw_UI_Text_Transparent
                                   (C, RB.x + 22, RB.y + 5,
                                    UI.Fit_UI_Text (AC.Image (S.Name), (if RB.w > BW + 34 then RB.w - BW - 34 else 80)),
                                    (if Sel then Colors.selectionText else Colors.text));
                                 Widgets.Badge
                                   (C, (RB.x + RB.w - BW - 6, RB.y + 3, BW, 20), Colors, Badge_S,
                                    (if Sel then Widgets.Badge_Good else Widgets.Badge_Neutral));

                                 if not Popup_Open and then Hot and then UI_St.pointer.pressed then
                                    MM.Tune_Station (V.Model, I);
                                    Set_Status (V, "Tuning live " & AC.Format_Tag (S.Format) & " stream: " & AC.Image (S.Name));
                                    Action := Action_Now_Playing_Changed;
                                 end if;
                              end;
                           end;
                        end loop;
                     end if;

                     --  Compact station management action bar: + Add | Import | Remove | Reset
                     declare
                        Bar_R : constant UI.Rect := (Page_R.x + 6, List_R.y + List_R.h + 4, List_R.w, 26);
                        BH    : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (Bar_R), Gap => 6);
                        Sl    : Stacks.Box;
                        Add_W : constant Natural := Widgets.Button_Width ("+ Add");
                        Imp_W : constant Natural := Widgets.Button_Width ("Import");
                        Del_W : constant Natural := Widgets.Button_Width ("Remove");
                        Rst_W : constant Natural := Widgets.Button_Width ("Reset");
                     begin
                        Stacks.Take_Left (BH, Stacks.Layout_Coord (Add_W), Sl);
                        Widgets.Button (C, UI_St, Map, ID_BTN_STA_ADD, Stacks.To_Rect (Sl), Damage, Colors, "+ Add", Btn_R);
                        if not Popup_Open and then Btn_R.activated then
                           Open_Add_Modal (V);
                        end if;

                        Stacks.Take_Left (BH, Stacks.Layout_Coord (Imp_W), Sl);
                        Widgets.Button (C, UI_St, Map, ID_BTN_STA_IMP, Stacks.To_Rect (Sl), Damage, Colors, "Import", Btn_R);
                        if not Popup_Open and then Btn_R.activated then
                           Action := Action_Import_Stations;
                        end if;

                        if V.Model.Active_Station in 1 .. V.Model.Station_Count then
                           Stacks.Take_Left (BH, Stacks.Layout_Coord (Del_W), Sl);
                           Widgets.Button (C, UI_St, Map, ID_BTN_STA_DEL, Stacks.To_Rect (Sl), Damage, Colors, "Remove", Btn_R);
                           if not Popup_Open and then Btn_R.activated then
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
                        end if;

                        if Stacks.Remaining_H (BH).w >= Stacks.Layout_Coord (Rst_W) then
                           Stacks.Take_Right (BH, Stacks.Layout_Coord (Rst_W), Sl);
                           Widgets.Button (C, UI_St, Map, ID_BTN_STA_RST, Stacks.To_Rect (Sl), Damage, Colors, "Reset", Btn_R);
                           if not Popup_Open and then Btn_R.activated then
                              Action := Action_Reset_Stations;
                           end if;
                        end if;
                     end;
                  else
                     --  Local Library folder summary
                     UI.Draw_Emphasis_Text_Transparent (C, List_R.x + 10, List_R.y + 10,
                                                        "@home/Music/", Colors.text);
                     UI.Draw_UI_Text_Transparent (C, List_R.x + 10, List_R.y + 32,
                                                  "Codecs: FLAC, MP3, Ogg Vorbis, WAV", Colors.muted);
                     UI.Draw_UI_Text_Transparent (C, List_R.x + 10, List_R.y + 52,
                                                  "Playlists: .m3u / .pls supported", Colors.muted);
                     UI.Draw_UI_Text_Transparent (C, List_R.x + 10, List_R.y + 72,
                                                  "Output: 48 kHz Stereo", Colors.muted);
                  end if;
               end;
            end;
         end;
      end if;

      -------------------------------------------------------------------------
      --  2B. Right Pane: WinAmp Playlist Table + Filter + .m3u Export
      -------------------------------------------------------------------------
      if V.Model.Show_Playlist and then Right_Pane.w >= 200 and then Right_Pane.h >= 80 then
         declare
            PL_Title : constant String :=
              "Playlist - " & Trim_Nat (V.Model.Visible_Count) & " tracks ("
              & MM.Format_MMSS (MM.Total_Playlist_Sec (V.Model)) & ")";
            PL_In    : UI.Rect;
         begin
            Widgets.Group_Box (C, Right_Pane, Colors, PL_Title, PL_In, padding => 8);
         declare
            PV      : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (PL_In), Gap => 6);
            Bar_B   : Stacks.Box;
            Tbl_B   : Stacks.Box;
            F_Str   : constant String := Filter_Edits.Content (V.Filter_Edit);
         begin
            Stacks.Take_Top (PV, 28, Bar_B);
            declare
               BR   : constant UI.Rect := Stacks.To_Rect (Bar_B);
               RH   : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (BR), Gap => 6);
               Slot : Stacks.Box;
               M3U_W : constant Natural := Widgets.Button_Width ("Save .m3u");
               Clr_W : constant Natural := Widgets.Button_Width ("Clear");
            begin
               Stacks.Take_Right (RH, Stacks.Layout_Coord (M3U_W), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_M3U, Stacks.To_Rect (Slot), Damage, Colors,
                               "Save .m3u", Btn_R);
               if Btn_R.activated then
                  Action := Action_Export_M3U;
               end if;

               Stacks.Take_Right (RH, Stacks.Layout_Coord (Clr_W), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_CLEAR, Stacks.To_Rect (Slot), Damage, Colors,
                               "Clear", Btn_R);
               if Btn_R.activated then
                  MM.Clear_Playlist (V.Model);
                  Set_Status (V, "Playlist cleared");
                  Action := Action_Now_Playing_Changed;
               end if;

               Slot := Stacks.Remaining_H (RH);
               declare
                  FR   : constant UI.Rect := Stacks.To_Rect (Slot);
                  Disp : constant String :=
                    (if F_Str'Length > 0 or else V.Filter_Focus then F_Str
                     else "Filter playlist... [/]");
               begin
                  if V.Filter_Focus then
                     UI_St.keyboardItem := State.Widget_ID (ID_FILTER_EDIT);
                     UI_St.textCursor := Filter_Edits.Cursor (V.Filter_Edit) - 1;
                     UI_St.textSelectionStart := Filter_Edits.Selection_First (V.Filter_Edit) - 1;
                     UI_St.textSelectionEnd := Filter_Edits.Selection_Last (V.Filter_Edit) - 1;
                  elsif UI_St.keyboardItem = State.Widget_ID (ID_FILTER_EDIT) then
                     UI_St.keyboardItem := State.NO_ITEM;
                  end if;
                  Widgets.Text_Field (C, UI_St, Map, ID_FILTER_EDIT, FR, Damage, Colors, Disp, Btn_R);
                  if Btn_R.activated or else (UI_St.pointer.pressed and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, FR)) then
                     V.Filter_Focus := True;
                  elsif UI_St.pointer.pressed and then not UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, FR) then
                     V.Filter_Focus := False;
                  end if;
               end;
            end;

            --  Sunken Playlist Table (CuBit.UI.Tables)
            Tbl_B := Stacks.Remaining_V (PV);
            declare
               TR      : constant UI.Rect := Stacks.To_Rect (Tbl_B);
               HeaderH : constant Natural := 24;
               Row_H   : constant Natural := 25;
               H_Rect  : constant UI.Rect := (TR.x, TR.y, TR.w, Natural'Min (HeaderH, TR.h));
               R_Area  : constant UI.Rect :=
                 (TR.x, TR.y + H_Rect.h, TR.w, (if TR.h > H_Rect.h then TR.h - H_Rect.h else 0));
               Right_F : constant Tables.Column_Flags := [4 => True, others => False];
               Hover_S : Boolean := False;

               function Col_Title (Col : Tables.Column_Index) return String is
                 (case Col is
                     when 1 => "#",
                     when 2 => "Track & Artist",
                     when 3 => "Format",
                     when others => "Time");
               procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
            begin
               UI.Fill_Rect (C, TR, Colors.field);
               UI.Stroke_Rect (C, TR, Colors.edge, Colors.highlight);
               Draw_Hdr (C, UI_St, Map, ID_PL_COLS, H_Rect, Damage, Colors,
                         V.PL_Cols, Right_Aligned => Right_F);

               Ctrls.Add_Surface (Map, ID_PL_SURF, R_Area);
               Hover_S := UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R_Area);
               V.Hovered_Row := 0;
               if Hover_S and then R_Area.h > 0 and then UI_St.pointer.y >= R_Area.y then
                  declare
                     Idx : constant Natural := ((UI_St.pointer.y - R_Area.y) / Row_H) + 1;
                  begin
                     if Idx >= 1 and then Idx <= V.Model.Visible_Count then
                        V.Hovered_Row := Idx;
                        if not Popup_Open and then UI_St.pointer.pressed then
                           MM.Select_Track (V.Model, V.Model.Visible (Idx), Auto_Play => True);
                           Refresh_Default_Status (V);
                           Action := Action_Now_Playing_Changed;
                        end if;
                     end if;
                  end;
               end if;

               for V_I in 1 .. V.Model.Visible_Count loop
                  exit when (V_I - 1) * Row_H + Row_H > R_Area.h;
                  declare
                     T_Idx : constant Positive := V.Model.Visible (V_I);
                     T     : MM.Track_Entry renames V.Model.Tracks (T_Idx);
                     RBox  : constant UI.Rect := (R_Area.x, R_Area.y + (V_I - 1) * Row_H, R_Area.w, Row_H);
                     Sel   : constant Boolean := (T_Idx = V.Model.Active_Track);
                     Num_S : constant String := (if V_I < 10 then "0" else "") & Trim_Nat (V_I);
                     function Cell (Col : Tables.Column_Index) return String is
                       (case Col is
                           when 1 => Num_S,
                           when 2 => AC.Image (T.Artist) & " - " & AC.Image (T.Title),
                           when 3 => AC.Format_Tag (T.Format),
                           when others => (if T.Is_Stream then "LIVE" else MM.Format_MMSS (T.Duration_Sec)));
                     function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                       (if Sel then Default
                        elsif Col = 1 or else Col = 3 then Colors.muted
                        elsif Col = 4 and then T.Is_Stream then Colors.danger
                        else Default);
                     procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
                  begin
                     Draw_Row (C, RBox, Colors, V.PL_Cols, Sel, V_I = V.Hovered_Row, Right_Aligned => Right_F);
                  end;
                  end loop;
               end;
            end;
         end;
      end if;

      -------------------------------------------------------------------------
      --  3. Bottom Status Line (CuBit.UI.Status_Lines with WinAmp keycaps)
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
         Lead : constant String := V.Status_Text (1 .. V.Status_Len);
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Space, "play/pause");
         SL.Add_Hint (Line, Chord_Z, "prev");
         SL.Add_Hint (Line, Chord_B, "next");
         SL.Add_Hint (Line, Chord_E, "eq");
         SL.Add_Hint (Line, Chord_P, "pl");
         SL.Add_Hint (Line, Chord_W, "mini");
         SL.Add_Hint (Line, Chord_M, "mute");
         SL.Draw (C, Status_R, Colors, Lead, Line, "48 kHz Stereo");
      end;

      -------------------------------------------------------------------------
      --  4. Top-Layer EQ Preset Combo & Menu Bar Overlays
      -------------------------------------------------------------------------
      if V.Model.Show_EQ and then Preset_R.w > 0 then
         Combo.Sync_Selection (V.Preset_Combo, P_Def, AC.EQ_Preset'Pos (V.Model.EQ.Preset) + 1);
         Combo.Draw (C, Map, V.Preset_Combo, P_Def, ID_PRESET_COMBO, Preset_R, Colors,
                     Focused => False, Enabled => True);
      end if;
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      -------------------------------------------------------------------------
      --  5. Themed 3D-Beveled "Add Radio Station" Modal Overlay
      -------------------------------------------------------------------------
      if V.Add_Open and then Full.w >= 460 and then Full.h >= 280 then
         declare
            MW : constant Natural := Natural'Min (520, Full.w - 40);
            MH : constant Natural := 248;
            MX : constant Natural := Full.x + (Full.w - MW) / 2;
            MY : constant Natural := Full.y + (Full.h - MH) / 2;
            MR : constant UI.Rect := (MX, MY, MW, MH);
            TH : constant Natural := 28;
            Y  : Natural := MY + TH + 14;
            LW : constant Natural := 92;
            FW : constant Natural := MW - LW - 32;
            Nm_S : constant String := Name_Edits.Content (V.Add_Name);
            Gn_S : constant String := Name_Edits.Content (V.Add_Genre);
            Ur_S : constant String := URL_Edits.Content (V.Add_URL);
            F1_R : constant UI.Rect := (MX + 14 + LW, Y, FW, 26);
            F2_R : constant UI.Rect := (MX + 14 + LW, Y + 36, FW, 26);
            F3_R : constant UI.Rect := (MX + 14 + LW, Y + 72, FW, 26);
            Save_W : constant Natural := Widgets.Button_Width ("Add Station", Keys."+" (Keys.Enter));
            Canc_W : constant Natural := Widgets.Button_Width ("Cancel", Keys."+" (Keys.Escape));
         begin
            --  Drop shadow + 3D raised modal window frame
            UI.Fill_Rect (C, (MX + 4, MY + 4, MW, MH), UI.Color (16#FF0E_141B#));
            UI.Draw_Raised_Box (C, MR, Colors);
            UI.Fill_Rect (C, (MX + 2, MY + 2, MW - 4, TH), Colors.accent);
            UI.Draw_Emphasis_Text_Transparent (C, MX + 12, MY + 7, "Add Internet Radio Station", Colors.selectionText);

            UI.Draw_UI_Text_Transparent (C, MX + 14, F1_R.y + 5, "Name:", Colors.text);
            if V.Add_Focus = Field_Name then
               UI_St.keyboardItem := State.Widget_ID (ID_ADD_NAME);
               UI_St.textCursor := Name_Edits.Cursor (V.Add_Name) - 1;
               UI_St.textSelectionStart := Name_Edits.Selection_First (V.Add_Name) - 1;
               UI_St.textSelectionEnd := Name_Edits.Selection_Last (V.Add_Name) - 1;
            end if;
            Widgets.Text_Field
              (C, UI_St, Map, ID_ADD_NAME, F1_R, Damage, Colors,
               (if Nm_S'Length > 0 or else V.Add_Focus = Field_Name then Nm_S else "e.g. SomaFM - Lush"),
               Btn_R);
            if UI_St.pointer.pressed and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, F1_R) then
               V.Add_Focus := Field_Name;
            end if;

            UI.Draw_UI_Text_Transparent (C, MX + 14, F2_R.y + 5, "Genre:", Colors.text);
            if V.Add_Focus = Field_Genre then
               UI_St.keyboardItem := State.Widget_ID (ID_ADD_GENRE);
               UI_St.textCursor := Name_Edits.Cursor (V.Add_Genre) - 1;
               UI_St.textSelectionStart := Name_Edits.Selection_First (V.Add_Genre) - 1;
               UI_St.textSelectionEnd := Name_Edits.Selection_Last (V.Add_Genre) - 1;
            end if;
            Widgets.Text_Field
              (C, UI_St, Map, ID_ADD_GENRE, F2_R, Damage, Colors,
               (if Gn_S'Length > 0 or else V.Add_Focus = Field_Genre then Gn_S else "e.g. Electronic / Ambient"),
               Btn_R);
            if UI_St.pointer.pressed and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, F2_R) then
               V.Add_Focus := Field_Genre;
            end if;

            UI.Draw_UI_Text_Transparent (C, MX + 14, F3_R.y + 5, "Stream URL:", Colors.text);
            if V.Add_Focus = Field_URL then
               UI_St.keyboardItem := State.Widget_ID (ID_ADD_URL);
               UI_St.textCursor := URL_Edits.Cursor (V.Add_URL) - 1;
               UI_St.textSelectionStart := URL_Edits.Selection_First (V.Add_URL) - 1;
               UI_St.textSelectionEnd := URL_Edits.Selection_Last (V.Add_URL) - 1;
            end if;
            Widgets.Text_Field (C, UI_St, Map, ID_ADD_URL, F3_R, Damage, Colors, Ur_S, Btn_R);
            if UI_St.pointer.pressed and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, F3_R) then
               V.Add_Focus := Field_URL;
            end if;

            Y := F3_R.y + 34;
            if V.Add_Err_Len > 0 then
               UI.Draw_UI_Text_Transparent (C, MX + 14, Y, V.Add_Err (1 .. V.Add_Err_Len), Colors.danger);
            else
               UI.Draw_UI_Text_Transparent
                 (C, MX + 14, Y, "Supports HTTPS Ogg-FLAC and MP3/ICY streams (saved to Config).", Colors.muted);
            end if;

            Widgets.Button
              (C, UI_St, Map, ID_ADD_SAVE,
               (MX + MW - Save_W - Canc_W - 22, MY + MH - 40, Save_W, 28),
               Damage, Colors, "Add Station", Btn_R, hint => Keys."+" (Keys.Enter));
            if Btn_R.activated then
               Submit_Add_Modal (V, Action);
            end if;

            Widgets.Button
              (C, UI_St, Map, ID_ADD_CANCEL,
               (MX + MW - Canc_W - 14, MY + MH - 40, Canc_W, 28),
               Damage, Colors, "Cancel", Btn_R, hint => Keys."+" (Keys.Escape));
            if Btn_R.activated then
               V.Add_Open := False;
               Set_Add_Err (V, "");
            end if;
         end;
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
      P_Def : constant Combo.Model := Preset_Model;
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
                  when CMD_ADD_STA    => Open_Add_Modal (V);
                  when CMD_IMP_STA    => Action := Action_Import_Stations;
                  when CMD_SAVE_M3U   => Action := Action_Export_M3U;
                  when CMD_CLOSE      => Action := Action_Close;
                  when CMD_PLAY_PAUSE => MM.Toggle_Play (V.Model); Refresh_Default_Status (V); Action := Action_Now_Playing_Changed;
                  when CMD_STOP       => MM.Stop (V.Model); Refresh_Default_Status (V); Action := Action_Now_Playing_Changed;
                  when CMD_PREV       => MM.Prev_Track (V.Model); Refresh_Default_Status (V); Action := Action_Now_Playing_Changed;
                  when CMD_NEXT       => MM.Next_Track (V.Model); Refresh_Default_Status (V); Action := Action_Now_Playing_Changed;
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
                  Refresh_Default_Status (V);
                  Action := Action_Now_Playing_Changed;
               end if;
            end;
         end if;
         if Hnd then Handled := True; end if;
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
               if Mod_E then MM.Set_Search (V.Model, Filter_Edits.Content (V.Filter_Edit)); end if;
            end;
            Handled := True;
            return;
         elsif Key = Keys.Delete then
            declare
               Mod_E : Boolean := False;
            begin
               Filter_Edits.Delete_Forward (V.Filter_Edit, Mod_E);
               if Mod_E then MM.Set_Search (V.Model, Filter_Edits.Content (V.Filter_Edit)); end if;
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
                  when CMD_ADD_STA    => Open_Add_Modal (V);
                  when CMD_IMP_STA    => Action := Action_Import_Stations;
                  when CMD_SAVE_M3U   => Action := Action_Export_M3U;
                  when CMD_CLOSE      => Action := Action_Close;
                  when CMD_PLAY_PAUSE => MM.Toggle_Play (V.Model); Refresh_Default_Status (V); Action := Action_Now_Playing_Changed;
                  when CMD_STOP       => MM.Stop (V.Model); Refresh_Default_Status (V); Action := Action_Now_Playing_Changed;
                  when CMD_PREV       => MM.Prev_Track (V.Model); Refresh_Default_Status (V); Action := Action_Now_Playing_Changed;
                  when CMD_NEXT       => MM.Next_Track (V.Model); Refresh_Default_Status (V); Action := Action_Now_Playing_Changed;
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

      --  Classic WinAmp shortcuts: Z prev, X play, C pause, V stop, B next, Space play/pause!
      if Key = Keys.Slash and then not Ctrl then
         V.Filter_Focus := True; Handled := True;
      elsif Key = Keys.Space and then not Ctrl then
         MM.Toggle_Play (V.Model); Refresh_Default_Status (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.Z and then not Ctrl then
         MM.Prev_Track (V.Model); Refresh_Default_Status (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.X and then not Ctrl then
         MM.Play (V.Model); Refresh_Default_Status (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.C and then not Ctrl then
         MM.Pause (V.Model); Refresh_Default_Status (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.V and then not Ctrl then
         MM.Stop (V.Model); Refresh_Default_Status (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.B and then not Ctrl then
         MM.Next_Track (V.Model); Refresh_Default_Status (V);
         Handled := True; Action := Action_Now_Playing_Changed;
      elsif Key = Keys.S and then not Ctrl then
         V.Model.Shuffle := not V.Model.Shuffle;
         Set_Status (V, (if V.Model.Shuffle then "Shuffle ON" else "Shuffle OFF"));
         Handled := True;
      elsif Key = Keys.R and then not Ctrl then
         V.Model.Repeat := not V.Model.Repeat;
         Set_Status (V, (if V.Model.Repeat then "Repeat ON" else "Repeat OFF"));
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
            Set_Status (V, "Mini Player mode  (press W, E, or P to expand)");
         else
            V.Model.Show_EQ := True;
            V.Model.Show_Playlist := True;
            Set_Status (V, "Expanded full CuBit Amp deck");
         end if;
         Handled := True; Action := Action_Layout_Changed;
      elsif Key = Keys.M and then not Ctrl then
         V.Model.Muted := not V.Model.Muted;
         Set_Status (V, (if V.Model.Muted then "Audio muted" else "Audio unmuted"));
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
      if not V.Add_Open
        and then V.Model.Show_EQ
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
      end if;
   end Handle_Wheel;
end Music_View;
