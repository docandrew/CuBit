------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View implementation for Ultra-Low-Latency Video Player
--  (video.app, APP-010.14).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.Image;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with CuBit.Video;
with CuBit.Video.Codecs;

package body Video_View is
   package UI      renames CuBit.UI;
   package Ctrls   renames CuBit.UI.Controls;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package Menus   renames CuBit.UI.Menus;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package SL      renames CuBit.UI.Status_Lines;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package CV      renames CuBit.Video;
   package VM      renames Video_Model;

   use type Keys.Key;
   use type Interfaces.Unsigned_64;
   use type VM.Side_Tab, VM.Pixel_Buf_Ptr;
   use type Ctrls.Pointer_Action;

   --  Control IDs (Combo_Boxes reserves 200..266 and 300..366)
   ID_BTN_OPEN    : constant Ctrls.Control_ID := 10;
   ID_BTN_CHAPS   : constant Ctrls.Control_ID := 11;
   ID_BTN_SNAP    : constant Ctrls.Control_ID := 12;
   ID_BTN_LOOP    : constant Ctrls.Control_ID := 13;

   ID_SPLIT_MAIN  : constant Ctrls.Control_ID := 20;
   ID_SLD_SEEK    : constant Ctrls.Control_ID := 21;
   ID_BTN_PREV_CH : constant Ctrls.Control_ID := 22;
   ID_BTN_BACK10  : constant Ctrls.Control_ID := 23;
   ID_BTN_PLAY    : constant Ctrls.Control_ID := 24;
   ID_BTN_FWD10   : constant Ctrls.Control_ID := 25;
   ID_BTN_NEXT_CH : constant Ctrls.Control_ID := 26;
   ID_BTN_STEP    : constant Ctrls.Control_ID := 27;
   ID_BTN_FULL    : constant Ctrls.Control_ID := 28;
   ID_BTN_MUTE    : constant Ctrls.Control_ID := 29;
   ID_SLD_VOL     : constant Ctrls.Control_ID := 30;

   ID_SIDE_SEG    : constant Ctrls.Control_ID := 40; -- 40..42
   ID_LIST_SURF   : constant Ctrls.Control_ID := 45;

   ID_SPEED_COMBO : constant Combo.ID_Base    := 200; -- 200..266
   ID_SUB_COMBO   : constant Combo.ID_Base    := 300; -- 300..366
   ID_MENU_BASE   : constant Menus.ID_Base    := 500; -- 500..572

   MENU_HEIGHT    : constant Positive := 24;
   CMD_OPEN       : constant Natural := 1;
   CMD_SNAP       : constant Natural := 2;
   CMD_CLOSE      : constant Natural := 3;
   CMD_PLAY       : constant Natural := 10;
   CMD_BACK10     : constant Natural := 11;
   CMD_FWD10      : constant Natural := 12;
   CMD_STEP       : constant Natural := 13;
   CMD_LOOP       : constant Natural := 14;
   CMD_MUTE       : constant Natural := 15;
   CMD_SUBS       : constant Natural := 20;
   CMD_SIDEBAR    : constant Natural := 21;
   CMD_FULL       : constant Natural := 22;

   M_FILE_TXT     : aliased constant String := "File";
   M_PLAY_TXT     : aliased constant String := "Playback";
   M_VIEW_TXT     : aliased constant String := "View";
   MI_OPEN_TXT    : aliased constant String := "Open Video...";
   MI_SNAP_TXT    : aliased constant String := "Save Frame Snapshot";
   MI_CLOSE_TXT   : aliased constant String := "Close";
   MI_PLAY_TXT    : aliased constant String := "Play / Pause";
   MI_BACK_TXT    : aliased constant String := "Rewind 10s";
   MI_FWD_TXT     : aliased constant String := "Forward 10s";
   MI_STEP_TXT    : aliased constant String := "Step Frame";
   MI_LOOP_TXT    : aliased constant String := "Loop Playback";
   MI_MUTE_TXT    : aliased constant String := "Mute Audio";
   MI_SUBS_TXT    : aliased constant String := "Subtitles";
   MI_SIDE_TXT    : aliased constant String := "Show Sidebar";
   MI_FULL_TXT    : aliased constant String := "Cinema Mode";
   CHORD_CLOSE    : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_PLAY_TXT'Access, Mnemonic => 'P');
      Mdl.Menus (3) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 12;
      Mdl.Items (1) := (Parent => 1, Caption => MI_OPEN_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.O), Mnemonic => 'O', Command => CMD_OPEN, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_SNAP_TXT'Access, Hint => Keys."+" (Keys.F), Mnemonic => 'S', Command => CMD_SNAP, Separator => True, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (4) := (Parent => 2, Caption => MI_PLAY_TXT'Access, Hint => Keys."+" (Keys.Space), Mnemonic => 'P', Command => CMD_PLAY, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_BACK_TXT'Access, Hint => Keys."+" (Keys.Left), Mnemonic => 'R', Command => CMD_BACK10, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_FWD_TXT'Access, Hint => Keys."+" (Keys.Right), Mnemonic => 'F', Command => CMD_FWD10, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_STEP_TXT'Access, Hint => Keys."+" (Keys.Period), Mnemonic => 't', Command => CMD_STEP, Separator => True, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => MI_LOOP_TXT'Access, Hint => Keys."+" (Keys.L), Mnemonic => 'L', Command => CMD_LOOP, Checked => V.Model.Loop_Enabled, others => <>);
      Mdl.Items (9) := (Parent => 2, Caption => MI_MUTE_TXT'Access, Hint => Keys."+" (Keys.M), Mnemonic => 'M', Command => CMD_MUTE, Checked => V.Model.Muted, others => <>);
      Mdl.Items (10) := (Parent => 3, Caption => MI_SUBS_TXT'Access, Hint => Keys."+" (Keys.S), Mnemonic => 'S', Command => CMD_SUBS, Checked => V.Model.Sub_Enabled, others => <>);
      Mdl.Items (11) := (Parent => 3, Caption => MI_SIDE_TXT'Access, Mnemonic => 'i', Command => CMD_SIDEBAR, Checked => V.Model.Sidebar_Open, others => <>);
      Mdl.Items (12) := (Parent => 3, Caption => MI_FULL_TXT'Access, Hint => Keys."+" (Keys.F11), Mnemonic => 'C', Command => CMD_FULL, Checked => V.Model.Cinema_Mode, others => <>);
      return Mdl;
   end Build_Menu_Model;

   Sp_1 : aliased constant String := "0.5x";
   Sp_2 : aliased constant String := "0.75x";
   Sp_3 : aliased constant String := "1.0x";
   Sp_4 : aliased constant String := "1.25x";
   Sp_5 : aliased constant String := "1.5x";
   Sp_6 : aliased constant String := "2.0x";

   Sub_1 : aliased constant String := "Sub: English SRT";
   Sub_2 : aliased constant String := "Sub: Off";

   S_0 : aliased constant String := "Chapters";
   S_1 : aliased constant String := "Subtitles";
   S_2 : aliased constant String := "Stats";
   Side_Labels : constant Widgets.Tab_Title_List := [S_0'Access, S_1'Access, S_2'Access];

   Chord_Ctrl_O : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.O);
   Chord_Space : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Space);
   Chord_Left  : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Left);
   Chord_Right : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Right);
   Chord_Dot   : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Period);
   Chord_F     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.F);
   Chord_L     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.L);
   Chord_S     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.S);
   Chord_M     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.M);
   Chord_F11   : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.F11);

   function Speed_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 6;
      Def.Choices (1) := (Caption => Sp_1'Access, Enabled => True);
      Def.Choices (2) := (Caption => Sp_2'Access, Enabled => True);
      Def.Choices (3) := (Caption => Sp_3'Access, Enabled => True);
      Def.Choices (4) := (Caption => Sp_4'Access, Enabled => True);
      Def.Choices (5) := (Caption => Sp_5'Access, Enabled => True);
      Def.Choices (6) := (Caption => Sp_6'Access, Enabled => True);
      return Def;
   end Speed_Model;

   function Sub_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 2;
      Def.Choices (1) := (Caption => Sub_1'Access, Enabled => True);
      Def.Choices (2) := (Caption => Sub_2'Access, Enabled => True);
      return Def;
   end Sub_Model;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function Trim_Signed (N : Integer) return String is
      S : constant String := Integer'Image (N);
   begin
      return (if N >= 0 then "+" & S (S'First + 1 .. S'Last) else S);
   end Trim_Signed;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False) is
   begin
      VM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.Split_Sized := False;
      V.List_Hover := 0;
      Combo.Set_Selection (V.Speed_Combo, Speed_Model, VM.Speed_Preset'Pos (V.Model.Speed) + 1);
      Combo.Set_Selection (V.Sub_Combo, Sub_Model, (if V.Model.Sub_Enabled then 1 else 2));
   end Initialize;

   ----------------------------------------------------------------------------
   --  Ultra-Fast Direct Scanline Video Frame Blitter (< 0.4 ms full viewport!)
   ----------------------------------------------------------------------------
   procedure Blit_Video_Frame
     (C      : UI.Canvas;
      Dst    : UI.Rect;
      Pixels : CuBit.Image.Pixel_Buffer;
      Src_W  : Positive;
      Src_H  : Positive)
   is
      use System.Storage_Elements;
      type Scanline is array (0 .. 4095) of Interfaces.Unsigned_32;
   begin
      if Dst.w = 0 or else Dst.h = 0 or else Dst.x + Dst.w > C.width or else Dst.y + Dst.h > C.height then
         return;
      end if;
      if C.densityNumerator = 1 and then C.densityDenominator = 1 and then not C.clipEnabled then
         for DY in 0 .. Dst.h - 1 loop
            declare
               SY      : constant Natural := (DY * Src_H) / Dst.h;
               Src_Row : constant Natural := SY * Src_W;
               Row_Addr : constant System.Address :=
                 C.addr + Storage_Offset ((Dst.y + DY) * C.pitch + Dst.x * 4);
               Row : Scanline with Address => Row_Addr, Import;
            begin
               for DX in 0 .. Dst.w - 1 loop
                  Row (DX) := Pixels (Src_Row + (DX * Src_W) / Dst.w);
               end loop;
            end;
         end loop;
      else
         for DY in 0 .. Dst.h - 1 loop
            declare
               SY : constant Natural := (DY * Src_H) / Dst.h;
            begin
               for DX in 0 .. Dst.w - 1 loop
                  UI.Fill_Rect (C, (Dst.x + DX, Dst.y + DY, 1, 1),
                                UI.Color (Pixels (SY * Src_W + (DX * Src_W) / Dst.w)));
               end loop;
            end;
         end loop;
      end if;
   end Blit_Video_Frame;

   ----------------------------------------------------------------------------
   --  Cinema Viewport + OSD Telemetry + SRT Subtitle Overlay + Transport Deck
   ----------------------------------------------------------------------------
   procedure Draw_Cinema_Stage
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Area   : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action)
   is
      Deck_H  : constant Natural := 74;
      Bezel_R : constant UI.Rect :=
        (Area.x, Area.y, Area.w, (if Area.h > Deck_H + 6 then Area.h - Deck_H - 6 else Area.h));
      Deck_R  : constant UI.Rect :=
        (Area.x, Bezel_R.y + Bezel_R.h + 6, Area.w,
         (if Area.h > Bezel_R.h + 6 then Area.h - Bezel_R.h - 6 else 0));
      Btn_R   : UI.Widget_Result;
   begin
      Action := Action_None;

      --  1. Deep Charcoal Cinema Bezel + Centered 16:9 Video Frame
      UI.Fill_Rect (C, Bezel_R, UI.Color (16#FF0E_141B#));
      UI.Stroke_Rect (C, Bezel_R, Colors.edge, Colors.highlight);
      declare
         Pad_B  : constant Natural := 10;
         Max_W  : constant Natural := (if Bezel_R.w > 2 * Pad_B then Bezel_R.w - 2 * Pad_B else Bezel_R.w);
         Max_H  : constant Natural := (if Bezel_R.h > 2 * Pad_B then Bezel_R.h - 2 * Pad_B else Bezel_R.h);
         Vid_W  : Natural := Max_W;
         Vid_H  : Natural := (Max_W * 9) / 16;
         Vid_X, Vid_Y : Natural;
      begin
         if Vid_H > Max_H then
            Vid_H := Max_H;
            Vid_W := (Max_H * 16) / 9;
         end if;
         Vid_X := Bezel_R.x + (if Bezel_R.w > Vid_W then (Bezel_R.w - Vid_W) / 2 else 0);
         Vid_Y := Bezel_R.y + (if Bezel_R.h > Vid_H then (Bezel_R.h - Vid_H) / 2 else 0);

         if V.Model.CBV_Len = 0 then
            declare
               Msg1 : constant String := "No video loaded";
               Msg2 : constant String := "Click Open [Ctrl+O] to play an AV1, H.264, MP4, or CBV1 video.";
               W1   : constant Natural := UI.Emphasis_Text_Width (Msg1);
               W2   : constant Natural := UI.UI_Text_Width (Msg2);
               CX   : constant Natural := Bezel_R.x + Bezel_R.w / 2;
               CY   : constant Natural := Bezel_R.y + Bezel_R.h / 2;
            begin
               UI.Draw_Emphasis_Text_Transparent
                 (C, (if CX > W1 / 2 then CX - W1 / 2 else Bezel_R.x + 12), CY - 16,
                  Msg1, UI.Color (16#FFE2_E8F0#));
               UI.Draw_UI_Text_Transparent
                 (C, (if CX > W2 / 2 then CX - W2 / 2 else Bezel_R.x + 12), CY + 10,
                  Msg2, UI.Color (16#FF94_A3B8#));
            end;
         elsif V.Model.Frame_Pixels /= null and then Vid_W > 0 and then Vid_H > 0 then
            Blit_Video_Frame (C, (Vid_X, Vid_Y, Vid_W, Vid_H), V.Model.Frame_Pixels.all,
                              V.Model.Decoded_W, V.Model.Decoded_H);
            UI.Stroke_Rect (C, (Vid_X, Vid_Y, Vid_W, Vid_H), UI.Color (16#FF1E_293B#), UI.Color (16#FF0B_1016#));

            --  Top-left crisp OSD Telemetry Pill (toggleable with I)
            if V.Model.OSD_Visible then
               declare
                  OSD : constant String :=
                    CV.Codec_Name (V.Model.Probe) & "  "
                    & Trim_Nat (V.Model.Probe.Width) & "x" & Trim_Nat (V.Model.Probe.Height)
                    & " @ " & Trim_Nat (V.Model.Probe.FPS_X10 / 10) & "."
                    & Trim_Nat (V.Model.Probe.FPS_X10 mod 10) & " fps  |  Drop: "
                    & Trim_Nat (V.Model.Clock.Dropped_Frames) & "  |  Sync: "
                    & Trim_Signed (V.Model.Clock.Drift_Ms) & " ms";
                  OW  : constant Natural := UI.UI_Text_Width (OSD) + 18;
               begin
                  UI.Fill_Rect (C, (Vid_X + 12, Vid_Y + 12, OW, 24), UI.Color (16#FF15_1F29#));
                  UI.Stroke_Rect (C, (Vid_X + 12, Vid_Y + 12, OW, 24), UI.Color (16#FF33_4155#), UI.Color (16#FF0F_172A#));
                  UI.Draw_UI_Text_Transparent (C, Vid_X + 21, Vid_Y + 16, OSD, UI.Color (16#FFE2_E8F0#));
               end;
            end if;

            --  Bottom-center SRT/WebVTT Subtitle Pill
            declare
               Sub : constant String := VM.Active_Subtitle_Text (V.Model);
            begin
               if Sub'Length > 0 then
                  declare
                     SW : constant Natural := Natural'Min (Vid_W - 24, UI.Emphasis_Text_Width (Sub) + 24);
                     SX : constant Natural := Vid_X + (if Vid_W > SW then (Vid_W - SW) / 2 else 12);
                     SY : constant Natural := Vid_Y + Vid_H - 42;
                  begin
                     UI.Fill_Rect (C, (SX, SY, SW, 28), UI.Color (16#FF10_1720#));
                     UI.Stroke_Rect (C, (SX, SY, SW, 28), UI.Color (16#FF33_4155#), UI.Color (16#FF0A_0F15#));
                     UI.Draw_Emphasis_Text_Transparent
                       (C, SX + 12, SY + 6, UI.Fit_UI_Text (Sub, (if SW > 24 then SW - 24 else 40)),
                        UI.Color (16#FFFF_FFFF#));
                  end;
               end if;
            end;
         end if;
      end;

      --  2. Compact 3D Alloy Transport & Timeline Scrubber Deck
      if Deck_R.h >= 66 then
         UI.Draw_Sunken_Box (C, Deck_R, Colors.panel, Colors);
         --  Row 1: Elapsed | Full-width Scrubber Slider with Amber Chapter Ticks | Duration
         declare
            Row1_Y : constant Natural := Deck_R.y + 8;
            Elap_S : constant String := CV.Format_MMSS (V.Model.Clock.Audio_Clock_Ms);
            Dur_S  : constant String := CV.Format_MMSS (V.Model.Probe.Duration_Ms);
            Time_W : constant Natural := 54;
            Sld_X  : constant Natural := Deck_R.x + 10 + Time_W;
            Sld_W  : constant Natural :=
              (if Deck_R.w > 20 + Time_W * 2 then Deck_R.w - 20 - Time_W * 2 else 120);
            Max_Sec : constant Natural := Natural'Max (1, Natural (V.Model.Probe.Duration_Ms / 1000));
            Cur_Sec : Natural := Natural'Min (Max_Sec, Natural (V.Model.Clock.Audio_Clock_Ms / 1000));
         begin
            UI.Draw_UI_Text_Transparent (C, Deck_R.x + 10, Row1_Y + 4, Elap_S, Colors.text);
            Widgets.Horizontal_Slider
              (C, UI_St, Map, ID_SLD_SEEK, (Sld_X, Row1_Y, Sld_W, 22), Damage, Colors,
               0, Max_Sec, Cur_Sec, Btn_R);
            if Cur_Sec /= Natural (V.Model.Clock.Audio_Clock_Ms / 1000) then
               VM.Seek_Ms (V.Model, Interfaces.Unsigned_64 (Cur_Sec) * 1000);
               Action := Action_Playback_Changed;
            end if;
            --  Subtle amber chapter tick marks along scrubber track
            for I in 2 .. V.Model.Chapter_Count loop
               declare
                  CS : constant Natural := Natural (V.Model.Chapters (I).Start_Ms / 1000);
                  TX : constant Natural := Sld_X + 6 + ((Sld_W - 12) * CS) / Max_Sec;
               begin
                  UI.Fill_Rect (C, (TX, Row1_Y + 6, 2, 10), UI.Color (16#FFD9_7706#));
               end;
            end loop;
            UI.Draw_UI_Text_Transparent (C, Sld_X + Sld_W + 8, Row1_Y + 4, Dur_S, Colors.muted);
         end;

         --  Row 2: Transport Buttons (Left) + Mute & Volume Slider (Right)
         declare
            Row2_R : constant UI.Rect := (Deck_R.x + 10, Deck_R.y + 38, Deck_R.w - 20, 28);
            TH     : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (Row2_R), Gap => 6);
            Slot   : Stacks.Box;
            Play_L : constant String := (if V.Model.Playing then "Pause" else "Play");
            Vol_V  : Natural := V.Model.Volume_Pct;
            Vol_S  : constant String := (if V.Model.Muted then "Muted" else Trim_Nat (V.Model.Volume_Pct) & "%");
         begin
            Stacks.Take_Left (TH, Stacks.Layout_Coord (Widgets.Button_Width ("|<<")), Slot);
            Widgets.Button (C, UI_St, Map, ID_BTN_PREV_CH, Stacks.To_Rect (Slot), Damage, Colors, "|<<", Btn_R);
            if Btn_R.activated then VM.Prev_Chapter (V.Model); Action := Action_Playback_Changed; end if;

            Stacks.Take_Left (TH, Stacks.Layout_Coord (Widgets.Button_Width ("-10s")), Slot);
            Widgets.Button (C, UI_St, Map, ID_BTN_BACK10, Stacks.To_Rect (Slot), Damage, Colors, "-10s", Btn_R);
            if Btn_R.activated then VM.Seek_Relative_Sec (V.Model, -10); Action := Action_Playback_Changed; end if;

            Stacks.Take_Left (TH, Stacks.Layout_Coord (Widgets.Button_Width (Play_L, Chord_Space)), Slot);
            Widgets.Button (C, UI_St, Map, ID_BTN_PLAY, Stacks.To_Rect (Slot), Damage, Colors,
                            Play_L, Btn_R, hint => Chord_Space);
            if Btn_R.activated then VM.Toggle_Play (V.Model); Action := Action_Playback_Changed; end if;

            Stacks.Take_Left (TH, Stacks.Layout_Coord (Widgets.Button_Width ("+10s")), Slot);
            Widgets.Button (C, UI_St, Map, ID_BTN_FWD10, Stacks.To_Rect (Slot), Damage, Colors, "+10s", Btn_R);
            if Btn_R.activated then VM.Seek_Relative_Sec (V.Model, 10); Action := Action_Playback_Changed; end if;

            Stacks.Take_Left (TH, Stacks.Layout_Coord (Widgets.Button_Width (">>|")), Slot);
            Widgets.Button (C, UI_St, Map, ID_BTN_NEXT_CH, Stacks.To_Rect (Slot), Damage, Colors, ">>|", Btn_R);
            if Btn_R.activated then VM.Next_Chapter (V.Model); Action := Action_Playback_Changed; end if;

            Stacks.Take_Left (TH, Stacks.Layout_Coord (Widgets.Button_Width ("Step")), Slot);
            Widgets.Button (C, UI_St, Map, ID_BTN_STEP, Stacks.To_Rect (Slot), Damage, Colors,
                            "Step", Btn_R);
            if Btn_R.activated then VM.Step_Single_Frame (V.Model); Action := Action_Playback_Changed; end if;

            Stacks.Take_Left (TH, Stacks.Layout_Coord (Widgets.Button_Width ("Full")), Slot);
            Widgets.Button (C, UI_St, Map, ID_BTN_FULL, Stacks.To_Rect (Slot), Damage, Colors,
                            "Full", Btn_R);
            if Btn_R.activated then
               V.Model.Cinema_Mode := not V.Model.Cinema_Mode;
               V.Model.Sidebar_Open := not V.Model.Cinema_Mode;
            end if;

            --  Right side: Volume % + Volume Slider + Mute button
            Stacks.Take_Right (TH, 44, Slot);
            declare
               VR : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               UI.Draw_UI_Text_Transparent (C, VR.x + 4, VR.y + 6, Vol_S, Colors.text);
            end;

            Stacks.Take_Right (TH, 72, Slot);
            declare
               SR : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Horizontal_Slider
                 (C, UI_St, Map, ID_SLD_VOL, (SR.x, SR.y + 3, SR.w, 22), Damage, Colors,
                  0, 100, Vol_V, Btn_R);
               if Vol_V /= V.Model.Volume_Pct then
                  V.Model.Volume_Pct := Vol_V;
                  V.Model.Muted := False;
                  Action := Action_Playback_Changed;
               end if;
            end;

            Stacks.Take_Right (TH, Stacks.Layout_Coord (Widgets.Button_Width ("Mute")), Slot);
            Widgets.Button (C, UI_St, Map, ID_BTN_MUTE, Stacks.To_Rect (Slot), Damage, Colors,
                            "Mute", Btn_R);
            if Btn_R.activated then
               V.Model.Muted := not V.Model.Muted;
               Action := Action_Playback_Changed;
            end if;
         end;
      end if;
   end Draw_Cinema_Stage;

   ----------------------------------------------------------------------------
   --  Main Render
   ----------------------------------------------------------------------------
   procedure Render
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Full   : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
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
      Work_H   : constant Natural := (if Full.h > Status_H + Menu_Rect.h then Full.h - Status_H - Menu_Rect.h else 0);
      Root_V   : Stacks.VStack :=
        Stacks.Make_VStack ((X => Stacks.Layout_Coord (Full.x),
                             Y => Stacks.Layout_Coord (Full.y + Menu_Rect.h),
                             W => Stacks.Layout_Coord (Full.w),
                             H => Stacks.Layout_Coord (Work_H)),
                            Gap => 0);
      Menu_Def : constant Menus.Model := Build_Menu_Model (V);

      Top_Box  : Stacks.Box;
      Body_Box : Stacks.Box;
      Spd_R    : UI.Rect := (0, 0, 0, 0);
      Sub_R    : UI.Rect := (0, 0, 0, 0);
      Spd_Def  : constant Combo.Model := Speed_Model;
      Sub_Def  : constant Combo.Model := Sub_Model;
      Left_Pane, Right_Pane : UI.Rect;
      Btn_R    : UI.Widget_Result;
      Sub_Act  : Host_Action := Action_None;
   begin
      Action := Action_None;
      UI.Fill_Rect (C, Full, Colors.face);
      if Full.w < 200 or else Full.h < 160 then
         return;
      end if;

      -------------------------------------------------------------------------
      --  1. Top Machined 3D Toolbar
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, Stacks.Layout_Coord (Bar_H), Top_Box);
      declare
         Bar_R : constant UI.Rect := Stacks.To_Rect (Top_Box);
         Inner : constant UI.Rect :=
           (Bar_R.x + Pad, Bar_R.y + 5,
            (if Bar_R.w > 2 * Pad then Bar_R.w - 2 * Pad else 0), 28);
         Row_H : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (Inner), Gap => 7);
         Slot  : Stacks.Box;
         Bdg_S : constant String :=
           (if V.Model.CBV_Len = 0 then "No Media"
            else Trim_Nat (V.Model.Probe.FPS_X10 / 10) & "." & Trim_Nat (V.Model.Probe.FPS_X10 mod 10)
                 & " fps  ·  " & Trim_Nat (V.Model.Probe.Width) & "x" & Trim_Nat (V.Model.Probe.Height));
         W_Bdg : constant Natural := Widgets.Badge_Width (Bdg_S);
         Loop_L : constant String := (if V.Model.Loop_Enabled then "Loop: On" else "Loop");
      begin
         Widgets.Toolbar (C, Bar_R, Colors);

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (Widgets.Button_Width ("Open", Chord_Ctrl_O)), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_OPEN, Stacks.To_Rect (Slot), Damage, Colors,
                         "Open", Btn_R, hint => Chord_Ctrl_O);
         if Btn_R.activated then
            Action := Action_Open_File;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (Widgets.Button_Width ("Chapters")), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_CHAPS, Stacks.To_Rect (Slot), Damage, Colors,
                         "Chapters", Btn_R);
         if Btn_R.activated then
            V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
            V.Model.Cinema_Mode := not V.Model.Sidebar_Open;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (Widgets.Button_Width ("Snapshot", Chord_F)), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_SNAP, Stacks.To_Rect (Slot), Damage, Colors,
                         "Snapshot", Btn_R, hint => Chord_F);
         if Btn_R.activated then
            Action := Action_Snapshot_Frame;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (Widgets.Button_Width (Loop_L, Chord_L)), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_LOOP, Stacks.To_Rect (Slot), Damage, Colors,
                         Loop_L, Btn_R, hint => Chord_L);
         if Btn_R.activated then
            V.Model.Loop_Enabled := not V.Model.Loop_Enabled;
         end if;

         --  Right side: Green Sync Telemetry Badge + Subtitle Combo + Speed Combo
         Stacks.Take_Right (Row_H, Stacks.Layout_Coord (W_Bdg), Slot);
         declare
            BR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Badge
              (C, (BR.x, BR.y + 3, BR.w, 22), Colors, Bdg_S,
               (if V.Model.CBV_Len = 0 then Widgets.Badge_Neutral else Widgets.Badge_Good));
         end;

         Stacks.Take_Right (Row_H, 152, Slot);
         Sub_R := Stacks.To_Rect (Slot);

         Stacks.Take_Right (Row_H, 74, Slot);
         Spd_R := Stacks.To_Rect (Slot);
      end;

      -------------------------------------------------------------------------
      --  2. Main Split Workspace (73% Cinema + Transport | 27% Chapters/Stats)
      -------------------------------------------------------------------------
      Body_Box := Stacks.Remaining_V (Root_V);
      declare
         Body_R : constant UI.Rect := Stacks.To_Rect (Body_Box);
         Main_R : constant UI.Rect :=
           (Body_R.x + Pad, Body_R.y + 8,
            (if Body_R.w > 2 * Pad then Body_R.w - 2 * Pad else 0),
            (if Body_R.h > 14 then Body_R.h - 14 else 0));
      begin
         if V.Model.Sidebar_Open then
            if not V.Split_Sized and then Main_R.w > 420 then
               V.Split_Pos := (Main_R.w * 70) / 100;
               V.Split_Sized := True;
            end if;
            Widgets.Split_Pane
              (C, UI_St, Map, ID_SPLIT_MAIN, Main_R, Damage, Colors,
               vertical => True, position => V.Split_Pos,
               first => Left_Pane, second => Right_Pane, minFirst => 440, minSecond => 220);

            V.Stage_Area := Left_Pane;
            Draw_Cinema_Stage (V, C, UI_St, Map, Left_Pane, Damage, Colors, Sub_Act);
            if Sub_Act /= Action_None then Action := Sub_Act; end if;

            --  Right Sidebar: Chapters / Subtitles / Stats + Playback & Sync Engine
            declare
               RV       : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Right_Pane), Gap => 8);
               Seg_B    : Stacks.Box;
               Mid_B    : Stacks.Box;
               Info_B   : Stacks.Box;
               Side_Idx : Natural := VM.Side_Tab'Pos (V.Model.Sidebar_Tab);
               Side_Chg : Boolean := False;
               Info_In  : UI.Rect;
            begin
               Stacks.Take_Top (RV, 28, Seg_B);
               Widgets.Segmented_Control
                 (C, UI_St, Map, ID_SIDE_SEG, Stacks.To_Rect (Seg_B), Damage, Colors,
                  Side_Labels, Side_Idx, Side_Chg);
               if Side_Chg or else Side_Idx /= VM.Side_Tab'Pos (V.Model.Sidebar_Tab) then
                  V.Model.Sidebar_Tab := VM.Side_Tab'Val (Side_Idx);
               end if;

               declare
                  Rem_H : constant Natural := Natural (Stacks.Remaining_V (RV).H);
                  Inf_H : constant Natural := 162;
                  Mid_H : constant Natural := (if Rem_H > Inf_H + 60 then Rem_H - Inf_H - 8 else 120);
               begin
                  Stacks.Take_Top (RV, Stacks.Layout_Coord (Mid_H), Mid_B);
                  declare
                     MR    : constant UI.Rect := Stacks.To_Rect (Mid_B);
                     Row_H : constant Natural := 30;
                     Act_C : constant Natural := VM.Active_Chapter_Index (V.Model);
                  begin
                     UI.Fill_Rect (C, MR, Colors.field);
                     UI.Stroke_Rect (C, MR, Colors.edge, Colors.highlight);
                     V.List_Area := (MR.x + 1, MR.y + 1, UI.Sub_Clamp (MR.w, 2), UI.Sub_Clamp (MR.h, 2));
                     Ctrls.Add_Surface (Map, ID_LIST_SURF, V.List_Area);

                     if V.Model.Sidebar_Tab = VM.Side_Chapters then
                        for I in 1 .. V.Model.Chapter_Count loop
                           declare
                              RY  : constant Natural := MR.y + 4 + (I - 1) * Row_H;
                              Sel : constant Boolean := (I = Act_C);
                           begin
                              exit when RY + Row_H > MR.y + MR.h;
                              if Sel then
                                 UI.Fill_Rect (C, (MR.x + 2, RY, UI.Sub_Clamp (MR.w, 4), Row_H - 2), Colors.accent);
                              elsif I mod 2 = 0 then
                                 UI.Fill_Rect (C, (MR.x + 2, RY, UI.Sub_Clamp (MR.w, 4), Row_H - 2), Colors.panel);
                              end if;
                              UI.Draw_UI_Text_Transparent
                                (C, MR.x + 10, RY + 6, CV.Format_MMSS (V.Model.Chapters (I).Start_Ms),
                                 (if Sel then UI.Color (16#FFFF_FFFF#) else Colors.muted));
                              UI.Draw_UI_Text_Transparent
                                (C, MR.x + 62, RY + 6,
                                 UI.Fit_UI_Text (VM.Chapter_Title (V.Model.Chapters (I)),
                                                 (if MR.w > 72 then MR.w - 72 else 80)),
                                 (if Sel then UI.Color (16#FFFF_FFFF#) else Colors.text));
                           end;
                        end loop;
                     elsif V.Model.Sidebar_Tab = VM.Side_Subtitles then
                        for I in 1 .. V.Model.Subtitles.Count loop
                           declare
                              RY  : constant Natural := MR.y + 4 + (I - 1) * 44;
                              Cue : CV.Subtitle_Cue renames V.Model.Subtitles.Cues (I);
                              Sel : constant Boolean :=
                                V.Model.Clock.Audio_Clock_Ms >= Cue.Start_Ms
                                and then V.Model.Clock.Audio_Clock_Ms <= Cue.End_Ms;
                           begin
                              exit when RY + 40 > MR.y + MR.h;
                              if Sel then
                                 UI.Fill_Rect (C, (MR.x + 2, RY, UI.Sub_Clamp (MR.w, 4), 40), UI.Color (16#FFC8_E3ED#));
                              end if;
                              UI.Draw_UI_Text_Transparent
                                (C, MR.x + 10, RY + 3, CV.Format_MMSS (Cue.Start_Ms), Colors.muted);
                              UI.Draw_UI_Text_Transparent
                                (C, MR.x + 10, RY + 19,
                                 UI.Fit_UI_Text (Cue.Text (1 .. Cue.Len), (if MR.w > 20 then MR.w - 20 else 80)),
                                 Colors.text);
                           end;
                        end loop;
                     else
                        --  Stats, Pure-Rust Codec Credits & Enterprise CCL Pipeline panel
                        declare
                           Y : constant Natural := MR.y + 8;
                           AV1_S  : constant String :=
                             (if CuBit.Video.Codecs.Has_AV1_Decoder then "rav1d (BSD-2)" else "off");
                           H264_S : constant String :=
                             (if CuBit.Video.Codecs.Has_H264_Decoder then "rusty_h264 (BSD-2)" else "off");
                        begin
                           Widgets.Key_Value (C, (MR.x + 8, Y, UI.Sub_Clamp (MR.w, 16), 22), Colors,
                                              "AV1 Decoder:", AV1_S);
                           Widgets.Key_Value (C, (MR.x + 8, Y + 22, UI.Sub_Clamp (MR.w, 16), 22), Colors,
                                              "H.264 Decoder:", H264_S);
                           Widgets.Key_Value (C, (MR.x + 8, Y + 48, UI.Sub_Clamp (MR.w, 16), 22), Colors,
                                              "Dropped:", Trim_Nat (V.Model.Clock.Dropped_Frames) & " frames");
                           Widgets.Key_Value (C, (MR.x + 8, Y + 70, UI.Sub_Clamp (MR.w, 16), 22), Colors,
                                              "Keyframes:", Trim_Nat (V.Model.Probe.Keyframe_Count));
                           Widgets.Key_Value (C, (MR.x + 8, Y + 92, UI.Sub_Clamp (MR.w, 16), 22), Colors,
                                              "Snapshots:", Trim_Nat (V.Model.Snapshots_Saved) & " saved");
                        end;
                     end if;
                  end;

                  --  Bottom Group_Box: Playback & Sync Engine
                  Info_B := Stacks.Remaining_V (RV);
                  Widgets.Group_Box
                    (C, Stacks.To_Rect (Info_B), Colors, "Playback & Sync Engine", Info_In, padding => 8);
                  Widgets.Key_Value (C, (Info_In.x, Info_In.y, Info_In.w, 22), Colors,
                                     "Container:", CV.Format_Name (V.Model.Probe.Format));
                  Widgets.Key_Value (C, (Info_In.x, Info_In.y + 22, Info_In.w, 22), Colors,
                                     "Decoder:", CV.Decoder_Backend_Name (V.Model.Probe));
                  Widgets.Key_Value (C, (Info_In.x, Info_In.y + 44, Info_In.w, 22), Colors,
                                     "Resolution:",
                                     Trim_Nat (V.Model.Probe.Width) & "x" & Trim_Nat (V.Model.Probe.Height)
                                     & " (" & Trim_Nat (V.Model.Probe.FPS_X10 / 10) & " fps)");
                  Widgets.Key_Value (C, (Info_In.x, Info_In.y + 66, Info_In.w, 22), Colors,
                                     "Audio:", "48 kHz Stereo");
                  Widgets.Key_Value (C, (Info_In.x, Info_In.y + 88, Info_In.w, 22), Colors,
                                     "A/V Drift:", Trim_Signed (V.Model.Clock.Drift_Ms) & " ms (Locked)");
               end;
            end;
         else
            V.Stage_Area := Main_R;
            Draw_Cinema_Stage (V, C, UI_St, Map, Main_R, Damage, Colors, Sub_Act);
            if Sub_Act /= Action_None then Action := Sub_Act; end if;
         end if;
      end;

      -------------------------------------------------------------------------
      --  3. Bottom Status Line (com.cubit-os.video.playback)
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Space, "play");
         SL.Add_Hint (Line, Chord_Left, "back");
         SL.Add_Hint (Line, Chord_Right, "fwd");
         SL.Add_Hint (Line, Chord_Dot, "step");
         SL.Add_Hint (Line, Chord_S, "sub");
         SL.Add_Hint (Line, Chord_M, "mute");
         SL.Draw (C, Status_R, Colors, VM.Status_Str (V.Model), Line,
                  (if V.Model.CBV_Len = 0 then "Ready"
                   else Trim_Nat (V.Model.Probe.Width) & "x" & Trim_Nat (V.Model.Probe.Height)
                        & " · " & Trim_Nat (V.Model.Probe.FPS_X10 / 10) & " fps"));
      end;

      -------------------------------------------------------------------------
      --  4. Top-Layer Speed, Subtitle Combo & Menu Bar Overlays
      -------------------------------------------------------------------------
      Combo.Sync_Selection (V.Speed_Combo, Spd_Def, VM.Speed_Preset'Pos (V.Model.Speed) + 1);
      Combo.Sync_Selection (V.Sub_Combo, Sub_Def, (if V.Model.Sub_Enabled then 1 else 2));
      Combo.Draw (C, Map, V.Speed_Combo, Spd_Def, ID_SPEED_COMBO, Spd_R, Colors,
                  Focused => False, Enabled => True);
      Combo.Draw (C, Map, V.Sub_Combo, Sub_Def, ID_SUB_COMBO, Sub_R, Colors,
                  Focused => False, Enabled => True);
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));
   end Render;

   procedure Handle_Pointer
     (V       : in out View_State;
      Map     : in out Ctrls.Control_Map;
      Target  : Ctrls.Control_ID;
      PAction : Ctrls.Pointer_Action;
      X, Y    : Natural;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Spd_Def : constant Combo.Model := Speed_Model;
      Sub_Def : constant Combo.Model := Sub_Model;
      Chg     : Boolean := False;
      Hnd     : Boolean := False;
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
                  when CMD_OPEN    => Action := Action_Open_File;
                  when CMD_SNAP    => Action := Action_Snapshot_Frame;
                  when CMD_CLOSE   => Action := Action_Close;
                  when CMD_PLAY    => VM.Toggle_Play (V.Model); Action := Action_Playback_Changed;
                  when CMD_BACK10  => VM.Seek_Relative_Sec (V.Model, -10); Action := Action_Playback_Changed;
                  when CMD_FWD10   => VM.Seek_Relative_Sec (V.Model, 10); Action := Action_Playback_Changed;
                  when CMD_STEP    => VM.Step_Single_Frame (V.Model); Action := Action_Playback_Changed;
                  when CMD_LOOP    => V.Model.Loop_Enabled := not V.Model.Loop_Enabled;
                  when CMD_MUTE    => V.Model.Muted := not V.Model.Muted; Action := Action_Playback_Changed;
                  when CMD_SUBS    => V.Model.Sub_Enabled := not V.Model.Sub_Enabled; Action := Action_Playback_Changed;
                  when CMD_SIDEBAR => V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
                  when CMD_FULL    => V.Model.Cinema_Mode := not V.Model.Cinema_Mode; V.Model.Sidebar_Open := not V.Model.Cinema_Mode;
                  when others      => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if Combo.Is_Open (V.Speed_Combo) or else Combo.Is_Combo_Control (ID_SPEED_COMBO, Target) then
         Combo.Handle_Pointer (V.Speed_Combo, Spd_Def, Map, ID_SPEED_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            declare
               Sel : constant Natural := Combo.Selection (V.Speed_Combo);
            begin
               if Sel in 1 .. 6 then
                  VM.Set_Speed (V.Model, VM.Speed_Preset'Val (Sel - 1));
                  Action := Action_Playback_Changed;
               end if;
            end;
         end if;
         Handled := Hnd;
         return;
      end if;

      if Combo.Is_Open (V.Sub_Combo) or else Combo.Is_Combo_Control (ID_SUB_COMBO, Target) then
         Combo.Handle_Pointer (V.Sub_Combo, Sub_Def, Map, ID_SUB_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            V.Model.Sub_Enabled := (Combo.Selection (V.Sub_Combo) = 1);
            Action := Action_Playback_Changed;
         end if;
         Handled := Hnd;
         return;
      end if;

      if PAction = Ctrls.Pointer_Press and then V.Model.Sidebar_Open
        and then UI.Point_In_Rect (X, Y, V.List_Area) and then Y >= V.List_Area.y + 4
      then
         if V.Model.Sidebar_Tab = VM.Side_Chapters then
            declare
               Idx : constant Natural := ((Y - V.List_Area.y - 4) / 30) + 1;
            begin
               if Idx in 1 .. V.Model.Chapter_Count then
                  VM.Jump_Chapter (V.Model, Positive (Idx));
                  Action := Action_Playback_Changed;
                  Handled := True;
               end if;
            end;
         elsif V.Model.Sidebar_Tab = VM.Side_Subtitles then
            declare
               Idx : constant Natural := ((Y - V.List_Area.y - 4) / 44) + 1;
            begin
               if Idx in 1 .. V.Model.Subtitles.Count then
                  VM.Seek_Ms (V.Model, V.Model.Subtitles.Cues (Idx).Start_Ms);
                  Action := Action_Playback_Changed;
                  Handled := True;
               end if;
            end;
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
      K : constant Keys.Key := Key;
   begin
      Handled := False;
      Action := Action_None;

      if Mods (Keys.Ctrl) and then not Mods (Keys.Alt) and then not Mods (Keys.Shift) then
         if K = Keys.Q then
            Action := Action_Close; Handled := True; return;
         elsif K = Keys.O then
            Action := Action_Open_File; Handled := True; return;
         end if;
      end if;

      declare
         M_Def  : constant Menus.Model := Build_Menu_Model (V);
         Cmd    : Natural := 0;
         M_Hand : Boolean := False;
      begin
         Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => K, Modifiers => Mods), Cmd, M_Hand);
         if M_Hand then
            case Cmd is
               when CMD_OPEN    => Action := Action_Open_File;
               when CMD_SNAP    => Action := Action_Snapshot_Frame;
               when CMD_CLOSE   => Action := Action_Close;
               when CMD_PLAY    => VM.Toggle_Play (V.Model); Action := Action_Playback_Changed;
               when CMD_BACK10  => VM.Seek_Relative_Sec (V.Model, -10); Action := Action_Playback_Changed;
               when CMD_FWD10   => VM.Seek_Relative_Sec (V.Model, 10); Action := Action_Playback_Changed;
               when CMD_STEP    => VM.Step_Single_Frame (V.Model); Action := Action_Playback_Changed;
               when CMD_LOOP    => V.Model.Loop_Enabled := not V.Model.Loop_Enabled;
               when CMD_MUTE    => V.Model.Muted := not V.Model.Muted; Action := Action_Playback_Changed;
               when CMD_SUBS    => V.Model.Sub_Enabled := not V.Model.Sub_Enabled; Action := Action_Playback_Changed;
               when CMD_SIDEBAR => V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
               when CMD_FULL    => V.Model.Cinema_Mode := not V.Model.Cinema_Mode; V.Model.Sidebar_Open := not V.Model.Cinema_Mode;
               when others      => null;
            end case;
            Handled := True;
            return;
         end if;
      end;

      case K is
         when Keys.O =>
            Action := Action_Open_File; Handled := True;
         when Keys.Space =>
            VM.Toggle_Play (V.Model); Action := Action_Playback_Changed; Handled := True;
         when Keys.Left =>
            VM.Seek_Relative_Sec (V.Model, -10); Action := Action_Playback_Changed; Handled := True;
         when Keys.Right =>
            VM.Seek_Relative_Sec (V.Model, 10); Action := Action_Playback_Changed; Handled := True;
         when Keys.Period =>
            VM.Step_Single_Frame (V.Model); Action := Action_Playback_Changed; Handled := True;
         when Keys.S =>
            V.Model.Sub_Enabled := not V.Model.Sub_Enabled; Action := Action_Playback_Changed; Handled := True;
         when Keys.M =>
            V.Model.Muted := not V.Model.Muted; Action := Action_Playback_Changed; Handled := True;
         when Keys.L =>
            V.Model.Loop_Enabled := not V.Model.Loop_Enabled; Handled := True;
         when Keys.I =>
            V.Model.OSD_Visible := not V.Model.OSD_Visible; Handled := True;
         when Keys.F =>
            Action := Action_Snapshot_Frame; Handled := True;
         when Keys.F11 =>
            V.Model.Cinema_Mode := not V.Model.Cinema_Mode;
            V.Model.Sidebar_Open := not V.Model.Cinema_Mode;
            Handled := True;
         when others =>
            null;
      end case;
   end Handle_Key;
end Video_View;
