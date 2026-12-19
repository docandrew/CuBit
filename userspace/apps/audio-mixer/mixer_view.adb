------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View implementation for Studio Recorder & Mixer
--  (audio-mixer.app, APP-010.9). Strictly uses 3D-beveled CuBit.UI widgets
--  including CuBit.UI.Widgets.Vertical_Slider.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Audio_Codecs;
with CuBit.UI.Widgets;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI_Metrics;

package body Mixer_View is
   package UI      renames CuBit.UI;
   package Ctrls   renames CuBit.UI.Controls;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package Menus   renames CuBit.UI.Menus;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package Tables  renames CuBit.UI.Tables;
   package SL      renames CuBit.UI.Status_Lines;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package MM      renames Mixer_Model;
   package AC      renames CuBit.Audio_Codecs;

   use type Keys.Key;
   use type MM.Transport_State;

   --  Control IDs (Combo_Boxes reserves Base .. Base+66)
   ID_CHK_MON     : constant Ctrls.Control_ID := 10;
   ID_CHK_HPF     : constant Ctrls.Control_ID := 11;
   ID_CHK_GATE    : constant Ctrls.Control_ID := 12;
   ID_BTN_EXPORT  : constant Ctrls.Control_ID := 13;

   ID_SPLIT_MAIN  : constant Ctrls.Control_ID := 20;
   ID_BTN_REC     : constant Ctrls.Control_ID := 21;
   ID_BTN_PAUSE   : constant Ctrls.Control_ID := 22;
   ID_BTN_STOP    : constant Ctrls.Control_ID := 23;
   ID_BTN_PLAY    : constant Ctrls.Control_ID := 24;
   ID_BTN_RETAKE  : constant Ctrls.Control_ID := 25;
   ID_BTN_MARKER  : constant Ctrls.Control_ID := 26;
   ID_BTN_DELETE  : constant Ctrls.Control_ID := 27;

   ID_TAKE_COLS   : constant Ctrls.Control_ID := 30; -- 30..45
   ID_TAKE_SURF   : constant Ctrls.Control_ID := 48;

   ID_FADER_BASE  : constant Ctrls.Control_ID := 50; -- 50..53
   ID_MUTE_BASE   : constant Ctrls.Control_ID := 60; -- 60..63

   ID_IN_COMBO    : constant Combo.ID_Base    := 200; -- 200..266
   ID_OUT_COMBO   : constant Combo.ID_Base    := 300; -- 300..366
   ID_MENU_BASE   : constant Menus.ID_Base    := 500; -- 500..572

   MENU_HEIGHT    : constant Positive := 24;
   CMD_EXPORT     : constant Natural := 1;
   CMD_CLOSE      : constant Natural := 2;
   CMD_REC        : constant Natural := 10;
   CMD_PAUSE      : constant Natural := 11;
   CMD_STOP       : constant Natural := 12;
   CMD_PLAY       : constant Natural := 13;
   CMD_RETAKE     : constant Natural := 14;
   CMD_MARKER     : constant Natural := 15;

   M_FILE_TXT     : aliased constant String := "File";
   M_TRANS_TXT    : aliased constant String := "Transport";
   MI_EXP_TXT     : aliased constant String := "Export WAV...";
   MI_CLOSE_TXT   : aliased constant String := "Close";
   MI_REC_TXT     : aliased constant String := "Record";
   MI_PAUSE_TXT   : aliased constant String := "Pause / Resume";
   MI_STOP_TXT    : aliased constant String := "Stop";
   MI_PLAY_TXT    : aliased constant String := "Play Selected Take";
   MI_RET_TXT     : aliased constant String := "Retake (-5s)";
   MI_MRK_TXT     : aliased constant String := "Drop Chapter Marker";
   CHORD_CLOSE    : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   function Build_Menu_Model return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 2;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_TRANS_TXT'Access, Mnemonic => 'T');
      Mdl.Item_Count := 8;
      Mdl.Items (1) := (Parent => 1, Caption => MI_EXP_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.S), Mnemonic => 'E', Command => CMD_EXPORT, Separator => True, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (3) := (Parent => 2, Caption => MI_REC_TXT'Access, Hint => Keys."+" (Keys.R), Mnemonic => 'R', Command => CMD_REC, others => <>);
      Mdl.Items (4) := (Parent => 2, Caption => MI_PAUSE_TXT'Access, Hint => Keys."+" (Keys.Space), Mnemonic => 'P', Command => CMD_PAUSE, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_STOP_TXT'Access, Hint => Keys."+" (Keys.S), Mnemonic => 'S', Command => CMD_STOP, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_PLAY_TXT'Access, Hint => Keys."+" (Keys.P), Mnemonic => 'l', Command => CMD_PLAY, Separator => True, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_RET_TXT'Access, Mnemonic => 't', Command => CMD_RETAKE, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => MI_MRK_TXT'Access, Hint => Keys."+" (Keys.M), Mnemonic => 'M', Command => CMD_MARKER, others => <>);
      return Mdl;
   end Build_Menu_Model;

   --  Combo captions (nominal unconstrained String)
   In_1 : aliased constant String := "USB Mic (48 kHz)";
   In_2 : aliased constant String := "Built-in HDA Mic";
   In_3 : aliased constant String := "App Audio Stream";

   Out_1 : aliased constant String := "Built-in HDA Stereo";
   Out_2 : aliased constant String := "USB Audio Interface";
   Out_3 : aliased constant String := "Monitor Output";

   function Input_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 3;
      Def.Choices (1) := (Caption => In_1'Access, Enabled => True);
      Def.Choices (2) := (Caption => In_2'Access, Enabled => True);
      Def.Choices (3) := (Caption => In_3'Access, Enabled => True);
      return Def;
   end Input_Model;

   function Output_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 3;
      Def.Choices (1) := (Caption => Out_1'Access, Enabled => True);
      Def.Choices (2) := (Caption => Out_2'Access, Enabled => True);
      Def.Choices (3) := (Caption => Out_3'Access, Enabled => True);
      return Def;
   end Output_Model;

   --  Raised 3D keycap chords
   Chord_R      : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.R);
   Chord_Space  : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Space);
   Chord_S      : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.S);
   Chord_P      : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.P);
   Chord_M      : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.M);
   Chord_Ctrl_S : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.S);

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
      Prefix : constant String :=
        (case V.Model.State is
            when MM.Rec_Recording => "Recording 48 kHz 16-bit PCM WAV",
            when MM.Rec_Paused    => "Recording paused",
            when MM.Rec_Playing   => "Playing selected take",
            when MM.Rec_Idle      => "Studio ready (48 kHz S16LE)");
   begin
      Set_Status
        (V,
         Prefix & "  |  " & Trim_Nat (V.Model.Underruns) & " underruns  |  Markers: "
         & Trim_Nat (V.Model.Marker_Count));
   end Refresh_Default_Status;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := True) is
   begin
      MM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.Split_Pos := 0;
      V.Split_Sized := False;
      Combo.Set_Selection (V.Input_Combo, Input_Model, MM.Input_Source'Pos (V.Model.Input_Src) + 1);
      Combo.Set_Selection (V.Output_Combo, Output_Model, MM.Output_Device'Pos (V.Model.Output_Dev) + 1);
      V.Hovered_Row := 0;

      V.Take_Cols := (others => <>);
      V.Take_Cols.Count := 5;
      V.Take_Cols.Flexible := 2;
      V.Take_Cols.Cell_Padding := 7;
      V.Take_Cols.Width (1) := 52;
      V.Take_Cols.Width (2) := 230;
      V.Take_Cols.Width (3) := 78;
      V.Take_Cols.Width (4) := 84;
      V.Take_Cols.Width (5) := 76;
      V.Take_Cols.Minimum (1) := 48;
      V.Take_Cols.Minimum (2) := 130;
      V.Take_Cols.Minimum (3) := 72;
      V.Take_Cols.Minimum (4) := 76;
      V.Take_Cols.Minimum (5) := 64;

      Refresh_Default_Status (V);
   end Initialize;

   ----------------------------------------------------------------------------
   --  Studio Stereo Horizontal VU Meter & Vertical Strip LED Meter Helpers
   ----------------------------------------------------------------------------
   procedure Draw_Stereo_VU
     (C          : UI.Canvas;
      R          : UI.Rect;
      L_Pct      : Natural;
      R_Pct      : Natural;
      Clip       : Boolean;
      Colors     : UI.Theme)
   is
      LED_W  : constant Natural := 10;
      Bar_W  : constant Natural := (if R.w > LED_W + 18 then R.w - LED_W - 18 else 20);
      Bar_X  : constant Natural := R.x + 8;
      Top_Y  : constant Natural := R.y + 5;
      Row_H  : constant Natural := 7;

      procedure Draw_Track (Y : Natural; Pct : Natural) is
         Fill_W : constant Natural := (Bar_W * Natural'Min (100, Pct)) / 100;
         G_Lim  : constant Natural := (Bar_W * 70) / 100;
         A_Lim  : constant Natural := (Bar_W * 88) / 100;
      begin
         UI.Fill_Rect (C, (Bar_X, Y, Bar_W, Row_H), UI.Color (16#FF1E_2832#));
         if Fill_W > 0 then
            UI.Fill_Rect (C, (Bar_X, Y, Natural'Min (Fill_W, G_Lim), Row_H), UI.Color (16#FF34_D399#));
            if Fill_W > G_Lim then
               UI.Fill_Rect (C, (Bar_X + G_Lim, Y, Natural'Min (Fill_W, A_Lim) - G_Lim, Row_H),
                             UI.Color (16#FFF5_9E0B#));
            end if;
            if Fill_W > A_Lim then
               UI.Fill_Rect (C, (Bar_X + A_Lim, Y, Fill_W - A_Lim, Row_H), UI.Color (16#FFEF_4444#));
            end if;
         end if;
         --  Clip LED on right
         UI.Fill_Rect (C, (Bar_X + Bar_W + 4, Y, LED_W, Row_H),
                       (if Clip then UI.Color (16#FFEF_4444#) else UI.Color (16#FF4C_1D24#)));
      end Draw_Track;
   begin
      UI.Fill_Rect (C, R, UI.Color (16#FF12_1920#));
      UI.Stroke_Rect (C, R, Colors.edge, Colors.highlight);
      Draw_Track (Top_Y, L_Pct);
      Draw_Track (Top_Y + Row_H + 3, R_Pct);
      --  dB scale ticks along bottom
      declare
         SY : constant Natural := Top_Y + Row_H * 2 + 5;
      begin
         UI.Draw_UI_Text_Transparent (C, Bar_X, SY, "-48", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (C, Bar_X + Bar_W / 4, SY, "-24", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (C, Bar_X + Bar_W / 2, SY, "-12", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (C, Bar_X + (Bar_W * 74) / 100, SY, "-6", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (C, Bar_X + Bar_W - 22, SY, "0 dB", UI.Color (16#FF94_A8BA#));
      end;
   end Draw_Stereo_VU;

   procedure Draw_Vertical_LED_Meter
     (C      : UI.Canvas;
      R      : UI.Rect;
      Pct    : Natural;
      Is_CCL : Boolean;
      Muted  : Boolean;
      Colors : UI.Theme)
   is
      Seg_H : constant Natural := 4;
      Seg_G : constant Natural := 2;
      Step  : constant Natural := Seg_H + Seg_G;
      Count : constant Natural := (if R.h > 4 then (R.h - 4) / Step else 1);
      Lit   : constant Natural := (if Muted then 0 else (Natural'Min (100, Pct) * Count) / 100);
   begin
      UI.Fill_Rect (C, R, UI.Color (16#FF12_1920#));
      UI.Stroke_Rect (C, R, Colors.edge, Colors.highlight);
      for S in 1 .. Count loop
         declare
            SY  : constant Natural := R.y + R.h - 2 - S * Step;
            Col : UI.Color;
         begin
            if S <= Lit then
               if S > (Count * 88) / 100 then
                  Col := UI.Color (16#FFEF_4444#);
               elsif S > (Count * 70) / 100 then
                  Col := UI.Color (16#FFF5_9E0B#);
               elsif Is_CCL then
                  Col := UI.Color (16#FF38_BDF8#); -- crisp cyan for Stream<Audio48k> CCL pipe!
               else
                  Col := UI.Color (16#FF34_D399#);
               end if;
            else
               Col := UI.Color (16#FF1E_2A34#);
            end if;
            UI.Fill_Rect (C, (R.x + 2, SY, (if R.w > 4 then R.w - 4 else 2), Seg_H), Col);
         end;
      end loop;
   end Draw_Vertical_LED_Meter;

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
      Work_H   : constant Natural := (if Full.h > Status_H + Menu_Rect.h then Full.h - Status_H - Menu_Rect.h else 0);
      Root_V   : Stacks.VStack :=
        Stacks.Make_VStack ((X => Stacks.Layout_Coord (Full.x),
                             Y => Stacks.Layout_Coord (Full.y + Menu_Rect.h),
                             W => Stacks.Layout_Coord (Full.w),
                             H => Stacks.Layout_Coord (Work_H)),
                            Gap => 0);
      Menu_Def : constant Menus.Model := Build_Menu_Model;

      Top_Box  : Stacks.Box;
      Body_Box : Stacks.Box;
      In_R     : UI.Rect := (0, 0, 0, 0);
      Out_R    : UI.Rect := (0, 0, 0, 0);
      In_Def   : constant Combo.Model := Input_Model;
      Out_Def  : constant Combo.Model := Output_Model;
      Pop_Open : constant Boolean :=
        Combo.Is_Open (V.Input_Combo) or else Combo.Is_Open (V.Output_Combo);

      Left_Pane, Right_Pane : UI.Rect;
      Btn_R    : UI.Widget_Result;
   begin
      Action := Action_None;
      UI.Fill_Rect (C, Full, Colors.face);

      -------------------------------------------------------------------------
      --  1. Top Routing, Voice Cleanup & Export Toolbar
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, Stacks.Layout_Coord (Bar_H), Top_Box);
      declare
         Bar_R  : constant UI.Rect := Stacks.To_Rect (Top_Box);
         Inner  : constant UI.Rect :=
           (Bar_R.x + Pad, Bar_R.y + 5,
            (if Bar_R.w > 2 * Pad then Bar_R.w - 2 * Pad else 0), 28);
         Row_H  : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (Inner), Gap => 8);
         Slot   : Stacks.Box;
         Mon_V  : Boolean := V.Model.Live_Monitor;
         HPF_V  : Boolean := V.Model.High_Pass_80;
         Gate_V : Boolean := V.Model.Noise_Gate;
         Exp_W  : constant Natural := Widgets.Button_Width ("Export WAV", Chord_Ctrl_S);
      begin
         Widgets.Toolbar (C, Bar_R, Colors);

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (Combo.Preferred_Width (In_Def, Min_Width => 160)), Slot);
         In_R := Stacks.To_Rect (Slot);

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (Combo.Preferred_Width (Out_Def, Min_Width => 160)), Slot);
         Out_R := Stacks.To_Rect (Slot);

         Stacks.Take_Left (Row_H, 86, Slot);
         Widgets.Checkbox (C, UI_St, Map, ID_CHK_MON, Stacks.To_Rect (Slot), Damage, Colors,
                           Mon_V, Btn_R, label => "Monitor");
         V.Model.Live_Monitor := Mon_V;

         Stacks.Take_Left (Row_H, 110, Slot);
         Widgets.Checkbox (C, UI_St, Map, ID_CHK_HPF, Stacks.To_Rect (Slot), Damage, Colors,
                           HPF_V, Btn_R, label => "HPF 80Hz");
         V.Model.High_Pass_80 := HPF_V;

         Stacks.Take_Left (Row_H, 68, Slot);
         Widgets.Checkbox (C, UI_St, Map, ID_CHK_GATE, Stacks.To_Rect (Slot), Damage, Colors,
                           Gate_V, Btn_R, label => "Gate");
         V.Model.Noise_Gate := Gate_V;

         Stacks.Take_Right (Row_H, Stacks.Layout_Coord (Exp_W), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_EXPORT, Stacks.To_Rect (Slot), Damage, Colors,
                         "Export WAV", Btn_R, hint => Chord_Ctrl_S);
         if Btn_R.activated then
            Action := Action_Export_WAV;
         end if;
      end;

      -------------------------------------------------------------------------
      --  2. Main Split Workspace (63% Recorder Studio | 37% 4-Ch Live Mixer)
      -------------------------------------------------------------------------
      Body_Box := Stacks.Remaining_V (Root_V);
      declare
         Body_R : constant UI.Rect := Stacks.To_Rect (Body_Box);
         Main_R : constant UI.Rect :=
           (Body_R.x + Pad, Body_R.y + Metrics.Space_S,
            (if Body_R.w > 2 * Pad then Body_R.w - 2 * Pad else 0),
            (if Body_R.h > 2 * Metrics.Space_S then Body_R.h - 2 * Metrics.Space_S else 0));
      begin
         if not V.Split_Sized and then Main_R.w > 420 then
            V.Split_Pos := (Main_R.w * 60) / 100;
            V.Split_Sized := True;
         end if;
         Widgets.Split_Pane
           (C, UI_St, Map, ID_SPLIT_MAIN, Main_R, Damage, Colors,
            vertical => True, position => V.Split_Pos,
            first => Left_Pane, second => Right_Pane, minFirst => 420, minSecond => 260);
      end;

      -------------------------------------------------------------------------
      --  2A. Left Pane: Voice & Audiobook Recorder + Chapters & Recorded Takes
      -------------------------------------------------------------------------
      declare
         LV      : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Left_Pane), Gap => Metrics.Space_M);
         Rec_Box : Stacks.Box;
         Tak_Box : Stacks.Box;
         Rec_In  : UI.Rect;
         Tak_In  : UI.Rect;
      begin
         --  Top Group_Box: Voice & Audiobook Recorder
         Stacks.Take_Top (LV, 330, Rec_Box);
         Widgets.Group_Box
           (C, Stacks.To_Rect (Rec_Box), Colors, "Voice & Audiobook Recorder", Rec_In, padding => 10);
         declare
            RV     : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Rec_In), Gap => 8);
            Wave_B : Stacks.Box;
            VU_B   : Stacks.Box;
            Tr_B   : Stacks.Box;
         begin
            --  Recessed Dark-Slate Waveform Oscilloscope + Chapter Markers
            Stacks.Take_Top (RV, 200, Wave_B);
            declare
               WR    : constant UI.Rect := Stacks.To_Rect (Wave_B);
               Mid_Y : constant Natural := WR.y + UI.Sub_Clamp (WR.h, 18) / 2;
               Max_A : constant Natural := UI.Sub_Clamp (WR.h, 46) / 2;
               PlotX : constant Natural := WR.x + 8;
               PlotW : constant Natural := Natural'Max (10, UI.Sub_Clamp (WR.w, 16));
            begin
               UI.Fill_Rect (C, WR, UI.Color (16#FF12_1920#));
               UI.Stroke_Rect (C, WR, Colors.edge, Colors.highlight);
               --  Subtle oscilloscope grid lines
               UI.Fill_Rect (C, (WR.x + 2, Mid_Y, UI.Sub_Clamp (WR.w, 4), 1), UI.Color (16#FF22_313E#));
               UI.Fill_Rect (C, (WR.x + 2, UI.Sub_Clamp (Mid_Y, Max_A / 2), UI.Sub_Clamp (WR.w, 4), 1), UI.Color (16#FF19_232D#));
               UI.Fill_Rect (C, (WR.x + 2, Mid_Y + Max_A / 2, UI.Sub_Clamp (WR.w, 4), 1), UI.Color (16#FF19_232D#));

               --  Symmetric glowing teal/emerald audio waveform envelope
               for B in 1 .. MM.Wave_Bins loop
                  declare
                     Env : constant Natural := V.Model.Wave_Env (B);
                     BX  : constant Natural := PlotX + ((B - 1) * PlotW) / MM.Wave_Bins;
                     BW  : constant Natural := Natural'Max (2, PlotW / MM.Wave_Bins - 1);
                  begin
                     if Env > 0 then
                        declare
                           Amp : constant Natural := Natural'Max (2, (Env * Max_A) / 100);
                           In_Amp : constant Natural := Natural'Max (1, (Amp * 62) / 100);
                        begin
                           UI.Fill_Rect (C, (BX, Mid_Y - Amp, BW, Amp * 2), UI.Color (16#FF1E_6B72#));
                           UI.Fill_Rect (C, (BX, Mid_Y - In_Amp, BW, In_Amp * 2), UI.Color (16#FF3E_C8B2#));
                        end;
                     end if;
                  end;
               end loop;

               --  Vertical Amber Chapter Marker Flags on Waveform (staggered band below status row)
               declare
                  Last_Row0_Right : Natural := 0;
               begin
                  for K in 1 .. V.Model.Marker_Count loop
                     if V.Model.Markers (K).Active and then V.Model.Markers (K).Bin_Pos in 1 .. MM.Wave_Bins then
                        declare
                           MX  : constant Natural :=
                             PlotX + ((V.Model.Markers (K).Bin_Pos - 1) * PlotW) / MM.Wave_Bins;
                           Lbl : constant String := AC.Image (V.Model.Markers (K).Label);
                           PW  : constant Natural := UI.UI_Text_Width (Lbl) + 10;
                           PX  : constant Natural :=
                             Natural'Min (WR.x + UI.Sub_Clamp (WR.w, PW + 6), MX);
                           PY  : Natural := WR.y + 32;
                        begin
                           if Last_Row0_Right > 0 and then PX < Last_Row0_Right + 6 then
                              PY := WR.y + 52;
                           else
                              Last_Row0_Right := PX + PW;
                           end if;
                           UI.Fill_Rect (C, (MX, WR.y + 32, 2, UI.Sub_Clamp (WR.h, 50)), UI.Color (16#FFE0_A43A#));
                           UI.Fill_Rect (C, (PX, PY, PW, 18), UI.Color (16#FFD9_9B38#));
                           UI.Draw_UI_Text_Transparent (C, PX + 5, PY + 2, Lbl, UI.Color (16#FF11_1827#));
                        end;
                     end if;
                  end loop;
               end;

               --  Red Playhead Cursor Line
               if V.Model.Wave_Cursor in 1 .. MM.Wave_Bins then
                  declare
                     Cur_X : constant Natural :=
                       PlotX + ((V.Model.Wave_Cursor - 1) * PlotW) / MM.Wave_Bins;
                  begin
                     UI.Fill_Rect (C, (Cur_X, WR.y + 24, 2, UI.Sub_Clamp (WR.h, 42)), UI.Color (16#FFEF_4444#));
                  end;
               end if;

               --  Top-left glowing REC / PAUSED / PLAY / READY badge
               declare
                  Badge_S : constant String :=
                    (case V.Model.State is
                        when MM.Rec_Recording => "REC  " & MM.Format_Time_Ds (V.Model.Elapsed_Ds),
                        when MM.Rec_Paused    => "PAUSED  " & MM.Format_Time_Ds (V.Model.Elapsed_Ds),
                        when MM.Rec_Playing   => "PLAY  " & MM.Format_Time_Ds (V.Model.Play_Ds),
                        when MM.Rec_Idle      => "READY  " & MM.Format_Time_Ds (V.Model.Elapsed_Ds));
                  BW : constant Natural := UI.Emphasis_Text_Width (Badge_S) + 18;
                  BG : constant UI.Color :=
                    (case V.Model.State is
                        when MM.Rec_Recording => UI.Color (16#FFB9_1C1C#),
                        when MM.Rec_Paused    => UI.Color (16#FFB4_5309#),
                        when MM.Rec_Playing   => UI.Color (16#FF15_803D#),
                        when MM.Rec_Idle      => UI.Color (16#FF27_3646#));
               begin
                  UI.Fill_Rect (C, (WR.x + 8, WR.y + 8, BW, 20), BG);
                  UI.Stroke_Rect (C, (WR.x + 8, WR.y + 8, BW, 20), UI.Color (16#FF47_5569#), UI.Color (16#FF1E_293B#));
                  UI.Draw_Emphasis_Text_Transparent (C, WR.x + 17, WR.y + 10, Badge_S, UI.Color (16#FFFF_FFFF#));
               end;

               --  Top-right live Peak dB Headroom Readout
               declare
                  Head : constant String :=
                    (if V.Model.Clip_Latched then "CLIP!"
                     elsif V.Model.Peak_dB_X10 > -30 then "(Hot)"
                     else "(Safe)");
                  dB_S : constant String := MM.Format_dB (V.Model.Peak_dB_X10) & " " & Head;
                  DW   : constant Natural := UI.Emphasis_Text_Width (dB_S);
                  Col  : constant UI.Color :=
                    (if V.Model.Clip_Latched then UI.Color (16#FFEF_4444#)
                     elsif V.Model.Peak_dB_X10 > -30 then UI.Color (16#FFF5_9E0B#)
                     else UI.Color (16#FF86_EFAC#));
               begin
                  UI.Draw_Emphasis_Text_Transparent (C, WR.x + UI.Sub_Clamp (WR.w, DW + 10), WR.y + 10, dB_S, Col);
               end;

               --  Bottom time ruler inside oscilloscope
               declare
                  RY : constant Natural := WR.y + UI.Sub_Clamp (WR.h, 17);
               begin
                  UI.Fill_Rect (C, (WR.x + 1, UI.Sub_Clamp (RY, 2), UI.Sub_Clamp (WR.w, 2), 18), UI.Color (16#FF18_222C#));
                  UI.Draw_UI_Text_Transparent (C, PlotX, RY, "00:00", UI.Color (16#FF7E_96AA#));
                  UI.Draw_UI_Text_Transparent (C, PlotX + PlotW / 3, RY, "00:15", UI.Color (16#FF7E_96AA#));
                  UI.Draw_UI_Text_Transparent (C, PlotX + (PlotW * 2) / 3, RY, "00:30", UI.Color (16#FF7E_96AA#));
                  UI.Draw_UI_Text_Transparent (C, PlotX + UI.Sub_Clamp (PlotW, 36), RY, "00:45", UI.Color (16#FF7E_96AA#));
               end;
            end;

            --  Horizontal Stereo Input Peak/RMS VU Bar
            Stacks.Take_Top (RV, 44, VU_B);
            Draw_Stereo_VU (C, Stacks.To_Rect (VU_B), V.Model.VU_L_Pct, V.Model.VU_R_Pct,
                            V.Model.Clip_Latched, Colors);

            --  Studio Transport Bar (Record, Pause, Stop, Play, Retake -5s, Marker)
            Stacks.Take_Top (RV, 30, Tr_B);
            declare
               TH   : Stacks.HStack := Stacks.Make_HStack (Tr_B, Gap => 6);
               Slot : Stacks.Box;
               W_Rec : constant Natural := Widgets.Button_Width ("Record", Chord_R);
               W_Pau : constant Natural := Widgets.Button_Width ("Pause", Chord_Space);
               W_Stp : constant Natural := Widgets.Button_Width ("Stop", Chord_S);
               W_Ply : constant Natural := Widgets.Button_Width ("Play", Chord_P);
               W_Ret : constant Natural := Widgets.Button_Width ("-5s");
               W_Mrk : constant Natural := Widgets.Button_Width ("Marker", Chord_M);
            begin
               Stacks.Take_Left (TH, Stacks.Layout_Coord (W_Rec), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_REC, Stacks.To_Rect (Slot), Damage, Colors,
                               "Record", Btn_R, hint => Chord_R);
               if Btn_R.activated then
                  MM.Start_Recording (V.Model);
                  Refresh_Default_Status (V);
                  Action := Action_Levels_Changed;
               end if;

               Stacks.Take_Left (TH, Stacks.Layout_Coord (W_Pau), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_PAUSE, Stacks.To_Rect (Slot), Damage, Colors,
                               "Pause", Btn_R, hint => Chord_Space);
               if Btn_R.activated then
                  MM.Toggle_Pause (V.Model);
                  Refresh_Default_Status (V);
                  Action := Action_Levels_Changed;
               end if;

               Stacks.Take_Left (TH, Stacks.Layout_Coord (W_Stp), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_STOP, Stacks.To_Rect (Slot), Damage, Colors,
                               "Stop", Btn_R, hint => Chord_S);
               if Btn_R.activated then
                  MM.Stop_Transport (V.Model);
                  Refresh_Default_Status (V);
                  Action := Action_Levels_Changed;
               end if;

               Stacks.Take_Left (TH, Stacks.Layout_Coord (W_Ply), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_PLAY, Stacks.To_Rect (Slot), Damage, Colors,
                               "Play", Btn_R, hint => Chord_P);
               if Btn_R.activated then
                  MM.Play_Selected_Take (V.Model);
                  Refresh_Default_Status (V);
                  Action := Action_Levels_Changed;
               end if;

               Stacks.Take_Left (TH, Stacks.Layout_Coord (W_Ret), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_RETAKE, Stacks.To_Rect (Slot), Damage, Colors,
                               "-5s", Btn_R);
               if Btn_R.activated then
                  MM.Retake_Back_5s (V.Model);
                  Set_Status (V, "Punched back 5s to " & MM.Format_Time_Ds (V.Model.Elapsed_Ds));
                  Action := Action_Levels_Changed;
               end if;

               Stacks.Take_Left (TH, Stacks.Layout_Coord (W_Mrk), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_MARKER, Stacks.To_Rect (Slot), Damage, Colors,
                               "Marker", Btn_R, hint => Chord_M);
               if Btn_R.activated then
                  MM.Add_Marker (V.Model);
                  Set_Status (V, "Dropped chapter marker at " & MM.Format_Time_Ds (V.Model.Elapsed_Ds));
                  Action := Action_Levels_Changed;
               end if;
            end;
         end;

         --  Bottom Group_Box: Chapters & Recorded Takes Table
         Tak_Box := Stacks.Remaining_V (LV);
         Widgets.Group_Box
           (C, Stacks.To_Rect (Tak_Box), Colors, "Chapters & Recorded Takes", Tak_In, padding => 8);
         declare
            Foot_H  : constant Natural := 30;
            Tbl_R   : constant UI.Rect :=
              (Tak_In.x, Tak_In.y, Tak_In.w,
               (if Tak_In.h > Foot_H + 6 then Tak_In.h - Foot_H - 6 else Tak_In.h));
            HeaderH : constant Natural := 24;
            Row_H   : constant Natural := 26;
            H_Rect  : constant UI.Rect := (Tbl_R.x, Tbl_R.y, Tbl_R.w, Natural'Min (HeaderH, Tbl_R.h));
            R_Area  : constant UI.Rect :=
              (Tbl_R.x, Tbl_R.y + H_Rect.h, Tbl_R.w,
               (if Tbl_R.h > H_Rect.h then Tbl_R.h - H_Rect.h else 0));
            Right_F : constant Tables.Column_Flags := [3 => True, 4 => True, 5 => True, others => False];
            Hover_S : Boolean := False;

            function Col_Title (Col : Tables.Column_Index) return String is
              (case Col is
                  when 1 => "Take",
                  when 2 => "Chapter / Title",
                  when 3 => "Duration",
                  when 4 => "Peak",
                  when others => "Size");
            procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
         begin
            UI.Fill_Rect (C, Tbl_R, Colors.field);
            UI.Stroke_Rect (C, Tbl_R, Colors.edge, Colors.highlight);
            Draw_Hdr (C, UI_St, Map, ID_TAKE_COLS, H_Rect, Damage, Colors,
                      V.Take_Cols, Right_Aligned => Right_F);

            Ctrls.Add_Surface (Map, ID_TAKE_SURF, R_Area);
            Hover_S := UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R_Area);
            V.Hovered_Row := 0;
            if Hover_S and then R_Area.h > 0 and then UI_St.pointer.y >= R_Area.y then
               declare
                  Idx : constant Natural := ((UI_St.pointer.y - R_Area.y) / Row_H) + 1;
               begin
                  if Idx >= 1 and then Idx <= V.Model.Take_Count then
                     V.Hovered_Row := Idx;
                     if not Pop_Open and then not Menus.Is_Open (V.Menu_State) and then UI_St.pointer.pressed then
                        V.Model.Selected_Take := Idx;
                     end if;
                  end if;
               end;
            end if;

            for I in 1 .. V.Model.Take_Count loop
               exit when (I - 1) * Row_H + Row_H > R_Area.h;
               declare
                  T    : MM.Take_Entry renames V.Model.Takes (I);
                  RBox : constant UI.Rect := (R_Area.x, R_Area.y + (I - 1) * Row_H, R_Area.w, Row_H);
                  Sel  : constant Boolean := (I = V.Model.Selected_Take);
                  NumS : constant String := (if I < 10 then "0" else "") & Trim_Nat (I);
                  function Cell (Col : Tables.Column_Index) return String is
                    (case Col is
                        when 1 => NumS,
                        when 2 => AC.Image (T.Title),
                        when 3 => MM.Format_MMSS (T.Duration_Sec),
                        when 4 => MM.Format_dB (T.Peak_dB_X10),
                        when others => MM.Format_MB (T.Size_Bytes));
                  function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                    (if Sel then Default
                     elsif Col = 1 or else Col = 5 then Colors.muted
                     else Default);
                  procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
               begin
                  Draw_Row (C, RBox, Colors, V.Take_Cols, Sel, I = V.Hovered_Row, Right_Aligned => Right_F);
               end;
            end loop;

            --  Footer row inside Chapters Group_Box: chapter count + Delete button
            declare
               FY    : constant Natural := Tbl_R.y + Tbl_R.h + 6;
               Del_W : constant Natural := Widgets.Button_Width ("Delete Take");
            begin
               UI.Draw_UI_Text_Transparent
                 (C, Tak_In.x + 2, FY + 6,
                  Trim_Nat (V.Model.Take_Count) & " takes in Recordings  |  48 kHz WAV",
                  Colors.muted);
               Widgets.Button
                 (C, UI_St, Map, ID_BTN_DELETE, (Tak_In.x + Tak_In.w - Del_W, FY, Del_W, 26),
                  Damage, Colors, "Delete Take", Btn_R);
               if Btn_R.activated then
                  if V.Model.Selected_Take in 1 .. V.Model.Take_Count then
                     MM.Delete_Selected_Take (V.Model);
                     Set_Status (V, "Deleted selected take");
                  else
                     Set_Status (V, "No take selected");
                  end if;
               end if;
            end;
         end;
      end;

      -------------------------------------------------------------------------
      --  2B. Right Pane: Live 4-Channel Vertical Fader Mixer Rack
      -------------------------------------------------------------------------
      declare
         Mix_In : UI.Rect;
      begin
         Widgets.Group_Box
           (C, Right_Pane, Colors, "Live Mixer - 48 kHz S16LE", Mix_In, padding => 10);
         declare
            Pipe_H  : constant Natural := 62;
            Rack_R  : constant UI.Rect :=
              (Mix_In.x, Mix_In.y, Mix_In.w,
               (if Mix_In.h > Pipe_H + 10 then Mix_In.h - Pipe_H - 10 else Mix_In.h));
            Pipe_R  : constant UI.Rect :=
              (Mix_In.x, Rack_R.y + Rack_R.h + 10, Mix_In.w, Pipe_H);
            Strip_G : constant Natural := 8;
            Strip_W : constant Natural :=
              (if Rack_R.w > Strip_G * 3 then (Rack_R.w - Strip_G * 3) / 4 else 60);
         begin
            --  4 Vertical Channel Strips using CuBit.UI.Widgets.Vertical_Slider!
            for Ch_I in MM.Channel_Index loop
               declare
                  Ch    : MM.Channel_Strip renames V.Model.Channels (Ch_I);
                  SX    : constant Natural := Rack_R.x + (Ch_I - 1) * (Strip_W + Strip_G);
                  SR    : constant UI.Rect := (SX, Rack_R.y, Strip_W, Rack_R.h);
                  Pct_S : constant String := Trim_Nat (Ch.Volume_Pct) & "%";
                  PW    : constant Natural := UI.Emphasis_Text_Width (Pct_S);
                  Nm    : constant String := AC.Image (Ch.Name);
                  NW    : constant Natural := UI.Emphasis_Text_Width (Nm);
                  Fad_Y : constant Natural := SR.y + 30;
                  Fad_H : constant Natural := (if SR.h > 92 then SR.h - 92 else 60);
                  Mid_X : constant Natural := SR.x + SR.w / 2;
                  Vol_V : Natural := Ch.Volume_Pct;
                  Mut_V : Boolean := Ch.Muted;
               begin
                  UI.Draw_Sunken_Box (C, SR, Colors.panel, Colors);

                  --  Top percentage readout
                  UI.Draw_Emphasis_Text_Transparent
                    (C, SR.x + (if SR.w > PW then (SR.w - PW) / 2 else 0), SR.y + 8,
                     Pct_S, (if Ch.Muted then Colors.muted else Colors.text));

                  --  Vertical_Slider on left half + Vertical LED peak meter on right half
                  Widgets.Vertical_Slider
                    (C, UI_St, Map, ID_FADER_BASE + Ctrls.Control_ID (Ch_I - 1),
                     (Mid_X - 24, Fad_Y, 22, Fad_H), Damage, Colors, 0, 100, Vol_V, Btn_R,
                     transparentBg => True);
                  if Vol_V /= Ch.Volume_Pct then
                     Ch.Volume_Pct := Vol_V;
                     Action := Action_Levels_Changed;
                  end if;

                  Draw_Vertical_LED_Meter
                    (C, (Mid_X + 4, Fad_Y, 14, Fad_H), Ch.Peak_Pct, Ch.Is_CCL, Ch.Muted, Colors);

                  --  Mute checkbox + Bold channel label at bottom
                  declare
                     MY : constant Natural := Fad_Y + Fad_H + 10;
                     MW : constant Natural := Natural'Min (70, (if SR.w > 6 then SR.w - 6 else SR.w));
                     MX : constant Natural := SR.x + (if SR.w > MW then (SR.w - MW) / 2 else 2);
                  begin
                     Widgets.Checkbox
                       (C, UI_St, Map, ID_MUTE_BASE + Ctrls.Control_ID (Ch_I - 1),
                        (MX, MY, MW, 20), Damage, Colors, Mut_V, Btn_R, label => "Mute");
                     if Mut_V /= Ch.Muted then
                        Ch.Muted := Mut_V;
                        Action := Action_Levels_Changed;
                     end if;
                     UI.Draw_Emphasis_Text_Transparent
                       (C, SR.x + (if SR.w > NW then (SR.w - NW) / 2 else 0),
                        MY + 25, Nm, Colors.text);
                  end;
               end;
            end loop;

            --  Bottom Audio Routing summary panel
            UI.Draw_Sunken_Box (C, Pipe_R, Colors.face, Colors);
            UI.Draw_Emphasis_Text_Transparent (C, Pipe_R.x + 10, Pipe_R.y + 8,
                                               "Audio Signal Chain:", Colors.text);
            UI.Draw_UI_Text_Transparent
              (C, Pipe_R.x + 10, Pipe_R.y + 26,
               "Input -> High-Pass & Gate -> Recorder", Colors.muted);
            UI.Draw_UI_Text_Transparent
              (C, Pipe_R.x + 10, Pipe_R.y + 42,
               "Monitor Output: 48 kHz 16-bit Stereo", Colors.accent);
         end;
      end;

      -------------------------------------------------------------------------
      --  3. Bottom Status Line (CuBit.UI.Status_Lines with raised keycaps)
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
         Lead : constant String := V.Status_Text (1 .. V.Status_Len);
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_R, "rec");
         SL.Add_Hint (Line, Chord_Space, "pause");
         SL.Add_Hint (Line, Chord_S, "stop");
         SL.Add_Hint (Line, Chord_M, "marker");
         SL.Add_Hint (Line, Chord_Ctrl_S, "export");
         SL.Draw (C, Status_R, Colors, Lead, Line, "48 kHz Stereo");
      end;

      -------------------------------------------------------------------------
      --  4. Top-Layer Input/Output Combo & Menu Bar Overlays
      -------------------------------------------------------------------------
      Combo.Sync_Selection (V.Input_Combo, In_Def, MM.Input_Source'Pos (V.Model.Input_Src) + 1);
      Combo.Sync_Selection (V.Output_Combo, Out_Def, MM.Output_Device'Pos (V.Model.Output_Dev) + 1);
      Combo.Draw (C, Map, V.Input_Combo, In_Def, ID_IN_COMBO, In_R, Colors,
                  Focused => False, Enabled => True);
      Combo.Draw (C, Map, V.Output_Combo, Out_Def, ID_OUT_COMBO, Out_R, Colors,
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
      In_Def  : constant Combo.Model := Input_Model;
      Out_Def : constant Combo.Model := Output_Model;
      Chg     : Boolean := False;
      Hnd     : Boolean := False;
   begin
      Handled := False;
      Action := Action_None;

      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model;
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, M_Def, Map, ID_MENU_BASE, Target, PAction, Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_EXPORT => Action := Action_Export_WAV;
                  when CMD_CLOSE  => Action := Action_Close;
                  when CMD_REC    => MM.Start_Recording (V.Model); Refresh_Default_Status (V); Action := Action_Levels_Changed;
                  when CMD_PAUSE  => MM.Toggle_Pause (V.Model); Refresh_Default_Status (V); Action := Action_Levels_Changed;
                  when CMD_STOP   => MM.Stop_Transport (V.Model); Refresh_Default_Status (V); Action := Action_Levels_Changed;
                  when CMD_PLAY   => MM.Play_Selected_Take (V.Model); Refresh_Default_Status (V); Action := Action_Levels_Changed;
                  when CMD_RETAKE => MM.Retake_Back_5s (V.Model); Action := Action_Levels_Changed;
                  when CMD_MARKER => MM.Add_Marker (V.Model); Action := Action_Levels_Changed;
                  when others     => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if Combo.Is_Open (V.Input_Combo) or else Combo.Is_Combo_Control (ID_IN_COMBO, Target) then
         Combo.Handle_Pointer (V.Input_Combo, In_Def, Map, ID_IN_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            declare
               Sel : constant Natural := Combo.Selection (V.Input_Combo);
            begin
               if Sel in 1 .. 3 then
                  V.Model.Input_Src := MM.Input_Source'Val (Sel - 1);
                  Set_Status (V, "Input source: " & MM.Input_Label (V.Model.Input_Src));
                  Action := Action_Levels_Changed;
               end if;
            end;
         end if;
         if Hnd then Handled := True; return; end if;
      end if;

      if Combo.Is_Open (V.Output_Combo) or else Combo.Is_Combo_Control (ID_OUT_COMBO, Target) then
         Combo.Handle_Pointer (V.Output_Combo, Out_Def, Map, ID_OUT_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            declare
               Sel : constant Natural := Combo.Selection (V.Output_Combo);
            begin
               if Sel in 1 .. 3 then
                  V.Model.Output_Dev := MM.Output_Device'Val (Sel - 1);
                  Set_Status (V, "Output device: " & MM.Output_Label (V.Model.Output_Dev));
                  Action := Action_Levels_Changed;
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
         Action := Action_Close; Handled := True; return;
      end if;

      declare
         M_Def  : constant Menus.Model := Build_Menu_Model;
         Cmd    : Natural := 0;
         M_Hand : Boolean := False;
      begin
         Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => Key, Modifiers => Mods), Cmd, M_Hand);
         if M_Hand then
            case Cmd is
               when CMD_EXPORT => Action := Action_Export_WAV;
               when CMD_CLOSE  => Action := Action_Close;
               when CMD_REC    => MM.Start_Recording (V.Model); Refresh_Default_Status (V); Action := Action_Levels_Changed;
               when CMD_PAUSE  => MM.Toggle_Pause (V.Model); Refresh_Default_Status (V); Action := Action_Levels_Changed;
               when CMD_STOP   => MM.Stop_Transport (V.Model); Refresh_Default_Status (V); Action := Action_Levels_Changed;
               when CMD_PLAY   => MM.Play_Selected_Take (V.Model); Refresh_Default_Status (V); Action := Action_Levels_Changed;
               when CMD_RETAKE => MM.Retake_Back_5s (V.Model); Action := Action_Levels_Changed;
               when CMD_MARKER => MM.Add_Marker (V.Model); Action := Action_Levels_Changed;
               when others     => null;
            end case;
            Handled := True;
            return;
         end if;
      end;

      if Ctrl and then Key = Keys.S then
         Action := Action_Export_WAV; Handled := True;
      elsif Key = Keys.R and then not Ctrl then
         MM.Start_Recording (V.Model); Refresh_Default_Status (V);
         Handled := True; Action := Action_Levels_Changed;
      elsif Key = Keys.Space and then not Ctrl then
         MM.Toggle_Pause (V.Model); Refresh_Default_Status (V);
         Handled := True; Action := Action_Levels_Changed;
      elsif Key = Keys.S and then not Ctrl then
         MM.Stop_Transport (V.Model); Refresh_Default_Status (V);
         Handled := True; Action := Action_Levels_Changed;
      elsif Key = Keys.P and then not Ctrl then
         MM.Play_Selected_Take (V.Model); Refresh_Default_Status (V);
         Handled := True; Action := Action_Levels_Changed;
      elsif Key = Keys.M and then not Ctrl then
         MM.Add_Marker (V.Model);
         Set_Status (V, "Dropped chapter marker at " & MM.Format_Time_Ds (V.Model.Elapsed_Ds));
         Handled := True; Action := Action_Levels_Changed;
      elsif Key = Keys.Backspace and then not Ctrl then
         MM.Retake_Back_5s (V.Model);
         Set_Status (V, "Punched back 5s to " & MM.Format_Time_Ds (V.Model.Elapsed_Ds));
         Handled := True; Action := Action_Levels_Changed;
      end if;
   end Handle_Key;
end Mixer_View;
