------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant CuBit.UI.Boxes view for Studio Recorder &
--  Live 48 kHz Audio Mixer (audio-mixer.app, APP-010.9).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Audio_Codecs;
with CuBit.CVIF.Codec;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Status_Lines;
with CuBit.UI.Stock_Icons;
with CuBit.UI_Metrics;

package body Mixer_View is
   package UI      renames CuBit.UI;
   package A11y    renames CuBit.UI.Accessibility;
   package BR      renames CuBit.UI.Boxes.Render;
   package Catalog renames CuBit.UI.Icon_Catalogs;
   package Codec   renames CuBit.CVIF.Codec;
   package Ctrls   renames CuBit.UI.Controls;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package I       renames CuBit.UI.Icons;
   package Keys    renames CuBit.Keys;
   package M       renames CuBit.UI_Metrics;
   package MD      renames CuBit.UI.Message_Dialogs;
   package Menus   renames CuBit.UI.Menus;
   package MM      renames Mixer_Model;
   package SL      renames CuBit.UI.Status_Lines;
   package Stock   renames CuBit.UI.Stock_Icons;
   package Tables  renames CuBit.UI.Tables;
   package TT      renames CuBit.UI.Tooltips;
   package AC      renames CuBit.Audio_Codecs;

   Stock_Art : Catalog.Context (1);

   use type Keys.Key, Codec.Decode_Status, MM.Transport_State;

   --  Disjoint Control & Boxes Widget IDs
   --  (Combo_Boxes reserves Base .. Base+66; Menus reserves Base .. Base+72)
   ID_CHK_MON        : constant Ctrls.Control_ID := 10;
   ID_CHK_HPF        : constant Ctrls.Control_ID := 11;
   ID_CHK_GATE       : constant Ctrls.Control_ID := 12;
   ID_BTN_EXPORT     : constant Ctrls.Control_ID := 13;
   ID_HELP_DSP       : constant Ctrls.Control_ID := 14;
   ID_HELP_MIXER     : constant Ctrls.Control_ID := 15;

   ID_IN_SLOT        : constant B.Widget_Id := 16;
   ID_OUT_SLOT       : constant B.Widget_Id := 17;
   ID_STATUS_BAR     : constant B.Widget_Id := 18;

   ID_SPLIT_MAIN     : constant Ctrls.Control_ID := 20;
   ID_BTN_REC        : constant Ctrls.Control_ID := 21;
   ID_BTN_PAUSE      : constant Ctrls.Control_ID := 22;
   ID_BTN_STOP       : constant Ctrls.Control_ID := 23;
   ID_BTN_PLAY       : constant Ctrls.Control_ID := 24;
   ID_BTN_RETAKE     : constant Ctrls.Control_ID := 25;
   ID_BTN_MARKER     : constant Ctrls.Control_ID := 26;
   ID_BTN_DELETE     : constant Ctrls.Control_ID := 27;

   ID_WAVE_BLOCK     : constant B.Widget_Id := 28;
   ID_VU_BLOCK       : constant B.Widget_Id := 29;

   ID_TAKE_COLS      : constant Ctrls.Control_ID := 30; -- 30..45
   ID_TAKES_BLOCK    : constant B.Widget_Id := 47;
   ID_TAKE_SURF      : constant Ctrls.Control_ID := 48;
   ID_LEFT_SCROLL    : constant Ctrls.Control_ID := 49;

   ID_FADER_BASE     : constant Ctrls.Control_ID := 50; -- 50..53
   ID_STRIP_BLK_BASE : constant B.Widget_Id := 55;      -- 55..58
   ID_MUTE_BASE      : constant Ctrls.Control_ID := 60; -- 60..63
   ID_STRIP_PAN_BASE : constant B.Widget_Id := 70;      -- 70..73

   ID_IN_COMBO       : constant Combo.ID_Base := 200;   -- 200..266
   ID_OUT_COMBO      : constant Combo.ID_Base := 300;   -- 300..366
   ID_MENU_BASE      : constant Menus.ID_Base := 500;   -- 500..572

   MENU_HEIGHT       : constant Positive := 24;
   NARROW_TABLE_W    : constant Positive := 430;

   --  Cached CVIF icon slots for Boxes.Render
   Slot_Small_Base   : constant Natural := 1;
   Slot_Medium_Base  : constant Natural := 20;
   Slot_Empty_Icon   : constant Natural := 30;

   function Small_Slot (Kind : Small_Icon_Kind) return Natural is
     (Slot_Small_Base + Small_Icon_Kind'Pos (Kind));

   function Medium_Slot (Kind : Medium_Icon_Kind) return Natural is
     (Slot_Medium_Base + Medium_Icon_Kind'Pos (Kind));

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
            K : constant Small_Icon_Kind := Small_Icon_Kind'Val (Slot - Slot_Small_Base);
         begin
            return Current_View.Small_Icons (K)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Medium_Base
        and then Slot < Slot_Medium_Base + Medium_Icon_Kind'Pos (Medium_Icon_Kind'Last) + 1
      then
         declare
            K : constant Medium_Icon_Kind := Medium_Icon_Kind'Val (Slot - Slot_Medium_Base);
         begin
            return Current_View.Medium_Icons (K)'Unchecked_Access;
         end;
      elsif Slot = Slot_Empty_Icon then
         return Current_View.Empty_Icon'Unchecked_Access;
      end if;
      return null;
   end Lookup_Icon;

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

   --  Concise plain-language device selector labels (no redundant sample rate)
   In_1  : aliased constant String := "USB Mic";
   In_2  : aliased constant String := "Built-in Mic";
   In_3  : aliased constant String := "App Audio Stream";

   Out_1 : aliased constant String := "Built-in Stereo";
   Out_2 : aliased constant String := "USB Audio";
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

   procedure Load_Icons (V : in out View_State) is
      procedure Load_Small (Slot : Small_Icon_Kind; Ref : Catalog.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalog.Load (Stock_Art, Ref, V.Small_Icons (Slot), St);
         if St /= Codec.OK then
            I.Clear (V.Small_Icons (Slot));
         end if;
      end Load_Small;

      procedure Load_Medium (Slot : Medium_Icon_Kind; Ref : Catalog.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalog.Load (Stock_Art, Ref, V.Medium_Icons (Slot), St);
         if St /= Codec.OK then
            I.Clear (V.Medium_Icons (Slot));
         end if;
      end Load_Medium;

      St_Emp : Codec.Decode_Status;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      V.Icons_Loaded := True;
      Load_Small  (Icon_Volume,       Stock.Volume);
      Load_Small  (Icon_Volume_Muted, Stock.Volume_Muted);
      Load_Small  (Icon_Save,         Stock.Save);
      Load_Small  (Icon_Marker,       Stock.Tag);
      Load_Small  (Icon_Record,       Stock.Media_Record);
      Load_Small  (Icon_Pause,        Stock.Media_Pause);
      Load_Small  (Icon_Stop,         Stock.Media_Stop);
      Load_Small  (Icon_Play,         Stock.Media_Play);
      Load_Small  (Icon_Microphone,   Stock.Microphone);
      Load_Small  (Icon_Headphones,   Stock.Headphones);
      Load_Medium (Icon_Mixer,        Stock.Audio_Mixer);
      Load_Medium (Icon_Spectrum,     Stock.Spectrum);
      Catalog.Load (Stock_Art, Stock.Music, V.Empty_Icon, St_Emp);
      if St_Emp /= Codec.OK then
         I.Clear (V.Empty_Icon);
      end if;
   end Load_Icons;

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
      MM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.Split_Pos := 0;
      V.Split_Sized := False;
      Combo.Set_Selection (V.Input_Combo, Input_Model, MM.Input_Source'Pos (V.Model.Input_Src) + 1);
      Combo.Set_Selection (V.Output_Combo, Output_Model, MM.Output_Device'Pos (V.Model.Output_Dev) + 1);
      V.Hovered_Row := 0;
      V.Strip_Bounds := [others => (0, 0, 0, 0)];
      V.Takes_Bounds := (0, 0, 0, 0);
      V.Activate_Help_ID := Ctrls.NO_CONTROL;
      TT.Clear (V.Tips);

      --  Wide 5-column Takes table layout
      V.Take_Cols_Wide := (others => <>);
      V.Take_Cols_Wide.Count := 5;
      V.Take_Cols_Wide.Flexible := 2;
      V.Take_Cols_Wide.Cell_Padding := 6;
      V.Take_Cols_Wide.Width (1) := 34;
      V.Take_Cols_Wide.Width (2) := 230;
      V.Take_Cols_Wide.Width (3) := 64;
      V.Take_Cols_Wide.Width (4) := 84;
      V.Take_Cols_Wide.Width (5) := 76;
      V.Take_Cols_Wide.Minimum (1) := 30;
      V.Take_Cols_Wide.Minimum (2) := 140;
      V.Take_Cols_Wide.Minimum (3) := 56;
      V.Take_Cols_Wide.Minimum (4) := 78;
      V.Take_Cols_Wide.Minimum (5) := 66;

      --  Compact 2-column Takes table layout for narrow windows (keeps full take titles readable)
      V.Take_Cols_Narrow := (others => <>);
      V.Take_Cols_Narrow.Count := 2;
      V.Take_Cols_Narrow.Flexible := 1;
      V.Take_Cols_Narrow.Cell_Padding := 5;
      V.Take_Cols_Narrow.Width (1) := 230;
      V.Take_Cols_Narrow.Width (2) := 56;
      V.Take_Cols_Narrow.Minimum (1) := 170;
      V.Take_Cols_Narrow.Minimum (2) := 52;

      Load_Icons (V);
      Clear_Status (V);
   end Initialize;

   ----------------------------------------------------------------------------
   --  Accessible 3D-Beveled Vertical Fader (reuses CuBit.UI.Draw_Vertical_Slider
   --  and CuBit.UI.State.Vertical_Slider with a non-empty A11y name)
   ----------------------------------------------------------------------------
   procedure Draw_Accessible_Vertical_Slider
     (C               : UI.Canvas;
      UI_St           : in out UI.State.UI_State;
      Map             : in out Ctrls.Control_Map;
      ID              : Ctrls.Control_ID;
      Bounds          : UI.Rect;
      Damage          : UI.Rect;
      Colors          : UI.Theme;
      Min_Value       : Natural;
      Max_Value       : Natural;
      Value           : in out Natural;
      Accessible_Name : String;
      Changed         : out Boolean)
   is
      Prev        : constant Natural := Value;
      Full_Damage : constant UI.Rect := UI.Union_Rect (Damage, Bounds);
      PC          : constant UI.Canvas := UI.With_Clip (C, Full_Damage);
      Res         : UI.Widget_Result;
   begin
      Ctrls.Add (Map, ID, Bounds, Full_Damage, continuousAction => True);
      Res := UI.State.Vertical_Slider
        (UI_St, Ctrls.Bounds (Map, ID),
         Value, Min_Value, Max_Value,
         UI.State.Widget_ID (ID));
      UI.Draw_Vertical_Slider
        (PC, Bounds, Colors, Min_Value, Max_Value, Value,
         Res.hot, Res.active, transparentBg => True);
      Ctrls.Record_Semantic
        (Map, ID, A11y.Role_Slider, Bounds, Accessible_Name,
         hasNumeric => True,
         numericMin => Min_Value,
         numericVal => Value,
         numericMax => Max_Value);
      Changed := Value /= Prev;
   end Draw_Accessible_Vertical_Slider;

   ----------------------------------------------------------------------------
   --  Oscilloscope Waveform + Chapter Markers Canvas
   ----------------------------------------------------------------------------
   procedure Draw_Oscilloscope
     (V      : View_State;
      C      : UI.Canvas;
      WR     : UI.Rect;
      Colors : UI.Theme)
   is
      Clip  : constant UI.Canvas := UI.With_Clip (C, WR);
      Mid_Y : constant Natural := WR.y + UI.Sub_Clamp (WR.h, 18) / 2;
      Max_A : constant Natural := Natural'Max (8, UI.Sub_Clamp (WR.h, 46) / 2);
      PlotX : constant Natural := WR.x + 8;
      PlotW : constant Natural := Natural'Max (10, UI.Sub_Clamp (WR.w, 16));
   begin
      if UI.Is_Empty (WR) or else WR.w < 40 or else WR.h < 40 then
         return;
      end if;

      UI.Fill_Rect (Clip, WR, UI.Color (16#FF12_1920#));
      UI.Stroke_Rect (Clip, WR, Colors.edge, Colors.highlight);

      --  Subtle oscilloscope grid lines
      UI.Fill_Rect (Clip, (WR.x + 2, Mid_Y, UI.Sub_Clamp (WR.w, 4), 1), UI.Color (16#FF22_313E#));
      UI.Fill_Rect (Clip, (WR.x + 2, UI.Sub_Clamp (Mid_Y, Max_A / 2), UI.Sub_Clamp (WR.w, 4), 1), UI.Color (16#FF19_232D#));
      UI.Fill_Rect (Clip, (WR.x + 2, Mid_Y + Max_A / 2, UI.Sub_Clamp (WR.w, 4), 1), UI.Color (16#FF19_232D#));

      --  Symmetric glowing teal/emerald audio waveform envelope
      for B_Idx in 1 .. MM.Wave_Bins loop
         declare
            Env : constant Natural := V.Model.Wave_Env (B_Idx);
            BX  : constant Natural := PlotX + ((B_Idx - 1) * PlotW) / MM.Wave_Bins;
            BW  : constant Natural := Natural'Max (2, PlotW / MM.Wave_Bins - 1);
         begin
            if Env > 0 then
               declare
                  Amp    : constant Natural := Natural'Max (2, (Env * Max_A) / 100);
                  In_Amp : constant Natural := Natural'Max (1, (Amp * 62) / 100);
               begin
                  UI.Fill_Rect (Clip, (BX, UI.Sub_Clamp (Mid_Y, Amp), BW, Amp * 2), UI.Color (16#FF1E_6B72#));
                  UI.Fill_Rect (Clip, (BX, UI.Sub_Clamp (Mid_Y, In_Amp), BW, In_Amp * 2), UI.Color (16#FF3E_C8B2#));
               end;
            end if;
         end;
      end loop;

      --  Vertical Amber Chapter Marker Flags on Waveform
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
                  PY  : Natural := WR.y + 30;
               begin
                  if Last_Row0_Right > 0 and then PX < Last_Row0_Right + 6 then
                     PY := WR.y + 50;
                  else
                     Last_Row0_Right := PX + PW;
                  end if;
                  UI.Fill_Rect (Clip, (MX, WR.y + 30, 2, UI.Sub_Clamp (WR.h, 48)), UI.Color (16#FFE0_A43A#));
                  UI.Fill_Rect (Clip, (PX, PY, PW, 18), UI.Color (16#FFD9_9B38#));
                  UI.Draw_UI_Text_Transparent (Clip, PX + 5, PY + 2, Lbl, UI.Color (16#FF11_1827#));
               end;
            end if;
         end loop;
      end;

      --  Playhead Cursor Line
      if V.Model.Wave_Cursor in 1 .. MM.Wave_Bins then
         declare
            Cur_X : constant Natural :=
              PlotX + ((V.Model.Wave_Cursor - 1) * PlotW) / MM.Wave_Bins;
         begin
            UI.Fill_Rect (Clip, (Cur_X, WR.y + 24, 2, UI.Sub_Clamp (WR.h, 42)), UI.Color (16#FFEF_4444#));
         end;
      end if;

      --  Top-left transport indicator + timecode (neutral when idle; active color only when live)
      declare
         Badge_S : constant String :=
           (case V.Model.State is
               when MM.Rec_Recording => "REC  " & MM.Format_Time_Ds (V.Model.Elapsed_Ds),
               when MM.Rec_Paused    => "PAUSED  " & MM.Format_Time_Ds (V.Model.Elapsed_Ds),
               when MM.Rec_Playing   => "PLAY  " & MM.Format_Time_Ds (V.Model.Play_Ds),
               when MM.Rec_Idle      => "IDLE  " & MM.Format_Time_Ds (V.Model.Elapsed_Ds));
         BW : constant Natural := UI.Emphasis_Text_Width (Badge_S) + 16;
         BG : constant UI.Color :=
           (case V.Model.State is
               when MM.Rec_Recording => UI.Color (16#FFB9_1C1C#),
               when MM.Rec_Paused    => UI.Color (16#FFB4_5309#),
               when MM.Rec_Playing   => UI.Color (16#FF1D_4ED8#),
               when MM.Rec_Idle      => UI.Color (16#FF27_3646#));
      begin
         UI.Fill_Rect (Clip, (WR.x + 8, WR.y + 7, BW, 20), BG);
         UI.Stroke_Rect (Clip, (WR.x + 8, WR.y + 7, BW, 20), UI.Color (16#FF47_5569#), UI.Color (16#FF1E_293B#));
         UI.Draw_Emphasis_Text_Transparent (Clip, WR.x + 16, WR.y + 9, Badge_S, UI.Color (16#FFFF_FFFF#));
      end;

      --  Top-right Peak dB Readout (quiet neutral normally; amber/red only on Hot/Clip)
      declare
         Head : constant String :=
           (if V.Model.Clip_Latched then "  CLIP"
            elsif V.Model.Peak_dB_X10 > -30 then "  Hot"
            else "");
         dB_S : constant String := MM.Format_dB (V.Model.Peak_dB_X10) & Head;
         DW   : constant Natural := UI.Emphasis_Text_Width (dB_S);
         Col  : constant UI.Color :=
           (if V.Model.Clip_Latched then UI.Color (16#FFEF_4444#)
            elsif V.Model.Peak_dB_X10 > -30 then UI.Color (16#FFF5_9E0B#)
            else UI.Color (16#FFCB_D5E1#));
      begin
         UI.Draw_Emphasis_Text_Transparent
           (Clip, WR.x + UI.Sub_Clamp (WR.w, DW + 10), WR.y + 9, dB_S, Col);
      end;

      --  Bottom time ruler inside oscilloscope
      declare
         RY : constant Natural := WR.y + UI.Sub_Clamp (WR.h, 17);
      begin
         UI.Fill_Rect (Clip, (WR.x + 1, UI.Sub_Clamp (RY, 2), UI.Sub_Clamp (WR.w, 2), 18), UI.Color (16#FF18_222C#));
         UI.Draw_UI_Text_Transparent (Clip, PlotX, RY, "00:00", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (Clip, PlotX + PlotW / 3, RY, "00:15", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (Clip, PlotX + (PlotW * 2) / 3, RY, "00:30", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (Clip, PlotX + UI.Sub_Clamp (PlotW, 36), RY, "00:45", UI.Color (16#FF7E_96AA#));
      end;
   end Draw_Oscilloscope;

   ----------------------------------------------------------------------------
   --  Studio Stereo Horizontal VU Meter & Vertical Strip LED Meter Helpers
   ----------------------------------------------------------------------------
   procedure Draw_Stereo_VU
     (C      : UI.Canvas;
      R      : UI.Rect;
      L_Pct  : Natural;
      R_Pct  : Natural;
      Clip   : Boolean;
      Colors : UI.Theme)
   is
      Clipped : constant UI.Canvas := UI.With_Clip (C, R);
      LED_W   : constant Natural := 10;
      Bar_W   : constant Natural := (if R.w > LED_W + 18 then R.w - LED_W - 18 else 20);
      Bar_X   : constant Natural := R.x + 8;
      Top_Y   : constant Natural := R.y + 4;
      Row_H   : constant Natural := 6;

      procedure Draw_Track (Y : Natural; Pct : Natural) is
         Fill_W : constant Natural := (Bar_W * Natural'Min (100, Pct)) / 100;
         G_Lim  : constant Natural := (Bar_W * 70) / 100;
         A_Lim  : constant Natural := (Bar_W * 88) / 100;
      begin
         UI.Fill_Rect (Clipped, (Bar_X, Y, Bar_W, Row_H), UI.Color (16#FF1E_2832#));
         if Fill_W > 0 then
            UI.Fill_Rect (Clipped, (Bar_X, Y, Natural'Min (Fill_W, G_Lim), Row_H), UI.Color (16#FF34_D399#));
            if Fill_W > G_Lim then
               UI.Fill_Rect
                 (Clipped,
                  (Bar_X + G_Lim, Y, Natural'Min (Fill_W, A_Lim) - G_Lim, Row_H),
                  UI.Color (16#FFF5_9E0B#));
            end if;
            if Fill_W > A_Lim then
               UI.Fill_Rect (Clipped, (Bar_X + A_Lim, Y, Fill_W - A_Lim, Row_H), UI.Color (16#FFEF_4444#));
            end if;
         end if;
         UI.Fill_Rect
           (Clipped, (Bar_X + Bar_W + 4, Y, LED_W, Row_H),
            (if Clip then UI.Color (16#FFEF_4444#) else UI.Color (16#FF4C_1D24#)));
      end Draw_Track;
   begin
      if UI.Is_Empty (R) or else R.w < 40 or else R.h < 28 then
         return;
      end if;
      UI.Fill_Rect (Clipped, R, UI.Color (16#FF12_1920#));
      UI.Stroke_Rect (Clipped, R, Colors.edge, Colors.highlight);
      Draw_Track (Top_Y, L_Pct);
      Draw_Track (Top_Y + Row_H + 3, R_Pct);
      declare
         SY : constant Natural := Top_Y + Row_H * 2 + 4;
      begin
         UI.Draw_UI_Text_Transparent (Clipped, Bar_X, SY, "-48", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (Clipped, Bar_X + Bar_W / 4, SY, "-24", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (Clipped, Bar_X + Bar_W / 2, SY, "-12", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (Clipped, Bar_X + (Bar_W * 74) / 100, SY, "-6", UI.Color (16#FF7E_96AA#));
         UI.Draw_UI_Text_Transparent (Clipped, Bar_X + UI.Sub_Clamp (Bar_W, 24), SY, "0 dB", UI.Color (16#FF94_A8BA#));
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
      if UI.Is_Empty (R) or else R.w < 6 or else R.h < 10 then
         return;
      end if;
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
                  Col := UI.Color (16#FF38_BDF8#);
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
   --  Chapters & Recorded Takes Table (or Calm Isometric Empty State)
   ----------------------------------------------------------------------------
   procedure Draw_Takes_Table
     (V        : aliased in out View_State;
      C        : UI.Canvas;
      UI_St    : in out UI.State.UI_State;
      Map      : in out Ctrls.Control_Map;
      Tbl_R    : UI.Rect;
      Damage   : UI.Rect;
      Colors   : UI.Theme;
      Pop_Open : Boolean)
   is
      HeaderH : constant Natural := 24;
      Row_H   : constant Natural := 25;
   begin
      V.Takes_Bounds := Tbl_R;
      if UI.Is_Empty (Tbl_R) or else Tbl_R.w < 40 or else Tbl_R.h < 32 then
         return;
      end if;

      UI.Fill_Rect (C, Tbl_R, Colors.field);
      UI.Stroke_Rect (C, Tbl_R, Colors.edge, Colors.highlight);

      --  HIG Empty State: calm 32px isometric icon + concise guidance
      if V.Model.Take_Count = 0 then
         declare
            Msg    : constant String := "No takes recorded yet. Press Record to begin.";
            Msg_W  : constant Natural := UI.UI_Text_Width (Msg);
            Show_I : constant Boolean := Tbl_R.h >= 64;
            Icon_H : constant Natural := (if Show_I then 32 else 0);
            Gap_Y  : constant Natural := (if Show_I then 6 else 0);
            Tot_H  : constant Natural := Icon_H + Gap_Y + UI.UI_Text_Height;
            Top_Y  : constant Natural :=
              Tbl_R.y + (if Tbl_R.h > Tot_H then (Tbl_R.h - Tot_H) / 2 else 4);
            Clip   : constant UI.Canvas := UI.With_Clip (C, (Tbl_R.x + 6, Tbl_R.y + 4, UI.Sub_Clamp (Tbl_R.w, 12), UI.Sub_Clamp (Tbl_R.h, 8)));
         begin
            if Show_I and then I.Is_Loaded (V.Empty_Icon) then
               I.Draw_Icon
                 (Clip,
                  (Tbl_R.x + (if Tbl_R.w > 32 then (Tbl_R.w - 32) / 2 else 0), Top_Y, 32, 32),
                  V.Empty_Icon, Use_Tint => False);
            end if;
            UI.Draw_UI_Text_Transparent
              (Clip,
               Tbl_R.x + (if Tbl_R.w > Msg_W then (Tbl_R.w - Msg_W) / 2 else 8),
               Top_Y + Icon_H + Gap_Y,
               Msg, Colors.muted);
         end;
         return;
      end if;

      declare
         Use_Wide : constant Boolean := Tbl_R.w >= NARROW_TABLE_W;
         H_Rect   : constant UI.Rect := (Tbl_R.x, Tbl_R.y, Tbl_R.w, Natural'Min (HeaderH, Tbl_R.h));
         R_Area   : constant UI.Rect :=
           (Tbl_R.x, Tbl_R.y + H_Rect.h, Tbl_R.w,
            (if Tbl_R.h > H_Rect.h then Tbl_R.h - H_Rect.h else 0));
         Right_F  : constant Tables.Column_Flags :=
           (if Use_Wide then [3 => True, 4 => True, 5 => True, others => False]
            else [2 => True, others => False]);
         Hover_S  : Boolean := False;

         function Col_Title (Col : Tables.Column_Index) return String is
           (if Use_Wide then
              (case Col is
                  when 1 => "#",
                  when 2 => "Take",
                  when 3 => "Time",
                  when 4 => "Peak",
                  when others => "Size")
            else
              (case Col is
                  when 1 => "Take",
                  when others => "Time"));
         procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
      begin
         if Use_Wide then
            Draw_Hdr (C, UI_St, Map, ID_TAKE_COLS, H_Rect, Damage, Colors,
                      V.Take_Cols_Wide, Right_Aligned => Right_F);
         else
            Draw_Hdr (C, UI_St, Map, ID_TAKE_COLS, H_Rect, Damage, Colors,
                      V.Take_Cols_Narrow, Right_Aligned => Right_F);
         end if;

         Ctrls.Add_Surface (Map, ID_TAKE_SURF, R_Area);
         Hover_S := UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R_Area);
         V.Hovered_Row := 0;
         if Hover_S and then R_Area.h > 0 and then UI_St.pointer.y >= R_Area.y then
            declare
               Idx : constant Natural := ((UI_St.pointer.y - R_Area.y) / Row_H) + 1;
            begin
               if Idx >= 1 and then Idx <= V.Model.Take_Count then
                  V.Hovered_Row := Idx;
                  if not Pop_Open
                    and then not Menus.Is_Open (V.Menu_State)
                    and then not MD.Is_Open (V.Help_Dialog)
                    and then UI_St.pointer.pressed
                  then
                     V.Model.Selected_Take := Idx;
                  end if;
               end if;
            end;
         end if;

         for Row_I in 1 .. V.Model.Take_Count loop
            exit when (Row_I - 1) * Row_H + Row_H > R_Area.h;
            declare
               T    : MM.Take_Entry renames V.Model.Takes (Row_I);
               RBox : constant UI.Rect := (R_Area.x, R_Area.y + (Row_I - 1) * Row_H, R_Area.w, Row_H);
               Sel  : constant Boolean := (Row_I = V.Model.Selected_Take);
               NumS : constant String := (if Row_I < 10 then "0" else "") & Trim_Nat (Row_I);

               function Cell (Col : Tables.Column_Index) return String is
                 (if Use_Wide then
                    (case Col is
                        when 1 => NumS,
                        when 2 => AC.Image (T.Title),
                        when 3 => MM.Format_MMSS (T.Duration_Sec),
                        when 4 => MM.Format_dB (T.Peak_dB_X10),
                        when others => MM.Format_MB (T.Size_Bytes))
                  else
                    (case Col is
                        when 1 => AC.Image (T.Title),
                        when others => MM.Format_MMSS (T.Duration_Sec)));

               function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                 (if Sel then Default
                  elsif Use_Wide and then (Col = 1 or else Col = 5) then Colors.muted
                  elsif not Use_Wide and then Col = 2 then Colors.muted
                  else Default);

               procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
            begin
               if Use_Wide then
                  Draw_Row
                    (C, RBox, Colors, V.Take_Cols_Wide, Sel, Row_I = V.Hovered_Row,
                     Right_Aligned => Right_F, Tips => V.Tips'Unchecked_Access);
               else
                  Draw_Row
                    (C, RBox, Colors, V.Take_Cols_Narrow, Sel, Row_I = V.Hovered_Row,
                     Right_Aligned => Right_F, Tips => V.Tips'Unchecked_Access);
               end if;
            end;
         end loop;
      end;
   end Draw_Takes_Table;

   ----------------------------------------------------------------------------
   --  Main Render (CuBit.UI.Boxes + Boxes.Render)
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
      Menu_Def   : constant Menus.Model := Build_Menu_Model;
      In_Def     : constant Combo.Model := Input_Model;
      Out_Def    : constant Combo.Model := Output_Model;
      In_W       : constant B.Extent :=
        B.Extent (Natural'Min (220, Combo.Preferred_Width (In_Def, Min_Width => 136)));
      Out_W      : constant B.Extent :=
        B.Extent (Natural'Min (220, Combo.Preferred_Width (Out_Def, Min_Width => 136)));
      Pop_Open   : constant Boolean :=
        Combo.Is_Open (V.Input_Combo) or else Combo.Is_Open (V.Output_Combo);
      Modal_Open : constant Boolean := MD.Is_Open (V.Help_Dialog);
      Compact_H  : constant Boolean := Full.h < 540;
      Shell_Pad  : constant B.Extent := (if Full.w < 780 then M.Space_S else M.Space_M);
      Wave_H     : constant B.Extent := (if Full.h >= 580 then 166 elsif Full.h >= 540 then 124 else 108);
      Inner_W    : constant Natural := UI.Sub_Clamp (Shell_Rect.w, 2 * Natural (Shell_Pad));
      Min_Left   : constant B.Extent := 336;
      Min_Right  : constant B.Extent := 356;
      Eff_Split  : Natural;
      Pause_Lbl  : constant String :=
        (if V.Model.State = MM.Rec_Paused then "Resume" else "Pause");
      Takes_Summary : constant String :=
        (if V.Model.Take_Count = 0 then "No takes yet"
         else Trim_Nat (V.Model.Take_Count)
              & (if V.Model.Take_Count = 1 then " take" else " takes")
              & (if V.Model.Marker_Count > 0
                 then " · " & Trim_Nat (V.Model.Marker_Count)
                      & (if V.Model.Marker_Count = 1 then " marker" else " markers")
                 else ""));
      Can_Retake : constant Boolean :=
        V.Model.State /= MM.Rec_Idle or else V.Model.Rec_Frames > 0 or else V.Model.Elapsed_Ds > 0;
   begin
      Action := Action_None;
      if not V.Icons_Loaded then
         Load_Icons (V);
      end if;

      TT.Clear (V.Tips);
      UI.Fill_Rect (C, Full, Colors.face);

      if not V.Split_Sized and then Inner_W > Natural (Min_Left + Min_Right) then
         V.Split_Pos := (Inner_W * 59) / 100;
         V.Split_Sized := True;
      end if;
      declare
         Max_Left : constant Natural :=
           Natural'Max (Natural (Min_Left), UI.Sub_Clamp (Inner_W, Natural (Min_Right) + 7));
      begin
         Eff_Split :=
           (if V.Split_Pos = 0 then Natural'Min (Max_Left, (Inner_W * 59) / 100)
            else Natural'Max (Natural (Min_Left), Natural'Min (Max_Left, V.Split_Pos)));
      end;

      -------------------------------------------------------------------------
      --  Build Canonical CuBit.UI.Boxes Layout Tree
      -------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => Shell_Pad, Spacing => M.Space_S);

         --  1. Top Routing, Voice Cleanup & Export Toolbar (wraps cleanly on narrow windows)
         B.Begin_Toolbar (V.Layout, Spacing => M.Space_S, Pad_X => M.Space_S, Pad_Y => M.Space_XS + 2);
            B.Begin_Flow_Row
              (V.Layout, Spacing => M.Space_M, Row_Spacing => M.Space_XS,
               Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Icon (V.Layout, Medium_Slot (Icon_Mixer), Edge => 24);
               B.Begin_Row (V.Layout, Spacing => M.Space_XS, Align => B.Align_Center);
                  B.Add_Icon (V.Layout, Small_Slot (Icon_Microphone), Edge => 16);
                  B.Add_Block
                    (V.Layout, ID_IN_SLOT,
                     B.Fixed_Hint (In_W), B.Fixed_Hint (M.Default_Input_Height));
               B.End_Box (V.Layout);
               B.Begin_Row (V.Layout, Spacing => M.Space_XS, Align => B.Align_Center);
                  B.Add_Icon (V.Layout, Small_Slot (Icon_Headphones), Edge => 16);
                  B.Add_Block
                    (V.Layout, ID_OUT_SLOT,
                     B.Fixed_Hint (Out_W), B.Fixed_Hint (M.Default_Input_Height));
               B.End_Box (V.Layout);
               B.Add_Checkbox (V.Layout, "Monitor", V.Model.Live_Monitor, B.Widget_Id (ID_CHK_MON));
               B.Add_Checkbox (V.Layout, "HPF 80 Hz", V.Model.High_Pass_80, B.Widget_Id (ID_CHK_HPF));
               B.Add_Checkbox (V.Layout, "Gate", V.Model.Noise_Gate, B.Widget_Id (ID_CHK_GATE));
               B.Add_Context_Help
                 (V.Layout, B.Widget_Id (ID_HELP_DSP),
                  Title => "Routing & Voice Cleanup",
                  Text  => "Live input routing and voice cleanup DSP." & ASCII.LF
                           & "Monitor routes input to your output device for headphone checks. "
                           & "HPF 80 Hz removes low-frequency desk rumble and plosives. "
                           & "Gate attenuates room noise below -42 dBFS between phrases.");
            B.End_Box (V.Layout);

            BR.Add_Icon_Button
              (V.Layout, "Export WAV", B.Widget_Id (ID_BTN_EXPORT),
               Icon_Slot => Small_Slot (Icon_Save),
               Icon_Size => 16,
               Shortcut  => Chord_Ctrl_S);
         B.End_Box (V.Layout);

         --  2. Main Resizable Split Workspace (Recorder & Takes | Live 4-Channel Mixer)
         B.Begin_Split
           (V.Layout, B.Widget_Id (ID_SPLIT_MAIN),
            Position     => Eff_Split,
            Vertical     => True,
            Min_First    => Min_Left,
            Min_Second   => Min_Right,
            Divider_Size => 7);

            --  2A. Left Column: Voice & Audiobook Recorder + Chapters & Recorded Takes
            if Compact_H then
               B.Begin_Scroll
                 (V.Layout, B.Widget_Id (ID_LEFT_SCROLL),
                  Scroll_Y      => V.Left_Scroll,
                  Min_Height    => 160,
                  Padding       => 0,
                  Spacing       => M.Space_S,
                  Width_Growth  => B.Fill,
                  Height_Growth => B.Fill);
            else
               B.Begin_Column
                 (V.Layout, Spacing => M.Space_S,
                  Width_Growth => B.Fill, Height_Growth => B.Fill);
            end if;

               B.Begin_Section
                 (V.Layout, "Voice & Audiobook Recorder",
                  Padding => M.Space_S, Spacing => M.Space_S,
                  Width_Growth => B.Fill, Height_Growth => B.From_Content);
                  B.Add_Block
                    (V.Layout, ID_WAVE_BLOCK,
                     B.Expand_Hint (Minimum => 180),
                     B.Fixed_Hint (Wave_H));
                  B.Add_Block
                    (V.Layout, ID_VU_BLOCK,
                     B.Expand_Hint (Minimum => 180),
                     B.Fixed_Hint (41));

                  --  Responsive Transport Flow Row (wraps cleanly on narrow windows)
                  B.Begin_Flow_Row
                    (V.Layout, Spacing => M.Space_XS, Row_Spacing => M.Space_XS,
                     Align => B.Align_Center, Width_Growth => B.Fill);
                     BR.Add_Icon_Button
                       (V.Layout, "Record", B.Widget_Id (ID_BTN_REC),
                        Icon_Slot => Small_Slot (Icon_Record),
                        Icon_Size => 16,
                        Tone      => (if V.Model.State = MM.Rec_Recording
                                      then B.Button_Danger else B.Button_Normal),
                        Selected  => V.Model.State = MM.Rec_Recording,
                        Shortcut  => Chord_R);
                     BR.Add_Icon_Button
                       (V.Layout, Pause_Lbl, B.Widget_Id (ID_BTN_PAUSE),
                        Icon_Slot => Small_Slot
                          (if V.Model.State = MM.Rec_Paused then Icon_Play else Icon_Pause),
                        Icon_Size => 16,
                        Enabled   => V.Model.State in MM.Rec_Recording | MM.Rec_Paused | MM.Rec_Playing,
                        Selected  => V.Model.State = MM.Rec_Paused,
                        Shortcut  => Chord_Space);
                     BR.Add_Icon_Button
                       (V.Layout, "Stop", B.Widget_Id (ID_BTN_STOP),
                        Icon_Slot => Small_Slot (Icon_Stop),
                        Icon_Size => 16,
                        Enabled   => V.Model.State /= MM.Rec_Idle,
                        Shortcut  => Chord_S);
                     BR.Add_Icon_Button
                       (V.Layout, "Play", B.Widget_Id (ID_BTN_PLAY),
                        Icon_Slot => Small_Slot (Icon_Play),
                        Icon_Size => 16,
                        Enabled   => V.Model.Take_Count > 0,
                        Selected  => V.Model.State = MM.Rec_Playing,
                        Shortcut  => Chord_P);
                     BR.Add_Button
                       (V.Layout, "-5s", B.Widget_Id (ID_BTN_RETAKE),
                        Enabled  => Can_Retake);
                     BR.Add_Icon_Button
                       (V.Layout, "Marker", B.Widget_Id (ID_BTN_MARKER),
                        Icon_Slot => Small_Slot (Icon_Marker),
                        Icon_Size => 16,
                        Shortcut  => Chord_M);
                     if V.Model.Clip_Latched then
                        B.Add_Badge (V.Layout, "Clipping", B.Badge_Danger);
                     end if;
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

               B.Begin_Section
                 (V.Layout, "Chapters & Recorded Takes",
                  Padding => M.Space_S, Spacing => M.Space_XS,
                  Width_Growth  => B.Fill,
                  Height_Growth => (if Compact_H then B.From_Content else B.Fill));
                  B.Add_Block
                    (V.Layout, ID_TAKES_BLOCK,
                     B.Expand_Hint (Minimum => 180),
                     (if Compact_H then B.Fixed_Hint (130) else B.Expand_Hint (Minimum => 68)),
                     Scrolls => True);
                  B.Begin_Row
                    (V.Layout, Spacing => M.Space_S, Align => B.Align_Center,
                     Width_Growth => B.Fill);
                     B.Add_Label (V.Layout, Takes_Summary, B.Muted_Text, Fill => True);
                     B.Add_Button
                       (V.Layout, "Delete Take", B.Widget_Id (ID_BTN_DELETE),
                        Tone    => B.Button_Danger,
                        Enabled => V.Model.Selected_Take in 1 .. V.Model.Take_Count);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            B.End_Box (V.Layout);

            --  2B. Right Pane: Live 4-Channel Vertical Fader Mixer Console
            B.Begin_Section
              (V.Layout, "Live Mixer",
               Padding => M.Space_S, Spacing => M.Space_S,
               Width_Growth => B.Fill, Height_Growth => B.Fill);

               B.Begin_Row
                 (V.Layout, Spacing => M.Space_S, Align => B.Align_Center,
                  Width_Growth => B.Fill);
                  B.Add_Icon (V.Layout, Medium_Slot (Icon_Spectrum), Edge => 24);
                  B.Add_Label (V.Layout, "Channel Console", B.Heading_Text, Fill => True);
                  if V.Model.Clip_Latched then
                     B.Add_Badge (V.Layout, "Clipping", B.Badge_Danger);
                  end if;
                  B.Add_Context_Help
                    (V.Layout, B.Widget_Id (ID_HELP_MIXER),
                     Title => "Live Mixer & Gain Staging",
                     Text  => "4-channel live fader console with peak metering." & ASCII.LF
                              & "Drag a fader or scroll the mouse wheel over a strip to adjust gain. "
                              & "Muting silences a channel without changing its fader position; "
                              & "muted strips show an exception badge so silent channels stand out.");
               B.End_Box (V.Layout);

               --  4 Equal-Width Vertical Channel Strips
               B.Begin_Row
                 (V.Layout, Spacing => M.Space_XS, Align => B.Align_Start,
                  Width_Growth => B.Fill, Height_Growth => B.Fill);
                  for Ch_I in MM.Channel_Index loop
                     declare
                        Ch  : MM.Channel_Strip renames V.Model.Channels (Ch_I);
                        Nm  : constant String := AC.Image (Ch.Name);
                        Pct : constant String := Trim_Nat (Ch.Volume_Pct) & "%";
                     begin
                        B.Begin_Panel
                          (V.Layout,
                           Id            => ID_STRIP_PAN_BASE + B.Widget_Id (Ch_I - 1),
                           Sunken        => False,
                           Padding       => M.Space_XS,
                           Spacing       => M.Space_XS,
                           Width_Growth  => B.Fill,
                           Height_Growth => B.Fill);

                           --  Top centered percentage readout
                           B.Begin_Row
                             (V.Layout, Spacing => 0, Align => B.Align_Center,
                              Width_Growth => B.Fill);
                              B.Add_Glue (V.Layout);
                              B.Add_Label
                                (V.Layout, Pct,
                                 (if Ch.Muted then B.Muted_Text else B.Heading_Text));
                              B.Add_Glue (V.Layout);
                           B.End_Box (V.Layout);

                           --  Exception-only Muted badge (fixed height slot so all 4 faders align!)
                           if Ch.Muted then
                              B.Begin_Row
                                (V.Layout, Spacing => 0, Align => B.Align_Center,
                                 Width_Growth => B.Fill);
                                 B.Add_Glue (V.Layout);
                                 B.Add_Badge (V.Layout, "Muted", B.Badge_Danger);
                                 B.Add_Glue (V.Layout);
                              B.End_Box (V.Layout);
                           else
                              B.Add_Gap (V.Layout, M.Default_Badge_Height);
                           end if;

                           --  Expanding vertical fader + LED peak meter canvas
                           B.Add_Block
                             (V.Layout,
                              ID_STRIP_BLK_BASE + B.Widget_Id (Ch_I - 1),
                              B.Expand_Hint (Minimum => 44),
                              B.Expand_Hint (Minimum => 96));

                           --  Inline clickable CuBit Isometric mute toggle button
                           B.Begin_Row
                             (V.Layout, Spacing => 0, Align => B.Align_Center,
                              Width_Growth => B.Fill);
                              B.Add_Glue (V.Layout);
                              BR.Add_Icon_Button
                                (V.Layout, "",
                                 B.Widget_Id (ID_MUTE_BASE + Ctrls.Control_ID (Ch_I - 1)),
                                 Icon_Slot       => (if Ch.Muted
                                                     then Small_Slot (Icon_Volume_Muted)
                                                     else Small_Slot (Icon_Volume)),
                                 Icon_Size       => 16,
                                 Tone            => (if Ch.Muted
                                                     then B.Button_Normal
                                                     else B.Button_Quiet),
                                 Selected        => False,
                                 Accessible_Name => (if Ch.Muted then "Unmute " else "Mute ") & Nm);
                              B.Add_Glue (V.Layout);
                           B.End_Box (V.Layout);

                           --  Bottom centered channel name (with stock icon for Master / Mic In)
                           B.Begin_Row
                             (V.Layout, Spacing => M.Space_XS, Align => B.Align_Center,
                              Width_Growth => B.Fill);
                              B.Add_Glue (V.Layout);
                              if Ch_I = 1 then
                                 B.Add_Icon (V.Layout, Small_Slot (Icon_Headphones), Edge => 16);
                              elsif Ch_I = 2 then
                                 B.Add_Icon (V.Layout, Small_Slot (Icon_Microphone), Edge => 16);
                              end if;
                              B.Add_Label (V.Layout, Nm, B.Body_Text);
                              B.Add_Glue (V.Layout);
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);
                     end;
                  end loop;
               B.End_Box (V.Layout);
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         --  3. Quiet Status Bar with Raised Shortcut Keycaps
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Shell_Rect);

      -------------------------------------------------------------------------
      --  Render Boxes Tree & Collect Immediate-Mode Interactions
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
         Block_Input : constant Boolean := Pop_Open or else Menus.Is_Open (V.Menu_State) or else Modal_Open;
      begin
         Current_View := V'Unchecked_Access;
         if Block_Input then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Damage, Retained_Input => False, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Damage, Retained_Input => False, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Ctrls.NO_CONTROL;
      end;

      --  Split sash drag handling
      if not (Pop_Open or else Menus.Is_Open (V.Menu_State) or else Modal_Open) then
         declare
            Div : UI.Rect;
            Origin, Pos, Min_P, Max_P : Natural;
            Vert : Boolean;
            Div_Res : UI.Widget_Result;
            pragma Warnings (Off, Div_Res);
         begin
            B.Split_Info (V.Layout, B.Widget_Id (ID_SPLIT_MAIN), Div, Origin, Pos, Min_P, Max_P, Vert);
            if not UI.Is_Empty (Div) and then Max_P > Min_P then
               Div_Res := UI.State.Button (UI_St, Div, UI.State.Widget_ID (ID_SPLIT_MAIN));
               if UI.State.Is_Last_Widget_Captured (UI_St) then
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

      --  Process toolbar & transport activations from Boxes.Render
      if BR.Activated (V.Layout, B.Widget_Id (ID_CHK_MON)) then
         V.Model.Live_Monitor := not V.Model.Live_Monitor;
         Action := Action_Levels_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_CHK_HPF)) then
         V.Model.High_Pass_80 := not V.Model.High_Pass_80;
         Action := Action_Levels_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_CHK_GATE)) then
         V.Model.Noise_Gate := not V.Model.Noise_Gate;
         Action := Action_Levels_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_EXPORT)) then
         Action := Action_Export_WAV;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_REC)) then
         MM.Start_Recording (V.Model);
         Clear_Status (V);
         Action := Action_Levels_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_PAUSE)) then
         MM.Toggle_Pause (V.Model);
         Clear_Status (V);
         Action := Action_Levels_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_STOP)) then
         MM.Stop_Transport (V.Model);
         Clear_Status (V);
         Action := Action_Levels_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_PLAY)) then
         MM.Play_Selected_Take (V.Model);
         Clear_Status (V);
         Action := Action_Levels_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_RETAKE)) then
         MM.Retake_Back_5s (V.Model);
         Set_Status (V, "Punched back 5s to " & MM.Format_Time_Ds (V.Model.Elapsed_Ds));
         Action := Action_Levels_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_MARKER)) then
         MM.Add_Marker (V.Model);
         Set_Status (V, "Dropped chapter marker at " & MM.Format_Time_Ds (V.Model.Elapsed_Ds));
         Action := Action_Levels_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_DELETE)) then
         if V.Model.Selected_Take in 1 .. V.Model.Take_Count then
            MM.Delete_Selected_Take (V.Model);
            Set_Status (V, "Deleted selected take");
         else
            Set_Status (V, "No take selected");
         end if;
      end if;

      --  Register mute icon tooltips and process mute toggles
      for Ch_I in MM.Channel_Index loop
         declare
            Ch  : MM.Channel_Strip renames V.Model.Channels (Ch_I);
            Nm  : constant String := AC.Image (Ch.Name);
            MID : constant Ctrls.Control_ID := ID_MUTE_BASE + Ctrls.Control_ID (Ch_I - 1);
         begin
            TT.Set (V.Tips, MID, (if Ch.Muted then "Unmute " else "Mute ") & Nm);
            if BR.Activated (V.Layout, B.Widget_Id (MID)) then
               Ch.Muted := not Ch.Muted;
               Action := Action_Levels_Changed;
            end if;
         end;
      end loop;

      -------------------------------------------------------------------------
      --  Draw Custom Studio Canvases Inside Arranged Boxes Blocks
      -------------------------------------------------------------------------
      if Compact_H then
         V.Left_Scroll := BR.Scroll_Value_Of (V.Layout, B.Widget_Id (ID_LEFT_SCROLL));
      else
         V.Left_Scroll := 0;
      end if;
      Draw_Oscilloscope
        (V, BR.Clipped_Canvas (C, V.Layout, ID_WAVE_BLOCK),
         B.Bounds (V.Layout, ID_WAVE_BLOCK), Colors);
      Draw_Stereo_VU
        (BR.Clipped_Canvas (C, V.Layout, ID_VU_BLOCK),
         B.Bounds (V.Layout, ID_VU_BLOCK),
         V.Model.VU_L_Pct, V.Model.VU_R_Pct, V.Model.Clip_Latched, Colors);
      Draw_Takes_Table
        (V, BR.Clipped_Canvas (C, V.Layout, ID_TAKES_BLOCK),
         UI_St, Map, B.Bounds (V.Layout, ID_TAKES_BLOCK), Damage, Colors, Pop_Open);

      --  4 Vertical Faders + LED Peak Meters inside their arranged channel strip blocks
      for Ch_I in MM.Channel_Index loop
         declare
            Ch    : MM.Channel_Strip renames V.Model.Channels (Ch_I);
            Nm    : constant String := AC.Image (Ch.Name);
            Blk_R : constant UI.Rect :=
              B.Bounds (V.Layout, ID_STRIP_BLK_BASE + B.Widget_Id (Ch_I - 1));
            Mid_X : constant Natural := Blk_R.x + Blk_R.w / 2;
            Fad_W : constant Natural := 22;
            LED_W : constant Natural := 12;
            Gap_X : constant Natural := 4;
            Tot_W : constant Natural := Fad_W + Gap_X + LED_W;
            Start_X : constant Natural :=
              (if Blk_R.w > Tot_W then Blk_R.x + (Blk_R.w - Tot_W) / 2 else Blk_R.x);
            Fad_R : constant UI.Rect := (Start_X, Blk_R.y, Fad_W, Blk_R.h);
            LED_R : constant UI.Rect :=
              (Start_X + Fad_W + Gap_X, Blk_R.y,
               (if Blk_R.x + Blk_R.w > Start_X + Fad_W + Gap_X
                then Natural'Min (LED_W, Blk_R.x + Blk_R.w - (Start_X + Fad_W + Gap_X))
                else 0),
               Blk_R.h);
            Vol_V : Natural := Ch.Volume_Pct;
            Chg   : Boolean := False;
            Idle_St : UI.State.UI_State;
            pragma Unreferenced (Mid_X);
         begin
            V.Strip_Bounds (Ch_I) := B.Bounds (V.Layout, ID_STRIP_PAN_BASE + B.Widget_Id (Ch_I - 1));
            if not UI.Is_Empty (Blk_R) and then Blk_R.h >= 24 then
               if Pop_Open or else Menus.Is_Open (V.Menu_State) or else Modal_Open then
                  Draw_Accessible_Vertical_Slider
                    (C, Idle_St, Map, ID_FADER_BASE + Ctrls.Control_ID (Ch_I - 1),
                     Fad_R, Damage, Colors, 0, 100, Vol_V, Nm & " volume", Chg);
               else
                  Draw_Accessible_Vertical_Slider
                    (C, UI_St, Map, ID_FADER_BASE + Ctrls.Control_ID (Ch_I - 1),
                     Fad_R, Damage, Colors, 0, 100, Vol_V, Nm & " volume", Chg);
                  if Chg then
                     Ch.Volume_Pct := Vol_V;
                     Action := Action_Levels_Changed;
                  end if;
               end if;
               Draw_Vertical_LED_Meter (C, LED_R, Ch.Peak_Pct, Ch.Is_CCL, Ch.Muted, Colors);
            end if;
         end;
      end loop;

      -------------------------------------------------------------------------
      --  Quiet Status Bar (transient notice only; raised keycaps; format once)
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
         Lead : constant String :=
           (if V.Status_Len > 0 then V.Status_Text (1 .. V.Status_Len)
            elsif V.Model.Underruns > 0 then Trim_Nat (V.Model.Underruns) & " audio underruns"
            else "");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_R, "rec");
         SL.Add_Hint (Line, Chord_Space, "pause");
         SL.Add_Hint (Line, Chord_S, "stop");
         SL.Add_Hint (Line, Chord_M, "marker");
         SL.Add_Hint (Line, Chord_Ctrl_S, "export");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead, Line, "48 kHz Stereo");
      end;

      -------------------------------------------------------------------------
      --  Top-Layer Combo Boxes, Menu Bar, Help Modal & Tooltips
      -------------------------------------------------------------------------
      Combo.Sync_Selection (V.Input_Combo, In_Def, MM.Input_Source'Pos (V.Model.Input_Src) + 1);
      Combo.Sync_Selection (V.Output_Combo, Out_Def, MM.Output_Device'Pos (V.Model.Output_Dev) + 1);
      Combo.Draw
        (C, Map, V.Input_Combo, In_Def, ID_IN_COMBO,
         B.Bounds (V.Layout, ID_IN_SLOT), Colors,
         Focused => False, Enabled => not Modal_Open, Tips => V.Tips'Unchecked_Access);
      Combo.Draw
        (C, Map, V.Output_Combo, Out_Def, ID_OUT_COMBO,
         B.Bounds (V.Layout, ID_OUT_SLOT), Colors,
         Focused => False, Enabled => not Modal_Open, Tips => V.Tips'Unchecked_Access);
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      if Modal_Open then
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
                  when CMD_REC    => MM.Start_Recording (V.Model); Clear_Status (V); Action := Action_Levels_Changed;
                  when CMD_PAUSE  => MM.Toggle_Pause (V.Model); Clear_Status (V); Action := Action_Levels_Changed;
                  when CMD_STOP   => MM.Stop_Transport (V.Model); Clear_Status (V); Action := Action_Levels_Changed;
                  when CMD_PLAY   => MM.Play_Selected_Take (V.Model); Clear_Status (V); Action := Action_Levels_Changed;
                  when CMD_RETAKE => MM.Retake_Back_5s (V.Model); Set_Status (V, "Punched back 5s to " & MM.Format_Time_Ds (V.Model.Elapsed_Ds)); Action := Action_Levels_Changed;
                  when CMD_MARKER => MM.Add_Marker (V.Model); Set_Status (V, "Dropped chapter marker at " & MM.Format_Time_Ds (V.Model.Elapsed_Ds)); Action := Action_Levels_Changed;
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
                  Set_Status (V, "Input: " & MM.Input_Label (V.Model.Input_Src));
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
                  Set_Status (V, "Output: " & MM.Output_Label (V.Model.Output_Dev));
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
               when CMD_REC    => MM.Start_Recording (V.Model); Clear_Status (V); Action := Action_Levels_Changed;
               when CMD_PAUSE  => MM.Toggle_Pause (V.Model); Clear_Status (V); Action := Action_Levels_Changed;
               when CMD_STOP   => MM.Stop_Transport (V.Model); Clear_Status (V); Action := Action_Levels_Changed;
               when CMD_PLAY   => MM.Play_Selected_Take (V.Model); Clear_Status (V); Action := Action_Levels_Changed;
               when CMD_RETAKE => MM.Retake_Back_5s (V.Model); Set_Status (V, "Punched back 5s to " & MM.Format_Time_Ds (V.Model.Elapsed_Ds)); Action := Action_Levels_Changed;
               when CMD_MARKER => MM.Add_Marker (V.Model); Set_Status (V, "Dropped chapter marker at " & MM.Format_Time_Ds (V.Model.Elapsed_Ds)); Action := Action_Levels_Changed;
               when others     => null;
            end case;
            Handled := True;
            return;
         end if;
      end;

      if Ctrl and then Key = Keys.S then
         Action := Action_Export_WAV; Handled := True;
      elsif Key = Keys.R and then not Ctrl then
         MM.Start_Recording (V.Model); Clear_Status (V);
         Handled := True; Action := Action_Levels_Changed;
      elsif Key = Keys.Space and then not Ctrl then
         MM.Toggle_Pause (V.Model); Clear_Status (V);
         Handled := True; Action := Action_Levels_Changed;
      elsif Key = Keys.S and then not Ctrl then
         MM.Stop_Transport (V.Model); Clear_Status (V);
         Handled := True; Action := Action_Levels_Changed;
      elsif Key = Keys.P and then not Ctrl then
         MM.Play_Selected_Take (V.Model); Clear_Status (V);
         Handled := True; Action := Action_Levels_Changed;
      elsif Key = Keys.M and then not Ctrl then
         MM.Add_Marker (V.Model);
         Set_Status (V, "Dropped chapter marker at " & MM.Format_Time_Ds (V.Model.Elapsed_Ds));
         Handled := True; Action := Action_Levels_Changed;
      elsif Key = Keys.Backspace and then not Ctrl then
         MM.Retake_Back_5s (V.Model);
         Set_Status (V, "Punched back 5s to " & MM.Format_Time_Ds (V.Model.Elapsed_Ds));
         Handled := True; Action := Action_Levels_Changed;
      elsif Key = Keys.Up and then not Ctrl and then V.Model.Take_Count > 0 then
         if V.Model.Selected_Take > 1 then
            V.Model.Selected_Take := V.Model.Selected_Take - 1;
            Handled := True;
         end if;
      elsif Key = Keys.Down and then not Ctrl and then V.Model.Take_Count > 0 then
         if V.Model.Selected_Take < V.Model.Take_Count then
            V.Model.Selected_Take := V.Model.Selected_Take + 1;
            Handled := True;
         end if;
      end if;
   end Handle_Key;

   procedure Handle_Wheel
     (V           : in out View_State;
      X, Y        : Natural;
      Wheel_Delta : Integer;
      Handled     : out Boolean;
      Action      : out Host_Action)
   is
      Step : constant Natural := 5;
   begin
      Handled := False;
      Action := Action_None;
      if Wheel_Delta = 0 then
         return;
      end if;
      for Ch_I in MM.Channel_Index loop
         if UI.Point_In_Rect (X, Y, V.Strip_Bounds (Ch_I)) then
            declare
               Ch : MM.Channel_Strip renames V.Model.Channels (Ch_I);
            begin
               if Wheel_Delta > 0 then
                  Ch.Volume_Pct := Natural'Min (100, Ch.Volume_Pct + Step);
               elsif Ch.Volume_Pct > Step then
                  Ch.Volume_Pct := Ch.Volume_Pct - Step;
               else
                  Ch.Volume_Pct := 0;
               end if;
               Handled := True;
               Action := Action_Levels_Changed;
               return;
            end;
         end if;
      end loop;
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
end Mixer_View;
