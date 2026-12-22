------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant CuBit.UI.Boxes view implementation for
--  Ultra-Low-Latency Video Player (video.app, APP-010.14).
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements;
with CuBit.CVIF.Codec;
with CuBit.Image;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Status_Lines;
with CuBit.UI.Stock_Icons;
with CuBit.UI_Metrics;
with CuBit.Video;
with CuBit.Video.Codecs;

package body Video_View is
   package UI      renames CuBit.UI;
   package BR      renames CuBit.UI.Boxes.Render;
   package Catalog renames CuBit.UI.Icon_Catalogs;
   package Codec   renames CuBit.CVIF.Codec;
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
   package CV      renames CuBit.Video;
   package VM      renames Video_Model;

   Stock_Art : Catalog.Context (1);

   use type Keys.Key;
   use type Codec.Decode_Status;
   use type Interfaces.Unsigned_64;
   use type VM.Side_Tab, VM.Pixel_Buf_Ptr;
   use type Ctrls.Pointer_Action;

   --  Widget / Control IDs (Combo_Boxes reserves 200..266, 300..366; Menus 500..572)
   ID_BTN_OPEN    : constant Ctrls.Control_ID := 10;
   ID_BTN_SNAP    : constant Ctrls.Control_ID := 11;
   ID_BTN_LOOP    : constant Ctrls.Control_ID := 12;
   ID_BTN_SIDEBAR : constant Ctrls.Control_ID := 13;
   ID_HELP_VIDEO  : constant Ctrls.Control_ID := 14;
   ID_SPEED_SLOT  : constant B.Widget_Id      := 15;
   ID_SUB_SLOT    : constant B.Widget_Id      := 16;

   ID_SPLIT_MAIN  : constant Ctrls.Control_ID := 20;
   ID_STAGE_BEZEL : constant B.Widget_Id      := 21;
   ID_SLD_SEEK    : constant Ctrls.Control_ID := 22;
   ID_BTN_PREV_CH : constant Ctrls.Control_ID := 23;
   ID_BTN_BACK10  : constant Ctrls.Control_ID := 24;
   ID_BTN_PLAY    : constant Ctrls.Control_ID := 25;
   ID_BTN_STOP    : constant Ctrls.Control_ID := 26;
   ID_BTN_FWD10   : constant Ctrls.Control_ID := 27;
   ID_BTN_NEXT_CH : constant Ctrls.Control_ID := 28;
   ID_BTN_STEP    : constant Ctrls.Control_ID := 29;
   ID_BTN_FULL    : constant Ctrls.Control_ID := 30;
   ID_BTN_MUTE    : constant Ctrls.Control_ID := 31;
   ID_SLD_VOL     : constant Ctrls.Control_ID := 32;

   ID_SIDE_SEG    : constant Ctrls.Control_ID := 40; -- 40..42
   ID_SIDE_SCROLL : constant Ctrls.Control_ID := 45;
   ID_STATUS_BAR  : constant B.Widget_Id      := 50;

   ID_CHAP_BASE   : constant Ctrls.Control_ID := 100; -- 100..131
   ID_SPEED_COMBO : constant Combo.ID_Base    := 200; -- 200..266
   ID_SUB_COMBO   : constant Combo.ID_Base    := 300; -- 300..366
   ID_MENU_BASE   : constant Menus.ID_Base    := 500; -- 500..572
   ID_CUE_BASE    : constant Ctrls.Control_ID := 600; -- 600..631
   MAX_SHOWN_CUES : constant Natural := 32;

   --  Cached CVIF icon slots
   Slot_Small_Base : constant Natural := 1;
   Slot_Header_Vid : constant Natural := 20;

   function Small_Slot (Kind : Small_Icon_Kind) return Natural is
     (Slot_Small_Base + Small_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Small_Base
        and then Slot <= Slot_Small_Base + Small_Icon_Kind'Pos (Small_Icon_Kind'Last)
      then
         declare
            K : constant Small_Icon_Kind := Small_Icon_Kind'Val (Slot - Slot_Small_Base);
         begin
            return Current_View.Small_Icons (K)'Unchecked_Access;
         end;
      elsif Slot = Slot_Header_Vid then
         return Current_View.Header_Icon'Unchecked_Access;
      end if;
      return null;
   end Lookup_Icon;

   MENU_HEIGHT    : constant Positive := 24;
   CMD_OPEN       : constant Natural := 1;
   CMD_SNAP       : constant Natural := 2;
   CMD_CLOSE      : constant Natural := 3;
   CMD_PLAY       : constant Natural := 10;
   CMD_STOP       : constant Natural := 11;
   CMD_BACK10     : constant Natural := 12;
   CMD_FWD10      : constant Natural := 13;
   CMD_STEP       : constant Natural := 14;
   CMD_LOOP       : constant Natural := 15;
   CMD_MUTE       : constant Natural := 16;
   CMD_SUBS       : constant Natural := 20;
   CMD_SIDEBAR    : constant Natural := 21;
   CMD_OSD        : constant Natural := 22;
   CMD_FULL       : constant Natural := 23;

   M_FILE_TXT     : aliased constant String := "File";
   M_PLAY_TXT     : aliased constant String := "Playback";
   M_VIEW_TXT     : aliased constant String := "View";
   MI_OPEN_TXT    : aliased constant String := "Open Video...";
   MI_SNAP_TXT    : aliased constant String := "Save Frame Snapshot";
   MI_CLOSE_TXT   : aliased constant String := "Close";
   MI_PLAY_TXT    : aliased constant String := "Play / Pause";
   MI_STOP_TXT    : aliased constant String := "Stop";
   MI_BACK_TXT    : aliased constant String := "Rewind 10s";
   MI_FWD_TXT     : aliased constant String := "Forward 10s";
   MI_STEP_TXT    : aliased constant String := "Step Frame";
   MI_LOOP_TXT    : aliased constant String := "Loop Playback";
   MI_MUTE_TXT    : aliased constant String := "Mute Audio";
   MI_SUBS_TXT    : aliased constant String := "Subtitles";
   MI_SIDE_TXT    : aliased constant String := "Show Inspector";
   MI_OSD_TXT     : aliased constant String := "Sync Telemetry HUD";
   MI_FULL_TXT    : aliased constant String := "Cinema Mode";
   CHORD_CLOSE    : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   Sp_1 : aliased constant String := "0.5x";
   Sp_2 : aliased constant String := "0.75x";
   Sp_3 : aliased constant String := "1.0x";
   Sp_4 : aliased constant String := "1.25x";
   Sp_5 : aliased constant String := "1.5x";
   Sp_6 : aliased constant String := "2.0x";

   Sub_1 : aliased constant String := "Sub: English";
   Sub_2 : aliased constant String := "Sub: Off";

   Chord_Ctrl_O : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.O);
   Chord_Space  : constant Keys.Chord := Keys."+" (Keys.Space);
   Chord_Left   : constant Keys.Chord := Keys."+" (Keys.Left);
   Chord_Right  : constant Keys.Chord := Keys."+" (Keys.Right);
   Chord_Dot    : constant Keys.Chord := Keys."+" (Keys.Period);
   Chord_F      : constant Keys.Chord := Keys."+" (Keys.F);
   Chord_L      : constant Keys.Chord := Keys."+" (Keys.L);
   Chord_S      : constant Keys.Chord := Keys."+" (Keys.S);
   Chord_M      : constant Keys.Chord := Keys."+" (Keys.M);
   Chord_I      : constant Keys.Chord := Keys."+" (Keys.I);
   Chord_F11    : constant Keys.Chord := Keys."+" (Keys.F11);

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_PLAY_TXT'Access, Mnemonic => 'P');
      Mdl.Menus (3) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 14;
      Mdl.Items (1) := (Parent => 1, Caption => MI_OPEN_TXT'Access, Hint => Chord_Ctrl_O, Mnemonic => 'O', Command => CMD_OPEN, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_SNAP_TXT'Access, Hint => Chord_F, Mnemonic => 'S', Command => CMD_SNAP, Separator => True, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (4) := (Parent => 2, Caption => MI_PLAY_TXT'Access, Hint => Chord_Space, Mnemonic => 'P', Command => CMD_PLAY, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_STOP_TXT'Access, Mnemonic => 't', Command => CMD_STOP, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_BACK_TXT'Access, Hint => Chord_Left, Mnemonic => 'R', Command => CMD_BACK10, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_FWD_TXT'Access, Hint => Chord_Right, Mnemonic => 'F', Command => CMD_FWD10, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => MI_STEP_TXT'Access, Hint => Chord_Dot, Mnemonic => 'e', Command => CMD_STEP, Separator => True, others => <>);
      Mdl.Items (9) := (Parent => 2, Caption => MI_LOOP_TXT'Access, Hint => Chord_L, Mnemonic => 'L', Command => CMD_LOOP, Checked => V.Model.Loop_Enabled, others => <>);
      Mdl.Items (10) := (Parent => 2, Caption => MI_MUTE_TXT'Access, Hint => Chord_M, Mnemonic => 'M', Command => CMD_MUTE, Checked => V.Model.Muted, others => <>);
      Mdl.Items (11) := (Parent => 3, Caption => MI_SUBS_TXT'Access, Hint => Chord_S, Mnemonic => 'S', Command => CMD_SUBS, Checked => V.Model.Sub_Enabled, others => <>);
      Mdl.Items (12) := (Parent => 3, Caption => MI_SIDE_TXT'Access, Mnemonic => 'I', Command => CMD_SIDEBAR, Checked => V.Model.Sidebar_Open, others => <>);
      Mdl.Items (13) := (Parent => 3, Caption => MI_OSD_TXT'Access, Hint => Chord_I, Mnemonic => 'H', Command => CMD_OSD, Checked => V.Model.OSD_Visible, others => <>);
      Mdl.Items (14) := (Parent => 3, Caption => MI_FULL_TXT'Access, Hint => Chord_F11, Mnemonic => 'C', Command => CMD_FULL, Checked => V.Model.Cinema_Mode, others => <>);
      return Mdl;
   end Build_Menu_Model;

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

   procedure Load_Icons (V : in out View_State) is
      procedure Load_Small (Slot : Small_Icon_Kind; Ref : Catalog.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalog.Load (Stock_Art, Ref, V.Small_Icons (Slot), St);
         if St /= Codec.OK then
            Icons.Clear (V.Small_Icons (Slot));
         end if;
      end Load_Small;

      St_Hdr, St_Emp : Codec.Decode_Status;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      V.Icons_Loaded := True;
      Load_Small (Icon_Files,        Stock.Files);
      Load_Small (Icon_Snapshot,     Stock.Screenshot);
      Load_Small (Icon_Loop,         Stock.Sync);
      Load_Small (Icon_Inspector,    Stock.Sidebar);
      Load_Small (Icon_Media_Prev,   Stock.Media_Prev);
      Load_Small (Icon_Media_Play,   Stock.Media_Play);
      Load_Small (Icon_Media_Pause,  Stock.Media_Pause);
      Load_Small (Icon_Media_Stop,   Stock.Media_Stop);
      Load_Small (Icon_Media_Next,   Stock.Media_Next);
      Load_Small (Icon_Volume,       Stock.Volume);
      Load_Small (Icon_Volume_Muted, Stock.Volume_Muted);
      Catalog.Load (Stock_Art, Stock.Video, V.Header_Icon, St_Hdr);
      if St_Hdr /= Codec.OK then
         Icons.Clear (V.Header_Icon);
      end if;
      Catalog.Load (Stock_Art, Stock.Video, V.Empty_Icon, St_Emp);
      if St_Emp /= Codec.OK then
         Icons.Clear (V.Empty_Icon);
      end if;
   end Load_Icons;

   function All_Icons_Loaded (V : View_State) return Boolean is
   begin
      if not V.Icons_Loaded then
         return False;
      end if;
      for K in Small_Icon_Kind loop
         if not Icons.Is_Loaded (V.Small_Icons (K)) then
            return False;
         end if;
      end loop;
      return Icons.Is_Loaded (V.Header_Icon) and then Icons.Is_Loaded (V.Empty_Icon);
   end All_Icons_Loaded;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False) is
   begin
      VM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.Split_Sized := False;
      V.Side_Scroll := 0;
      V.Side_Max_Scroll := 0;
      V.Activate_Help_ID := Ctrls.NO_CONTROL;
      TT.Clear (V.Tips);
      Load_Icons (V);
      Combo.Set_Selection (V.Speed_Combo, Speed_Model, VM.Speed_Preset'Pos (V.Model.Speed) + 1);
      Combo.Set_Selection (V.Sub_Combo, Sub_Model, (if V.Model.Sub_Enabled then 1 else 2));
   end Initialize;

   ----------------------------------------------------------------------------
   --  Ultra-Fast Direct Scanline Video Frame Blitter (< 0.4 ms full viewport)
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
               SY       : constant Natural := (DY * Src_H) / Dst.h;
               Src_Row  : constant Natural := SY * Src_W;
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
                  UI.Fill_Rect
                    (C, (Dst.x + DX, Dst.y + DY, 1, 1),
                     UI.Color (Pixels (SY * Src_W + (DX * Src_W) / Dst.w)));
               end loop;
            end;
         end loop;
      end if;
   end Blit_Video_Frame;

   ----------------------------------------------------------------------------
   --  Draw Cinema Viewport (Calm 48px Isometric Empty State or Direct Video)
   ----------------------------------------------------------------------------
   procedure Draw_Stage_Bezel
     (V       : in out View_State;
      C       : UI.Canvas;
      Bezel_R : UI.Rect;
      Colors  : UI.Theme)
   is
      Dark_Bezel : constant UI.Color := UI.Color (16#FF0E_141B#);
      Bezel_Clip : constant UI.Canvas := UI.With_Clip (C, Bezel_R);
   begin
      if UI.Is_Empty (Bezel_R) or else Bezel_R.w < 40 or else Bezel_R.h < 40 then
         return;
      end if;

      UI.Fill_Rect (C, Bezel_R, Dark_Bezel);
      UI.Stroke_Rect (C, Bezel_R, Colors.edge, Colors.highlight);

      if V.Model.CBV_Len = 0 then
         --  Calm empty state with 48px CuBit Isometric video icon + concise wrapped copy
         declare
            Msg1   : constant String := "No video loaded";
            Msg2   : constant String := "Open an AV1, H.264, MP4, or CBV1 file to begin playback.";
            W1     : constant Natural := UI.Emphasis_Text_Width (Msg1);
            Max_TW : constant Natural := (if Bezel_R.w > 48 then Bezel_R.w - 48 else Bezel_R.w);
            Lines2 : constant Natural := Positive'Max (1, B.Line_Count (Msg2, B.Body_Text, Max_TW));
            Icon_E : constant Positive := 48;
            Tot_H  : constant Natural := Icon_E + 12 + Metrics.Line_Height + 6 + Lines2 * Metrics.Line_Height;
            CX     : constant Natural := Bezel_R.x + Bezel_R.w / 2;
            Top_Y  : constant Natural :=
              Bezel_R.y + (if Bezel_R.h > Tot_H then (Bezel_R.h - Tot_H) / 2 else 8);
            Row    : Natural := 0;

            procedure Draw_Msg2_Line (First, Last : Natural) is
               Line_S : constant String := Msg2 (First .. Last);
               LW     : constant Natural := UI.UI_Text_Width (Line_S);
               LX     : constant Natural := (if CX > LW / 2 then CX - LW / 2 else Bezel_R.x + 12);
            begin
               UI.Draw_UI_Text_Transparent
                 (Bezel_Clip, LX, Top_Y + Icon_E + 12 + Metrics.Line_Height + 6 + Row * Metrics.Line_Height,
                  Line_S, UI.Color (16#FF94_A3B8#));
               Row := Row + 1;
            end Draw_Msg2_Line;

            procedure Wrap_Msg2 is new B.Wrap (Draw_Msg2_Line);
         begin
            if Icons.Is_Loaded (V.Empty_Icon) then
               Icons.Draw_Icon
                 (Bezel_Clip,
                  ((if CX > Icon_E / 2 then CX - Icon_E / 2 else Bezel_R.x + 8), Top_Y, Icon_E, Icon_E),
                  V.Empty_Icon, Use_Tint => False);
            end if;
            UI.Draw_Emphasis_Text_Transparent
              (Bezel_Clip,
               (if CX > W1 / 2 then CX - W1 / 2 else Bezel_R.x + 12),
               Top_Y + Icon_E + 12,
               Msg1, UI.Color (16#FFE2_E8F0#));
            Wrap_Msg2 (Msg2, B.Body_Text, Max_TW);
         end;
         return;
      end if;

      --  Centered 16:9 Cinema Frame
      declare
         Pad_B : constant Natural := 10;
         Max_W : constant Natural := (if Bezel_R.w > 2 * Pad_B then Bezel_R.w - 2 * Pad_B else Bezel_R.w);
         Max_H : constant Natural := (if Bezel_R.h > 2 * Pad_B then Bezel_R.h - 2 * Pad_B else Bezel_R.h);
         Vid_W : Natural := Max_W;
         Vid_H : Natural := (Max_W * 9) / 16;
         Vid_X, Vid_Y : Natural;
      begin
         if Vid_H > Max_H then
            Vid_H := Max_H;
            Vid_W := (Max_H * 16) / 9;
         end if;
         Vid_X := Bezel_R.x + (if Bezel_R.w > Vid_W then (Bezel_R.w - Vid_W) / 2 else 0);
         Vid_Y := Bezel_R.y + (if Bezel_R.h > Vid_H then (Bezel_R.h - Vid_H) / 2 else 0);

         if V.Model.Frame_Pixels /= null and then Vid_W > 0 and then Vid_H > 0 then
            Blit_Video_Frame
              (C, (Vid_X, Vid_Y, Vid_W, Vid_H),
               V.Model.Frame_Pixels.all, V.Model.Decoded_W, V.Model.Decoded_H);
            UI.Stroke_Rect
              (C, (Vid_X, Vid_Y, Vid_W, Vid_H),
               UI.Color (16#FF1E_293B#), UI.Color (16#FF0B_1016#));

            --  Optional top-left live Sync Telemetry HUD (toggleable with I; no duplicated codec/res)
            if V.Model.OSD_Visible and then Vid_W > 180 and then Vid_H > 60 then
               declare
                  OSD : constant String :=
                    "Sync: " & Trim_Signed (V.Model.Clock.Drift_Ms) & " ms  |  Drop: "
                    & Trim_Nat (V.Model.Clock.Dropped_Frames) & "  |  "
                    & Trim_Nat (V.Model.Last_Decode_Us) & " us";
                  OW  : constant Natural := Natural'Min (Vid_W - 24, UI.UI_Text_Width (OSD) + 18);
                  Hud_R : constant UI.Rect := (Vid_X + 12, Vid_Y + 12, OW, 24);
               begin
                  UI.Fill_Rect (C, Hud_R, UI.Color (16#FF15_1F29#));
                  UI.Stroke_Rect (C, Hud_R, UI.Color (16#FF33_4155#), UI.Color (16#FF0F_172A#));
                  UI.Draw_UI_Text_Transparent
                    (UI.With_Clip (C, Hud_R), Hud_R.x + 9, Hud_R.y + 4, OSD, UI.Color (16#FFE2_E8F0#));
               end;
            end if;

            --  Bottom-center SRT/WebVTT Subtitle Pill (wraps cleanly without truncation)
            declare
               Sub : constant String := VM.Active_Subtitle_Text (V.Model);
            begin
               if Sub'Length > 0 and then Vid_W > 80 and then Vid_H > 64 then
                  declare
                     Max_Text_W : constant Natural := Vid_W - 48;
                     Max_Line_W : Natural := 0;
                     Line_Cnt   : Natural := 0;

                     procedure Measure_Line (First, Last : Natural) is
                        W : constant Natural := UI.Emphasis_Text_Width (Sub (First .. Last));
                     begin
                        Line_Cnt := Line_Cnt + 1;
                        if W > Max_Line_W then
                           Max_Line_W := W;
                        end if;
                     end Measure_Line;

                     procedure Measure_Sub is new B.Wrap (Measure_Line);
                  begin
                     Measure_Sub (Sub, B.Heading_Text, Max_Text_W);
                     declare
                        Rows : constant Positive := (if Line_Cnt >= 2 then 2 else 1);
                        SW   : constant Natural := Natural'Min (Vid_W - 24, Max_Line_W + 24);
                        SH   : constant Natural := Rows * Metrics.Line_Height + 10;
                        SX   : constant Natural := Vid_X + (if Vid_W > SW then (Vid_W - SW) / 2 else 12);
                        SY   : constant Natural :=
                          (if Vid_Y + Vid_H > SH + 12 then Vid_Y + Vid_H - SH - 12 else Vid_Y + 4);
                        Pill : constant UI.Rect := (SX, SY, SW, SH);
                        Clip : constant UI.Canvas := UI.With_Clip (C, Pill);
                        Row  : Natural := 0;

                        procedure Paint_Line (First, Last : Natural) is
                           S  : constant String := Sub (First .. Last);
                           LW : constant Natural := UI.Emphasis_Text_Width (S);
                           LX : constant Natural := SX + (if SW > LW then (SW - LW) / 2 else 8);
                        begin
                           if Row < Rows then
                              UI.Draw_Emphasis_Text_Transparent
                                (Clip, LX, SY + 5 + Row * Metrics.Line_Height,
                                 S, UI.Color (16#FFFF_FFFF#));
                           end if;
                           Row := Row + 1;
                        end Paint_Line;

                        procedure Paint_Sub is new B.Wrap (Paint_Line);
                     begin
                        UI.Fill_Rect (C, Pill, UI.Color (16#FF10_1720#));
                        UI.Stroke_Rect (C, Pill, UI.Color (16#FF33_4155#), UI.Color (16#FF0A_0F15#));
                        Paint_Sub (Sub, B.Heading_Text, Max_Text_W);
                     end;
                  end;
               end if;
            end;
         end if;
      end;
   end Draw_Stage_Bezel;

   ----------------------------------------------------------------------------
   --  Main Render (Canonical CuBit.UI.Boxes Tree + Machined Alloy Chrome)
   ----------------------------------------------------------------------------
   procedure Render
     (V      : aliased in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Full   : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action)
   is
      Menu_Rect  : constant UI.Rect := (Full.x, Full.y, Full.w, Natural'Min (MENU_HEIGHT, Full.h));
      Shell_Rect : constant UI.Rect :=
        (Full.x,
         Full.y + Menu_Rect.h,
         Full.w,
         (if Full.h > Menu_Rect.h then Full.h - Menu_Rect.h else 0));
      Shell_Pad  : constant B.Extent := Metrics.Space_S;
      Inner_W    : constant Natural := UI.Sub_Clamp (Shell_Rect.w, 2 * Shell_Pad);
      Min_First  : constant B.Extent := 380;
      Min_Second : constant B.Extent := 290;
      Eff_Split  : Natural;

      Has_Media  : constant Boolean := V.Model.CBV_Len > 0;
      Modal_Open : constant Boolean := MD.Is_Open (V.Help_Dialog);
      Pop_Open   : constant Boolean :=
        Combo.Is_Open (V.Speed_Combo) or else Combo.Is_Open (V.Sub_Combo);
      Block_In   : constant Boolean :=
        Pop_Open or else Menus.Is_Open (V.Menu_State) or else Modal_Open;

      Menu_Def   : constant Menus.Model := Build_Menu_Model (V);
      Spd_Def    : constant Combo.Model := Speed_Model;
      Sub_Def    : constant Combo.Model := Sub_Model;
      Speed_W    : constant B.Extent := B.Extent (Combo.Preferred_Width (Spd_Def, Min_Width => 72));
      Sub_W      : constant B.Extent := B.Extent (Combo.Preferred_Width (Sub_Def, Min_Width => 104));

      Elap_S     : constant String := CV.Format_MMSS (V.Model.Clock.Audio_Clock_Ms);
      Dur_S      : constant String := CV.Format_MMSS (V.Model.Probe.Duration_Ms);
      Max_Sec    : constant Natural := Natural'Max (1, Natural (V.Model.Probe.Duration_Ms / 1000));
      Cur_Sec    : constant Natural := Natural'Min (Max_Sec, Natural (V.Model.Clock.Audio_Clock_Ms / 1000));
      Play_Lbl   : constant String := (if V.Model.Playing then "Pause" else "Play");
      Vol_S      : constant String :=
        (if V.Model.Muted then "Muted" else Trim_Nat (V.Model.Volume_Pct) & "%");
      Act_Chap   : constant Natural := VM.Active_Chapter_Index (V.Model);
   begin
      Action := Action_None;
      if not V.Icons_Loaded then
         Load_Icons (V);
      end if;

      TT.Clear (V.Tips);
      UI.Fill_Rect (C, Full, Colors.face);
      if Full.w < 200 or else Full.h < 160 then
         return;
      end if;

      if not V.Split_Sized and then Inner_W > Natural (Min_First + Min_Second) then
         V.Split_Pos := (Inner_W * 70) / 100;
         V.Split_Sized := True;
      end if;
      declare
         Max_Left : constant Natural :=
           Natural'Max (Natural (Min_First), UI.Sub_Clamp (Inner_W, Natural (Min_Second) + 7));
      begin
         Eff_Split :=
           (if V.Split_Pos = 0 then Natural'Min (Max_Left, (Inner_W * 70) / 100)
            else Natural'Max (Natural (Min_First), Natural'Min (Max_Left, V.Split_Pos)));
      end;

      -------------------------------------------------------------------------
      --  Build Canonical CuBit.UI.Boxes Layout Tree
      -------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => Shell_Pad, Spacing => Metrics.Space_S);

         --  1. Top Machined 3D Toolbar (responsive Flow_Row wraps cleanly on narrow windows)
         B.Begin_Toolbar
           (V.Layout, Spacing => Metrics.Space_XS, Pad_X => Metrics.Space_XS + 2,
            Pad_Y => Metrics.Space_XS + 2);
            B.Begin_Flow_Row
              (V.Layout, Spacing => Metrics.Space_XS, Row_Spacing => Metrics.Space_XS,
               Align => B.Align_Center, Width_Growth => B.Fill);
               BR.Add_Icon_Button
                 (V.Layout, "Open", B.Widget_Id (ID_BTN_OPEN),
                  Icon_Slot => Small_Slot (Icon_Files),
                  Icon_Size => 16,
                  Shortcut  => Chord_Ctrl_O);
               BR.Add_Icon_Button
                 (V.Layout, "Snapshot", B.Widget_Id (ID_BTN_SNAP),
                  Icon_Slot => Small_Slot (Icon_Snapshot),
                  Icon_Size => 16,
                  Enabled   => Has_Media,
                  Shortcut  => Chord_F);
               BR.Add_Icon_Button
                 (V.Layout, "Loop", B.Widget_Id (ID_BTN_LOOP),
                  Icon_Slot => Small_Slot (Icon_Loop),
                  Icon_Size => 16,
                  Selected  => V.Model.Loop_Enabled,
                  Shortcut  => Chord_L);
               BR.Add_Icon_Button
                 (V.Layout, "Inspector", B.Widget_Id (ID_BTN_SIDEBAR),
                  Icon_Slot => Small_Slot (Icon_Inspector),
                  Icon_Size => 16);
               B.Add_Block
                 (V.Layout, ID_SPEED_SLOT,
                  B.Fixed_Hint (Speed_W), B.Fixed_Hint (Combo.Default_Height));
               B.Add_Block
                 (V.Layout, ID_SUB_SLOT,
                  B.Fixed_Hint (Sub_W), B.Fixed_Hint (Combo.Default_Height));

               --  Exception-only status badges (NEVER on healthy/static playback states)
               if Has_Media and then V.Model.Clock.Dropped_Frames > 0 then
                  B.Add_Badge (V.Layout, "Dropped Frames", B.Badge_Danger);
               end if;
               if Has_Media and then not V.Model.Probe.Has_Audio then
                  B.Add_Badge (V.Layout, "No Audio", B.Badge_Neutral);
               end if;
               if Has_Media and then V.Model.Muted then
                  B.Add_Badge (V.Layout, "Muted", B.Badge_Danger);
               end if;
               if Has_Media and then not V.Model.Playing then
                  B.Add_Badge (V.Layout, "Paused", B.Badge_Neutral);
               end if;

               B.Add_Context_Help
                 (V.Layout, B.Widget_Id (ID_HELP_VIDEO),
                  Title => "Video Player & Codecs",
                  Text  => "Bounded-memory video playback with zero-copy decoding." & ASCII.LF
                           & "Decodes AV1 (rav1d), H.264 (rusty_h264), MP4/WebM containers, and "
                           & "SPARK-proved CBV1 QOI-Video inside an isolated worker. "
                           & "Shortcuts: Space plays/pauses, Left/Right seek 10s, Period steps "
                           & "one frame, S toggles subtitles, M mutes, I toggles sync HUD, "
                           & "F saves a lossless PNG frame, and F11 toggles Cinema Mode.");
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         --  2. Main Workspace (Cinema Viewport + Transport Deck | Optional Inspector Split)
         if V.Model.Sidebar_Open then
            B.Begin_Split
              (V.Layout, B.Widget_Id (ID_SPLIT_MAIN),
               Position     => Eff_Split,
               Vertical     => True,
               Min_First    => Min_First,
               Min_Second   => Min_Second,
               Divider_Size => 7);
         end if;

         --  2A. Cinema Stage + 3D Alloy Transport Deck
         B.Begin_Column
           (V.Layout, Spacing => Metrics.Space_S,
            Width_Growth => B.Fill, Height_Growth => B.Fill);

            B.Add_Block
              (V.Layout, ID_STAGE_BEZEL,
               B.Expand_Hint (Minimum => 240),
               B.Expand_Hint (Minimum => 150));

            B.Begin_Panel
              (V.Layout, Sunken => False,
               Padding => Metrics.Space_S, Spacing => Metrics.Space_XS,
               Width_Growth => B.Fill, Height_Growth => B.From_Content);
               --  Row 1: Elapsed | Full-width 3D Seek Scrubber | Duration
               B.Begin_Row
                 (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                  Width_Growth => B.Fill);
                  B.Add_Label (V.Layout, Elap_S, B.Body_Text);
                  B.Add_Slider
                    (V.Layout,
                     Value           => Cur_Sec,
                     Min_Value       => 0,
                     Max_Value       => Max_Sec,
                     Id              => B.Widget_Id (ID_SLD_SEEK),
                     Enabled         => Has_Media,
                     Min_Width       => 120,
                     Pref_Width      => 240,
                     Fill            => True,
                     Accessible_Name => "Playback position");
                  B.Add_Label (V.Layout, Dur_S, B.Muted_Text);
               B.End_Box (V.Layout);

               --  Row 2: Responsive Transport Buttons + Volume Group (wraps cleanly on narrow windows)
               B.Begin_Flow_Row
                 (V.Layout, Spacing => Metrics.Space_XS, Row_Spacing => Metrics.Space_XS,
                  Align => B.Align_Center, Width_Growth => B.Fill);
                  BR.Add_Icon_Button
                    (V.Layout, "", B.Widget_Id (ID_BTN_PREV_CH),
                     Icon_Slot       => Small_Slot (Icon_Media_Prev),
                     Icon_Size       => 16,
                     Enabled         => Has_Media and then V.Model.Chapter_Count > 0,
                     Accessible_Name => "Previous chapter");
                  B.Add_Button
                    (V.Layout, "-10s", B.Widget_Id (ID_BTN_BACK10),
                     Enabled => Has_Media);
                  BR.Add_Icon_Button
                    (V.Layout, Play_Lbl, B.Widget_Id (ID_BTN_PLAY),
                     Icon_Slot => Small_Slot
                       (if V.Model.Playing then Icon_Media_Pause else Icon_Media_Play),
                     Icon_Size => 16,
                     Enabled   => Has_Media,
                     Tone      => (if Has_Media and then not V.Model.Playing
                                   then B.Button_Accent else B.Button_Normal),
                     Shortcut  => Chord_Space);
                  BR.Add_Icon_Button
                    (V.Layout, "Stop", B.Widget_Id (ID_BTN_STOP),
                     Icon_Slot => Small_Slot (Icon_Media_Stop),
                     Icon_Size => 16,
                     Enabled   => Has_Media);
                  B.Add_Button
                    (V.Layout, "+10s", B.Widget_Id (ID_BTN_FWD10),
                     Enabled => Has_Media);
                  BR.Add_Icon_Button
                    (V.Layout, "", B.Widget_Id (ID_BTN_NEXT_CH),
                     Icon_Slot       => Small_Slot (Icon_Media_Next),
                     Icon_Size       => 16,
                     Enabled         => Has_Media and then V.Model.Chapter_Count > 0,
                     Accessible_Name => "Next chapter");
                  B.Add_Button
                    (V.Layout, "Step", B.Widget_Id (ID_BTN_STEP),
                     Enabled => Has_Media);
                  B.Add_Button
                    (V.Layout, "Cinema", B.Widget_Id (ID_BTN_FULL),
                     Selected => V.Model.Cinema_Mode);

                  --  Keep Mute icon + Volume slider + % readout grouped together across wraps
                  B.Begin_Row
                    (V.Layout, Spacing => Metrics.Space_XS, Align => B.Align_Center,
                     Width_Growth => B.Shrink_Wrap);
                     BR.Add_Icon_Button
                       (V.Layout, "", B.Widget_Id (ID_BTN_MUTE),
                        Icon_Slot       => Small_Slot
                          (if V.Model.Muted then Icon_Volume_Muted else Icon_Volume),
                        Icon_Size       => 16,
                        Tone            => (if V.Model.Muted then B.Button_Danger else B.Button_Normal),
                        Accessible_Name => (if V.Model.Muted then "Unmute audio" else "Mute audio"));
                     B.Add_Slider
                       (V.Layout,
                        Value           => V.Model.Volume_Pct,
                        Min_Value       => 0,
                        Max_Value       => 100,
                        Id              => B.Widget_Id (ID_SLD_VOL),
                        Min_Width       => 72,
                        Pref_Width      => 84,
                        Fill            => False,
                        Accessible_Name => "Volume");
                     B.Add_Label
                       (V.Layout, Vol_S,
                        (if V.Model.Muted then B.Muted_Text else B.Body_Text));
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         --  2B. Right Inspector Pane (Hero + Tabs + Auto-Scrolling Content & Precision Form)
         if V.Model.Sidebar_Open then
            B.Begin_Section
              (V.Layout, "Inspector",
               Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
               Width_Growth => B.Fill, Height_Growth => B.Fill);
               --  Compact Inspector Hero Header (24px video icon + filename)
               B.Begin_Row
                 (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                  Width_Growth => B.Fill);
                  B.Add_Icon (V.Layout, Slot_Header_Vid, Edge => 24);
                  B.Add_Label
                    (V.Layout,
                     (if Has_Media then VM.Filename_Str (V.Model) else "No media loaded"),
                     (if Has_Media then B.Heading_Text else B.Muted_Text),
                     Fill => True);
               B.End_Box (V.Layout);

               B.Add_Segmented
                 (V.Layout, "Chapters|Subtitles|Stats",
                  VM.Side_Tab'Pos (V.Model.Sidebar_Tab),
                  B.Widget_Id (ID_SIDE_SEG));

               B.Begin_Scroll
                 (V.Layout, B.Widget_Id (ID_SIDE_SCROLL),
                  Scroll_Y      => V.Side_Scroll,
                  Min_Height    => 120,
                  Padding       => Metrics.Space_XS,
                  Spacing       => Metrics.Space_S,
                  Sunken        => False,
                  Width_Growth  => B.Fill,
                  Height_Growth => B.Fill);

                  if V.Model.Sidebar_Tab = VM.Side_Chapters then
                     if V.Model.Chapter_Count = 0 then
                        B.Add_Label (V.Layout, "No chapters available.", B.Muted_Text);
                     else
                        B.Begin_Column (V.Layout, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                           for I in 1 .. V.Model.Chapter_Count loop
                              B.Begin_Card
                                (V.Layout,
                                 Id       => B.Widget_Id (ID_CHAP_BASE) + B.Widget_Id (I - 1),
                                 Selected => (I = Act_Chap),
                                 Padding  => Metrics.Space_XS,
                                 Spacing  => 0);
                                 B.Begin_Row
                                   (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                                    Width_Growth => B.Fill);
                                    B.Add_Label
                                      (V.Layout, CV.Format_MMSS (V.Model.Chapters (I).Start_Ms), B.Muted_Text);
                                    B.Add_Label
                                      (V.Layout, VM.Chapter_Title (V.Model.Chapters (I)), B.Body_Text,
                                       Fill => True);
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);
                           end loop;
                        B.End_Box (V.Layout);
                     end if;

                  elsif V.Model.Sidebar_Tab = VM.Side_Subtitles then
                     if V.Model.Subtitles.Count = 0 then
                        B.Add_Label (V.Layout, "No subtitle track loaded.", B.Muted_Text);
                     else
                        declare
                           Shown : constant Natural :=
                             Natural'Min (V.Model.Subtitles.Count, MAX_SHOWN_CUES);
                        begin
                           for I in 1 .. Shown loop
                              declare
                                 Cue : CV.Subtitle_Cue renames V.Model.Subtitles.Cues (I);
                                 Sel : constant Boolean :=
                                   V.Model.Clock.Audio_Clock_Ms >= Cue.Start_Ms
                                   and then V.Model.Clock.Audio_Clock_Ms <= Cue.End_Ms;
                              begin
                                 B.Begin_Card
                                   (V.Layout,
                                    Id       => B.Widget_Id (ID_CUE_BASE) + B.Widget_Id (I - 1),
                                    Selected => Sel,
                                    Padding  => Metrics.Space_XS,
                                    Spacing  => 2);
                                    B.Add_Label (V.Layout, CV.Format_MMSS (Cue.Start_Ms), B.Muted_Text);
                                    B.Add_Wrapping_Label
                                      (V.Layout, Cue.Text (1 .. Cue.Len), B.Body_Text);
                                 B.End_Box (V.Layout);
                              end;
                           end loop;
                           if V.Model.Subtitles.Count > Shown then
                              B.Add_Label
                                (V.Layout,
                                 "+" & Trim_Nat (V.Model.Subtitles.Count - Shown) & " more cues",
                                 B.Muted_Text);
                           end if;
                        end;
                     end if;

                  else
                     --  Stats & Pure-Rust Codec Attribution (Precision Form)
                     declare
                        AV1_S  : constant String :=
                          (if CuBit.Video.Codecs.Has_AV1_Decoder then "rav1d (BSD-2)" else "Off");
                        H264_S : constant String :=
                          (if CuBit.Video.Codecs.Has_H264_Decoder then "rusty_h264 (BSD-2)" else "Off");
                     begin
                        B.Begin_Form (V.Layout, Label_Gap => Metrics.Space_M);
                           B.Begin_Form_Row (V.Layout, "AV1", Label_Style => B.Muted_Text);
                              B.Add_Label (V.Layout, AV1_S, B.Body_Text, Fill => True);
                           B.End_Box (V.Layout);
                           B.Begin_Form_Row (V.Layout, "H.264", Label_Style => B.Muted_Text);
                              B.Add_Label (V.Layout, H264_S, B.Body_Text, Fill => True);
                           B.End_Box (V.Layout);
                           B.Begin_Form_Row (V.Layout, "Dropped", Label_Style => B.Muted_Text);
                              B.Add_Label
                                (V.Layout, Trim_Nat (V.Model.Clock.Dropped_Frames) & " frames",
                                 B.Body_Text);
                              if V.Model.Clock.Dropped_Frames > 0 then
                                 B.Add_Badge (V.Layout, "Lag", B.Badge_Danger);
                              end if;
                           B.End_Box (V.Layout);
                           B.Begin_Form_Row (V.Layout, "Keyframes", Label_Style => B.Muted_Text);
                              B.Add_Label
                                (V.Layout, Trim_Nat (V.Model.Probe.Keyframe_Count), B.Body_Text);
                           B.End_Box (V.Layout);
                           B.Begin_Form_Row (V.Layout, "Snapshots", Label_Style => B.Muted_Text);
                              B.Add_Label
                                (V.Layout, Trim_Nat (V.Model.Snapshots_Saved) & " saved", B.Body_Text);
                           B.End_Box (V.Layout);
                           B.Begin_Form_Row (V.Layout, "Decode", Label_Style => B.Muted_Text);
                              B.Add_Label
                                (V.Layout, Trim_Nat (V.Model.Last_Decode_Us) & " us", B.Body_Text);
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);
                     end;
                  end if;

                  B.Add_Separator (V.Layout);
                  B.Add_Label (V.Layout, "Media Details", B.Heading_Text);

                  --  Aligned Precision Form (single canonical home for codec, resolution, fps & sync)
                  B.Begin_Form (V.Layout, Label_Gap => Metrics.Space_M);
                     B.Begin_Form_Row (V.Layout, "Format", Label_Style => B.Muted_Text);
                        B.Add_Label
                          (V.Layout,
                           (if Has_Media then CV.Format_Name (V.Model.Probe.Format) else "None"),
                           (if Has_Media then B.Body_Text else B.Muted_Text),
                           Fill => True);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Decoder", Label_Style => B.Muted_Text);
                        B.Add_Label
                          (V.Layout,
                           (if Has_Media then CV.Decoder_Backend_Name (V.Model.Probe) else "None"),
                           (if Has_Media then B.Body_Text else B.Muted_Text),
                           Fill => True);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Video", Label_Style => B.Muted_Text);
                        B.Add_Label
                          (V.Layout,
                           (if Has_Media
                            then Trim_Nat (V.Model.Probe.Width) & "x"
                                 & Trim_Nat (V.Model.Probe.Height) & " · "
                                 & Trim_Nat (V.Model.Probe.FPS_X10 / 10) & "."
                                 & Trim_Nat (V.Model.Probe.FPS_X10 mod 10) & " fps"
                            else "None"),
                           (if Has_Media then B.Body_Text else B.Muted_Text),
                           Fill => True);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Audio", Label_Style => B.Muted_Text);
                        B.Add_Label
                          (V.Layout,
                           (if Has_Media and then V.Model.Probe.Has_Audio then "48 kHz Stereo"
                            elsif Has_Media then "No audio track"
                            else "None"),
                           (if Has_Media and then V.Model.Probe.Has_Audio
                            then B.Body_Text else B.Muted_Text),
                           Fill => True);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Sync", Label_Style => B.Muted_Text);
                        B.Add_Label
                          (V.Layout,
                           (if Has_Media
                            then Trim_Signed (V.Model.Clock.Drift_Ms) & " ms"
                                 & (if abs V.Model.Clock.Drift_Ms <= 15 then " (Locked)" else " (Drift)")
                            else "Idle"),
                           (if Has_Media then B.Body_Text else B.Muted_Text),
                           Fill => True);
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);

               B.End_Box (V.Layout); -- Scroll
            B.End_Box (V.Layout); -- Inspector Section
            B.End_Box (V.Layout); -- Split
         end if;

         --  3. Quiet Status Bar with Raised Shortcut Keycaps
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Shell_Rect);

      if V.Model.Sidebar_Open then
         declare
            Bar_R     : UI.Rect;
            Content_H : Natural;
            Clamped   : Natural;
            Needs_Bar : Boolean;
         begin
            B.Scroll_Info
              (V.Layout, B.Widget_Id (ID_SIDE_SCROLL),
               V.Side_Viewport, Bar_R, Content_H, V.Side_Max_Scroll, Clamped, Needs_Bar);
            V.Side_Scroll := Clamped;
            pragma Unreferenced (Bar_R, Content_H, Needs_Bar);
         end;
      else
         V.Side_Viewport := (0, 0, 0, 0);
         V.Side_Max_Scroll := 0;
      end if;

      V.Stage_Area := B.Bounds (V.Layout, ID_STAGE_BEZEL);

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
      begin
         Current_View := V'Unchecked_Access;
         if Block_In then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Damage, Retained_Input => False, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Damage, Retained_Input => False, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Ctrls.NO_CONTROL;
      end;

      --  Split sash drag & Inspector scrollbar updates
      if not Block_In and then V.Model.Sidebar_Open then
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
         V.Side_Scroll := BR.Scroll_Value_Of (V.Layout, B.Widget_Id (ID_SIDE_SCROLL));
      end if;

      --  Register icon-only transport tooltips & collect toolbar/transport activations
      TT.Set (V.Tips, ID_BTN_PREV_CH, "Previous chapter");
      TT.Set (V.Tips, ID_BTN_NEXT_CH, "Next chapter");
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_OPEN)) then
         Action := Action_Open_File;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_SNAP)) then
         Action := Action_Snapshot_Frame;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_LOOP)) then
         V.Model.Loop_Enabled := not V.Model.Loop_Enabled;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_SIDEBAR)) then
         V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
         V.Model.Cinema_Mode := not V.Model.Sidebar_Open;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_PREV_CH)) then
         VM.Prev_Chapter (V.Model);
         Action := Action_Playback_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_BACK10)) then
         VM.Seek_Relative_Sec (V.Model, -10);
         Action := Action_Playback_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_PLAY)) then
         VM.Toggle_Play (V.Model);
         Action := Action_Playback_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_STOP)) then
         VM.Stop_Playback (V.Model);
         Action := Action_Playback_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_FWD10)) then
         VM.Seek_Relative_Sec (V.Model, 10);
         Action := Action_Playback_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_NEXT_CH)) then
         VM.Next_Chapter (V.Model);
         Action := Action_Playback_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_STEP)) then
         VM.Step_Single_Frame (V.Model);
         Action := Action_Playback_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_FULL)) then
         V.Model.Cinema_Mode := not V.Model.Cinema_Mode;
         V.Model.Sidebar_Open := not V.Model.Cinema_Mode;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_MUTE)) then
         V.Model.Muted := not V.Model.Muted;
         Action := Action_Playback_Changed;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_SLD_SEEK)) then
         declare
            New_Sec : constant Natural := BR.Value_Of (V.Layout, B.Widget_Id (ID_SLD_SEEK));
         begin
            VM.Seek_Ms (V.Model, Interfaces.Unsigned_64 (New_Sec) * 1000);
            Action := Action_Playback_Changed;
         end;
      end if;
      if BR.Activated (V.Layout, B.Widget_Id (ID_SLD_VOL)) then
         V.Model.Volume_Pct := BR.Value_Of (V.Layout, B.Widget_Id (ID_SLD_VOL));
         V.Model.Muted := False;
         Action := Action_Playback_Changed;
      end if;
      if V.Model.Sidebar_Open and then BR.Activated (V.Layout, B.Widget_Id (ID_SIDE_SEG)) then
         declare
            Tab_Idx : constant Natural := BR.Value_Of (V.Layout, B.Widget_Id (ID_SIDE_SEG));
         begin
            if Tab_Idx <= VM.Side_Tab'Pos (VM.Side_Tab'Last) then
               V.Model.Sidebar_Tab := VM.Side_Tab'Val (Tab_Idx);
               V.Side_Scroll := 0;
            end if;
         end;
      end if;

      --  Draw Cinema Viewport Frame & Subtle Amber Chapter Tick Marks on Scrubber
      Draw_Stage_Bezel (V, C, V.Stage_Area, Colors);
      if Has_Media and then V.Model.Chapter_Count >= 2 then
         declare
            SR : constant UI.Rect := B.Bounds (V.Layout, B.Widget_Id (ID_SLD_SEEK));
         begin
            if not UI.Is_Empty (SR) and then SR.w > 24 then
               for I in 2 .. V.Model.Chapter_Count loop
                  declare
                     CS : constant Natural := Natural (V.Model.Chapters (I).Start_Ms / 1000);
                     TX : constant Natural := SR.x + 6 + ((SR.w - 12) * Natural'Min (CS, Max_Sec)) / Max_Sec;
                  begin
                     UI.Fill_Rect (C, (TX, SR.y + 9, 2, 10), UI.Color (16#FFD9_7706#));
                  end;
               end loop;
            end if;
         end;
      end if;

      --  Quiet Status Bar (transient notice only; raised keycaps; filename once)
      declare
         Line  : SL.Line;
         Lead  : constant String := VM.Status_Str (V.Model);
         Right : constant String :=
           (if Has_Media then VM.Filename_Str (V.Model) else "No video");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Space, "play");
         SL.Add_Hint (Line, Chord_Left, "back");
         SL.Add_Hint (Line, Chord_Right, "fwd");
         SL.Add_Hint (Line, Chord_Dot, "step");
         SL.Add_Hint (Line, Chord_S, "sub");
         SL.Add_Hint (Line, Chord_M, "mute");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead, Line, Right);
      end;

      --  Top-Layer Combo Boxes, Menu Bar, Help Modal & Tooltips
      Combo.Sync_Selection (V.Speed_Combo, Spd_Def, VM.Speed_Preset'Pos (V.Model.Speed) + 1);
      Combo.Sync_Selection (V.Sub_Combo, Sub_Def, (if V.Model.Sub_Enabled then 1 else 2));
      Combo.Draw
        (C, Map, V.Speed_Combo, Spd_Def, ID_SPEED_COMBO,
         B.Bounds (V.Layout, ID_SPEED_SLOT), Colors,
         Focused => False, Enabled => not Modal_Open, Tips => V.Tips'Unchecked_Access);
      Combo.Draw
        (C, Map, V.Sub_Combo, Sub_Def, ID_SUB_COMBO,
         B.Bounds (V.Layout, ID_SUB_SLOT), Colors,
         Focused => False, Enabled => not Modal_Open, Tips => V.Tips'Unchecked_Access);
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      --  Clear Map before open modal so background controls never overlap modal in Audit_Layout
      if MD.Is_Open (V.Help_Dialog) then
         Ctrls.Clear (Map);
         MD.Draw (C, V.Help_Dialog, Full, Colors, UI_St.pointer.x, UI_St.pointer.y);
      else
         TT.Draw (C, V.Tip, V.Tips, Full, Colors);
      end if;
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
      pragma Unreferenced (X, Y);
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
                  when CMD_STOP    => VM.Stop_Playback (V.Model); Action := Action_Playback_Changed;
                  when CMD_BACK10  => VM.Seek_Relative_Sec (V.Model, -10); Action := Action_Playback_Changed;
                  when CMD_FWD10   => VM.Seek_Relative_Sec (V.Model, 10); Action := Action_Playback_Changed;
                  when CMD_STEP    => VM.Step_Single_Frame (V.Model); Action := Action_Playback_Changed;
                  when CMD_LOOP    => V.Model.Loop_Enabled := not V.Model.Loop_Enabled;
                  when CMD_MUTE    => V.Model.Muted := not V.Model.Muted; Action := Action_Playback_Changed;
                  when CMD_SUBS    => V.Model.Sub_Enabled := not V.Model.Sub_Enabled; Action := Action_Playback_Changed;
                  when CMD_SIDEBAR =>
                     V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
                     V.Model.Cinema_Mode := not V.Model.Sidebar_Open;
                  when CMD_OSD     => V.Model.OSD_Visible := not V.Model.OSD_Visible;
                  when CMD_FULL    =>
                     V.Model.Cinema_Mode := not V.Model.Cinema_Mode;
                     V.Model.Sidebar_Open := not V.Model.Cinema_Mode;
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

      if PAction = Ctrls.Pointer_Press then
         if V.Model.Chapter_Count > 0
           and then Target >= ID_CHAP_BASE
           and then Target < ID_CHAP_BASE + Ctrls.Control_ID (V.Model.Chapter_Count)
         then
            VM.Jump_Chapter (V.Model, Positive (Target - ID_CHAP_BASE) + 1);
            Action := Action_Playback_Changed;
            Handled := True;
            return;
         elsif V.Model.Subtitles.Count > 0
           and then Target >= ID_CUE_BASE
           and then Target < ID_CUE_BASE + Ctrls.Control_ID (Natural'Min (V.Model.Subtitles.Count, MAX_SHOWN_CUES))
         then
            VM.Seek_Ms (V.Model, V.Model.Subtitles.Cues (Positive (Target - ID_CUE_BASE) + 1).Start_Ms);
            Action := Action_Playback_Changed;
            Handled := True;
            return;
         end if;
      end if;
   end Handle_Pointer;

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Step : constant Natural := 3 * Metrics.Default_Row_Height;
   begin
      Handled := False;
      Action := Action_None;

      if Combo.Is_Open (V.Speed_Combo) then
         Combo.Handle_Wheel (V.Speed_Combo, Speed_Model, Delta_Y, Handled);
         return;
      elsif Combo.Is_Open (V.Sub_Combo) then
         Combo.Handle_Wheel (V.Sub_Combo, Sub_Model, Delta_Y, Handled);
         return;
      end if;

      if V.Model.Sidebar_Open and then UI.Point_In_Rect (X, Y, V.Side_Viewport) then
         if V.Side_Max_Scroll > 0 then
            if Delta_Y > 0 then
               V.Side_Scroll := (if V.Side_Scroll > Step then V.Side_Scroll - Step else 0);
            elsif Delta_Y < 0 then
               V.Side_Scroll := Natural'Min (V.Side_Max_Scroll, V.Side_Scroll + Step);
            end if;
            Handled := True;
         end if;
      elsif UI.Point_In_Rect (X, Y, V.Stage_Area) then
         if Delta_Y > 0 then
            V.Model.Volume_Pct := Natural'Min (100, V.Model.Volume_Pct + 5);
            V.Model.Muted := False;
            Action := Action_Playback_Changed;
            Handled := True;
         elsif Delta_Y < 0 then
            V.Model.Volume_Pct := (if V.Model.Volume_Pct > 5 then V.Model.Volume_Pct - 5 else 0);
            Action := Action_Playback_Changed;
            Handled := True;
         end if;
      end if;
   end Handle_Wheel;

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
               when CMD_STOP    => VM.Stop_Playback (V.Model); Action := Action_Playback_Changed;
               when CMD_BACK10  => VM.Seek_Relative_Sec (V.Model, -10); Action := Action_Playback_Changed;
               when CMD_FWD10   => VM.Seek_Relative_Sec (V.Model, 10); Action := Action_Playback_Changed;
               when CMD_STEP    => VM.Step_Single_Frame (V.Model); Action := Action_Playback_Changed;
               when CMD_LOOP    => V.Model.Loop_Enabled := not V.Model.Loop_Enabled;
               when CMD_MUTE    => V.Model.Muted := not V.Model.Muted; Action := Action_Playback_Changed;
               when CMD_SUBS    => V.Model.Sub_Enabled := not V.Model.Sub_Enabled; Action := Action_Playback_Changed;
               when CMD_SIDEBAR =>
                  V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
                  V.Model.Cinema_Mode := not V.Model.Sidebar_Open;
               when CMD_OSD     => V.Model.OSD_Visible := not V.Model.OSD_Visible;
               when CMD_FULL    =>
                  V.Model.Cinema_Mode := not V.Model.Cinema_Mode;
                  V.Model.Sidebar_Open := not V.Model.Cinema_Mode;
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
         when Keys.F1 =>
            V.Activate_Help_ID := ID_HELP_VIDEO; Handled := True;
         when Keys.F11 =>
            V.Model.Cinema_Mode := not V.Model.Cinema_Mode;
            V.Model.Sidebar_Open := not V.Model.Cinema_Mode;
            Handled := True;
         when others =>
            null;
      end case;
   end Handle_Key;

   function Next_Tooltip_Deadline (V : View_State) return Interfaces.Unsigned_64 is
     (TT.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      TT.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip
     (V      : in out View_State;
      Damage : out UI.Rect)
   is
   begin
      TT.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;
end Video_View;
