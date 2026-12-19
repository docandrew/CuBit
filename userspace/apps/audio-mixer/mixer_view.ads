------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View for Studio Recorder & Live Audio Mixer
--  (audio-mixer.app, APP-010.9), reusing CuBit.UI.Widgets.Vertical_Slider
--  for all 4 live channel strips!
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.State;
with CuBit.UI.Controls;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Menus;
with CuBit.UI.Tables;
with Mixer_Model;

package Mixer_View is
   type Host_Action is
     (Action_None,
      Action_Levels_Changed,
      Action_Export_WAV,
      Action_Close);

   type View_State is record
      Model        : Mixer_Model.Model_State;

      Menu_State   : CuBit.UI.Menus.Menu_State;
      Split_Pos    : Natural := 0;
      Split_Sized  : Boolean := False;
      Input_Combo  : CuBit.UI.Combo_Boxes.Combo_State;
      Output_Combo : CuBit.UI.Combo_Boxes.Combo_State;
      Take_Cols    : CuBit.UI.Tables.Column_Layout;
      Hovered_Row  : Natural := 0;

      Status_Text  : String (1 .. 96) := [others => ' '];
      Status_Len   : Natural := 0;
   end record;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := True);

   procedure Set_Status (V : in out View_State; Msg : String);

   procedure Render
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : out Host_Action);

   procedure Handle_Pointer
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      Target  : CuBit.UI.Controls.Control_ID;
      PAction : CuBit.UI.Controls.Pointer_Action;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action);
end Mixer_View;
