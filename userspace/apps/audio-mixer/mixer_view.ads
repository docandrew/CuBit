------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant CuBit.UI.Boxes view for Studio Recorder &
--  Live 48 kHz Audio Mixer (audio-mixer.app, APP-010.9): responsive Boxes
--  layout, cached CuBit Isometric iconography, contextual help bubbles,
--  exception-only status badges, and accessible 3D beveled vertical faders.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tables;
with CuBit.UI.Tooltips;
with Mixer_Model;

package Mixer_View is
   package B renames CuBit.UI.Boxes;

   type Host_Action is
     (Action_None,
      Action_Levels_Changed,
      Action_Export_WAV,
      Action_Close);

   type Small_Icon_Kind is
     (Icon_Volume,
      Icon_Volume_Muted,
      Icon_Save,
      Icon_Marker,
      Icon_Record,
      Icon_Pause,
      Icon_Stop,
      Icon_Play,
      Icon_Microphone,
      Icon_Headphones);
   type Small_Icon_Array is
     array (Small_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Medium_Icon_Kind is (Icon_Mixer, Icon_Spectrum);
   type Medium_Icon_Array is
     array (Medium_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (24);

   type Strip_Bounds_Array is
     array (Mixer_Model.Channel_Index) of CuBit.UI.Rect;

   type View_State is limited record
      Model            : Mixer_Model.Model_State;

      Layout           : B.Tree (Capacity => 224, Text_Capacity => 4_096);
      Menu_State       : CuBit.UI.Menus.Menu_State;
      Split_Pos        : Natural := 0;
      Split_Sized      : Boolean := False;
      Left_Scroll      : Natural := 0;
      Input_Combo      : CuBit.UI.Combo_Boxes.Combo_State;
      Output_Combo     : CuBit.UI.Combo_Boxes.Combo_State;
      Take_Cols_Wide   : CuBit.UI.Tables.Column_Layout;
      Take_Cols_Narrow : CuBit.UI.Tables.Column_Layout;
      Hovered_Row      : Natural := 0;

      Strip_Bounds     : Strip_Bounds_Array := [others => (0, 0, 0, 0)];
      Takes_Bounds     : CuBit.UI.Rect := (0, 0, 0, 0);

      Small_Icons      : Small_Icon_Array;
      Medium_Icons     : Medium_Icon_Array;
      Empty_Icon       : aliased CuBit.UI.Icons.Icon_Object (32);
      Icons_Loaded     : Boolean := False;

      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;

      Status_Text      : String (1 .. 96) := [others => ' '];
      Status_Len       : Natural range 0 .. 96 := 0;
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True);

   procedure Set_Status (V : in out View_State; Msg : String);
   procedure Clear_Status (V : in out View_State);

   procedure Render
     (V      : aliased in out View_State;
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

   procedure Handle_Wheel
     (V           : in out View_State;
      X, Y        : Natural;
      Wheel_Delta : Integer;
      Handled     : out Boolean;
      Action      : out Host_Action);

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64;
   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect);
   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect);
end Mixer_View;
