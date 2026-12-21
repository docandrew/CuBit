------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant CuBit.UI.Boxes view for Ultra-Low-Latency
--  Video Player (video.app, APP-010.14): responsive Boxes layout, cached
--  CuBit Isometric iconography, contextual help, exception-only status
--  badges, and direct scanline cinema blitting.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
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
with CuBit.UI.Tooltips;
with Video_Model;

package Video_View is
   package B renames CuBit.UI.Boxes;

   type Host_Action is
     (Action_None,
      Action_Open_File,
      Action_Playback_Changed,
      Action_Snapshot_Frame,
      Action_Close);

   type Small_Icon_Kind is
     (Icon_Files,
      Icon_Snapshot,
      Icon_Loop,
      Icon_Inspector,
      Icon_Media_Prev,
      Icon_Media_Play,
      Icon_Media_Pause,
      Icon_Media_Stop,
      Icon_Media_Next,
      Icon_Volume,
      Icon_Volume_Muted);

   type Small_Icon_Array is
     array (Small_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type View_State is limited record
      Model            : Video_Model.Player_State;
      Layout           : B.Tree (Capacity => 384, Text_Capacity => 8_192);
      Menu_State       : CuBit.UI.Menus.Menu_State;
      Split_Pos        : Natural := 0;
      Split_Sized      : Boolean := False;
      Side_Scroll      : Natural := 0;
      Side_Viewport    : CuBit.UI.Rect := (0, 0, 0, 0);
      Side_Max_Scroll  : Natural := 0;
      Speed_Combo      : CuBit.UI.Combo_Boxes.Combo_State;
      Sub_Combo        : CuBit.UI.Combo_Boxes.Combo_State;
      Stage_Area       : CuBit.UI.Rect := (0, 0, 0, 0);

      Small_Icons      : Small_Icon_Array;
      Header_Icon      : aliased CuBit.UI.Icons.Icon_Object (24);
      Empty_Icon       : aliased CuBit.UI.Icons.Icon_Object (48);
      Icons_Loaded     : Boolean := False;

      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False);

   function All_Icons_Loaded (V : View_State) return Boolean;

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
      X, Y    : Natural;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action);

   function Next_Tooltip_Deadline (V : View_State) return Interfaces.Unsigned_64;

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out CuBit.UI.Rect);

   procedure Dismiss_Tooltip
     (V      : in out View_State;
      Damage : out CuBit.UI.Rect);
end Video_View;
