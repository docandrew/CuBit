------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View for Decker-inspired Ultra-Low-Latency Video Player
--  (video.app, APP-010.14). Strictly uses 3D-beveled CuBit.UI widgets.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Controls;
with CuBit.UI.Menus;
with CuBit.UI.State;
with Video_Model;

package Video_View is
   type Host_Action is
     (Action_None,
      Action_Open_File,
      Action_Playback_Changed,
      Action_Snapshot_Frame,
      Action_Close);

   type View_State is record
      Model       : Video_Model.Player_State;
      Menu_State  : CuBit.UI.Menus.Menu_State;
      Split_Pos   : Natural := 0;
      Split_Sized : Boolean := False;
      Speed_Combo : CuBit.UI.Combo_Boxes.Combo_State;
      Sub_Combo   : CuBit.UI.Combo_Boxes.Combo_State;
      List_Area   : CuBit.UI.Rect := (0, 0, 0, 0);
      Stage_Area  : CuBit.UI.Rect := (0, 0, 0, 0);
      List_Hover  : Natural := 0;
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False);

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
      X, Y    : Natural;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action);
end Video_View;
