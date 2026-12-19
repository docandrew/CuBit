------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  Alloy 3D-beveled 2-pane UI (Conversations + Active Chat) with hidden
--  About / Security / Link QR drawer and toggleable Desktop Notifications
--  for CuBit Signal (signal.app, APP-010.15).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.State;
with Signal_Model;

package Signal_View is
   package Search_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);
   package Compose_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 200);

   type Focus_Target is (Focus_Composer, Focus_Search);
   type Host_Action is (Action_None, Action_State_Changed, Action_Close);

   type Row_Map_Array is array (1 .. Signal_Model.MAX_CHATS) of Natural;

   type View_State is limited record
      Model      : Signal_Model.App_State;
      Menu_State : CuBit.UI.Menus.Menu_State;
      Search     : Search_Edits.Edit_State;
      Composer   : Compose_Edits.Edit_State;
      Focus      : Focus_Target := Focus_Composer;
      List_Rect  : CuBit.UI.Rect := (0, 0, 0, 0);
      Row_Map    : Row_Map_Array := [others => 0];
      Row_Count  : Natural := 0;
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False);
   procedure Shutdown (V : in out View_State);

   procedure Render
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Area   : CuBit.UI.Rect;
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

   procedure Handle_Text
     (V       : in out View_State;
      Ch      : Character;
      Handled : out Boolean);
end Signal_View;
