------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View for photos.app (APP-010.7):
--  Single-photo swiping stage + bottom beveled filmstrip, scannable Grid
--  preview, live toolbar search (filename / EXIF / object tags), collapsible
--  EXIF Inspector sidebar, and Status_Lines with raised keycaps.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.State;
with CuBit.UI.Controls;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with Photos_Model;

package Photos_View is
   package Search_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);

   type Host_Action is
     (Action_None,
      Action_Selection_Changed,
      Action_Set_Wallpaper,
      Action_Export_PNG,
      Action_Close);

   type View_State is record
      Model         : Photos_Model.Model_State;

      --  Widget state
      Menu_State    : CuBit.UI.Menus.Menu_State;
      Split_Pos     : Natural := 0;
      Split_Sized   : Boolean := False;
      Sort_Combo    : CuBit.UI.Combo_Boxes.Combo_State;
      Search_Edit   : Search_Edits.Edit_State;
      Search_Focus  : Boolean := False;

      --  Panning state (when zoomed 100% / 200%)
      Panning       : Boolean := False;
      Pan_Origin_X  : Natural := 0;
      Pan_Origin_Y  : Natural := 0;
      Pan_Start_X   : Integer := 0;
      Pan_Start_Y   : Integer := 0;

      Status_Text   : String (1 .. 96) := [others => ' '];
      Status_Len    : Natural := 0;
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

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Handled : out Boolean;
      Action  : out Host_Action);
end Photos_View;
