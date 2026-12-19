------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View for CuBit Amp — WinAmp-inspired Music Player &
--  Internet Radio (music.app, APP-010.11):
--  Top LCD Deck (7-segment timer, 16-band spectrum analyzer, track ticker,
--  cover art, seek/transport/volume/balance) + 10-Band Graphic EQ using
--  CuBit.UI.Widgets.Vertical_Slider + Sources/Internet Radio + Playlist Table.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.State;
with CuBit.UI.Controls;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.Tables;
with Music_Model;

package Music_View is
   package Filter_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 48);
   package Name_Edits   is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);
   package URL_Edits    is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 128);

   FULL_WIDTH  : constant Positive := 1000;
   FULL_HEIGHT : constant Positive := 680;
   MINI_WIDTH  : constant Positive := 900;
   MINI_HEIGHT : constant Positive := 274;

   type Host_Action is
     (Action_None,
      Action_Now_Playing_Changed,
      Action_Layout_Changed,
      Action_Stations_Changed,
      Action_Import_Stations,
      Action_Reset_Stations,
      Action_Export_M3U,
      Action_Close);

   type Add_Modal_Field is (Field_Name, Field_Genre, Field_URL);

   type View_State is record
      Model        : Music_Model.Model_State;

      Menu_State   : CuBit.UI.Menus.Menu_State;
      Split_Pos    : Natural := 0;
      Split_Sized  : Boolean := False;
      Preset_Combo : CuBit.UI.Combo_Boxes.Combo_State;
      Filter_Edit  : Filter_Edits.Edit_State;
      Filter_Focus : Boolean := False;
      PL_Cols      : CuBit.UI.Tables.Column_Layout;
      Hovered_Row  : Natural := 0;
      Hovered_Sta  : Natural := 0;
      Station_Top  : Natural := 0;
      Station_Rect : CuBit.UI.Rect := (0, 0, 0, 0);

      --  Add Radio Station modal (themed 3D-beveled dialog)
      Add_Open     : Boolean := False;
      Add_Focus    : Add_Modal_Field := Field_Name;
      Add_Name     : Name_Edits.Edit_State;
      Add_Genre    : Name_Edits.Edit_State;
      Add_URL      : URL_Edits.Edit_State;
      Add_Err      : String (1 .. 72) := [others => ' '];
      Add_Err_Len  : Natural := 0;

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

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean);
end Music_View;
