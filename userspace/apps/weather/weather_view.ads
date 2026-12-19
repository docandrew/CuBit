------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy 3D-beveled view for weather.app: toolbar, Current Conditions
--  (CVIF native vector weather icons), Atmosphere & Sun (Key_Value +
--  Level_Meter), Next 24 Hours (Temperature / Precip % / Wind / Aviation
--  METAR+TAF & CVIF Wind Compass), 7-Day Forecast table, Add City modal,
--  and Status_Lines footer.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Controls;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.State;
with CuBit.UI.Tables;
with Weather_Icons;
with Weather_Model;

package Weather_View is
   package UI       renames CuBit.UI;
   package State    renames CuBit.UI.State;
   package Controls renames CuBit.UI.Controls;
   package Tables   renames CuBit.UI.Tables;
   package Combo    renames CuBit.UI.Combo_Boxes;
   package Menus    renames CuBit.UI.Menus;
   package M        renames Weather_Model;

   package City_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 48);

   type Host_Action is
     (Action_None,
      Action_Refresh_Requested,
      Action_State_Changed,
      Action_Units_Changed,
      Action_City_Changed,
      Action_Close);

   type View_State is record
      Model        : M.Weather_State;
      Icons        : Weather_Icons.Icon_Cache;
      City_Combo   : Combo.Combo_State;
      Menu_State   : Menus.Menu_State;
      Day_Columns  : Tables.Column_Layout;
      Add_Modal    : Boolean := False;
      Add_Edit     : City_Edits.Edit_State;
      Add_Error    : String (1 .. 48) := [others => ' '];
      Add_Err_Len  : Natural := 0;
      Plot_Rect    : UI.Rect := (others => 0);
      Table_Rows   : UI.Rect := (others => 0);
      Hovered_Day  : Natural := 0;
      Last_Bounds  : UI.Rect := (0, 0, 1040, 680);
   end record;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := False);

   procedure Sync_Combo (V : in out View_State);

   procedure Render
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out State.UI_State;
      Map    : in out Controls.Control_Map;
      Bounds : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      UI_St   : in out State.UI_State;
      Changed : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Changed : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out Controls.Control_Map;
      UI_St    : in out State.UI_State;
      Action_P : Controls.Pointer_Action;
      X, Y     : Natural;
      Consumed : out Boolean;
      Changed  : out Boolean;
      Action   : out Host_Action);
end Weather_View;
