------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view for weather.app built on CuBit.UI.Boxes
--  with cached CuBit Isometric symbols, CVIF vector weather illustrations &
--  live aviation wind compass, aligned Precision Forms, 24-hour charts,
--  7-day forecast table, contextual help, and auto-sized Add Location modal.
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
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tables;
with CuBit.UI.Tooltips;
with Weather_Icons;
with Weather_Model;

package Weather_View is
   package UI       renames CuBit.UI;
   package B        renames CuBit.UI.Boxes;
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

   type Symbol_Kind is
     (Sym_Refresh,
      Sym_Add_City,
      Sym_Temp,
      Sym_Humidity,
      Sym_Pressure,
      Sym_Wind,
      Sym_Air_Quality,
      Sym_Daylight,
      Sym_Warning);

   type Symbol_Array is array (Symbol_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type View_State is limited record
      Model           : M.Weather_State;
      Icons           : Weather_Icons.Icon_Cache;
      Symbols         : Symbol_Array;
      Symbols_Loaded  : Boolean := False;
      City_Combo      : Combo.Combo_State;
      Menu_State      : Menus.Menu_State;
      Day_Columns     : Tables.Column_Layout;

      Layout          : B.Tree (Capacity => 256, Text_Capacity => 4_096);
      Modal_Layout    : B.Tree (Capacity => 64, Text_Capacity => 1_024);
      Scroll_Y        : Natural := 0;
      Scroll_Max      : Natural := 0;
      Scroll_Viewport : UI.Rect := (others => 0);

      Tips            : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip             : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog     : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art        : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help   : Controls.Control_ID := Controls.NO_CONTROL;

      Add_Modal       : Boolean := False;
      Add_Edit        : City_Edits.Edit_State;
      Add_Error       : String (1 .. 48) := [others => ' '];
      Add_Err_Len     : Natural := 0;
      Plot_Rect       : UI.Rect := (others => 0);
      Table_Rows      : UI.Rect := (others => 0);
      Hovered_Day     : Natural := 0;
      Last_Bounds     : UI.Rect := (0, 0, 1040, 680);
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False);

   procedure Sync_Combo (V : in out View_State);

   procedure Render
     (V      : aliased in out View_State;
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

   procedure Handle_Wheel
     (V       : in out View_State;
      Delta_Y : Integer;
      Changed : out Boolean);

   procedure Pointer_Tooltip
     (V      : in out View_State;
      Map    : Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect);

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64;

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect);

   procedure Dismiss_Tooltip
     (V      : in out View_State;
      Damage : out UI.Rect);
end Weather_View;
