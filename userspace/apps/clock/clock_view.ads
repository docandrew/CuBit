------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure CuBit.UI view and input controller for Clock (clock.app, APP-010.1).
--  Strictly uses standard 3D-beveled CuBit.UI widgets across all 4 tabs
--  (World Clock, Timers, Stopwatch, Alarms) and runs identically on native
--  CuBit and hosted Linux test/PNG harnesses.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Controls;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tables;
with Clock_Model;

package Clock_View is
   package M renames Clock_Model;
   package UI renames CuBit.UI;
   package Controls renames CuBit.UI.Controls;
   package State renames CuBit.UI.State;
   package Tables renames CuBit.UI.Tables;
   package Combo renames CuBit.UI.Combo_Boxes;
   package Menus renames CuBit.UI.Menus;
   package Dialogs renames CuBit.UI.Message_Dialogs;

   type Host_Action is
     (Action_None,
      Action_Copy_Summary,
      Action_Save_Prefs,
      Action_Close);

   type View_State is record
      Model             : M.Model_State;

      --  Split pane positions & table layouts per tab.
      World_Split       : Natural := 620;
      Timer_Split       : Natural := 620;
      Alarm_Split       : Natural := 620;
      Splits_Sized      : Boolean := False;

      World_Columns     : Tables.Column_Layout;
      Timer_Columns     : Tables.Column_Layout;
      Lap_Columns       : Tables.Column_Layout;
      Alarm_Columns     : Tables.Column_Layout;

      Table_Rows_Rect   : UI.Rect := (others => 0);
      Hovered_Row       : Natural := 0;

      --  Combo box states (Add City catalog + Alarm Repeat selector) & Menu bar.
      City_Combo        : Combo.Combo_State;
      Repeat_Combo      : Combo.Combo_State;
      Menu_State        : Menus.Menu_State;

      --  Completion alert dialog (timer done / alarm fired).
      Alert             : Dialogs.Dialog;
      Pointer_X         : Natural := 0;
      Pointer_Y         : Natural := 0;

      --  Status notice.
      Notice_Buf        : String (1 .. 128) := [others => ' '];
      Notice_Len        : Natural range 0 .. 128 := 0;
      Last_Bounds       : UI.Rect := (others => 0);
   end record;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := False);

   procedure Set_Notice (V : in out View_State; Text : String);
   procedure Clear_Notice (V : in out View_State);

   --  Display a modal CuBit.UI.Message_Dialogs alert when a timer/alarm fires.
   procedure Notify_Event (V : in out View_State; Event : M.Triggered_Event);

   procedure Render
     (V       : in out View_State;
      C       : UI.Canvas;
      UI_St   : in out State.UI_State;
      Map     : in out Controls.Control_Map;
      Bounds  : UI.Rect;
      Damage  : UI.Rect;
      Colors  : UI.Theme;
      Action  : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      Changed : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out Controls.Control_Map;
      Action_P : Controls.Pointer_Action;
      X, Y     : Natural;
      Consumed : out Boolean;
      Changed  : out Boolean;
      Action   : out Host_Action);

end Clock_View;
