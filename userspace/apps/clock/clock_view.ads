------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure CuBit.UI.Boxes HIG-compliant view and input controller for Clock
--  (clock.app, APP-010.1): World Clock, concurrent Timers, millisecond
--  Stopwatch with laps, and recurring Alarms. Uses CuBit.UI.Boxes,
--  Boxes.Render, cached CuBit Isometric CVIF icons, Context_Help, Tooltips,
--  Status_Lines, and Machined Alloy 3D-beveled widgets across native CuBit
--  and hosted Linux test/PNG harnesses.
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
with Clock_Model;

package Clock_View is
   package M        renames Clock_Model;
   package UI       renames CuBit.UI;
   package B        renames CuBit.UI.Boxes;
   package Controls renames CuBit.UI.Controls;
   package State    renames CuBit.UI.State;
   package Tables   renames CuBit.UI.Tables;
   package Combo    renames CuBit.UI.Combo_Boxes;
   package Menus    renames CuBit.UI.Menus;
   package Dialogs  renames CuBit.UI.Message_Dialogs;
   package Tooltips renames CuBit.UI.Tooltips;

   type Host_Action is
     (Action_None,
      Action_Copy_Summary,
      Action_Save_Prefs,
      Action_Close);

   --  Cached CuBit Isometric CVIF artwork (decoded once in Initialize).
   type Small_Icon_Kind is
     (Icon_World,
      Icon_Timer,
      Icon_Stopwatch,
      Icon_Alarm,
      Icon_Copy,
      Icon_Trash);
   type Small_Icon_Array is array (Small_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is
     (Hero_Clock,
      Hero_World,
      Hero_Timer,
      Hero_Stopwatch,
      Hero_Alarm);
   type Hero_Icon_Array is array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type View_State is limited record
      Model             : M.Model_State;

      --  Boxes layout tree (audited by CuBit.UI.Test_Audit.Audit_Layout).
      Layout            : B.Tree (Capacity => 256, Text_Capacity => 4_096);

      --  Split pane positions, detail scroll, and responsive table layouts.
      World_Split       : Natural := 540;
      Timer_Split       : Natural := 540;
      Alarm_Split       : Natural := 540;
      Splits_Sized      : Boolean := False;
      Detail_Scroll     : Natural := 0;

      World_Cols_Wide   : Tables.Column_Layout;
      World_Cols_Narrow : Tables.Column_Layout;
      Timer_Cols_Wide   : Tables.Column_Layout;
      Timer_Cols_Narrow : Tables.Column_Layout;
      Lap_Columns       : Tables.Column_Layout;
      Alarm_Cols_Wide   : Tables.Column_Layout;
      Alarm_Cols_Narrow : Tables.Column_Layout;

      Table_Rows_Rect   : UI.Rect := (others => 0);
      Hovered_Row       : Natural := 0;

      --  Add City catalog combo box & top Menu bar.
      City_Combo        : Combo.Combo_State;
      Menu_State        : Menus.Menu_State;

      --  Cached CuBit Isometric CVIF artwork.
      Small_Icons       : Small_Icon_Array;
      Hero_Icons        : Hero_Icon_Array;
      Icons_Loaded      : Boolean := False;

      --  Contextual help & hover tooltips.
      Tips              : aliased Tooltips.Tip_Table;
      Tip               : Tooltips.Tooltip;
      Help_Dialog       : aliased Dialogs.Dialog;
      Help_Art          : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID  : Controls.Control_ID := Controls.NO_CONTROL;

      --  Completion alert dialog (timer done / alarm fired).
      Alert             : Dialogs.Dialog;
      Pointer_X         : Natural := 0;
      Pointer_Y         : Natural := 0;

      --  Transient feedback notice in status bar.
      Notice_Buf        : String (1 .. 128) := [others => ' '];
      Notice_Len        : Natural range 0 .. 128 := 0;
      Last_Bounds       : UI.Rect := (others => 0);
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False);

   function All_Icons_Loaded (V : View_State) return Boolean;

   function Modal_Open (V : View_State) return Boolean is
     (Dialogs.Is_Open (V.Alert) or else Dialogs.Is_Open (V.Help_Dialog));

   procedure Set_Notice (V : in out View_State; Text : String);
   procedure Clear_Notice (V : in out View_State);

   --  Display a modal CuBit.UI.Message_Dialogs alert when a timer/alarm fires.
   procedure Notify_Event (V : in out View_State; Event : M.Triggered_Event);

   procedure Render
     (V       : aliased in out View_State;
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

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Changed : out Boolean);

   --  Tooltip lifecycle hooks (for native event loop).
   procedure Pointer_Moved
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

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out UI.Rect);

end Clock_View;
