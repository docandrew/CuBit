------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure CuBit.UI view and input controller for Task Manager (tasks.app,
--  APP-001.11). Runs identically on native CuBit and hosted Linux test/PNG
--  harnesses using strictly standard 3D-beveled CuBit.UI widgets.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Controls;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tables;
with Tasks_Model;

package Tasks_View is
   package M renames Tasks_Model;
   package UI renames CuBit.UI;
   package Controls renames CuBit.UI.Controls;
   package State renames CuBit.UI.State;
   package Tables renames CuBit.UI.Tables;
   package Combo renames CuBit.UI.Combo_Boxes;
   package Menus renames CuBit.UI.Menus;
   package Dialogs renames CuBit.UI.Message_Dialogs;

   package Filter_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => M.Max_Filter_Len);

   --  Host actions emitted by user interaction (native app executes IPC).
   type Host_Action is
     (Action_None,
      Action_Refresh_Now,
      Action_Copy_Selected,
      Action_Freeze_Zone,
      Action_Thaw_Zone,
      Action_Force_Reap,
      Action_Close);

   type Action_Request is record
      Kind        : Host_Action := Action_None;
      Target_Zone : Unsigned_64 := 0;
      Target_Pid  : Unsigned_64 := 0;
   end record;

   type Confirm_Kind is (Confirm_None, Confirm_Freeze_Zone, Confirm_Thaw_Zone, Confirm_Force_Reap);

   type View_State is record
      Model             : M.Model_State;
      Filter_Edit       : Filter_Edits.Edit_State;
      Filter_Focused    : Boolean := False;

      --  Split pane and table scroll/column state.
      Split_Pos         : Natural := 760;
      Split_Initialized : Boolean := False;
      Scroll_Row        : Natural := 0;
      Visible_Rows_Page : Positive := 12;
      Hovered_Row       : Natural := 0;
      Table_Columns     : Tables.Column_Layout;
      Table_Rows_Rect   : UI.Rect := (others => 0);

      --  Combo box states (Zone filter + Column preset) and Menu bar.
      Zone_Combo        : Combo.Combo_State;
      Preset_Combo      : Combo.Combo_State;
      Menu_State        : Menus.Menu_State;

      --  Authority capability flags (supplied by native host).
      Can_Control_Zones   : Boolean := False;
      Can_Reap_Components : Boolean := False;

      --  Confirmation modal for authority-gated actions.
      Confirm           : Dialogs.Dialog;
      Pending_Confirm   : Confirm_Kind := Confirm_None;
      Pending_Zone_Word : Unsigned_64 := 0;
      Pending_Pid       : Unsigned_64 := 0;

      --  Pointer hover position (for Message_Dialogs hover face).
      Pointer_X         : Natural := 0;
      Pointer_Y         : Natural := 0;

      --  Transient feedback banner in status line.
      Notice_Buf        : String (1 .. 128) := [others => ' '];
      Notice_Len        : Natural range 0 .. 128 := 0;

      --  Last window bounds (used for dialog layout / resize).
      Last_Bounds       : UI.Rect := (others => 0);
   end record;

   procedure Initialize
     (V                   : out View_State;
      Can_Control_Zones   : Boolean := False;
      Can_Reap_Components : Boolean := False);

   procedure Set_Notice (V : in out View_State; Text : String);
   procedure Clear_Notice (V : in out View_State);

   --  Synchronize table column layout widths/sort indicator with V.Model.
   procedure Sync_Table_Columns (V : in out View_State);

   --  Render the full Task Manager UI onto C using strictly standard CuBit.UI widgets.
   procedure Render
     (V       : in out View_State;
      C       : UI.Canvas;
      UI_St   : in out State.UI_State;
      Map     : in out Controls.Control_Map;
      Bounds  : UI.Rect;
      Damage  : UI.Rect;
      Colors  : UI.Theme;
      Request : out Action_Request);

   --  Handle keyboard chord (physical key + modifiers).
   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      UI_St   : in out State.UI_State;
      Changed : out Boolean;
      Request : out Action_Request);

   --  Handle UTF-8 typed text (for filter input or modal prompt).
   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Changed : out Boolean);

   --  Handle pointer event; returns True in Consumed if modal/popup took it.
   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out Controls.Control_Map;
      UI_St    : in out State.UI_State;
      Action   : Controls.Pointer_Action;
      X, Y     : Natural;
      Consumed : out Boolean;
      Changed  : out Boolean;
      Request  : out Action_Request);

   --  Handle mouse wheel delta over popups or table.
   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Changed : out Boolean);

end Tasks_View;
