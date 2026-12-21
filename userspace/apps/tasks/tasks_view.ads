------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure CuBit.UI.Boxes HIG-compliant view and input controller for Task
--  Manager (tasks.app, APP-001.11). Runs identically on native CuBit and
--  hosted Linux test/PNG harnesses using CuBit.UI.Boxes, Boxes.Render,
--  cached CuBit Isometric CVIF icons, Context_Help, and 3D-beveled widgets.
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
with Tasks_Model;

package Tasks_View is
   package M        renames Tasks_Model;
   package UI       renames CuBit.UI;
   package B        renames CuBit.UI.Boxes;
   package Controls renames CuBit.UI.Controls;
   package State    renames CuBit.UI.State;
   package Tables   renames CuBit.UI.Tables;
   package Combo    renames CuBit.UI.Combo_Boxes;
   package Menus    renames CuBit.UI.Menus;
   package Dialogs  renames CuBit.UI.Message_Dialogs;
   package Tooltips renames CuBit.UI.Tooltips;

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

   --  Cached CuBit Isometric CVIF icons (decoded once in Initialize).
   type Toolbar_Icon_Kind is (Icon_Refresh, Icon_Copy, Icon_Pause, Icon_Resume);
   type Toolbar_Icon_Array is array (Toolbar_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is
     (Hero_Text,
      Hero_Files,
      Hero_Browser,
      Hero_Tasks,
      Hero_Console,
      Hero_SSH,
      Hero_System,
      Hero_Gpu,
      Hero_Devices,
      Hero_Network,
      Hero_Storage,
      Hero_Audio,
      Hero_Secrets,
      Hero_Power,
      Hero_Metrics,
      Hero_Service,
      Hero_Component,
      Hero_App);
   type Hero_Icon_Array is array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type Zone_Caption_Ptr is access String;
   type Zone_Caption_Array is array (1 .. M.Max_Zones) of Zone_Caption_Ptr;

   type View_State is limited record
      Model             : M.Model_State;
      Filter_Edit       : Filter_Edits.Edit_State;
      Filter_Focused    : Boolean := False;

      --  Boxes layout tree (audited by CuBit.UI.Test_Audit.Audit_Layout).
      Layout            : B.Tree (Capacity => 256, Text_Capacity => 4_096);

      --  Split pane, inspector scroll, and table scroll/column state.
      Split_Pos         : Natural := 720;
      Split_User_Set    : Boolean := False;
      Inspector_Scroll  : Natural := 0;
      Scroll_Row        : Natural := 0;
      Visible_Rows_Page : Positive := 12;
      Hovered_Row       : Natural := 0;
      Table_Columns     : Tables.Column_Layout;
      Table_Rows_Rect   : UI.Rect := (others => 0);

      --  Combo box states (Zone filter + Column preset) and Menu bar.
      Zone_Combo        : Combo.Combo_State;
      Preset_Combo      : Combo.Combo_State;
      Zone_Captions     : Zone_Caption_Array := [others => null];
      Menu_State        : Menus.Menu_State;

      --  Authority capability flags (supplied by native host).
      Can_Control_Zones   : Boolean := False;
      Can_Reap_Components : Boolean := False;

      --  Cached CuBit Isometric CVIF artwork.
      Toolbar_Icons     : Toolbar_Icon_Array;
      Hero_Icons        : Hero_Icon_Array;
      Icons_Loaded      : Boolean := False;

      --  Contextual help & hover tooltips.
      Tips              : aliased Tooltips.Tip_Table;
      Tip               : Tooltips.Tooltip;
      Help_Dialog       : aliased Dialogs.Dialog;
      Help_Art          : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID  : Controls.Control_ID := Controls.NO_CONTROL;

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
     (V                   : in out View_State;
      Can_Control_Zones   : Boolean := False;
      Can_Reap_Components : Boolean := False);

   procedure Set_Notice (V : in out View_State; Text : String);
   procedure Clear_Notice (V : in out View_State);

   function Modal_Open (V : View_State) return Boolean is
     (Dialogs.Is_Open (V.Confirm) or else Dialogs.Is_Open (V.Help_Dialog));

   function All_Icons_Loaded (V : View_State) return Boolean;

   --  Synchronize table column layout widths/sort indicator with V.Model.
   procedure Sync_Table_Columns (V : in out View_State);

   --  Render the full Task Manager UI onto C using CuBit.UI.Boxes + Boxes.Render.
   procedure Render
     (V       : aliased in out View_State;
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

   --  Handle mouse wheel delta over popups, inspector scroll, or table.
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

end Tasks_View;
