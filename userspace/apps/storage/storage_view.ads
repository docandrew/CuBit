------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant 3-Tab view for Storage, Snapshots & Storehouse
--  Manager (storage.app, APP-010.12) using CuBit.UI.Boxes, cached CuBit
--  Isometric icons, contextual help, and destructive action confirmations.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Line_Edits;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tables;
with CuBit.UI.Tooltips;
with CuBit.UI.Tree_Tables;
with Storage_Model;

package Storage_View is
   package B renames CuBit.UI.Boxes;
   package Pkg_Filter_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 48);

   --  Stable control IDs referenced by hosted tests & keyboard routing.
   ID_BTN_SCAN  : constant CuBit.UI.Controls.Control_ID := 10;
   ID_TABS_MAIN : constant CuBit.UI.Controls.Control_ID := 15; -- 15..17

   type Host_Action is
     (Action_None,
      Action_Usage_Changed,
      Action_Close);

   type Active_Modal_Kind is
     (Modal_None,
      Modal_Confirm_GC,
      Modal_Confirm_Switch);

   type Action_Icon_Kind is
     (Icon_Scan,
      Icon_Snapshot,
      Icon_Clean,
      Icon_Verify,
      Icon_Rollback,
      Icon_Export,
      Icon_Compare,
      Icon_Pin,
      Icon_Star_On,
      Icon_Star_Off);
   type Action_Icon_Array is array (Action_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is
     (Hero_Volume,
      Hero_Block,
      Hero_Snapshot,
      Hero_Package,
      Hero_Executable,
      Hero_Library,
      Hero_Toolchain,
      Hero_Warning,
      Hero_Rollback);
   type Hero_Icon_Array is array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type View_State is limited record
      Model            : Storage_Model.Storage_State;
      Vol_Combo        : CuBit.UI.Combo_Boxes.Combo_State;
      Filter_Edit      : Pkg_Filter_Edits.Edit_State;
      Filter_Focus     : Boolean := False;

      --  CuBit.UI.Boxes trees (main window + confirmation modals)
      Layout           : B.Tree (Capacity => 256, Text_Capacity => 6_144);
      Modal_Tree       : B.Tree (Capacity => 64, Text_Capacity => 2_048);

      --  Split positions & inspector scroll offsets per tab
      Disk_Split       : Natural := 0;
      Disk_Sized       : Boolean := False;
      Disk_Scroll      : Natural := 0;

      Snap_Split       : Natural := 0;
      Snap_Sized       : Boolean := False;
      Snap_Mono_Scroll : Natural := 0;
      Snap_Mono_Max    : Natural := 0;
      Snap_Mono_Area   : CuBit.UI.Rect := (0, 0, 0, 0);

      Store_Split      : Natural := 0;
      Store_Sized      : Boolean := False;
      Store_Scroll     : Natural := 0;

      --  Tab 1 Tree_Table state
      Dir_Tree         : CuBit.UI.Tree_Tables.View;
      Dir_Area         : CuBit.UI.Rect := (0, 0, 0, 0);

      --  Tab 2 Snapshots table state
      Snap_Cols        : CuBit.UI.Tables.Column_Layout;
      Snap_Hover       : Natural := 0;

      --  Tab 3 Storehouse table state
      Pkg_Cols         : CuBit.UI.Tables.Column_Layout;
      Pkg_Hover        : Natural := 0;

      --  Destructive confirmation modal state
      Active_Modal     : Active_Modal_Kind := Modal_None;
      Pending_Switch   : Storage_Model.Snap_Index := 1;

      --  Cached CuBit Isometric icons (decoded once in Initialize)
      Action_Icons     : Action_Icon_Array;
      Hero_Icons       : Hero_Icon_Array;
      Icons_Loaded     : Boolean := False;

      --  Contextual help & tooltips
      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;

      --  Quiet-at-rest transient status notice (only shown after user actions)
      Show_Notice      : Boolean := False;
      Now_Ms           : Interfaces.Unsigned_64 := 0;
   end record;

   procedure Initialize (V : in out View_State);

   procedure Render
     (V      : aliased in out View_State;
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

   function Is_Modal_Open (V : View_State) return Boolean;
   function Next_Tooltip_Deadline (V : View_State) return Interfaces.Unsigned_64;
   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out CuBit.UI.Rect);
   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect);
end Storage_View;
