------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view for devices.app (lspci + lsusb + ACPI),
--  built on CuBit.UI.Boxes + Boxes.Render.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Clipboard_Text;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Editor;
with CuBit.UI.Focus;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Icons;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with CuBit.UI.Trees;
with Devices_Model;

package Devices_View is
   CONTROL_REFRESH       : constant CuBit.UI.Controls.Control_ID := 1;
   CONTROL_SPLITTER      : constant CuBit.UI.Controls.Control_ID := 2;
   CONTROL_SCROLLBAR     : constant CuBit.UI.Controls.Control_ID := 3;
   CONTROL_COPY_DETAILS  : constant CuBit.UI.Controls.Control_ID := 4;
   CONTROL_DETAIL_SCROLL : constant CuBit.UI.Controls.Control_ID := 5;
   LAYOUT_TREE_AREA      : constant CuBit.UI.Boxes.Widget_Id := 6;
   LAYOUT_STATUS_BAR     : constant CuBit.UI.Boxes.Widget_Id := 7;
   CONTROL_HELP_INSPECT  : constant CuBit.UI.Controls.Control_ID := 8;
   CONTROL_HELP_IRQ      : constant CuBit.UI.Controls.Control_ID := 9;
   CONTROL_FILTER_FIELD  : constant CuBit.UI.Controls.Control_ID := 10;
   CONTROL_FILTER_CLEAR  : constant CuBit.UI.Controls.Control_ID := 11;
   CONTROL_TREE_FIRST    : constant CuBit.UI.Controls.Control_ID := 20;

   DETAILS_TEXT_CAPACITY : constant := 4_096;

   type Toolbar_Icon_Kind is (Icon_Refresh, Icon_Copy);
   type Toolbar_Icon_Array is array (Toolbar_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Detail_Icon_Kind is
     (Icon_System,
      Icon_Motherboard,
      Icon_Cpu,
      Icon_Memory,
      Icon_Devices,
      Icon_Nvme,
      Icon_Ssd,
      Icon_Network,
      Icon_Gpu_Card,
      Icon_Audio,
      Icon_Usb_Port,
      Icon_Usb_Plug,
      Icon_Mouse,
      Icon_Security,
      Icon_Power);
   type Detail_Icon_Array is array (Detail_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type Host_Action is
     (Action_None,
      Action_Refresh,
      Action_Copy_Details,
      Action_Close);

   type View_State is limited record
      Model            : Devices_Model.Model_State;
      Layout           : CuBit.UI.Boxes.Tree (Capacity => 220, Text_Capacity => 6_144);
      Toolbar_Icons    : Toolbar_Icon_Array;
      Detail_Icons     : Detail_Icon_Array;
      Tree_Art         : aliased CuBit.UI.Icon_Catalogs.Context (16);
      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
      Details_Text     : Clipboard_Text.Builder (DETAILS_TEXT_CAPACITY);
      Tree             : CuBit.UI.Trees.Tree_State;
      Tree_Focused     : Boolean := True;
      Filter_Focused   : Boolean := False;
      Filter_Edit      : aliased CuBit.UI.Editor.Edit_State;
      Focus            : aliased CuBit.UI.Focus.Focus_State;
      Split_Position   : Natural := 320;
      Last_Tree_Bounds : CuBit.UI.Rect := (others => 0);
      Notice_Len       : Natural range 0 .. 48 := 0;
      Notice           : String (1 .. 48) := [others => ' '];
      Initialized      : Boolean := False;
   end record;

   procedure Initialize (V : in out View_State);

   procedure Set_Notice (V : in out View_State; Text : String);
   procedure Clear_Notice (V : in out View_State);
   function Details_Clipboard_Text (V : View_State) return String;

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme);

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

   procedure Handle_Pointer_Down
     (V       : in out View_State;
      X, Y    : Natural;
      Changed : out Boolean);

   procedure Handle_Pointer_Up
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      X, Y    : Natural;
      Changed : out Boolean;
      Action  : out Host_Action;
      Now_Ms  : Unsigned_64 := 0);

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Changed : out Boolean);

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64;
   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect);
   procedure Pointer_Moved
     (V      : in out View_State;
      Map    : CuBit.UI.Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect);
   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect);
end Devices_View;
