------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  3-Tab CuBit.UI Alloy View for Storage, Snapshots & Storehouse Manager
--  (storage.app, APP-010.12). Strictly uses 3D-beveled CuBit.UI widgets.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Controls;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.State;
with CuBit.UI.Tables;
with CuBit.UI.Tree_Tables;
with Storage_Model;

package Storage_View is
   package Pkg_Filter_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 48);

   type Host_Action is
     (Action_None,
      Action_Usage_Changed,
      Action_Close);

   type View_State is record
      Model         : Storage_Model.Storage_State;
      Menu_State    : CuBit.UI.Menus.Menu_State;
      Vol_Combo     : CuBit.UI.Combo_Boxes.Combo_State;
      Filter_Edit   : Pkg_Filter_Edits.Edit_State;
      Filter_Focus  : Boolean := False;

      --  Split positions per tab
      Disk_Split    : Natural := 0;
      Disk_Sized    : Boolean := False;
      Snap_Split    : Natural := 0;
      Snap_Sized    : Boolean := False;
      Store_Split   : Natural := 0;
      Store_Sized   : Boolean := False;

      --  Tab 1 Tree_Table state
      Dir_Tree      : CuBit.UI.Tree_Tables.View;
      Dir_Area      : CuBit.UI.Rect := (0, 0, 0, 0);

      --  Tab 2 Snapshots table state
      Snap_Cols     : CuBit.UI.Tables.Column_Layout;
      Snap_Hover    : Natural := 0;

      --  Tab 3 Storehouse table state
      Pkg_Cols      : CuBit.UI.Tables.Column_Layout;
      Pkg_Hover     : Natural := 0;

      Now_Ms        : Interfaces.Unsigned_64 := 0;
   end record;

   procedure Initialize (V : in out View_State);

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
end Storage_View;
