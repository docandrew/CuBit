------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view for Archive Manager (archives.app):
--  built on CuBit.UI.Boxes + Boxes.Render, cached CuBit Isometric CVIF
--  icons, Precision Form metadata, contextual help, quiet chrome at rest,
--  and exception-only badges.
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
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with CuBit.UI.Tree_Tables;
with Archives_Model;

package Archives_View is
   package B renames CuBit.UI.Boxes;

   type Host_Action is
     (Action_None,
      Action_Progress_Changed,
      Action_Open_Cycle,
      Action_New_Archive,
      Action_Add_File,
      Action_Extract_All,
      Action_Test_Integrity,
      Action_Close);

   package Filter_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);

   type Toolbar_Icon_Kind is
     (Icon_Open, Icon_New, Icon_Add, Icon_Extract, Icon_Verify);
   type Toolbar_Icon_Array is
     array (Toolbar_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is
     (Icon_Archive, Icon_Archive_Zip, Icon_Archive_Tar,
      Icon_File_Generic, Icon_File_Ada, Icon_File_Ccl, Icon_File_Md, Icon_File_Txt,
      Icon_Folder, Icon_Blocked, Icon_Shield);
   type Hero_Icon_Array is
     array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type View_State is limited record
      Model            : Archives_Model.Studio_Archive;
      Layout           : B.Tree (Capacity => 160, Text_Capacity => 4_096);
      Menu_State       : CuBit.UI.Menus.Menu_State;
      Split_Pos        : Natural := 0;
      Split_Sized      : Boolean := False;
      Inspector_Scroll : Natural := 0;
      Format_Combo     : CuBit.UI.Combo_Boxes.Combo_State;
      Filter_Edit      : Filter_Edits.Edit_State;
      Filter_Focus     : Boolean := False;
      Tree_View        : CuBit.UI.Tree_Tables.View;
      Tree_Area        : CuBit.UI.Rect := (0, 0, 0, 0);
      Demo_Cycle       : Natural := 0;
      Now_Ms           : Interfaces.Unsigned_64 := 0;
      Show_Notice      : Boolean := False;
      Pointer_X        : Natural := 0;
      Pointer_Y        : Natural := 0;

      Toolbar_Icons    : Toolbar_Icon_Array;
      Hero_Icons       : Hero_Icon_Array;
      Empty_Icon       : aliased CuBit.UI.Icons.Icon_Object (48);
      Icons_Loaded     : Boolean := False;

      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True);

   function All_Icons_Loaded (V : View_State) return Boolean;
   function Help_Dialog_Open (V : View_State) return Boolean;
   procedure Open_Safety_Help (V : in out View_State);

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

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean);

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

   procedure Pointer_Moved
     (V      : in out View_State;
      Map    : CuBit.UI.Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out CuBit.UI.Rect);

   function Next_Tooltip_Deadline (V : View_State) return Interfaces.Unsigned_64;

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out CuBit.UI.Rect);

   procedure Dismiss_Tooltip
     (V      : in out View_State;
      Damage : out CuBit.UI.Rect);
end Archives_View;
