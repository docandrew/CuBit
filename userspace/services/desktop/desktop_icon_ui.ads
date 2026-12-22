------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure host-testable CuBit.UI.Popup_Menus context menus and CuBit.UI.Boxes
--  modals (New Folder, Rename, Delete confirmation, Properties) for CuBit
--  Desktop Icons. Uses UI-066 unified retained Boxes controls, Focus_State,
--  and Widget_Key handles; audited via CuBit.UI.Test_Audit.Audit_Layout
--  in both Light and Dark themes (tests/desktop-icons).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes;
with CuBit.UI.Boxes.Events;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Controls;
with CuBit.UI.Editor;
with CuBit.UI.Focus;
with CuBit.UI.Popup_Menus;
with CuBit.UI.State;
with Desktop_Icon_Grid;

package Desktop_Icon_UI is
   package UI  renames CuBit.UI;
   package B   renames CuBit.UI.Boxes;
   package BR  renames CuBit.UI.Boxes.Render;
   package BE  renames CuBit.UI.Boxes.Events;
   package Ctl renames CuBit.UI.Controls;
   package Ed  renames CuBit.UI.Editor;
   package Foc renames CuBit.UI.Focus;
   package PM  renames CuBit.UI.Popup_Menus;
   package G   renames Desktop_Icon_Grid;

   ---------------------------------------------------------------------------
   --  Context menu commands
   ---------------------------------------------------------------------------
   Cmd_None            : constant PM.Command := PM.NO_COMMAND;
   Cmd_New_Folder      : constant PM.Command := 101;
   Cmd_Refresh         : constant PM.Command := 102;
   Cmd_Clean_Up        : constant PM.Command := 103;
   Cmd_Sort_Manual     : constant PM.Command := 110;
   Cmd_Sort_Name       : constant PM.Command := 111;
   Cmd_Sort_Kind       : constant PM.Command := 112;
   Cmd_Sort_Type       : constant PM.Command := 113;
   Cmd_Size_32         : constant PM.Command := 120;
   Cmd_Size_48         : constant PM.Command := 121;
   Cmd_Size_64         : constant PM.Command := 122;
   Cmd_Open_Appearance : constant PM.Command := 130;
   Cmd_Open_Display    : constant PM.Command := 131;

   Cmd_Open            : constant PM.Command := 201;
   Cmd_Unpin           : constant PM.Command := 202;
   Cmd_Rename          : constant PM.Command := 203;
   Cmd_Delete          : constant PM.Command := 204;
   Cmd_Eject           : constant PM.Command := 205;
   Cmd_Properties      : constant PM.Command := 206;
   Cmd_Open_In_Zone_Base : constant PM.Command := 300;
   Max_Zone_Entries      : constant := 16;

   type Zone_Entry is record
      Label : String (1 .. 40) := [others => ' '];
      Len   : Natural range 0 .. 40 := 0;
   end record;
   type Zone_List is array (1 .. Max_Zone_Entries) of Zone_Entry;

   procedure Build_Background_Menu
     (Model            : out PM.Model;
      Preset           : G.Icon_Size_Preset;
      Sort             : G.Sort_Mode;
      Can_Create_Files : Boolean);

   procedure Build_Item_Menu
     (Model      : out PM.Model;
      Item       : G.Desktop_Item;
      Zones      : Zone_List;
      Zone_Count : Natural);

   ---------------------------------------------------------------------------
   --  Typed Widget_Keys for Desktop Icons modals
   ---------------------------------------------------------------------------
   Key_Input  : constant Ctl.Widget_Key := Ctl.Make_Key (Ctl.Action_Group (70), 1);
   Key_Cancel : constant Ctl.Widget_Key := Ctl.Make_Key (Ctl.Action_Group (70), 2);
   Key_Submit : constant Ctl.Widget_Key := Ctl.Make_Key (Ctl.Action_Group (70), 3);

   ---------------------------------------------------------------------------
   --  Desktop Icons Modal (Boxes + Boxes.Render + Boxes.Events)
   ---------------------------------------------------------------------------
   type Modal_Kind is
     (Modal_None,
      Modal_New_Folder,
      Modal_Rename,
      Modal_Delete,
      Modal_Properties);

   type Modal_Outcome is
     (Outcome_None,
      Outcome_Cancelled,
      Outcome_Create_Folder,
      Outcome_Rename_Entry,
      Outcome_Delete_Entry);

   type Modal_State is record
      Kind        : Modal_Kind := Modal_None;
      Item        : G.Desktop_Item;
      Zone_Name   : String (1 .. 48) := [others => ' '];
      Zone_Len    : Natural range 0 .. 48 := 0;
      Error_Text  : String (1 .. 80) := [others => ' '];
      Error_Len   : Natural range 0 .. 80 := 0;
      Edit        : aliased Ed.Edit_State;
      Focus       : aliased Foc.Focus_State;
      UI_State    : CuBit.UI.State.UI_State;
      Controls    : Ctl.Control_Map;
      Tree        : B.Tree (Capacity => 96, Text_Capacity => 2_048);
      Layout_W    : Natural := 380;
      Layout_H    : Natural := 220;
      Dirty       : Boolean := True;
   end record;

   function Is_Open (M : Modal_State) return Boolean is (M.Kind /= Modal_None);

   procedure Close (M : in out Modal_State);

   procedure Open_New_Folder (M : in out Modal_State; Zone_Label : String);
   procedure Open_Rename (M : in out Modal_State; Item : G.Desktop_Item; Zone_Label : String);
   procedure Open_Delete (M : in out Modal_State; Item : G.Desktop_Item; Zone_Label : String);
   procedure Open_Properties (M : in out Modal_State; Item : G.Desktop_Item; Zone_Label : String);

   function Input_Text (M : Modal_State) return String;

   --  Measure required modal dimensions so the compositor dynamically sizes
   --  its Desktop_Layer to fit the modal cleanly without clipping.
   procedure Measure
     (M      : in out Modal_State;
      Max_W  : Natural;
      Max_H  : Natural;
      Out_W  : out Positive;
      Out_H  : out Positive);

   --  Render modal onto local Canvas (0, 0, W, H). Optionally populates A11y
   --  for CuBit.UI.Test_Audit.Audit_Layout verification.
   procedure Render
     (M      : in out Modal_State;
      Canvas : UI.Canvas;
      Th     : UI.Theme;
      A11y   : Ctl.Accessibility_Sink := null);

   procedure Handle_Pointer
     (M       : in out Modal_State;
      Action  : Ctl.Pointer_Action;
      Local_X : Natural;
      Local_Y : Natural;
      Changed : out Boolean;
      Outcome : out Modal_Outcome);

   procedure Handle_Key
     (M       : in out Modal_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Ch      : Character;
      Changed : out Boolean;
      Outcome : out Modal_Outcome);
end Desktop_Icon_UI;
