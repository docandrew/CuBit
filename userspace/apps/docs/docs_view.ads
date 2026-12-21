------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view for Document & PDF Viewer (docs.app,
--  APP-010.13): declarative CuBit.UI.Boxes layout, cached CuBit Isometric
--  icons, Precision Form properties inspector, contextual help, and quiet
--  status chrome.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Document;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with Docs_Model;

package Docs_View is
   package B renames CuBit.UI.Boxes;
   package Search_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);

   type Host_Action is
     (Action_None,
      Action_Open_File,
      Action_Copy_Page,
      Action_Reading_Changed,
      Action_Close);

   type Toolbar_Icon_Kind is (Icon_Open, Icon_Sidebar, Icon_Bookmark, Icon_Copy);
   type Toolbar_Icon_Array is array (Toolbar_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is (Hero_Pdf, Hero_Reference, Hero_Md, Hero_Bookmark, Hero_Lock, Hero_Warning);
   type Hero_Icon_Array is array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type Outline_Row_Hit is record
      Item_Idx : Positive := 1;
      Row_Rect : CuBit.UI.Rect := (0, 0, 0, 0);
      Toggle_X : Natural := 0;
   end record;
   type Outline_Hit_Array is array (1 .. CuBit.Document.MAX_OUTLINE) of Outline_Row_Hit;

   type View_State is limited record
      Model            : Docs_Model.Reader_State;
      Layout           : B.Tree (Capacity => 160, Text_Capacity => 4_096);
      Menu_State       : CuBit.UI.Menus.Menu_State;
      Split_Pos        : Natural := 0;
      Split_Sized      : Boolean := False;
      Search_Edit      : Search_Edits.Edit_State;
      Search_Focus     : Boolean := False;
      Outline_Area     : CuBit.UI.Rect := (0, 0, 0, 0);
      Outline_Scroll   : Natural := 0;
      Outline_Hits     : Outline_Hit_Array;
      Outline_Hit_Cnt  : Natural := 0;
      Paper_Area       : CuBit.UI.Rect := (0, 0, 0, 0);
      Bookmarks_Scroll : Natural := 0;
      Info_Scroll      : Natural := 0;
      Pointer_X        : Natural := 0;
      Pointer_Y        : Natural := 0;

      Notice           : String (1 .. 96) := [others => ' '];
      Notice_Len       : Natural := 0;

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

   procedure Set_Notice (V : in out View_State; Msg : String);
   procedure Clear_Notice (V : in out View_State);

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
      Action  : out Host_Action;
      Now_Ms  : Unsigned_64 := 0);

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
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

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64;

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect);

   procedure Dismiss_Tooltip
     (V      : in out View_State;
      Damage : out CuBit.UI.Rect);
end Docs_View;
