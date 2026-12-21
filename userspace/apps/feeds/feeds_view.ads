------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant UI view for CuBit Daily Brief & Feeds
--  (feeds.app): CuBit.UI.Boxes responsive 3-pane stream, cached CuBit
--  Isometric icons, Morning Edition Newspaper Reader mode, auto-sized Add
--  Feed modal, contextual help, and built-in Podcast transport bar.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Line_Edits;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with Feeds_Model;

package Feeds_View is
   package B renames CuBit.UI.Boxes;
   package Field_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 160);

   type Host_Action is (Action_None, Action_State_Changed, Action_Export_PDF, Action_Close);

   type Focus_Field is (Focus_None, Focus_Search, Focus_Sub_Title, Focus_Sub_URL);

   type Toolbar_Icon_Kind is
     (Icon_Feeds,
      Icon_Pdf,
      Icon_Web,
      Icon_Sync,
      Icon_Clipboard,
      Icon_Notes,
      Icon_Bookmark,
      Icon_Mail,
      Icon_Signal,
      Icon_Podcast,
      Icon_Media_Play,
      Icon_Media_Pause,
      Icon_Lock,
      Icon_Weather,
      Icon_Warning);

   type Toolbar_Icon_Array is
     array (Toolbar_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is
     (Hero_Feeds,
      Hero_Docs,
      Hero_Web,
      Hero_Podcast,
      Hero_Mail,
      Hero_Signal,
      Hero_Notes);

   type Hero_Icon_Array is
     array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type View_State is limited record
      Model            : Feeds_Model.App_State;
      Search_Edit      : Field_Edits.Edit_State;
      Sub_Title        : Field_Edits.Edit_State;
      Sub_URL          : Field_Edits.Edit_State;
      Sub_Is_Podcast   : Boolean := False;
      Sub_Error        : String (1 .. 64) := [others => ' '];
      Sub_Error_Len    : Natural range 0 .. 64 := 0;
      Focus            : Focus_Field := Focus_None;
      Show_Notice      : Boolean := False;

      --  Responsive split positions & scroll offsets (retained via Boxes.Render)
      Outer_Split      : Natural := 212;
      Inner_Split      : Natural := 332;
      Sidebar_Scroll   : Natural := 0;
      Sidebar_Max_Scr  : Natural := 0;
      Sidebar_Bounds   : CuBit.UI.Rect := (others => 0);
      Stream_Scroll    : Natural := 0;
      Stream_Max_Scr   : Natural := 0;
      Stream_Bounds    : CuBit.UI.Rect := (others => 0);
      Reader_Scroll    : Natural := 0;
      Paper_Scroll     : Natural := 0;
      Empty_Scroll     : Natural := 0;

      --  Boxes layout trees (main window & Add Feed modal)
      Layout           : B.Tree (Capacity => 256, Text_Capacity => 8_192);
      Modal_Layout     : B.Tree (Capacity => 64, Text_Capacity => 2_048);

      --  Cached CuBit Isometric CVIF artwork (loaded once in Initialize)
      Toolbar_Icons    : Toolbar_Icon_Array;
      Hero_Icons       : Hero_Icon_Array;
      Icons_Loaded     : Boolean := False;

      --  Contextual help & tooltips
      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
      Initialized      : Boolean := False;
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False);

   function All_Icons_Loaded (V : View_State) return Boolean;

   procedure Render
     (V        : aliased in out View_State;
      C        : CuBit.UI.Canvas;
      UI_St    : in out CuBit.UI.State.UI_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Bounds   : CuBit.UI.Rect;
      Damage   : CuBit.UI.Rect;
      Colors   : CuBit.UI.Theme;
      Action   : out Host_Action);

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

   procedure Handle_Pointer
     (V        : in out View_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Hit      : CuBit.UI.Controls.Control_ID;
      Act      : CuBit.UI.Controls.Pointer_Action;
      X, Y     : Natural;
      Handled  : out Boolean;
      Host_Act : out Host_Action;
      Now_Ms   : Unsigned_64 := 0);

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean);

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64;

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect);

   procedure Dismiss_Tooltip
     (V      : in out View_State;
      Damage : out CuBit.UI.Rect);

end Feeds_View;
