------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG & CuBit.UI.Boxes View for photos.app (APP-010.7):
--  Single-photo swiping stage + theme-aware beveled filmstrip, scannable
--  Grid preview, live toolbar search (filename / EXIF / object tags),
--  scrollable Precision Form EXIF Inspector, cached CuBit Isometric icons,
--  contextual help bubbles, and quiet Status_Lines with raised keycaps.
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
with CuBit.UI.Tooltips;
with Photos_Model;

package Photos_View is
   package B            renames CuBit.UI.Boxes;
   package Search_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);

   type Host_Action is
     (Action_None,
      Action_Selection_Changed,
      Action_Set_Wallpaper,
      Action_Export_PNG,
      Action_Close);

   --  Cached CuBit Isometric icons (decoded once at Initialize).
   type Small_Icon_Kind is
     (Icon_Photos,
      Icon_Files,
      Icon_Save,
      Icon_Rotate_Ccw,
      Icon_Rotate_Cw,
      Icon_Reset,
      Icon_Sidebar,
      Icon_Arrow_Back,
      Icon_Arrow_Fwd,
      Icon_Video,
      Icon_Tag);
   type Small_Icon_Array is
     array (Small_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is (Hero_Photos, Hero_Video);
   type Hero_Icon_Array is
     array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type View_State is limited record
      Model            : Photos_Model.Model_State;

      --  Canonical CuBit.UI.Boxes layout tree (audited by Test_Audit.Audit_Layout)
      Layout           : B.Tree (Capacity => 192, Text_Capacity => 4_096);

      --  Cached CuBit Isometric artwork
      Small_Icons      : Small_Icon_Array;
      Hero_Icons       : Hero_Icon_Array;
      Empty_Icon       : aliased CuBit.UI.Icons.Icon_Object (48);
      Icons_Loaded     : Boolean := False;

      --  Tooltips & contextual help modal
      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;

      --  Widget & scroll state
      Menu_State       : CuBit.UI.Menus.Menu_State;
      Split_Pos        : Natural := 0;
      Split_Sized      : Boolean := False;
      Insp_Scroll_Y    : Natural := 0;
      Grid_Scroll_Y    : Natural := 0;
      Grid_Max_Scroll  : Natural := 0;
      Sort_Combo       : CuBit.UI.Combo_Boxes.Combo_State;
      Search_Edit      : Search_Edits.Edit_State;
      Search_Focus     : Boolean := False;

      --  Panning state (when zoomed 100% / 200%)
      Panning          : Boolean := False;
      Pan_Origin_X     : Natural := 0;
      Pan_Origin_Y     : Natural := 0;
      Pan_Start_X      : Integer := 0;
      Pan_Start_Y      : Integer := 0;

      --  Transient feedback notice (empty at rest per HIG quiet chrome)
      Status_Text      : String (1 .. 96) := [others => ' '];
      Status_Len       : Natural := 0;
      Export_Error     : Boolean := False;
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True);

   procedure Set_Status (V : in out View_State; Msg : String);
   procedure Clear_Status (V : in out View_State);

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
      Handled : out Boolean;
      Action  : out Host_Action);

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64;
   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect);
   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect);
end Photos_View;
