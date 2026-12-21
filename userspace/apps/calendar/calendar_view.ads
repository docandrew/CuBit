------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view for calendar.app (APP-010.4): built on
--  CuBit.UI.Boxes + Boxes.Render with cached CuBit Isometric CVIF icons,
--  contextual help bubbles, Month/Week/Agenda views (CuBit.UI.Calendar_Grids),
--  scrollable Day Inspector (live Weather forecast + Schedule + clickable Note
--  To-Dos), auto-sized Add Event modal, and quiet Status_Lines footer.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Calendar_Grids;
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
with Calendar_Icons;
with Calendar_Model;

package Calendar_View is
   package UI       renames CuBit.UI;
   package B        renames CuBit.UI.Boxes;
   package CG       renames CuBit.UI.Calendar_Grids;
   package Combo    renames CuBit.UI.Combo_Boxes;
   package Controls renames CuBit.UI.Controls;
   package Dialogs  renames CuBit.UI.Message_Dialogs;
   package Menus    renames CuBit.UI.Menus;
   package State    renames CuBit.UI.State;
   package Tables   renames CuBit.UI.Tables;
   package Tooltips renames CuBit.UI.Tooltips;
   package M        renames Calendar_Model;

   package Title_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 56);
   package Time_Edits  is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 12);

   type Host_Action is
     (Action_None,
      Action_Events_Changed,
      Action_Todo_Toggled,
      Action_Holiday_Changed,
      Action_Export_ICS,
      Action_Close);

   type Modal_Focus is (MF_Title, MF_Time);

   Max_Agenda_Rows : constant := 64;

   type Agenda_Row is record
      Date    : CG.Calendar_Date := (2026, 12, 16);
      Is_Todo : Boolean := False;
      Slot    : Natural := 0;
   end record;

   type Agenda_Array is array (1 .. Max_Agenda_Rows) of Agenda_Row;

   --  Cached CuBit Isometric CVIF artwork (decoded once in Initialize).
   type Toolbar_Icon_Kind is
     (Icon_New_Event,
      Icon_Export,
      Icon_Arrow_Back,
      Icon_Arrow_Fwd,
      Icon_Trash);
   type Toolbar_Icon_Array is array (Toolbar_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is (Hero_Calendar, Hero_Weather);
   type Hero_Icon_Array is array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type Empty_Icon_Kind is (Empty_Schedule, Empty_Notes);
   type Empty_Icon_Array is array (Empty_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (24);

   type View_State is limited record
      Model            : M.Calendar_State;
      Icons            : Calendar_Icons.Icon_Cache;

      --  Declarative CuBit.UI.Boxes layout trees (audited via Test_Audit.Audit_Layout).
      Layout           : B.Tree (Capacity => 256, Text_Capacity => 4_096);
      Modal_Tree       : B.Tree (Capacity => 96, Text_Capacity => 1_536);

      --  Cached CuBit Isometric CVIF icons.
      Toolbar_Icons    : Toolbar_Icon_Array;
      Hero_Icons       : Hero_Icon_Array;
      Empty_Icons      : Empty_Icon_Array;
      Icons_Loaded     : Boolean := False;

      --  Menus, Combo, Contextual Help & Tooltips.
      Menu_State       : Menus.Menu_State;
      Holiday_Combo    : Combo.Combo_State;
      Tips             : aliased Tooltips.Tip_Table;
      Tip              : Tooltips.Tooltip;
      Help_Dialog      : aliased Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : Controls.Control_ID := Controls.NO_CONTROL;

      --  Split & Inspector scroll state.
      Split_Pos        : Natural := 760;
      Split_Sized      : Boolean := False;
      Inspector_Scroll : Natural := 0;
      Inspector_Rect   : UI.Rect := (others => 0);

      --  Calendar canvas interaction geometry.
      Grid_Layout      : CG.Grid_Layout;
      Has_Hover        : Boolean := False;
      Hovered_Date     : CG.Calendar_Date := (2026, 12, 16);

      Week_Rect        : UI.Rect := (others => 0);
      Week_Start       : CG.Calendar_Date := (2026, 12, 13);

      Agenda_Cols      : Tables.Column_Layout;
      Agenda_Rows_R    : UI.Rect := (others => 0);
      Agenda_Items     : Agenda_Array;
      Agenda_Count     : Natural := 0;
      Agenda_Sel       : Natural := 1;
      Agenda_Hover     : Natural := 0;

      Schedule_Rect    : UI.Rect := (others => 0);
      Day_Ev_Slots     : M.Slot_List := [others => 0];
      Day_Ev_Count     : Natural := 0;
      Day_Todo_Slots   : M.Slot_List := [others => 0];
      Day_Todo_Count   : Natural := 0;

      --  Add Event Modal state.
      Add_Modal        : Boolean := False;
      Add_Focus        : Modal_Focus := MF_Title;
      Title_Edit       : Title_Edits.Edit_State;
      Time_Edit        : Time_Edits.Edit_State;
      Add_Category     : M.Event_Category := M.Cat_Work;

      Pointer_X        : Natural := 0;
      Pointer_Y        : Natural := 0;

      Notice_Buf       : String (1 .. 96) := [others => ' '];
      Notice_Len       : Natural range 0 .. 96 := 0;
      Last_Bounds      : UI.Rect := (0, 0, 1160, 720);
   end record;

   procedure Initialize (V : in out View_State; Seed_Examples : Boolean := False);
   procedure Sync_Holiday_Combo (V : in out View_State);
   procedure Rebuild_Agenda (V : in out View_State);

   function All_Icons_Loaded (V : View_State) return Boolean;

   function Modal_Open (V : View_State) return Boolean is
     (V.Add_Modal or else Dialogs.Is_Open (V.Help_Dialog));

   procedure Render
     (V      : aliased in out View_State;
      C      : UI.Canvas;
      UI_St  : in out State.UI_State;
      Map    : in out Controls.Control_Map;
      Bounds : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      UI_St   : in out State.UI_State;
      Changed : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Changed : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out Controls.Control_Map;
      UI_St    : in out State.UI_State;
      Action_P : Controls.Pointer_Action;
      X, Y     : Natural;
      Consumed : out Boolean;
      Changed  : out Boolean;
      Action   : out Host_Action);

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Changed : out Boolean);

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
end Calendar_View;
