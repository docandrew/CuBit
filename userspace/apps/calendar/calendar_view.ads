------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy 3D-beveled view for calendar.app: Month view (built on the
--  reusable CuBit.UI.Calendar_Grids toolkit widget), Week hourly view, Agenda
--  table view, Day Inspector sidebar (live Weather forecast + Schedule +
--  clickable Note To-Dos), Add Event modal, and Status_Lines footer.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Calendar_Grids;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Controls;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.State;
with CuBit.UI.Tables;
with Calendar_Icons;
with Calendar_Model;

package Calendar_View is
   package UI       renames CuBit.UI;
   package CG       renames CuBit.UI.Calendar_Grids;
   package Combo    renames CuBit.UI.Combo_Boxes;
   package Controls renames CuBit.UI.Controls;
   package Menus    renames CuBit.UI.Menus;
   package State    renames CuBit.UI.State;
   package Tables   renames CuBit.UI.Tables;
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
      Date      : CG.Calendar_Date := (2026, 12, 16);
      Is_Todo   : Boolean := False;
      Slot      : Natural := 0;
   end record;

   type Agenda_Array is array (1 .. Max_Agenda_Rows) of Agenda_Row;

   type View_State is record
      Model          : M.Calendar_State;
      Icons          : Calendar_Icons.Icon_Cache;
      Menu_State     : Menus.Menu_State;
      Holiday_Combo  : Combo.Combo_State;
      Split_Pos      : Natural := 760;
      Split_Sized    : Boolean := False;

      Grid_Layout    : CG.Grid_Layout;
      Has_Hover      : Boolean := False;
      Hovered_Date   : CG.Calendar_Date := (2026, 12, 16);

      Week_Rect      : UI.Rect := (others => 0);
      Week_Start     : CG.Calendar_Date := (2026, 12, 13);

      Agenda_Cols    : Tables.Column_Layout;
      Agenda_Rows_R  : UI.Rect := (others => 0);
      Agenda_Items   : Agenda_Array;
      Agenda_Count   : Natural := 0;
      Agenda_Sel     : Natural := 1;
      Agenda_Hover   : Natural := 0;

      Schedule_Rect  : UI.Rect := (others => 0);
      Day_Ev_Slots   : M.Slot_List := [others => 0];
      Day_Ev_Count   : Natural := 0;

      Add_Modal      : Boolean := False;
      Add_Focus      : Modal_Focus := MF_Title;
      Title_Edit     : Title_Edits.Edit_State;
      Time_Edit      : Time_Edits.Edit_State;
      Add_Category   : M.Event_Category := M.Cat_Work;

      Notice_Buf     : String (1 .. 96) := [others => ' '];
      Notice_Len     : Natural := 0;
      Last_Bounds    : UI.Rect := (0, 0, 1100, 720);
   end record;

   procedure Initialize (V : out View_State; Seed_Examples : Boolean := False);
   procedure Sync_Holiday_Combo (V : in out View_State);
   procedure Rebuild_Agenda (V : in out View_State);

   procedure Render
     (V      : in out View_State;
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
end Calendar_View;
