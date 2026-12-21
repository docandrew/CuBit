------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view for power.app: interactive Power
--  Topology graph, aligned Precision Form details with CuBit Isometric icons,
--  instant-apply CPU profile & battery threshold spinners, and quiet chrome.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Clipboard_Text;
with CuBit.CPU_Power;
with CuBit.Keys;
with CuBit.Power_Sources;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.Power_Topology;
with CuBit.UI.State;
with CuBit.UI.Tooltips;

package Power_App_View is
   package PS renames CuBit.Power_Sources;
   package CP renames CuBit.CPU_Power;
   package PT renames CuBit.UI.Power_Topology;

   CONTROL_REFRESH       : constant CuBit.UI.Controls.Control_ID := 1;
   CONTROL_PROF_EFF      : constant CuBit.UI.Controls.Control_ID := 2;
   CONTROL_PROF_BAL      : constant CuBit.UI.Controls.Control_ID := 3;
   CONTROL_PROF_PERF     : constant CuBit.UI.Controls.Control_ID := 4;
   CONTROL_CHK_AUTO_EFF  : constant CuBit.UI.Controls.Control_ID := 5;
   CONTROL_CHK_SHUTDOWN  : constant CuBit.UI.Controls.Control_ID := 6;
   CONTROL_SPLIT         : constant CuBit.UI.Controls.Control_ID := 7;
   CONTROL_DETAIL_SCROLL : constant CuBit.UI.Controls.Control_ID := 8;
   LAYOUT_TOPO_AREA      : constant CuBit.UI.Boxes.Widget_Id := 9;
   CONTROL_COPY_DETAILS  : constant CuBit.UI.Controls.Control_ID := 10;
   LAYOUT_STATUS_BAR     : constant CuBit.UI.Boxes.Widget_Id := 11;

   --  Spinners reserve baseID (down) and baseID + 1 (up)
   CONTROL_EFF_SPIN      : constant CuBit.UI.Controls.Control_ID := 20; -- 20..21
   CONTROL_REST_SPIN     : constant CuBit.UI.Controls.Control_ID := 22; -- 22..23
   CONTROL_LOW_SPIN      : constant CuBit.UI.Controls.Control_ID := 24; -- 24..25

   --  Contextual help bubbles
   CONTROL_HELP_POWER    : constant CuBit.UI.Controls.Control_ID := 30;
   CONTROL_HELP_PROFILE  : constant CuBit.UI.Controls.Control_ID := 31;
   CONTROL_HELP_AUTO_EFF : constant CuBit.UI.Controls.Control_ID := 32;
   CONTROL_HELP_LOW_PWR  : constant CuBit.UI.Controls.Control_ID := 33;

   CONTROL_NODE_FIRST    : constant CuBit.UI.Controls.Control_ID := 100;

   type Natural_List is array (Positive range <>) of Natural;
   EFF_THRESHOLDS  : constant Natural_List (1 .. 5) := [20, 30, 50, 75, 100];
   REST_THRESHOLDS : constant Natural_List (1 .. 5) := [0, 25, 50, 75, 90];
   LOW_THRESHOLDS  : constant Natural_List (1 .. 5) := [5, 10, 15, 20, 25];

   type Toolbar_Icon_Kind is (Icon_Refresh, Icon_Copy);
   type Toolbar_Icon_Array is array (Toolbar_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Detail_Icon_Kind is (Icon_Machine, Icon_Battery, Icon_Plug, Icon_UPS);
   type Detail_Icon_Array is array (Detail_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);
   type Topo_Icon_Array is array (PT.Node_Kind) of aliased CuBit.UI.Icons.Icon_Object (24);

   type Host_Action is
     (Action_None,
      Action_Refresh,
      Action_Apply_Profile,
      Action_Save_Policy,
      Action_Copy_Details,
      Action_Close);

   DETAILS_TEXT_CAPACITY : constant := 2_048;

   type View_State is limited record
      Sources_Available : Boolean := False;
      Summary           : PS.Summary := (others => <>);
      Sources           : PS.Source_Array := [others => (others => <>)];
      Source_Count      : PS.Source_Count := 0;

      Perf_Available    : Boolean := False;
      Perf_Info         : CP.CPU_Performance_Info := (others => <>);

      Graph             : PT.Topology_Graph;
      Node_Rects        : PT.Node_Rects := [others => (x => 0, y => 0, w => 0, h => 0)];
      Selected_Node     : Natural := 1;
      Hovered_Node      : Natural := 0;
      Topology_Focused  : Boolean := True;
      Last_Topo_Bounds  : CuBit.UI.Rect := (others => 0);

      --  Instant-apply policy state (persisted to config.svc "power.*")
      Profile_Choice           : Natural range 0 .. 2 := 1;
      Auto_Eff_On_Battery      : Boolean := True;
      Eff_Threshold_Choice     : Natural := 30;
      Restore_Threshold_Choice : Natural := 50;
      Protection_Enabled       : Boolean := False;
      Low_Threshold_Choice     : Natural := 10;

      Layout            : CuBit.UI.Boxes.Tree (Capacity => 180, Text_Capacity => 4_096);
      Split_Pos         : Natural := 530;
      Detail_Scroll     : Natural := 0;
      Details_Text      : Clipboard_Text.Builder (DETAILS_TEXT_CAPACITY);

      Toolbar_Icons     : Toolbar_Icon_Array;
      Detail_Icons      : Detail_Icon_Array;
      Topo_Icons        : Topo_Icon_Array;
      Tips              : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip               : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog       : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art          : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID  : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;

      Notice_Len        : Natural range 0 .. 96 := 0;
      Notice            : String (1 .. 96) := [others => ' '];
      Initialized       : Boolean := False;
   end record;

   procedure Initialize (V : in out View_State);
   procedure Rebuild_Graph (V : in out View_State);

   procedure Set_Notice (V : in out View_State; Text : String);
   procedure Clear_Notice (V : in out View_State);
   function Details_Clipboard_Text (V : View_State) return String;

   function Step_Value
     (Current : Natural;
      Steps   : Natural_List;
      Forward : Boolean) return Natural;

   function Parse_Charge_Step
     (Text    : String;
      Default : Natural;
      Steps   : Natural_List) return Natural;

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

   procedure Handle_Pointer_Move
     (V        : in out View_State;
      Map      : CuBit.UI.Controls.Control_Map;
      X, Y     : Natural;
      Now_Ms   : Unsigned_64;
      Hover_Ch : out Boolean;
      Tip_Dmg  : out CuBit.UI.Rect);

   procedure Handle_Pointer_Down
     (V       : in out View_State;
      X, Y    : Natural;
      Changed : out Boolean);

   procedure Handle_Pointer_Up
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      X, Y    : Natural;
      Changed : out Boolean;
      Action  : out Host_Action);

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64;
   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect);
   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect);
end Power_App_View;
