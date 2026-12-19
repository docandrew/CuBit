------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Tasks_View using strictly standard 3D-beveled CuBit.UI
--  widgets, CuBit.UI.Layout.Stacks, CuBit.UI_Metrics, and CuBit.UI.Keycaps.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Icons;
with CuBit.UI.Keycaps;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Tasks_View is
   package Keys    renames CuBit.Keys;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package SL      renames CuBit.UI.Status_Lines;
   package Metrics renames CuBit.UI_Metrics;
   use type Keys.Key, Controls.Pointer_Action, Tables.Sort_Order,
            State.Widget_ID, M.Column_Kind, M.Category_Filter,
            M.Process_State, M.Sched_Kind,
            Dialogs.Answer;

   --  Disjoint Control_ID allocations.
   ID_FILTER_FIELD   : constant Controls.Control_ID := 10;
   ID_CAT_FIRST      : constant Controls.Control_ID := 20;  -- 20 .. 23 (4 segments)
   ID_BTN_PAUSE      : constant Controls.Control_ID := 30;
   ID_BTN_REFRESH    : constant Controls.Control_ID := 31;
   ID_SPLIT_MAIN     : constant Controls.Control_ID := 40;
   ID_TABLE_SCROLL   : constant Controls.Control_ID := 41;
   ID_TABLE_SURFACE  : constant Controls.Control_ID := 42;
   ID_BTN_FREEZE     : constant Controls.Control_ID := 50;
   ID_BTN_COPY       : constant Controls.Control_ID := 51;
   ID_BTN_REAP       : constant Controls.Control_ID := 52;
   ID_TABLE_COL_BASE : constant Tables.Column_ID_Base := 100; -- 100 .. 115
   ID_ZONE_COMBO     : constant Combo.ID_Base := 200;         -- 200 .. 266
   ID_PRESET_COMBO   : constant Combo.ID_Base := 300;         -- 300 .. 366
   ID_MENU_BASE      : constant Menus.ID_Base := 500;         -- 500 .. 572

   MENU_HEIGHT       : constant Positive := 24;
   CMD_REFRESH       : constant Natural := 1;
   CMD_PAUSE         : constant Natural := 2;
   CMD_COPY          : constant Natural := 3;
   CMD_CLOSE         : constant Natural := 4;
   CMD_CAT_ALL       : constant Natural := 10;
   CMD_CAT_APPS      : constant Natural := 11;
   CMD_CAT_SERVICES  : constant Natural := 12;
   CMD_CAT_COMP      : constant Natural := 13;
   CMD_CAT_RT        : constant Natural := 14;

   M_FILE_TXT        : aliased constant String := "File";
   M_VIEW_TXT        : aliased constant String := "View";
   MI_REFRESH_TXT    : aliased constant String := "Refresh Now";
   MI_PAUSE_TXT      : aliased constant String := "Pause / Resume";
   MI_COPY_TXT       : aliased constant String := "Copy Process Info";
   MI_CLOSE_TXT      : aliased constant String := "Close";
   MI_ALL_TXT        : aliased constant String := "All Processes";
   MI_APPS_TXT       : aliased constant String := "Applications";
   MI_SERVICES_TXT   : aliased constant String := "Services";
   MI_COMP_TXT       : aliased constant String := "On-Demand Components";
   MI_RT_TXT         : aliased constant String := "Realtime";

   CHORD_CLOSE       : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 2;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 9;
      Mdl.Items (1) := (Parent => 1, Caption => MI_REFRESH_TXT'Access, Hint => Keys."+" (Keys.F5), Mnemonic => 'R', Command => CMD_REFRESH, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_PAUSE_TXT'Access, Hint => Keys."+" (Keys.Space), Mnemonic => 'P', Command => CMD_PAUSE, Checked => V.Model.Paused, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_COPY_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.C), Mnemonic => 'C', Command => CMD_COPY, Separator => True, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_ALL_TXT'Access, Mnemonic => 'A', Command => CMD_CAT_ALL, Checked => V.Model.Category = M.Cat_All, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_APPS_TXT'Access, Mnemonic => 'p', Command => CMD_CAT_APPS, Checked => V.Model.Category = M.Cat_Apps, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_SERVICES_TXT'Access, Mnemonic => 'S', Command => CMD_CAT_SERVICES, Checked => V.Model.Category = M.Cat_Services, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => MI_COMP_TXT'Access, Mnemonic => 'O', Command => CMD_CAT_COMP, Checked => V.Model.Category = M.Cat_Components, others => <>);
      Mdl.Items (9) := (Parent => 2, Caption => MI_RT_TXT'Access, Mnemonic => 'R', Command => CMD_CAT_RT, Checked => V.Model.Category = M.Cat_Realtime, others => <>);
      return Mdl;
   end Build_Menu_Model;

   procedure Dispatch_Menu_Command
     (V       : in out View_State;
      Cmd     : Natural;
      Request : out Action_Request)
   is
   begin
      Request := (others => <>);
      case Cmd is
         when CMD_REFRESH =>
            Request.Kind := Action_Refresh_Now;
         when CMD_PAUSE =>
            V.Model.Paused := not V.Model.Paused;
            Set_Notice (V, (if V.Model.Paused then "Live refresh paused." else "Live refresh resumed."));
         when CMD_COPY =>
            Request.Kind := Action_Copy_Selected;
         when CMD_CLOSE =>
            Request.Kind := Action_Close;
         when CMD_CAT_ALL =>
            M.Set_Category (V.Model, M.Cat_All);
         when CMD_CAT_APPS =>
            M.Set_Category (V.Model, M.Cat_Apps);
         when CMD_CAT_SERVICES =>
            M.Set_Category (V.Model, M.Cat_Services);
         when CMD_CAT_COMP =>
            M.Set_Category (V.Model, M.Cat_Components);
         when CMD_CAT_RT =>
            M.Set_Category (V.Model, M.Cat_Realtime);
         when others =>
            null;
      end case;
   end Dispatch_Menu_Command;

   --  Static captions for Segmented_Control and Column Preset combo box.
   CAT_ALL_TXT      : aliased constant String := "All";
   CAT_APPS_TXT     : aliased constant String := "Apps";
   CAT_SERVICES_TXT : aliased constant String := "Svcs";
   CAT_COMP_TXT     : aliased constant String := "Pool";
   CAT_RT_TXT       : aliased constant String := "RT";
   CAT_LABELS : constant Widgets.Tab_Title_List (1 .. 5) :=
     [CAT_ALL_TXT'Access, CAT_APPS_TXT'Access, CAT_SERVICES_TXT'Access,
      CAT_COMP_TXT'Access, CAT_RT_TXT'Access];

   PRESET_DEF_TXT  : aliased constant String := "Cols: Default";
   PRESET_PERF_TXT : aliased constant String := "Cols: Perf";
   PRESET_SYS_TXT  : aliased constant String := "Cols: System";
   PRESET_TEL_TXT  : aliased constant String := "Cols: Telemetry";

   --  Static zone choice captions (Index 1 = "Zone: All Zones", 2..17 = zones).
   ZONE_ALL_TXT : aliased constant String := "Zone: All Zones";
   Zone_Choice_Strings : array (1 .. M.Max_Zones) of aliased String (1 .. M.Max_Zone_Len) :=
     [others => [others => ' ']];

   --  Standard keycap chords.
   CHORD_FILTER  : constant Keys.Chord := Keys."+" (Keys.Slash);
   CHORD_PAUSE   : constant Keys.Chord := Keys."+" (Keys.Space);
   CHORD_REFRESH : constant Keys.Chord := Keys."+" (Keys.F5);
   CHORD_COPY    : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.C);
   CHORD_FREEZE  : constant Keys.Chord := Keys."+" (Keys.Delete);

   ROW_HEIGHT      : constant Positive := Metrics.Default_Row_Height;
   HEADER_HEIGHT   : constant Positive := Metrics.Header_Height;
   CONTROL_HEIGHT  : constant Positive := Metrics.Default_Button_Height;
   STATUS_HEIGHT   : constant Positive := Metrics.Header_Height;
   SCROLLBAR_WIDTH : constant Positive := 16;

   function Activity_Tier_Of (Percent : Natural) return UI.Activity_Tier is
   begin
      if Percent = 0 then
         return UI.Activity_Idle;
      elsif Percent < 40 then
         return UI.Activity_Low;
      elsif Percent < 75 then
         return UI.Activity_Moderate;
      else
         return UI.Activity_High;
      end if;
   end Activity_Tier_Of;

   function Point_In (R : UI.Rect; X, Y : Natural) return Boolean is
     (R.w > 0 and then R.h > 0
      and then X >= R.x and then X < R.x + R.w
      and then Y >= R.y and then Y < R.y + R.h);

   function Preset_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 4;
      Def.Choices (1) := (Caption => PRESET_DEF_TXT'Access, Enabled => True);
      Def.Choices (2) := (Caption => PRESET_PERF_TXT'Access, Enabled => True);
      Def.Choices (3) := (Caption => PRESET_SYS_TXT'Access, Enabled => True);
      Def.Choices (4) := (Caption => PRESET_TEL_TXT'Access, Enabled => True);
      return Def;
   end Preset_Model;

   --  Static trimmed-copy strings for zone combo box (avoids dynamic allocation).
   Zone_Caption_1  : aliased String (1 .. 32) := [others => ' '];
   Zone_Caption_2  : aliased String (1 .. 32) := [others => ' '];
   Zone_Caption_3  : aliased String (1 .. 32) := [others => ' '];
   Zone_Caption_4  : aliased String (1 .. 32) := [others => ' '];
   Zone_Caption_5  : aliased String (1 .. 32) := [others => ' '];
   Zone_Caption_6  : aliased String (1 .. 32) := [others => ' '];
   Zone_Caption_7  : aliased String (1 .. 32) := [others => ' '];
   Zone_Caption_8  : aliased String (1 .. 32) := [others => ' '];
   Zone_Label_System  : aliased constant String := "Zone: System";
   Zone_Label_Home    : aliased constant String := "Zone: Home";
   Zone_Label_Work    : aliased constant String := "Zone: Work";
   Zone_Label_Vault   : aliased constant String := "Zone: Vault";
   Zone_Label_Sandbox : aliased constant String := "Zone: Sandbox";
   Zone_Label_Guest   : aliased constant String := "Zone: Guest";
   Zone_Label_Admin   : aliased constant String := "Zone: Admin";
   Zone_Label_Agent   : aliased constant String := "Zone: Agent";
   Zone_Label_User    : aliased constant String := "Zone: User";
   Zone_Label_Other   : aliased constant String := "Zone: Custom";

   pragma Unreferenced (Zone_Choice_Strings, Zone_Caption_1, Zone_Caption_2,
                        Zone_Caption_3, Zone_Caption_4, Zone_Caption_5,
                        Zone_Caption_6, Zone_Caption_7, Zone_Caption_8);

   function Zone_Choice_Caption (Name : String) return Combo.Text is
   begin
      if Name = "System" then return Zone_Label_System'Access;
      elsif Name = "Home" then return Zone_Label_Home'Access;
      elsif Name = "Work" then return Zone_Label_Work'Access;
      elsif Name = "Vault" then return Zone_Label_Vault'Access;
      elsif Name = "Sandbox" then return Zone_Label_Sandbox'Access;
      elsif Name = "Guest" then return Zone_Label_Guest'Access;
      elsif Name = "Admin" then return Zone_Label_Admin'Access;
      elsif Name = "Agent" then return Zone_Label_Agent'Access;
      elsif Name = "User" then return Zone_Label_User'Access;
      else return Zone_Label_Other'Access;
      end if;
   end Zone_Choice_Caption;

   function Zone_Combo_Model (V : View_State) return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 1;
      Def.Choices (1) := (Caption => ZONE_ALL_TXT'Access, Enabled => True);
      for Z in 1 .. V.Model.Zone_Total loop
         exit when Def.Count = Combo.Max_Choices;
         Def.Count := Def.Count + 1;
         Def.Choices (Def.Count) :=
           (Caption => Zone_Choice_Caption (M.Zone_Label (V.Model, Z)),
            Enabled => True);
      end loop;
      return Def;
   end Zone_Combo_Model;

   procedure Sync_Table_Columns (V : in out View_State) is
      Sort_Vis : Tables.Column_Count := 0;
   begin
      V.Table_Columns.Count := M.Max_Visible_Columns;
      V.Table_Columns.Flexible := 1;  -- Name column flexes to fill remaining width.
      V.Table_Columns.Sortable := True;
      V.Table_Columns.Cell_Padding := 6;
      for I in M.Visible_Column_Index loop
         declare
            Col : constant M.Column_Kind := V.Model.Columns (I);
         begin
            V.Table_Columns.Width (I) := M.Column_Default_Width (Col);
            V.Table_Columns.Minimum (I) := M.Column_Min_Width (Col);
            if Col = V.Model.Sort_Column then
               Sort_Vis := I;
            end if;
         end;
      end loop;
      V.Table_Columns.Sort_Column := Sort_Vis;
      V.Table_Columns.Order :=
        (if V.Model.Sort_Ascending then Tables.Ascending else Tables.Descending);
   end Sync_Table_Columns;

   procedure Initialize
     (V                   : out View_State;
      Can_Control_Zones   : Boolean := False;
      Can_Reap_Components : Boolean := False)
   is
      Accepted : Boolean;
      Z_Def    : Combo.Model;
      P_Def    : constant Combo.Model := Preset_Model;
   begin
      M.Initialize (V.Model);
      Filter_Edits.Initialize (V.Filter_Edit, "", Accepted);
      pragma Unreferenced (Accepted);
      V.Filter_Focused := False;
      V.Split_Pos := 760;
      V.Split_Initialized := False;
      V.Scroll_Row := 0;
      V.Visible_Rows_Page := 12;
      V.Hovered_Row := 0;
      V.Can_Control_Zones := Can_Control_Zones;
      V.Can_Reap_Components := Can_Reap_Components;
      V.Pending_Confirm := Confirm_None;
      V.Pending_Zone_Word := 0;
      V.Pending_Pid := 0;
      V.Pointer_X := 0;
      V.Pointer_Y := 0;
      V.Notice_Buf := [others => ' '];
      V.Notice_Len := 0;
      V.Last_Bounds := (others => 0);

      Sync_Table_Columns (V);
      Z_Def := Zone_Combo_Model (V);
      Combo.Set_Selection (V.Zone_Combo, Z_Def, 1);
      Combo.Set_Selection (V.Preset_Combo, P_Def, 1);
   end Initialize;

   procedure Set_Notice (V : in out View_State; Text : String) is
      N : constant Natural := Natural'Min (Text'Length, V.Notice_Buf'Length);
   begin
      V.Notice_Len := N;
      V.Notice_Buf := [others => ' '];
      if N > 0 then
         V.Notice_Buf (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
   end Set_Notice;

   procedure Clear_Notice (V : in out View_State) is
   begin
      V.Notice_Len := 0;
   end Clear_Notice;

   procedure Ensure_Selection_Visible (V : in out View_State) is
   begin
      if V.Model.Selected_Row = 0 then
         V.Scroll_Row := 0;
         return;
      end if;
      declare
         Zero_Idx : constant Natural := V.Model.Selected_Row - 1;
      begin
         if Zero_Idx < V.Scroll_Row then
            V.Scroll_Row := Zero_Idx;
         elsif Zero_Idx >= V.Scroll_Row + V.Visible_Rows_Page then
            V.Scroll_Row := Zero_Idx - V.Visible_Rows_Page + 1;
         end if;
      end;
      if V.Model.Visible_Count <= V.Visible_Rows_Page then
         V.Scroll_Row := 0;
      else
         declare
            Max_Top : constant Natural := V.Model.Visible_Count - V.Visible_Rows_Page;
         begin
            if V.Scroll_Row > Max_Top then
               V.Scroll_Row := Max_Top;
            end if;
         end;
      end if;
   end Ensure_Selection_Visible;

   procedure Open_Zone_Confirm (V : in out View_State) is
   begin
      if not M.Has_Selection (V.Model) or else not V.Can_Control_Zones then
         return;
      end if;
      declare
         P          : constant M.Process_Info := M.Selected_Process (V.Model);
         Is_Sys     : constant Boolean := M.Zone_Is_System (V.Model, P.Zone_Slot);
         Was_Frozen : constant Boolean := M.Zone_Is_Frozen (V.Model, P.Zone_Slot);
         Z_Name     : constant String := M.Zone_Label (V.Model, P.Zone_Slot);
      begin
         if Is_Sys then
            Set_Notice (V, "System TCB domain cannot be frozen.");
            return;
         end if;
         V.Pending_Zone_Word := P.Domain_Word;
         if Was_Frozen then
            V.Pending_Confirm := Confirm_Thaw_Zone;
            Dialogs.Open
              (V.Confirm, Dialogs.Confirm,
               "Thaw Trust Zone?",
               "Resume execution of Trust Zone '" & Z_Name &
               "' and its processes (including " & M.Process_Name (P) & ")?");
         else
            V.Pending_Confirm := Confirm_Freeze_Zone;
            Dialogs.Open
              (V.Confirm, Dialogs.Confirm,
               "Freeze Trust Zone?",
               "Suspend all processes in Trust Zone '" & Z_Name &
               "' (selected: " & M.Process_Name (P) & ", PID " &
               M.Format_Unsigned (P.Pid) & ")? Authority enforced by procmgr.");
         end if;
         if V.Last_Bounds.w > 0 and then V.Last_Bounds.h > 0 then
            Dialogs.Layout (V.Confirm, V.Last_Bounds);
         end if;
      end;
   end Open_Zone_Confirm;

   procedure Open_Reap_Confirm (V : in out View_State) is
   begin
      if not M.Has_Selection (V.Model) or else not V.Can_Reap_Components then
         return;
      end if;
      declare
         P : constant M.Process_Info := M.Selected_Process (V.Model);
      begin
         if not P.Is_Component then
            return;
         end if;
         V.Pending_Pid := P.Pid;
         V.Pending_Confirm := Confirm_Force_Reap;
         Dialogs.Open
           (V.Confirm, Dialogs.Confirm,
            "Force Reap On-Demand Component?",
            "Stop on-demand provider '" & M.Process_Name (P) & "' (PID " &
            M.Format_Unsigned (P.Pid) & ", contract " & M.Component_Contract (P) &
            ")? Active clients will re-bind on demand if needed.");
         if V.Last_Bounds.w > 0 and then V.Last_Bounds.h > 0 then
            Dialogs.Layout (V.Confirm, V.Last_Bounds);
         end if;
      end;
   end Open_Reap_Confirm;

   procedure Draw_Text_Metric_Card
     (C      : UI.Canvas;
      Bounds : UI.Rect;
      Colors : UI.Theme;
      Title  : String;
      Value  : String)
   is
      Content : UI.Rect;
   begin
      Widgets.Panel (C, Bounds, Colors, Content, Widgets.DENSE_PADDING);
      Widgets.Label
        (C,
         (x => Content.x, y => Content.y, w => Content.w, h => UI.UI_Text_Height + 2),
         Colors, Title, muted => True);
      Widgets.Label
        (C,
         (x => Content.x, y => Content.y + UI.UI_Text_Height + 6,
          w => Content.w, h => UI.UI_Text_Height + 2),
         Colors, Value, muted => False);
   end Draw_Text_Metric_Card;

   procedure Render
     (V       : in out View_State;
      C       : UI.Canvas;
      UI_St   : in out State.UI_State;
      Map     : in out Controls.Control_Map;
      Bounds  : UI.Rect;
      Damage  : UI.Rect;
      Colors  : UI.Theme;
      Request : out Action_Request)
   is
      Menu_Rect   : constant UI.Rect := (Bounds.x, Bounds.y, Bounds.w, Natural'Min (MENU_HEIGHT, Bounds.h));
      Body_Bounds : constant UI.Rect :=
        (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w,
         (if Bounds.h > Menu_Rect.h then Bounds.h - Menu_Rect.h else 0));
      Outer_Box   : constant Stacks.Box := Stacks.To_Box (Body_Bounds);
      Inner_Box   : constant Stacks.Box := Stacks.Inset (Outer_Box, Widgets.DEFAULT_PADDING, Widgets.DEFAULT_PADDING);
      Root_V      : Stacks.VStack := Stacks.Make_VStack (Inner_Box, Gap => Metrics.Space_M);
      Menu_Def    : constant Menus.Model := Build_Menu_Model (V);
      Summary_Box : Stacks.Box;
      Toolbar_Box : Stacks.Box;
      Body_Box    : Stacks.Box;
      Status_Rect : UI.Rect;

      Zone_Def    : constant Combo.Model := Zone_Combo_Model (V);
      Preset_Def  : constant Combo.Model := Preset_Model;
      Zone_Rect   : UI.Rect := (others => 0);
      Preset_Rect : UI.Rect := (others => 0);
      Main_Rect   : UI.Rect;
      Left_Pane   : UI.Rect;
      Right_Pane  : UI.Rect;
      Split_Dam   : constant UI.Rect := Bounds;
      W_Res       : UI.Widget_Result;
      pragma Unreferenced (W_Res);
   begin
      Request := (others => <>);
      V.Last_Bounds := Bounds;

      --  Sync combo box models without dismissing an open popup.
      Combo.Sync_Selection (V.Zone_Combo, Zone_Def, V.Model.Zone_Filter + 1);
      Combo.Sync_Selection (V.Preset_Combo, Preset_Def, M.Column_Preset'Pos (V.Model.Preset) + 1);

      --  Paint window background.
      UI.Fill_Rect (C, Bounds, Colors.panel);
      if Bounds.w < 200 or else Bounds.h < 160 then
         return;
      end if;

      --  Reserve status bar at bottom cleanly.
      Status_Rect :=
        (x => Bounds.x,
         y => Bounds.y + UI.Sub_Clamp (Bounds.h, STATUS_HEIGHT),
         w => Bounds.w,
         h => Natural'Min (STATUS_HEIGHT, Bounds.h));
      if Root_V.Bottom_Y > STATUS_HEIGHT + Widgets.DEFAULT_PADDING then
         Root_V.Bottom_Y := Bounds.y + UI.Sub_Clamp (Bounds.h, STATUS_HEIGHT + Widgets.DEFAULT_PADDING);
      end if;

      -------------------------------------------------------------------------
      --  1. Top Summary Strip (5 Metric Cards + CPU/RAM Level Meters + Core Grid)
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, 58, Summary_Box);
      declare
         Sum_H       : Stacks.HStack := Stacks.Make_HStack (Summary_Box, Gap => Metrics.Space_M);
         Card_Box    : Stacks.Box;
         Gauges_Box  : Stacks.Box;
         Card_W      : constant Stacks.Layout_Coord :=
           Stacks.Layout_Coord (Natural'Max (84, Natural'Min (122, Bounds.w / 10)));
         S           : M.System_Summary renames V.Model.Summary;
      begin
         Stacks.Take_Left (Sum_H, Card_W, Card_Box);
         Widgets.Metric_Card (C, Stacks.To_Rect (Card_Box), Colors, "Processes", S.Total_Processes);

         Stacks.Take_Left (Sum_H, Card_W, Card_Box);
         Widgets.Metric_Card (C, Stacks.To_Rect (Card_Box), Colors, "Running", S.Running_Count);

         Stacks.Take_Left (Sum_H, Card_W + 14, Card_Box);
         Draw_Text_Metric_Card
           (C, Stacks.To_Rect (Card_Box), Colors, "Memory",
            M.Format_Memory_MiB (S.Total_Frames));

         Stacks.Take_Left (Sum_H, Card_W, Card_Box);
         Draw_Text_Metric_Card
           (C, Stacks.To_Rect (Card_Box), Colors, "Power",
            M.Format_Power_Summary (S));

         Stacks.Take_Left (Sum_H, Card_W - 10, Card_Box);
         Widgets.Metric_Card (C, Stacks.To_Rect (Card_Box), Colors, "Zones", S.Active_Zones);

         Gauges_Box := Stacks.Remaining_H (Sum_H);
         declare
            Gauge_Inner : UI.Rect;
            G_H         : Stacks.HStack;
            Slot_Box    : Stacks.Box;
            RAM_Pct     : constant Natural :=
              (if S.RAM_Total_MiB > 0
               then Natural'Min (100, Natural ((S.Total_Frames * 4 * 100) / (Unsigned_64 (S.RAM_Total_MiB) * 1_024)))
               else Natural'Min (100, Natural (S.Total_Frames / 1_024)));
            CPU_Lbl     : constant String := "CPU " & M.Format_Unsigned (Unsigned_64 (S.CPU_Busy_Percent)) & "%";
            RAM_Lbl     : constant String := "RAM " & M.Format_Unsigned (Unsigned_64 (RAM_Pct)) & "%";
            Cores_N     : constant Natural := Natural'Max (1, Natural'Min (S.Core_Count, 16));
            Core_Tiers  : UI.Activity_Tier_Array (0 .. Cores_N - 1) := [others => UI.Activity_Idle];
         begin
            for K in 0 .. Cores_N - 1 loop
               if K + 1 <= S.Core_Count then
                  Core_Tiers (K) := Activity_Tier_Of (S.Core_Load (K + 1));
               end if;
            end loop;
            Widgets.Panel (C, Stacks.To_Rect (Gauges_Box), Colors, Gauge_Inner, Widgets.DEFAULT_PADDING);
            G_H := Stacks.Make_HStack (Stacks.To_Box (Gauge_Inner), Gap => Metrics.Space_L);

            Stacks.Take_Left (G_H, 108, Slot_Box);
            Widgets.Level_Meter
              (C, Stacks.To_Rect (Slot_Box), Colors,
               percent => S.CPU_Busy_Percent,
               tier    => Activity_Tier_Of (S.CPU_Busy_Percent),
               label   => CPU_Lbl);

            Stacks.Take_Left (G_H, 108, Slot_Box);
            Widgets.Level_Meter
              (C, Stacks.To_Rect (Slot_Box), Colors,
               percent => RAM_Pct,
               tier    => Activity_Tier_Of (RAM_Pct),
               label   => RAM_Lbl);

            Slot_Box := Stacks.Remaining_H (G_H);
            Widgets.Activity_Grid
              (C, Stacks.To_Rect (Slot_Box), Colors,
               cells => Core_Tiers,
               label => "Cores");
         end;
      end;

      -------------------------------------------------------------------------
      --  2. Filter & Control Bar (Line Edit + Zone Combo + Category + Preset + Buttons)
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, Stacks.Layout_Coord (CONTROL_HEIGHT), Toolbar_Box);
      declare
         Bar_H       : Stacks.HStack := Stacks.Make_HStack (Toolbar_Box, Gap => Metrics.Space_S);
         Item_Box    : Stacks.Box;
         Refresh_Lbl : constant String := "     Refresh";
         Pause_Lbl   : constant String := (if V.Model.Paused then "Resume" else "Pause");
         Refresh_W   : constant Natural := Widgets.Button_Width (Refresh_Lbl, CHORD_REFRESH);
         Pause_W     : constant Natural := Widgets.Button_Width (Pause_Lbl, CHORD_PAUSE);
         Zone_W      : constant Natural := Combo.Preferred_Width (Zone_Def, Min_Width => 126);
         Preset_W    : constant Natural := Combo.Preferred_Width (Preset_Def, Min_Width => 124);
         Cat_W       : constant Natural := 268;
         Cat_Idx     : Natural := M.Category_Filter'Pos (V.Model.Category);
         Cat_Changed : Boolean := False;
         Filter_Str  : constant String := Filter_Edits.Content (V.Filter_Edit);
         Btn_Res     : UI.Widget_Result;
      begin
         --  Right-aligned action buttons with icon & Keycaps.
         Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Refresh_W), Item_Box);
         declare
            RR : constant UI.Rect := Stacks.To_Rect (Item_Box);
         begin
            Widgets.Button
              (C, UI_St, Map, ID_BTN_REFRESH, RR, Split_Dam, Colors,
               Refresh_Lbl, Btn_Res, hint => CHORD_REFRESH);
            CuBit.UI.Icons.Draw
              (C, RR.x + 6, RR.y + (if RR.h > 16 then (RR.h - 16) / 2 else 0), CuBit.UI.Icons.Refresh);
         end;
         if Btn_Res.activated then
            Request.Kind := Action_Refresh_Now;
         end if;

         Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Pause_W), Item_Box);
         Widgets.Button
           (C, UI_St, Map, ID_BTN_PAUSE, Stacks.To_Rect (Item_Box), Split_Dam, Colors,
            Pause_Lbl, Btn_Res, hint => CHORD_PAUSE);
         if Btn_Res.activated then
            V.Model.Paused := not V.Model.Paused;
            Set_Notice (V, (if V.Model.Paused then "Live refresh paused." else "Live refresh resumed."));
         end if;

         --  Column preset combo box.
         Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Preset_W), Item_Box);
         Preset_Rect := Stacks.To_Rect (Item_Box);

         --  Category segmented control (All | Apps | Services | Realtime).
         Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Cat_W), Item_Box);
         Widgets.Segmented_Control
           (C, UI_St, Map, ID_CAT_FIRST, Stacks.To_Rect (Item_Box), Split_Dam, Colors,
            CAT_LABELS, Cat_Idx, Cat_Changed);
         if Cat_Changed and then Cat_Idx <= M.Category_Filter'Pos (M.Category_Filter'Last) then
            M.Set_Category (V.Model, M.Category_Filter'Val (Cat_Idx));
            Ensure_Selection_Visible (V);
         end if;

         --  Zone filter combo box.
         Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Zone_W), Item_Box);
         Zone_Rect := Stacks.To_Rect (Item_Box);

         --  Remaining left width: filter text field.
         Item_Box := Stacks.Remaining_H (Bar_H);
         declare
            Field_Rect : constant UI.Rect := Stacks.To_Rect (Item_Box);
            Display    : constant String :=
              (if Filter_Str'Length > 0 or else V.Filter_Focused
               then Filter_Str
               else "Filter processes... [/]");
         begin
            if V.Filter_Focused then
               UI_St.keyboardItem := State.Widget_ID (ID_FILTER_FIELD);
               UI_St.textCursor := Filter_Edits.Cursor (V.Filter_Edit) - 1;
               UI_St.textSelectionStart := Filter_Edits.Selection_First (V.Filter_Edit) - 1;
               UI_St.textSelectionEnd := Filter_Edits.Selection_Last (V.Filter_Edit) - 1;
            elsif UI_St.keyboardItem = State.Widget_ID (ID_FILTER_FIELD) then
               UI_St.keyboardItem := State.NO_ITEM;
            end if;
            Widgets.Text_Field
              (C, UI_St, Map, ID_FILTER_FIELD, Field_Rect, Split_Dam, Colors, Display, Btn_Res);
         end;
      end;

      -------------------------------------------------------------------------
      --  3. Main Split Workspace (Sortable Table | Process Inspector)
      -------------------------------------------------------------------------
      Body_Box := Stacks.Remaining_V (Root_V);
      Main_Rect := Stacks.To_Rect (Body_Box);
      if not V.Split_Initialized and then Main_Rect.w > 400 then
         V.Split_Pos := (Main_Rect.w * 65) / 100;
         V.Split_Initialized := True;
      end if;

      Widgets.Split_Pane
        (C, UI_St, Map, ID_SPLIT_MAIN, Main_Rect, Split_Dam, Colors,
         vertical => True,
         position => V.Split_Pos,
         first    => Left_Pane,
         second   => Right_Pane,
         minFirst => 360,
         minSecond => 260);

      -------------------------------------------------------------------------
      --  3A. Left Pane: Sortable 8-Column Process Table + Scrollbar
      -------------------------------------------------------------------------
      declare
         Table_Frame : constant UI.Rect := Left_Pane;
         Inner_T     : constant UI.Rect :=
           (x => Table_Frame.x + 1, y => Table_Frame.y + 1,
            w => (if Table_Frame.w > 2 then Table_Frame.w - 2 else 0),
            h => (if Table_Frame.h > 2 then Table_Frame.h - 2 else 0));
         Header_Rect : constant UI.Rect :=
           (x => Inner_T.x, y => Inner_T.y,
            w => Inner_T.w, h => Natural'Min (HEADER_HEIGHT, Inner_T.h));
         Rows_Total_H : constant Natural :=
           (if Inner_T.h > Header_Rect.h then Inner_T.h - Header_Rect.h else 0);
         Rows_Page   : constant Positive := Positive'Max (1, Rows_Total_H / ROW_HEIGHT);
         Need_Scroll : constant Boolean := V.Model.Visible_Count > Rows_Page;
         Scroll_Room : constant Natural := (if Need_Scroll then SCROLLBAR_WIDTH else 0);
         Rows_W      : constant Natural :=
           (if Inner_T.w > Scroll_Room then Inner_T.w - Scroll_Room else 0);
         Rows_Area   : constant UI.Rect :=
           (x => Inner_T.x, y => Inner_T.y + Header_Rect.h, w => Rows_W, h => Rows_Total_H);
         Scroll_Rect : constant UI.Rect :=
           (x => Inner_T.x + Rows_W, y => Rows_Area.y, w => Scroll_Room, h => Rows_Total_H);
         Right_Flags : Tables.Column_Flags := Tables.NO_COLUMNS;

         function Header_Title (Col : Tables.Column_Index) return String is
           (M.Column_Title (V.Model.Columns (Col)));
         procedure Draw_Header is new Tables.Columns_Header (Header_Title);
      begin
         V.Visible_Rows_Page := Rows_Page;
         V.Table_Rows_Rect := Rows_Area;
         if V.Model.Visible_Count <= Rows_Page then
            V.Scroll_Row := 0;
         elsif V.Scroll_Row > V.Model.Visible_Count - Rows_Page then
            V.Scroll_Row := V.Model.Visible_Count - Rows_Page;
         end if;

         for I in M.Visible_Column_Index loop
            Right_Flags (I) := M.Column_Right_Aligned (V.Model.Columns (I));
         end loop;

         --  Sunken 3D well around table.
         UI.Fill_Rect (C, Table_Frame, Colors.field);
         UI.Stroke_Rect (C, Table_Frame, Colors.shadow, Colors.highlight);
         Controls.Add_Surface (Map, ID_TABLE_SURFACE, Rows_Area);

         --  Keep Table_Columns sort metadata synced with Model.
         V.Table_Columns.Sort_Column := 0;
         for I in M.Visible_Column_Index loop
            if V.Model.Columns (I) = V.Model.Sort_Column then
               V.Table_Columns.Sort_Column := I;
               exit;
            end if;
         end loop;
         V.Table_Columns.Order :=
           (if V.Model.Sort_Ascending then Tables.Ascending else Tables.Descending);

         Draw_Header
           (C, UI_St, Map, ID_TABLE_COL_BASE, Header_Rect, Split_Dam, Colors,
            V.Table_Columns, Scrollbar_Room => Scroll_Room, Right_Aligned => Right_Flags);

         if V.Model.Visible_Count = 0 then
            Widgets.Label
              (C, (x => Rows_Area.x + 12, y => Rows_Area.y + 16,
                   w => (if Rows_Area.w > 24 then Rows_Area.w - 24 else 0),
                   h => UI.UI_Text_Height + 4),
               Colors, "No matching processes.", muted => True);
         else
            declare
               First_Row : constant Positive := V.Scroll_Row + 1;
               Last_Row  : constant Natural :=
                 Natural'Min (V.Model.Visible_Count, V.Scroll_Row + Rows_Page);
            begin
               for Row in First_Row .. Last_Row loop
                  declare
                     Vis_Offset : constant Natural := Row - First_Row;
                     Row_Box    : constant UI.Rect :=
                       (x => Rows_Area.x,
                        y => Rows_Area.y + Vis_Offset * ROW_HEIGHT,
                        w => Rows_Area.w,
                        h => ROW_HEIGHT);
                     Proc       : constant M.Process_Info := M.Process_At_Row (V.Model, Row);
                     Selected   : constant Boolean := (Row = V.Model.Selected_Row);
                     Hot        : constant Boolean := (Row = V.Hovered_Row);

                     function Cell (Col : Tables.Column_Index) return String is
                       (M.Cell_Text (V.Model, Proc, V.Model.Columns (Col)));

                     function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                        K : constant M.Column_Kind := V.Model.Columns (Col);
                     begin
                        if Selected then
                           return Default;
                        elsif K = M.Col_State then
                           if Proc.State = M.State_Running then
                              return Colors.accent;
                           elsif Proc.State = M.State_Suspended then
                              return Colors.danger;
                           else
                              return Colors.muted;
                           end if;
                        elsif K = M.Col_Class and then Proc.Sched_Class = M.Sched_Realtime then
                           return Colors.accent;
                        elsif K = M.Col_PID or else K = M.Col_Uptime then
                           return Colors.muted;
                        else
                           return Default;
                        end if;
                     end Ink;

                     procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
                  begin
                     Draw_Row
                       (C, Row_Box, Colors, V.Table_Columns,
                        selected => Selected, hot => Hot,
                        Right_Aligned => Right_Flags);
                  end;
               end loop;
            end;
         end if;

         if Need_Scroll then
            declare
               Max_Scroll : constant Natural := V.Model.Visible_Count - Rows_Page;
               SB_Res     : UI.Widget_Result;
            begin
               Widgets.Vertical_Scrollbar
                 (C, UI_St, Map, ID_TABLE_SCROLL, Scroll_Rect, Split_Dam, Colors,
                  minValue => 0, maxValue => Max_Scroll,
                  value => V.Scroll_Row, result => SB_Res,
                  pageSize => Rows_Page, wheelArea => Rows_Area);
               pragma Unreferenced (SB_Res);
            end;
         end if;
      end;

      -------------------------------------------------------------------------
      --  3B. Right Pane: Process Inspector Group Box
      -------------------------------------------------------------------------
      declare
         Insp_Inner : UI.Rect;
         Insp_V     : Stacks.VStack;
         Row_Box    : Stacks.Box;
         Row_H      : constant Stacks.Layout_Coord := Stacks.Layout_Coord (UI.UI_Text_Height + 6);
      begin
         Widgets.Group_Box (C, Right_Pane, Colors, "Process Inspector", Insp_Inner, Widgets.DEFAULT_PADDING);
         Insp_V := Stacks.Make_VStack (Stacks.To_Box (Insp_Inner), Gap => Metrics.Space_S);

         if not M.Has_Selection (V.Model) then
            Stacks.Take_Top (Insp_V, Row_H, Row_Box);
            Widgets.Label (C, Stacks.To_Rect (Row_Box), Colors, "Select a process to inspect.", muted => True);
         else
            declare
               P          : constant M.Process_Info := M.Selected_Process (V.Model);
               Zone_Name  : constant String := M.Zone_Label (V.Model, P.Zone_Slot);
               Zone_Sys   : constant Boolean := M.Zone_Is_System (V.Model, P.Zone_Slot);
               Zone_Froz  : constant Boolean := M.Zone_Is_Frozen (V.Model, P.Zone_Slot);
               State_Txt  : constant String := M.State_Label (P.State);
               State_Bad  : constant Boolean := P.State = M.State_Suspended;
               Zone_Bad   : constant Boolean := Zone_Froz;
               Header_Box : Stacks.Box;
               Header_H   : Stacks.HStack;
               Badge_Box  : Stacks.Box;
               Z_BW       : constant Natural :=
                 (if Zone_Bad then Widgets.Badge_Width (Zone_Name)
                  else Widgets.Metadata_Width (Zone_Name, with_dot => not Zone_Sys));
               S_BW       : constant Natural :=
                 (if State_Bad then Widgets.Badge_Width (State_Txt)
                  else Widgets.Metadata_Width (State_Txt, with_dot => True));
               Btn_Row    : UI.Rect;
               Btn_H      : Stacks.HStack;
               B_Box      : Stacks.Box;
               Copy_Lbl   : constant String := "Copy";
               Freeze_Lbl : constant String := (if Zone_Froz then "Thaw Zone" else "Freeze Zone");
               Copy_W     : constant Natural := Widgets.Button_Width (Copy_Lbl, CHORD_COPY);
               Freeze_W   : constant Natural := Widgets.Button_Width (Freeze_Lbl, CHORD_FREEZE);
               Btn_Res    : UI.Widget_Result;
            begin
               --  Process title + clean Zone & State indicators.
               Stacks.Take_Top (Insp_V, Stacks.Layout_Coord (Metrics.Default_Badge_Height + 4), Header_Box);
               Header_H := Stacks.Make_HStack (Header_Box, Gap => Metrics.Space_S);

               Stacks.Take_Right (Header_H, Stacks.Layout_Coord (S_BW), Badge_Box);
               if State_Bad then
                  Widgets.Badge (C, Stacks.To_Rect (Badge_Box), Colors, State_Txt, Widgets.Badge_Danger);
               else
                  Widgets.Metadata_Item
                    (C, Stacks.To_Rect (Badge_Box), Colors, State_Txt,
                     dot_color => (if P.State = M.State_Running then Colors.good else Colors.muted),
                     with_dot => True, muted => P.State /= M.State_Running);
               end if;

               Stacks.Take_Right (Header_H, Stacks.Layout_Coord (Z_BW), Badge_Box);
               if Zone_Bad then
                  Widgets.Badge (C, Stacks.To_Rect (Badge_Box), Colors, Zone_Name, Widgets.Badge_Danger);
               else
                  Widgets.Metadata_Item
                    (C, Stacks.To_Rect (Badge_Box), Colors, Zone_Name,
                     dot_color => Colors.good, with_dot => not Zone_Sys, muted => Zone_Sys);
               end if;

               Badge_Box := Stacks.Remaining_H (Header_H);
               Widgets.Label (C, Stacks.To_Rect (Badge_Box), Colors, M.Process_Name (P));

               --  Key-Value facts from Process_Observer + metrics.svc.
               Stacks.Take_Top (Insp_V, Row_H, Row_Box);
               Widgets.Key_Value (C, Stacks.To_Rect (Row_Box), Colors, "Identity", M.Process_Identity (P));

               Stacks.Take_Top (Insp_V, Row_H, Row_Box);
               Widgets.Key_Value (C, Stacks.To_Rect (Row_Box), Colors, "PID", M.Format_Unsigned (P.Pid));

               Stacks.Take_Top (Insp_V, Row_H, Row_Box);
               Widgets.Key_Value (C, Stacks.To_Rect (Row_Box), Colors, "Launcher",
                                  M.Launcher_Display (V.Model, P.Launcher_Pid));

               Stacks.Take_Top (Insp_V, Row_H, Row_Box);
               Widgets.Key_Value
                 (C, Stacks.To_Rect (Row_Box), Colors, "Trust Domain",
                  Zone_Name & " (#" & M.Format_Unsigned (P.Domain_Word) & ")" &
                  (if Zone_Froz then " [Frozen]" else ""));

               Stacks.Take_Top (Insp_V, Row_H, Row_Box);
               Widgets.Key_Value (C, Stacks.To_Rect (Row_Box), Colors, "Sched Class",
                                  M.Sched_Label (P.Sched_Class));

               Stacks.Take_Top (Insp_V, Row_H, Row_Box);
               Widgets.Key_Value
                 (C, Stacks.To_Rect (Row_Box), Colors, "Memory",
                  M.Format_Memory_Frames (P.Frames) & " (" &
                  M.Format_Unsigned (Unsigned_64 (P.Frames)) & " pages)");

               Stacks.Take_Top (Insp_V, Row_H, Row_Box);
               Widgets.Key_Value (C, Stacks.To_Rect (Row_Box), Colors, "CPU Core",
                                  "Core " & M.Format_Unsigned (Unsigned_64 (P.CPU_Core)));

               Stacks.Take_Top (Insp_V, Row_H, Row_Box);
               Widgets.Key_Value (C, Stacks.To_Rect (Row_Box), Colors, "Latency (p95)",
                                  M.Format_Latency (P.Latency_Known, P.Latency_Us),
                                  mutedValue => not P.Latency_Known);

               Stacks.Take_Top (Insp_V, Row_H, Row_Box);
               Widgets.Key_Value (C, Stacks.To_Rect (Row_Box), Colors, "Uptime",
                                  M.Format_Uptime (V.Model.Summary.Now_Ms, P.Started_Ms));

               --  COMP-001.4: On-Demand Component telemetry & pool state.
               if P.Is_Component
                 and then Insp_V.Cursor_Y + Row_H + CONTROL_HEIGHT + Metrics.Space_M <= Insp_V.Bottom_Y
               then
                  Stacks.Skip_V (Insp_V, Metrics.Space_S);
                  declare
                     Comp_Hdr  : Stacks.Box;
                     Comp_H    : Stacks.HStack;
                     Mode_Box  : Stacks.Box;
                     Mode_Lbl  : constant String := M.Component_Mode_Label (P);
                     Mode_Bad  : constant Boolean := P.Comp_State_Code = 4;
                     Mode_W    : constant Natural :=
                       (if Mode_Bad then Widgets.Badge_Width (Mode_Lbl)
                        else Widgets.Metadata_Width (Mode_Lbl, with_dot => True));
                  begin
                     Stacks.Take_Top (Insp_V, Stacks.Layout_Coord (Metrics.Default_Badge_Height + 2), Comp_Hdr);
                     Comp_H := Stacks.Make_HStack (Comp_Hdr, Gap => Metrics.Space_S);
                     Stacks.Take_Right (Comp_H, Stacks.Layout_Coord (Mode_W), Mode_Box);
                     if Mode_Bad then
                        Widgets.Badge (C, Stacks.To_Rect (Mode_Box), Colors, Mode_Lbl, Widgets.Badge_Danger);
                     else
                        Widgets.Metadata_Item
                          (C, Stacks.To_Rect (Mode_Box), Colors, Mode_Lbl,
                           dot_color => (if P.Comp_State_Code = 3 then Colors.good else Colors.muted),
                           with_dot => True, muted => P.Comp_State_Code /= 3);
                     end if;
                     Mode_Box := Stacks.Remaining_H (Comp_H);
                     Widgets.Label (C, Stacks.To_Rect (Mode_Box), Colors, "On-Demand Component", muted => True);
                  end;

                  if Insp_V.Cursor_Y + Row_H + CONTROL_HEIGHT + Metrics.Space_M <= Insp_V.Bottom_Y then
                     Stacks.Take_Top (Insp_V, Row_H, Row_Box);
                     Widgets.Key_Value (C, Stacks.To_Rect (Row_Box), Colors, "Contract",
                                        M.Component_Contract (P));
                  end if;
                  if Insp_V.Cursor_Y + Row_H + CONTROL_HEIGHT + Metrics.Space_M <= Insp_V.Bottom_Y then
                     Stacks.Take_Top (Insp_V, Row_H, Row_Box);
                     Widgets.Key_Value (C, Stacks.To_Rect (Row_Box), Colors, "Purity",
                                        M.Component_Purity_Label (P));
                  end if;
                  if Insp_V.Cursor_Y + Row_H + CONTROL_HEIGHT + Metrics.Space_M <= Insp_V.Bottom_Y then
                     Stacks.Take_Top (Insp_V, Row_H, Row_Box);
                     Widgets.Key_Value
                       (C, Stacks.To_Rect (Row_Box), Colors, "Clients / Cap",
                        M.Format_Unsigned (Unsigned_64 (P.Comp_Clients)) & "/" &
                        M.Format_Unsigned (Unsigned_64 (P.Comp_Max_Clients)) & " | " &
                        M.Format_Unsigned (Unsigned_64 (P.Comp_RAM_Ceiling_MB)) & " MiB");
                  end if;
                  if Insp_V.Cursor_Y + Row_H + CONTROL_HEIGHT + Metrics.Space_M <= Insp_V.Bottom_Y then
                     Stacks.Take_Top (Insp_V, Row_H, Row_Box);
                     Widgets.Key_Value (C, Stacks.To_Rect (Row_Box), Colors, "Idle Timer",
                                        M.Format_Idle_Remaining (P.Comp_Idle_Rem_Ms, P.Comp_State_Code));
                  end if;
               end if;

               --  Live metrics.svc series for this process (when published).
               if P.Series_Count > 0 then
                  Stacks.Skip_V (Insp_V, Metrics.Space_S);
                  Stacks.Take_Top (Insp_V, Row_H, Row_Box);
                  Widgets.Label (C, Stacks.To_Rect (Row_Box), Colors, "Process Metrics", muted => True);
                  for S_Idx in 1 .. P.Series_Count loop
                     exit when Insp_V.Cursor_Y + Row_H + CONTROL_HEIGHT + Metrics.Space_M > Insp_V.Bottom_Y;
                     declare
                        Ser : M.Metric_Sample renames P.Series (S_Idx);
                        Val : constant String :=
                          (if Ser.Is_Micros
                           then M.Format_Latency (True, Ser.Value_Us)
                           else M.Format_Unsigned (Ser.Count_Val));
                     begin
                        Stacks.Take_Top (Insp_V, Row_H, Row_Box);
                        Widgets.Key_Value
                          (C, Stacks.To_Rect (Row_Box), Colors,
                           Ser.Name (1 .. Ser.Name_Len), Val);
                     end;
                  end loop;
               end if;

               --  Bottom inspector action bar (authority-gated Freeze/Thaw + Copy).
               if Insp_Inner.h >= CONTROL_HEIGHT then
                  Btn_Row :=
                    (x => Insp_Inner.x,
                     y => Insp_Inner.y + Insp_Inner.h - CONTROL_HEIGHT,
                     w => Insp_Inner.w,
                     h => CONTROL_HEIGHT);
                  Btn_H := Stacks.Make_HStack (Stacks.To_Box (Btn_Row), Gap => Metrics.Space_S);

                  Stacks.Take_Right (Btn_H, Stacks.Layout_Coord (Copy_W), B_Box);
                  Widgets.Button
                    (C, UI_St, Map, ID_BTN_COPY, Stacks.To_Rect (B_Box), Split_Dam, Colors,
                     Copy_Lbl, Btn_Res, hint => CHORD_COPY);
                  if Btn_Res.activated then
                     Request.Kind := Action_Copy_Selected;
                  end if;

                  if P.Is_Component then
                     declare
                        Reap_Lbl : constant String := "Force Reap";
                        Reap_W   : constant Natural := Widgets.Button_Width (Reap_Lbl);
                     begin
                        Stacks.Take_Left
                          (Btn_H,
                           Stacks.Layout_Coord (Natural'Min (Reap_W, Natural (Stacks.Remaining_H (Btn_H).W))),
                           B_Box);
                        if V.Can_Reap_Components then
                           Widgets.Button
                             (C, UI_St, Map, ID_BTN_REAP, Stacks.To_Rect (B_Box), Split_Dam, Colors,
                              Reap_Lbl, Btn_Res);
                           if Btn_Res.activated then
                              Open_Reap_Confirm (V);
                           end if;
                        else
                           Widgets.Disabled_Button (C, Stacks.To_Rect (B_Box), Colors, Reap_Lbl);
                        end if;
                     end;
                  else
                     Stacks.Take_Left
                       (Btn_H,
                        Stacks.Layout_Coord (Natural'Min (Freeze_W, Natural (Stacks.Remaining_H (Btn_H).W))),
                        B_Box);
                     if V.Can_Control_Zones and then not Zone_Sys then
                        Widgets.Button
                          (C, UI_St, Map, ID_BTN_FREEZE, Stacks.To_Rect (B_Box), Split_Dam, Colors,
                           Freeze_Lbl, Btn_Res, hint => CHORD_FREEZE, shade => CuBit.UI.Keycaps.Neutral);
                        if Btn_Res.activated then
                           Open_Zone_Confirm (V);
                        end if;
                     else
                        Widgets.Disabled_Button (C, Stacks.To_Rect (B_Box), Colors, Freeze_Lbl);
                     end if;
                  end if;
               end if;
            end;
         end if;
      end;

      -------------------------------------------------------------------------
      --  4. Bottom Status Line (CuBit.UI.Status_Lines)
      -------------------------------------------------------------------------
      declare
         Line      : SL.Line;
         Mode_Txt  : constant String := (if V.Model.Paused then "Paused" else "Live 1 Hz");
         Pool_Txt  : constant String :=
           (if V.Model.Summary.Pool_Budget_MB > 0
            then " | On-Demand: " & M.Format_Unsigned (Unsigned_64 (V.Model.Summary.Pool_Active)) &
                 " (" & M.Format_Unsigned (Unsigned_64 (V.Model.Summary.Pool_Reserved_MB)) & "/" &
                 M.Format_Unsigned (Unsigned_64 (V.Model.Summary.Pool_Budget_MB)) & " MiB)"
            else "");
         Lead_Text : constant String :=
           (if V.Notice_Len > 0
            then V.Notice_Buf (1 .. V.Notice_Len)
            else M.Format_Unsigned (Unsigned_64 (V.Model.Visible_Count)) & "/" &
                 M.Format_Unsigned (Unsigned_64 (V.Model.Process_Total)) & " procs" &
                 Pool_Txt & " | " & Mode_Txt);
         Right_Txt : constant String := (if V.Model.Paused then "Paused" else "Live Telemetry");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, CHORD_FILTER, "filter");
         SL.Add_Hint (Line, CHORD_PAUSE, "pause");
         SL.Add_Hint (Line, CHORD_REFRESH, "refresh");
         SL.Add_Hint (Line, CHORD_COPY, "copy");
         SL.Draw (C, Status_Rect, Colors, Lead_Text, Line, Right_Txt);
      end;

      -------------------------------------------------------------------------
      --  5. Combo Box Popups & Menu Bar (drawn after content so popups layer on top)
      -------------------------------------------------------------------------
      Combo.Draw (C, Map, V.Zone_Combo, Zone_Def, ID_ZONE_COMBO, Zone_Rect, Colors);
      Combo.Draw (C, Map, V.Preset_Combo, Preset_Def, ID_PRESET_COMBO, Preset_Rect, Colors);
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      -------------------------------------------------------------------------
      --  6. Modal Confirmation Dialog (drawn last over everything)
      -------------------------------------------------------------------------
      if Dialogs.Is_Open (V.Confirm) then
         Dialogs.Draw (C, V.Confirm, Bounds, Colors, V.Pointer_X, V.Pointer_Y);
      end if;

      pragma Unreferenced (Damage);
   end Render;

   procedure Complete_Confirm
     (V       : in out View_State;
      Answer  : Dialogs.Answer;
      Request : out Action_Request)
   is
   begin
      Request := (others => <>);
      if Answer = Dialogs.Accepted then
         case V.Pending_Confirm is
            when Confirm_Freeze_Zone =>
               Request := (Kind => Action_Freeze_Zone, Target_Zone => V.Pending_Zone_Word, Target_Pid => 0);
            when Confirm_Thaw_Zone =>
               Request := (Kind => Action_Thaw_Zone, Target_Zone => V.Pending_Zone_Word, Target_Pid => 0);
            when Confirm_Force_Reap =>
               Request := (Kind => Action_Force_Reap, Target_Zone => 0, Target_Pid => V.Pending_Pid);
            when Confirm_None =>
               null;
         end case;
      end if;
      if Answer /= Dialogs.No_Answer then
         Dialogs.Close (V.Confirm);
         V.Pending_Confirm := Confirm_None;
         V.Pending_Zone_Word := 0;
         V.Pending_Pid := 0;
      end if;
   end Complete_Confirm;

   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      UI_St   : in out State.UI_State;
      Changed : out Boolean;
      Request : out Action_Request)
   is
      K         : constant Keys.Key := Pressed.Pressed;
      Has_Ctrl  : constant Boolean := Pressed.Modifiers (Keys.Ctrl);
      Has_Shift : constant Boolean := Pressed.Modifiers (Keys.Shift);
   begin
      Changed := False;
      Request := (others => <>);

      if Dialogs.Is_Open (V.Confirm) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Key (V.Confirm, Pressed, Ans);
            Complete_Confirm (V, Ans, Request);
            Changed := True;
            return;
         end;
      end if;

      if Has_Ctrl and then not Pressed.Modifiers (Keys.Alt) and then not Has_Shift and then K = Keys.Q then
         Request.Kind := Action_Close;
         Changed := True;
         return;
      end if;

      declare
         Menu_Def : constant Menus.Model := Build_Menu_Model (V);
         Cmd      : Natural := 0;
         M_Hand   : Boolean := False;
      begin
         Menus.Handle_Chord (V.Menu_State, Menu_Def, Pressed, Cmd, M_Hand);
         if M_Hand then
            if Cmd /= 0 then
               Dispatch_Menu_Command (V, Cmd, Request);
               Ensure_Selection_Visible (V);
            end if;
            Changed := True;
            return;
         end if;
      end;

      --  Close open combo popups on Escape.
      if K = Keys.Escape then
         if Combo.Is_Open (V.Zone_Combo) or else Combo.Is_Open (V.Preset_Combo) then
            Combo.Dismiss (V.Zone_Combo);
            Combo.Dismiss (V.Preset_Combo);
            Changed := True;
            return;
         elsif V.Filter_Focused then
            V.Filter_Focused := False;
            UI_St.keyboardItem := State.NO_ITEM;
            if Filter_Edits.Length (V.Filter_Edit) > 0 then
               Filter_Edits.Wipe (V.Filter_Edit);
               M.Set_Filter (V.Model, "");
               Ensure_Selection_Visible (V);
            end if;
            Changed := True;
            return;
         end if;
      end if;

      --  Global shortcuts.
      if K = Keys.F5 then
         Clear_Notice (V);
         Request.Kind := Action_Refresh_Now;
         Changed := True;
         return;
      elsif Has_Ctrl and then K = Keys.F then
         V.Filter_Focused := True;
         UI_St.keyboardItem := State.Widget_ID (ID_FILTER_FIELD);
         Filter_Edits.Select_All (V.Filter_Edit);
         Changed := True;
         return;
      elsif Has_Ctrl and then K = Keys.C and then not V.Filter_Focused then
         if M.Has_Selection (V.Model) then
            Request.Kind := Action_Copy_Selected;
            Changed := True;
         end if;
         return;
      end if;

      --  Filter text field editing when focused.
      if V.Filter_Focused then
         declare
            Edit_Changed : Boolean := False;
         begin
            case K is
               when Keys.Backspace =>
                  Filter_Edits.Backspace (V.Filter_Edit, Edit_Changed);
               when Keys.Delete =>
                  Filter_Edits.Delete_Forward (V.Filter_Edit, Edit_Changed);
               when Keys.Left =>
                  Filter_Edits.Move (V.Filter_Edit,
                                     (if Has_Ctrl then Filter_Edits.Move_Word_Left else Filter_Edits.Move_Left),
                                     Extend_Selection => Has_Shift);
                  Changed := True;
               when Keys.Right =>
                  Filter_Edits.Move (V.Filter_Edit,
                                     (if Has_Ctrl then Filter_Edits.Move_Word_Right else Filter_Edits.Move_Right),
                                     Extend_Selection => Has_Shift);
                  Changed := True;
               when Keys.Home =>
                  Filter_Edits.Move (V.Filter_Edit, Filter_Edits.Move_Start, Extend_Selection => Has_Shift);
                  Changed := True;
               when Keys.End_Key =>
                  Filter_Edits.Move (V.Filter_Edit, Filter_Edits.Move_End, Extend_Selection => Has_Shift);
                  Changed := True;
               when Keys.Enter | Keys.Tab | Keys.Down =>
                  V.Filter_Focused := False;
                  UI_St.keyboardItem := State.NO_ITEM;
                  Changed := True;
               when Keys.A =>
                  if Has_Ctrl then
                     Filter_Edits.Select_All (V.Filter_Edit);
                     Changed := True;
                  end if;
               when others =>
                  null;
            end case;
            if Edit_Changed then
               M.Set_Filter (V.Model, Filter_Edits.Content (V.Filter_Edit));
               Ensure_Selection_Visible (V);
               Changed := True;
            end if;
         end;
         return;
      end if;

      --  Table navigation & quick actions when filter is not focused.
      case K is
         when Keys.Slash =>
            V.Filter_Focused := True;
            UI_St.keyboardItem := State.Widget_ID (ID_FILTER_FIELD);
            Changed := True;
         when Keys.Space =>
            V.Model.Paused := not V.Model.Paused;
            Set_Notice (V, (if V.Model.Paused then "Live refresh paused." else "Live refresh resumed."));
            Changed := True;
         when Keys.Up =>
            M.Move_Selection (V.Model, -1);
            Ensure_Selection_Visible (V);
            Changed := True;
         when Keys.Down =>
            M.Move_Selection (V.Model, 1);
            Ensure_Selection_Visible (V);
            Changed := True;
         when Keys.Page_Up =>
            M.Move_Selection (V.Model, -Integer (V.Visible_Rows_Page));
            Ensure_Selection_Visible (V);
            Changed := True;
         when Keys.Page_Down =>
            M.Move_Selection (V.Model, Integer (V.Visible_Rows_Page));
            Ensure_Selection_Visible (V);
            Changed := True;
         when Keys.Home =>
            if V.Model.Visible_Count > 0 then
               M.Select_Row (V.Model, 1);
               Ensure_Selection_Visible (V);
               Changed := True;
            end if;
         when Keys.End_Key =>
            if V.Model.Visible_Count > 0 then
               M.Select_Row (V.Model, V.Model.Visible_Count);
               Ensure_Selection_Visible (V);
               Changed := True;
            end if;
         when Keys.Delete =>
            Open_Zone_Confirm (V);
            Changed := True;
         when others =>
            null;
      end case;
   end Handle_Key;

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Changed : out Boolean)
   is
   begin
      Changed := False;
      if Dialogs.Is_Open (V.Confirm) then
         Dialogs.Handle_Text (V.Confirm, Text);
         Changed := True;
         return;
      end if;
      if V.Filter_Focused and then Text'Length > 0 then
         --  Skip leading '/' shortcut echo if field is empty.
         if Text = "/" and then Filter_Edits.Length (V.Filter_Edit) = 0 then
            return;
         end if;
         Filter_Edits.Insert (V.Filter_Edit, Text, Changed);
         if Changed then
            M.Set_Filter (V.Model, Filter_Edits.Content (V.Filter_Edit));
            Ensure_Selection_Visible (V);
         end if;
      end if;
   end Handle_Text;

   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out Controls.Control_Map;
      UI_St    : in out State.UI_State;
      Action   : Controls.Pointer_Action;
      X, Y     : Natural;
      Consumed : out Boolean;
      Changed  : out Boolean;
      Request  : out Action_Request)
   is
      Target    : Controls.Control_ID;
      Zone_Def  : constant Combo.Model := Zone_Combo_Model (V);
      Pre_Def   : constant Combo.Model := Preset_Model;
      C_Changed : Boolean := False;
      C_Handled : Boolean := False;
   begin
      Consumed := False;
      Changed := False;
      Request := (others => <>);
      V.Pointer_X := X;
      V.Pointer_Y := Y;

      --  1. Modal confirmation dialog owns all pointer events while open.
      if Dialogs.Is_Open (V.Confirm) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Pointer (V.Confirm, Action, X, Y, Ans);
            Complete_Confirm (V, Ans, Request);
            Consumed := True;
            Changed := True;
            return;
         end;
      end if;

      Target := Controls.Hit (Map, X, Y);

      --  1b. Menu bar owns pointer while open or when clicking a menu control.
      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
         declare
            Menu_Def : constant Menus.Model := Build_Menu_Model (V);
            Cmd      : Natural := 0;
            M_Hand   : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, Menu_Def, Map, ID_MENU_BASE, Target, Action, Cmd, M_Hand);
            if M_Hand then
               if Cmd /= 0 then
                  Dispatch_Menu_Command (V, Cmd, Request);
                  Ensure_Selection_Visible (V);
               end if;
               Consumed := True;
               Changed := True;
               return;
            end if;
         end;
      end if;

      --  2. Open combo box popups get first crack at pointer events.
      if Combo.Is_Open (V.Zone_Combo) or else Combo.Is_Combo_Control (ID_ZONE_COMBO, Target) then
         Combo.Handle_Pointer (V.Zone_Combo, Zone_Def, Map, ID_ZONE_COMBO, Target, Action, C_Changed, C_Handled);
         if C_Changed then
            declare
               Sel : constant Natural := Combo.Selection (V.Zone_Combo);
            begin
               M.Set_Zone_Filter (V.Model, (if Sel > 1 then Sel - 1 else 0));
               Ensure_Selection_Visible (V);
            end;
            Changed := True;
         end if;
         if C_Handled then
            Consumed := True;
            Changed := True;
            return;
         end if;
      end if;

      if Combo.Is_Open (V.Preset_Combo) or else Combo.Is_Combo_Control (ID_PRESET_COMBO, Target) then
         Combo.Handle_Pointer (V.Preset_Combo, Pre_Def, Map, ID_PRESET_COMBO, Target, Action, C_Changed, C_Handled);
         if C_Changed then
            declare
               Sel : constant Natural := Combo.Selection (V.Preset_Combo);
            begin
               if Sel in 1 .. 4 then
                  M.Set_Preset (V.Model, M.Column_Preset'Val (Sel - 1));
                  Sync_Table_Columns (V);
               end if;
            end;
            Changed := True;
         end if;
         if C_Handled then
            Consumed := True;
            Changed := True;
            return;
         end if;
      end if;

      --  3. Filter field focus management on pointer press.
      if Action = Controls.Pointer_Press then
         if Target = ID_FILTER_FIELD then
            V.Filter_Focused := True;
            UI_St.keyboardItem := State.Widget_ID (ID_FILTER_FIELD);
            Changed := True;
         elsif V.Filter_Focused then
            V.Filter_Focused := False;
            UI_St.keyboardItem := State.NO_ITEM;
            Changed := True;
         end if;
      end if;

      --  4. Table header sort click on release.
      if Action = Controls.Pointer_Release then
         declare
            Header_Changed : Boolean := False;
         begin
            Tables.Handle_Header_Release
              (V.Table_Columns, Map, ID_TABLE_COL_BASE, Target, Header_Changed);
            if Header_Changed and then V.Table_Columns.Sort_Column in M.Visible_Column_Index then
               M.Set_Sort
                 (V.Model,
                  V.Model.Columns (V.Table_Columns.Sort_Column),
                  V.Table_Columns.Order = Tables.Ascending);
               Ensure_Selection_Visible (V);
               Changed := True;
               Consumed := True;
               return;
            end if;
         end;
      end if;

      --  5. Table row hover and click selection.
      if Point_In (V.Table_Rows_Rect, X, Y) then
         declare
            Row_Idx : constant Natural := V.Scroll_Row + ((Y - V.Table_Rows_Rect.y) / ROW_HEIGHT) + 1;
         begin
            if Row_Idx <= V.Model.Visible_Count then
               if V.Hovered_Row /= Row_Idx then
                  V.Hovered_Row := Row_Idx;
                  Changed := True;
               end if;
               if Action = Controls.Pointer_Press then
                  M.Select_Row (V.Model, Row_Idx);
                  Clear_Notice (V);
                  Changed := True;
               end if;
            elsif V.Hovered_Row /= 0 then
               V.Hovered_Row := 0;
               Changed := True;
            end if;
         end;
      elsif V.Hovered_Row /= 0 then
         V.Hovered_Row := 0;
         Changed := True;
      end if;
   end Handle_Pointer;

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Changed : out Boolean)
   is
      Handled : Boolean := False;
      Step    : constant Integer := (-Delta_Y) * Widgets.WHEEL_STEP;
   begin
      Changed := False;
      if Dialogs.Is_Open (V.Confirm) then
         return;
      end if;
      if Combo.Is_Open (V.Zone_Combo) then
         Combo.Handle_Wheel (V.Zone_Combo, Zone_Combo_Model (V), Delta_Y, Handled);
         Changed := Handled;
         return;
      elsif Combo.Is_Open (V.Preset_Combo) then
         Combo.Handle_Wheel (V.Preset_Combo, Preset_Model, Delta_Y, Handled);
         Changed := Handled;
         return;
      end if;
      if Point_In (V.Table_Rows_Rect, X, Y) and then V.Model.Visible_Count > V.Visible_Rows_Page then
         declare
            Max_Top : constant Natural := V.Model.Visible_Count - V.Visible_Rows_Page;
            Next    : Integer := Integer (V.Scroll_Row) + Step;
         begin
            if Next < 0 then
               Next := 0;
            elsif Next > Integer (Max_Top) then
               Next := Integer (Max_Top);
            end if;
            if Natural (Next) /= V.Scroll_Row then
               V.Scroll_Row := Natural (Next);
               Changed := True;
            end if;
         end;
      end if;
   end Handle_Wheel;

end Tasks_View;
