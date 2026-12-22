------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Tasks_View using CuBit.UI.Boxes, Boxes.Render, cached
--  CuBit Isometric CVIF icons, Context_Help, Status_Lines, and Machined
--  Alloy 3D-beveled widgets.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with CuBit.CVIF.Codec;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Tasks_View is
   package BR      renames CuBit.UI.Boxes.Render;
   package Codec   renames CuBit.CVIF.Codec;
   package Icons   renames CuBit.UI.Icons;
   package Keys    renames CuBit.Keys;
   package Widgets renames CuBit.UI.Widgets;
   package SL      renames CuBit.UI.Status_Lines;
   package Metrics renames CuBit.UI_Metrics;
   use type Keys.Key, Controls.Pointer_Action, Tables.Sort_Order,
            M.Column_Kind, M.Category_Filter,
            M.Process_State, M.Sched_Kind,
            Dialogs.Answer, Codec.Decode_Status;

   procedure Free_Caption is new Ada.Unchecked_Deallocation (String, Zone_Caption_Ptr);

   --  Disjoint Widget_Id / Control_ID allocations.
   ID_SUMMARY_CPU_BAR  : constant B.Widget_Id := 1;
   ID_SUMMARY_RAM_BAR  : constant B.Widget_Id := 2;
   ID_SUMMARY_CORES    : constant B.Widget_Id := 3;
   ID_STATUS_BAR       : constant B.Widget_Id := 4;
   ID_TABLE_AREA       : constant B.Widget_Id := 5;
   ID_FILTER_FIELD     : constant Controls.Control_ID := 10;
   ID_ZONE_SLOT        : constant B.Widget_Id := 11;
   ID_PRESET_SLOT      : constant B.Widget_Id := 12;
   ID_CAT_FIRST        : constant Controls.Control_ID := 20;  -- 20 .. 24 (5 segments)
   ID_BTN_PAUSE        : constant Controls.Control_ID := 30;
   ID_BTN_REFRESH      : constant Controls.Control_ID := 31;
   ID_HELP_OVERVIEW    : constant Controls.Control_ID := 32;
   ID_HELP_ZONE        : constant Controls.Control_ID := 33;
   ID_SPLIT_MAIN       : constant Controls.Control_ID := 40;
   ID_TABLE_SCROLL     : constant Controls.Control_ID := 41;
   ID_TABLE_SURFACE    : constant Controls.Control_ID := 42;
   ID_INSPECTOR_SCROLL : constant Controls.Control_ID := 43;
   ID_BTN_FREEZE       : constant Controls.Control_ID := 50;
   ID_BTN_COPY         : constant Controls.Control_ID := 51;
   ID_BTN_REAP         : constant Controls.Control_ID := 52;
   ID_TABLE_COL_BASE   : constant Tables.Column_ID_Base := 100; -- 100 .. 115
   ID_ZONE_COMBO       : constant Combo.ID_Base := 200;         -- 200 .. 266
   ID_PRESET_COMBO     : constant Combo.ID_Base := 300;         -- 300 .. 366
   ID_MENU_BASE        : constant Menus.ID_Base := 500;         -- 500 .. 572

   MENU_HEIGHT         : constant Positive := 24;
   CMD_REFRESH         : constant Natural := 1;
   CMD_PAUSE           : constant Natural := 2;
   CMD_COPY            : constant Natural := 3;
   CMD_CLOSE           : constant Natural := 4;
   CMD_CAT_ALL         : constant Natural := 10;
   CMD_CAT_APPS        : constant Natural := 11;
   CMD_CAT_SERVICES    : constant Natural := 12;
   CMD_CAT_COMP        : constant Natural := 13;
   CMD_CAT_RT          : constant Natural := 14;

   M_FILE_TXT          : aliased constant String := "File";
   M_VIEW_TXT          : aliased constant String := "View";
   MI_REFRESH_TXT      : aliased constant String := "Refresh Now";
   MI_PAUSE_TXT        : aliased constant String := "Pause / Resume";
   MI_COPY_TXT         : aliased constant String := "Copy Process Info";
   MI_CLOSE_TXT        : aliased constant String := "Close";
   MI_ALL_TXT          : aliased constant String := "All Processes";
   MI_APPS_TXT         : aliased constant String := "Applications";
   MI_SERVICES_TXT     : aliased constant String := "Services";
   MI_COMP_TXT         : aliased constant String := "On-Demand Components";
   MI_RT_TXT           : aliased constant String := "Realtime";

   PRESET_DEF_TXT      : aliased constant String := "Cols: Default";
   PRESET_PERF_TXT     : aliased constant String := "Cols: Perf";
   PRESET_SYS_TXT      : aliased constant String := "Cols: System";
   PRESET_TEL_TXT      : aliased constant String := "Cols: Telemetry";
   ZONE_ALL_TXT        : aliased constant String := "Zone: All Zones";

   CHORD_CLOSE         : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);
   CHORD_FILTER        : constant Keys.Chord := Keys."+" (Keys.Slash);
   CHORD_PAUSE         : constant Keys.Chord := Keys."+" (Keys.Space);
   CHORD_REFRESH       : constant Keys.Chord := Keys."+" (Keys.F5);
   CHORD_COPY          : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.C);
   CHORD_FREEZE        : constant Keys.Chord := Keys."+" (Keys.Delete);

   ROW_HEIGHT          : constant Positive := Metrics.Default_Row_Height;
   HEADER_HEIGHT       : constant Positive := Metrics.Header_Height;
   SCROLLBAR_WIDTH     : constant Positive := 16;

   --  Cached CVIF icon slot mapping for Boxes.Render.
   Slot_Toolbar_Base   : constant Natural := 1;
   Slot_Hero_Base      : constant Natural := 10;

   function Toolbar_Slot (Kind : Toolbar_Icon_Kind) return Natural is
     (Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Toolbar_Base
        and then Slot <= Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Toolbar_Icon_Kind'Last)
      then
         declare
            Idx : constant Toolbar_Icon_Kind := Toolbar_Icon_Kind'Val (Slot - Slot_Toolbar_Base);
         begin
            return Current_View.Toolbar_Icons (Idx)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot <= Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last)
      then
         declare
            Idx : constant Hero_Icon_Kind := Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (Idx)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   function Contains_Lower (Haystack, Needle : String) return Boolean is
      function Lo (Ch : Character) return Character is
        (if Ch in 'A' .. 'Z'
         then Character'Val (Character'Pos (Ch) - Character'Pos ('A') + Character'Pos ('a'))
         else Ch);
   begin
      if Needle'Length = 0 or else Haystack'Length < Needle'Length then
         return False;
      end if;
      for Start in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for K in 0 .. Needle'Length - 1 loop
               if Lo (Haystack (Start + K)) /= Lo (Needle (Needle'First + K)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_Lower;

   function Hero_Icon_For (P : M.Process_Info) return Hero_Icon_Kind is
      Name : constant String := M.Process_Name (P);
      Id   : constant String := M.Process_Identity (P);
   begin
      if P.Is_Component then
         return Hero_Component;
      elsif Contains_Lower (Name, "ladybird") or else Contains_Lower (Name, "browser") then
         return Hero_Browser;
      elsif Name = "text.app" or else Name = "text" then
         return Hero_Text;
      elsif Name = "files.app" or else Name = "files" then
         return Hero_Files;
      elsif Name = "tasks.app" or else Name = "tasks" then
         return Hero_Tasks;
      elsif Contains_Lower (Name, "cussh") or else Contains_Lower (Name, "ssh") then
         return Hero_SSH;
      elsif Contains_Lower (Name, "console") or else Contains_Lower (Name, "term")
        or else Contains_Lower (Name, "shell")
      then
         return Hero_Console;
      elsif Contains_Lower (Name, "secret") or else Contains_Lower (Id, "secret") then
         return Hero_Secrets;
      elsif Contains_Lower (Name, "power") then
         return Hero_Power;
      elsif Contains_Lower (Name, "mixer") or else Contains_Lower (Name, "audio") then
         return Hero_Audio;
      elsif Contains_Lower (Name, "filesystem") or else Contains_Lower (Name, "storage")
        or else Contains_Lower (Name, "nvme")
      then
         return Hero_Storage;
      elsif Contains_Lower (Name, "netstack") or else Contains_Lower (Name, "wifi")
        or else Contains_Lower (Name, "tls")
      then
         return Hero_Network;
      elsif Contains_Lower (Name, "metric") or else Contains_Lower (Name, "trace") then
         return Hero_Metrics;
      elsif Contains_Lower (Name, "gpu") then
         return Hero_Gpu;
      elsif Contains_Lower (Name, "devmgr")
        or else Contains_Lower (Name, "xhci")
      then
         return Hero_Devices;
      elsif Contains_Lower (Name, "desktop") or else Contains_Lower (Name, "procmgr")
        or else Contains_Lower (Name, "init") or else Contains_Lower (Name, "clock")
      then
         return Hero_System;
      elsif M.Is_Service (P) then
         return Hero_Service;
      else
         return Hero_App;
      end if;
   end Hero_Icon_For;

   procedure Load_Icons (V : in out View_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_TB (Slot : Toolbar_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            Icons.Load_From_Pack_Name
              (V.Toolbar_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               Icons.Clear (V.Toolbar_Icons (Slot));
            end if;
         else
            Icons.Clear (V.Toolbar_Icons (Slot));
         end if;
      end Load_TB;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            Icons.Load_From_Pack_Name
              (V.Hero_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               Icons.Clear (V.Hero_Icons (Slot));
            end if;
         else
            Icons.Clear (V.Hero_Icons (Slot));
         end if;
      end Load_Hero;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      V.Icons_Loaded := True;
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_TB   (Icon_Refresh,   "sync");
      Load_TB   (Icon_Copy,      "clipboard");
      Load_TB   (Icon_Pause,     "media-pause");
      Load_TB   (Icon_Resume,    "media-play");
      Load_Hero (Hero_Text,      "text");
      Load_Hero (Hero_Files,     "files");
      Load_Hero (Hero_Browser,   "ladybird");
      Load_Hero (Hero_Tasks,     "tasks");
      Load_Hero (Hero_Console,   "console");
      Load_Hero (Hero_SSH,       "cussh");
      Load_Hero (Hero_System,    "system");
      Load_Hero (Hero_Gpu,       "gpu");
      Load_Hero (Hero_Devices,   "devices");
      Load_Hero (Hero_Network,   "network");
      Load_Hero (Hero_Storage,   "storage");
      Load_Hero (Hero_Audio,     "audio-mixer");
      Load_Hero (Hero_Secrets,   "secrets");
      Load_Hero (Hero_Power,     "power");
      Load_Hero (Hero_Metrics,   "metrics");
      Load_Hero (Hero_Service,   "server");
      Load_Hero (Hero_Component, "container");
      Load_Hero (Hero_App,       "executable");
   end Load_Icons;

   function All_Icons_Loaded (V : View_State) return Boolean is
   begin
      for K in Toolbar_Icon_Kind loop
         if not Icons.Is_Loaded (V.Toolbar_Icons (K)) then
            return False;
         end if;
      end loop;
      for K in Hero_Icon_Kind loop
         if not Icons.Is_Loaded (V.Hero_Icons (K)) then
            return False;
         end if;
      end loop;
      return True;
   end All_Icons_Loaded;

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 2;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 9;
      Mdl.Items (1) := (Parent => 1, Caption => MI_REFRESH_TXT'Access, Hint => CHORD_REFRESH, Mnemonic => 'R', Command => CMD_REFRESH, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_PAUSE_TXT'Access, Hint => CHORD_PAUSE, Mnemonic => 'P', Command => CMD_PAUSE, Checked => V.Model.Paused, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_COPY_TXT'Access, Hint => CHORD_COPY, Mnemonic => 'C', Command => CMD_COPY, Separator => True, others => <>);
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

   procedure Sync_Zone_Captions (V : in out View_State) is
   begin
      for Z in 1 .. V.Model.Zone_Total loop
         declare
            Desired : constant String := "Zone: " & M.Zone_Label (V.Model, Z);
         begin
            if V.Zone_Captions (Z) = null or else V.Zone_Captions (Z).all /= Desired then
               if V.Zone_Captions (Z) /= null then
                  Free_Caption (V.Zone_Captions (Z));
               end if;
               V.Zone_Captions (Z) := new String'(Desired);
            end if;
         end;
      end loop;
   end Sync_Zone_Captions;

   function Zone_Combo_Model (V : View_State) return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 1;
      Def.Choices (1) := (Caption => ZONE_ALL_TXT'Access, Enabled => True);
      for Z in 1 .. V.Model.Zone_Total loop
         exit when Def.Count = Combo.Max_Choices;
         if V.Zone_Captions (Z) /= null then
            Def.Count := Def.Count + 1;
            Def.Choices (Def.Count) :=
              (Caption => Combo.Text (V.Zone_Captions (Z)),
               Enabled => True);
         end if;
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
     (V                   : in out View_State;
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
      V.Split_Pos := 720;
      V.Split_User_Set := False;
      V.Inspector_Scroll := 0;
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
      V.Activate_Help_ID := Controls.NO_CONTROL;
      Dialogs.Close (V.Confirm);
      Dialogs.Close (V.Help_Dialog);
      Tooltips.Clear (V.Tips);

      Load_Icons (V);
      Sync_Table_Columns (V);
      Sync_Zone_Captions (V);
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

   function Compact_Column_Width (Col : M.Column_Kind) return Natural is
     (case Col is
        when M.Col_Name     => 116,
        when M.Col_PID      => 40,
        when M.Col_Zone     => 72,
        when M.Col_State    => 72,
        when M.Col_Class    => 62,
        when M.Col_Memory   => 86,
        when M.Col_Latency  => 72,
        when M.Col_Uptime   => 72,
        when M.Col_CPU_Core => 48,
        when M.Col_Launcher => 58,
        when M.Col_CPU_Pct  => 58,
        when M.Col_Power    => 64,
        when M.Col_GPU      => 58,
        when M.Col_IO_Lat   => 68);

   procedure Draw_Table_Pane
     (V       : in out View_State;
      C       : UI.Canvas;
      UI_St   : in out State.UI_State;
      Map     : in out Controls.Control_Map;
      Area    : UI.Rect;
      Damage  : UI.Rect;
      Colors  : UI.Theme)
   is
      Inner_T      : constant UI.Rect :=
        (x => Area.x + 1, y => Area.y + 1,
         w => (if Area.w > 2 then Area.w - 2 else 0),
         h => (if Area.h > 2 then Area.h - 2 else 0));
      Header_Rect  : constant UI.Rect :=
        (x => Inner_T.x, y => Inner_T.y,
         w => Inner_T.w, h => Natural'Min (HEADER_HEIGHT, Inner_T.h));
      Rows_Total_H : constant Natural :=
        (if Inner_T.h > Header_Rect.h then Inner_T.h - Header_Rect.h else 0);
      Rows_Page    : constant Positive := Positive'Max (1, Rows_Total_H / ROW_HEIGHT);
      Need_Scroll  : constant Boolean := V.Model.Visible_Count > Rows_Page;
      Scroll_Room  : constant Natural := (if Need_Scroll then SCROLLBAR_WIDTH else 0);
      Rows_W       : constant Natural :=
        (if Inner_T.w > Scroll_Room then Inner_T.w - Scroll_Room else 0);
      Rows_Area    : constant UI.Rect :=
        (x => Inner_T.x, y => Inner_T.y + Header_Rect.h, w => Rows_W, h => Rows_Total_H);
      Scroll_Rect  : constant UI.Rect :=
        (x => Inner_T.x + Rows_W, y => Rows_Area.y, w => Scroll_Room, h => Rows_Total_H);
      Right_Flags  : Tables.Column_Flags := Tables.NO_COLUMNS;
      Is_Compact   : constant Boolean := Rows_W < 680;
      Active_Cols  : Tables.Column_Layout := V.Table_Columns;

      function Header_Title (Col : Tables.Column_Index) return String is
        (M.Column_Title (V.Model.Columns (Col)));
      procedure Draw_Header is new Tables.Columns_Header (Header_Title);
   begin
      if UI.Is_Empty (Area) then
         V.Table_Rows_Rect := (others => 0);
         return;
      end if;

      V.Visible_Rows_Page := Rows_Page;
      V.Table_Rows_Rect := Rows_Area;
      Active_Cols.Cell_Padding := (if Is_Compact then 4 else 6);

      if Is_Compact then
         for I in M.Visible_Column_Index loop
            declare
               Col : constant M.Column_Kind := V.Model.Columns (I);
               CW  : constant Natural := Compact_Column_Width (Col);
            begin
               Active_Cols.Width (I) := CW;
               Active_Cols.Minimum (I) := Natural'Min (Active_Cols.Minimum (I), CW);
            end;
         end loop;
         --  Responsively hide trailing overflow columns when narrow so every
         --  visible column remains 100% legible without truncation.
         while Active_Cols.Count > 4 loop
            declare
               Needed : Natural := 0;
            begin
               for I in 1 .. Active_Cols.Count loop
                  Needed := Needed + Active_Cols.Width (I);
               end loop;
               exit when Needed <= Rows_W;
               Active_Cols.Count := Active_Cols.Count - 1;
            end;
         end loop;
      end if;

      if V.Model.Visible_Count <= Rows_Page then
         V.Scroll_Row := 0;
      elsif V.Scroll_Row > V.Model.Visible_Count - Rows_Page then
         V.Scroll_Row := V.Model.Visible_Count - Rows_Page;
      end if;

      for I in 1 .. Active_Cols.Count loop
         Right_Flags (I) := M.Column_Right_Aligned (V.Model.Columns (I));
      end loop;

      --  Sunken 3D well around table.
      UI.Fill_Rect (C, Area, Colors.field);
      UI.Stroke_Rect (C, Area, Colors.shadow, Colors.highlight);
      Controls.Add_Surface (Map, ID_TABLE_SURFACE, Rows_Area);

      --  Keep Table_Columns sort metadata synced with Model.
      Active_Cols.Sort_Column := 0;
      for I in 1 .. Active_Cols.Count loop
         if V.Model.Columns (I) = V.Model.Sort_Column then
            Active_Cols.Sort_Column := I;
            exit;
         end if;
      end loop;
      Active_Cols.Order :=
        (if V.Model.Sort_Ascending then Tables.Ascending else Tables.Descending);

      Draw_Header
        (C, UI_St, Map, ID_TABLE_COL_BASE, Header_Rect, Damage, Colors,
         Active_Cols, Scrollbar_Room => Scroll_Room, Right_Aligned => Right_Flags);
      if not Is_Compact then
         V.Table_Columns := Active_Cols;
      else
         V.Table_Columns.Sort_Column := Active_Cols.Sort_Column;
         V.Table_Columns.Order := Active_Cols.Order;
      end if;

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
                    (C, Row_Box, Colors, Active_Cols,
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
              (C, UI_St, Map, ID_TABLE_SCROLL, Scroll_Rect, Damage, Colors,
               minValue => 0, maxValue => Max_Scroll,
               value => V.Scroll_Row, result => SB_Res,
               pageSize => Rows_Page, wheelArea => Rows_Area);
            pragma Unreferenced (SB_Res);
         end;
      end if;
   end Draw_Table_Pane;

   procedure Render
     (V       : aliased in out View_State;
      C       : UI.Canvas;
      UI_St   : in out State.UI_State;
      Map     : in out Controls.Control_Map;
      Bounds  : UI.Rect;
      Damage  : UI.Rect;
      Colors  : UI.Theme;
      Request : out Action_Request)
   is
      Menu_Rect   : constant UI.Rect :=
        (Bounds.x, Bounds.y, Bounds.w, Natural'Min (MENU_HEIGHT, Bounds.h));
      Body_Bounds : constant UI.Rect :=
        (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w,
         (if Bounds.h > Menu_Rect.h then Bounds.h - Menu_Rect.h else 0));
      Menu_Def    : constant Menus.Model := Build_Menu_Model (V);
      Zone_Def    : Combo.Model;
      Preset_Def  : constant Combo.Model := Preset_Model;
      S           : M.System_Summary renames V.Model.Summary;
      RAM_Pct     : constant Natural :=
        (if S.RAM_Total_MiB > 0
         then Natural'Min (100, Natural ((S.Total_Frames * 4 * 100) / (Unsigned_64 (S.RAM_Total_MiB) * 1_024)))
         else Natural'Min (100, Natural (S.Total_Frames / 1_024)));
      Cores_N     : constant Positive := Positive'Max (1, Natural'Min (S.Core_Count, 16));
      Grid_W      : constant Natural := Natural'Max (48, UI.Measure_Activity_Grid (Cores_N, ""));
      Zone_W      : Natural;
      Preset_W    : constant Natural := Combo.Preferred_Width (Preset_Def, Min_Width => 124);
      Filter_Txt  : constant String := Filter_Edits.Content (V.Filter_Edit);
      Pause_Lbl   : constant String := (if V.Model.Paused then "Resume" else "Pause");
      Split_Avail : constant Natural :=
        (if Body_Bounds.w > 2 * Metrics.Space_M then Body_Bounds.w - 2 * Metrics.Space_M else 0);
      Min_Left    : constant Natural := 460;
      Min_Right   : constant Natural := 288;
      Split_Pos   : Natural;
      Modal_Now   : Boolean;
      Ignored_B   : Boolean;
   begin
      Request := (others => <>);
      V.Last_Bounds := Bounds;

      if not V.Icons_Loaded then
         Load_Icons (V);
      end if;

      --  Pull retained interactions before clearing Map for this frame.
      if BR.Pull_Value (Map, ID_SPLIT_MAIN, V.Split_Pos) then
         V.Split_User_Set := True;
      end if;
      Ignored_B := BR.Pull_Value (Map, ID_INSPECTOR_SCROLL, V.Inspector_Scroll);
      if BR.Was_Clicked (Map, ID_BTN_FREEZE) then
         Open_Zone_Confirm (V);
      end if;
      if BR.Was_Clicked (Map, ID_BTN_REAP) then
         Open_Reap_Confirm (V);
      end if;

      Controls.Clear (Map);
      Tooltips.Clear (V.Tips);

      --  Sync dynamic zone captions and combo box models without closing popups.
      Sync_Zone_Captions (V);
      Zone_Def := Zone_Combo_Model (V);
      Zone_W := Combo.Preferred_Width (Zone_Def, Min_Width => 126);
      Combo.Sync_Selection (V.Zone_Combo, Zone_Def, V.Model.Zone_Filter + 1);
      Combo.Sync_Selection (V.Preset_Combo, Preset_Def, M.Column_Preset'Pos (V.Model.Preset) + 1);

      --  Paint window background.
      UI.Fill_Rect (C, Bounds, Colors.face);
      if Bounds.w < 400 or else Bounds.h < 220 then
         return;
      end if;

      --  Compute balanced split position for current window width.
      if not V.Split_User_Set then
         Split_Pos := (Split_Avail * 64) / 100;
      else
         Split_Pos := V.Split_Pos;
      end if;
      if Split_Avail > Min_Right + 7 then
         Split_Pos := Natural'Max (Min_Left, Natural'Min (Split_Pos, Split_Avail - Min_Right - 7));
      end if;

      -------------------------------------------------------------------------
      --  Build declarative CuBit.UI.Boxes layout tree
      -------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => Metrics.Space_M, Spacing => Metrics.Space_S);

         ----------------------------------------------------------------------
         --  1. Top Summary Strip (Spacious cards + horizontal CPU/RAM bars)
         ----------------------------------------------------------------------
         B.Begin_Row
           (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Start,
            Width_Growth => B.Fill, Height_Growth => B.Shrink_Wrap);

            --  Processes (combined total + active count)
            B.Begin_Panel
              (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_XS,
               Width_Growth => B.From_Content, Height_Growth => B.Fill);
               B.Add_Label (V.Layout, "Processes", B.Muted_Text);
               B.Add_Label
                 (V.Layout,
                  M.Format_Unsigned (Unsigned_64 (S.Total_Processes)) & " ("
                  & M.Format_Unsigned (Unsigned_64 (S.Running_Count)) & " active)",
                  B.Heading_Text);
            B.End_Box (V.Layout);

            --  CPU load + full-width 3D progress bar
            B.Begin_Panel
              (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_XS,
               Width_Growth => B.Fill, Height_Growth => B.Fill);
               B.Begin_Row (V.Layout, Spacing => Metrics.Space_S, Width_Growth => B.Fill);
                  B.Add_Label (V.Layout, "CPU", B.Muted_Text);
                  B.Add_Glue (V.Layout);
                  B.Add_Label
                    (V.Layout, M.Format_Unsigned (Unsigned_64 (S.CPU_Busy_Percent)) & "%",
                     B.Heading_Text);
               B.End_Box (V.Layout);
               B.Add_Block
                 (V.Layout, ID_SUMMARY_CPU_BAR,
                  B.Expand_Hint (Minimum => 72, Preferred => 140),
                  B.Fixed_Hint (14));
            B.End_Box (V.Layout);

            --  Memory usage + full-width 3D progress bar
            B.Begin_Panel
              (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_XS,
               Width_Growth => B.Fill, Height_Growth => B.Fill);
               B.Begin_Row (V.Layout, Spacing => Metrics.Space_S, Width_Growth => B.Fill);
                  B.Add_Label (V.Layout, "Memory", B.Muted_Text);
                  B.Add_Glue (V.Layout);
                  B.Add_Label (V.Layout, M.Format_Memory_MiB (S.Total_Frames), B.Heading_Text);
               B.End_Box (V.Layout);
               B.Add_Block
                 (V.Layout, ID_SUMMARY_RAM_BAR,
                  B.Expand_Hint (Minimum => 72, Preferred => 140),
                  B.Fixed_Hint (14));
            B.End_Box (V.Layout);

            --  Per-core activity grid
            B.Begin_Panel
              (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_XS,
               Width_Growth => B.From_Content, Height_Growth => B.Fill);
               B.Add_Label
                 (V.Layout, "Cores (" & M.Format_Unsigned (Unsigned_64 (Cores_N)) & ")",
                  B.Muted_Text);
               B.Add_Block
                 (V.Layout, ID_SUMMARY_CORES,
                  B.Fixed_Hint (Grid_W),
                  B.Fixed_Hint (18));
            B.End_Box (V.Layout);

            --  Power draw
            B.Begin_Panel
              (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_XS,
               Width_Growth => B.From_Content, Height_Growth => B.Fill);
               B.Add_Label (V.Layout, "Power", B.Muted_Text);
               B.Add_Label (V.Layout, M.Format_Power_Summary (S), B.Heading_Text);
            B.End_Box (V.Layout);

            --  Active Trust Zones
            B.Begin_Panel
              (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_XS,
               Width_Growth => B.From_Content, Height_Growth => B.Fill);
               B.Add_Label (V.Layout, "Zones", B.Muted_Text);
               B.Add_Label
                 (V.Layout, M.Format_Unsigned (Unsigned_64 (S.Active_Zones)), B.Heading_Text);
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         ----------------------------------------------------------------------
         --  2. Responsive Control Bar (wraps cleanly at narrow 860px width)
         ----------------------------------------------------------------------
         B.Begin_Panel
           (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_XS,
            Width_Growth => B.Fill, Height_Growth => B.Shrink_Wrap);
            B.Begin_Flow_Row
              (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => Metrics.Space_XS,
               Align => B.Align_Center, Width_Growth => B.Fill);
               B.Add_Block
                 (V.Layout, ID_FILTER_FIELD,
                  B.Expand_Hint (Minimum => 160, Preferred => 220),
                  B.Fixed_Hint (Metrics.Default_Input_Height));
               B.Add_Block
                 (V.Layout, ID_ZONE_SLOT,
                  B.Fixed_Hint (Zone_W),
                  B.Fixed_Hint (Combo.Default_Height));
               B.Add_Segmented
                 (V.Layout, "All|Apps|Svcs|Pool|RT",
                  M.Category_Filter'Pos (V.Model.Category),
                  ID_CAT_FIRST);
               B.Add_Block
                 (V.Layout, ID_PRESET_SLOT,
                  B.Fixed_Hint (Preset_W),
                  B.Fixed_Hint (Combo.Default_Height));
               BR.Add_Icon_Button
                 (V.Layout, Pause_Lbl, ID_BTN_PAUSE,
                  Icon_Slot => Toolbar_Slot (if V.Model.Paused then Icon_Resume else Icon_Pause),
                  Icon_Size => 16,
                  Tone      => (if V.Model.Paused then B.Button_Accent else B.Button_Normal),
                  Selected  => V.Model.Paused,
                  Shortcut  => CHORD_PAUSE);
               BR.Add_Icon_Button
                 (V.Layout, "Refresh", ID_BTN_REFRESH,
                  Icon_Slot => Toolbar_Slot (Icon_Refresh),
                  Icon_Size => 16);
               B.Add_Context_Help
                 (V.Layout, ID_HELP_OVERVIEW,
                  Title => "Task Manager & Telemetry",
                  Text  => "Live view of running processes, Trust Zones, and on-demand components."
                           & ASCII.LF
                           & "CPU and RAM read zero-syscall kernel counters; per-process latency "
                           & "comes from metrics.svc and power draw from power.svc. Use the category "
                           & "filter to focus on Apps, Services, On-Demand Pool providers, or Realtime tasks.");
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         ----------------------------------------------------------------------
         --  3. Main Resizable Split (Process Table | Scrollable Inspector)
         ----------------------------------------------------------------------
         B.Begin_Split
           (V.Layout, ID_SPLIT_MAIN,
            Position     => Split_Pos,
            Vertical     => True,
            Min_First    => Min_Left,
            Min_Second   => Min_Right,
            Divider_Size => 7);

            --  3A. Left Pane: Sortable 8-Column Process Table
            B.Add_Block
              (V.Layout, ID_TABLE_AREA,
               B.Expand_Hint (Minimum => 360),
               B.Expand_Hint (Minimum => 160),
               Scrolls => True);

            --  3B. Right Pane: Process Inspector (Hero + Scrollable Form + Action Bar)
            B.Begin_Section
              (V.Layout, "Process Inspector",
               Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
               Width_Growth => B.Fill, Height_Growth => B.Fill);
               if not M.Has_Selection (V.Model) then
                  B.Add_Label (V.Layout, "Select a process to inspect.", B.Muted_Text);
               else
                  declare
                     P          : constant M.Process_Info := M.Selected_Process (V.Model);
                     Zone_Name  : constant String := M.Zone_Label (V.Model, P.Zone_Slot);
                     Zone_Sys   : constant Boolean := M.Zone_Is_System (V.Model, P.Zone_Slot);
                     Zone_Froz  : constant Boolean := M.Zone_Is_Frozen (V.Model, P.Zone_Slot);
                     State_Txt  : constant String := M.State_Label (P.State);
                     Is_Except  : constant Boolean :=
                       Zone_Froz or else P.State in M.State_Suspended | M.State_Vm_Halted;
                     Except_Lbl : constant String :=
                       (if Zone_Froz then "Frozen Zone"
                        elsif P.State = M.State_Suspended then "Suspended"
                        else "VM Halted");
                     Hero_Kind  : constant Hero_Icon_Kind := Hero_Icon_For (P);
                     Subtitle   : constant String := Zone_Name & " · " & State_Txt;
                     Freeze_Lbl : constant String :=
                       (if Zone_Froz then "Thaw Zone" else "Freeze Zone");
                     Can_Freeze : constant Boolean := V.Can_Control_Zones and then not Zone_Sys;
                  begin
                     --  Inspector Hero Header (32px CuBit Isometric icon + title + muted subtitle)
                     B.Begin_Row
                       (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                        Width_Growth => B.Fill);
                        B.Add_Icon (V.Layout, Hero_Slot (Hero_Kind), Edge => 32);
                        B.Begin_Column (V.Layout, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                           B.Add_Wrapping_Label (V.Layout, M.Process_Name (P), B.Heading_Text);
                           B.Begin_Row
                             (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                              Width_Growth => B.Fill);
                              B.Add_Label (V.Layout, Subtitle, B.Muted_Text, Fill => True);
                              if Is_Except then
                                 B.Add_Badge (V.Layout, Except_Lbl, B.Badge_Danger);
                              end if;
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);

                     B.Add_Separator (V.Layout);

                     --  Scrollable Precision Form (details + On-Demand Component + Process Metrics)
                     B.Begin_Scroll
                       (V.Layout, ID_INSPECTOR_SCROLL,
                        Scroll_Y   => V.Inspector_Scroll,
                        Min_Height => 120,
                        Padding    => Metrics.Space_XS,
                        Spacing    => Metrics.Space_S);

                        B.Begin_Form
                          (V.Layout, Row_Spacing => Metrics.Space_XS, Label_Gap => Metrics.Space_M);
                           B.Begin_Form_Row (V.Layout, "Identity", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label (V.Layout, M.Process_Identity (P), B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "PID", Label_Style => B.Muted_Text);
                              B.Add_Label (V.Layout, M.Format_Unsigned (P.Pid), B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Launcher", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout, M.Launcher_Display (V.Model, P.Launcher_Pid), B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Zone", Label_Style => B.Muted_Text);
                              B.Begin_Row
                                (V.Layout, Spacing => Metrics.Space_XS, Align => B.Align_Center,
                                 Width_Growth => B.Fill);
                                 B.Add_Label
                                   (V.Layout,
                                    Zone_Name & " (#" & M.Format_Unsigned (P.Domain_Word) & ")",
                                    B.Body_Text);
                                 B.Add_Context_Help
                                   (V.Layout, ID_HELP_ZONE,
                                    Title => "Trust Zone",
                                    Text  => "Processes run inside isolated Trust Zones enforced by procmgr."
                                             & ASCII.LF
                                             & "Freezing a non-System zone suspends all processes in that "
                                             & "zone until thawed. The System TCB domain cannot be frozen.");
                              B.End_Box (V.Layout);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Schedule", Label_Style => B.Muted_Text);
                              B.Add_Label (V.Layout, M.Sched_Label (P.Sched_Class), B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Memory", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout,
                                 M.Format_Memory_Frames (P.Frames) & " ("
                                 & M.Format_Unsigned (Unsigned_64 (P.Frames)) & " pages)",
                                 B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "CPU Core", Label_Style => B.Muted_Text);
                              B.Add_Label
                                (V.Layout, "Core " & M.Format_Unsigned (Unsigned_64 (P.CPU_Core)),
                                 B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Latency", Label_Style => B.Muted_Text);
                              B.Add_Label
                                (V.Layout, M.Format_Latency (P.Latency_Known, P.Latency_Us),
                                 (if P.Latency_Known then B.Body_Text else B.Muted_Text));
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Uptime", Label_Style => B.Muted_Text);
                              B.Add_Label
                                (V.Layout, M.Format_Uptime (V.Model.Summary.Now_Ms, P.Started_Ms),
                                 B.Body_Text);
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);

                        --  COMP-001.4: On-Demand Component telemetry & pool state
                        if P.Is_Component then
                           B.Add_Separator (V.Layout);
                           B.Begin_Row
                             (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                              Width_Growth => B.Fill);
                              B.Add_Label (V.Layout, "On-Demand Component", B.Heading_Text);
                              if P.Comp_State_Code = 4 then
                                 B.Add_Badge (V.Layout, "Draining", B.Badge_Danger);
                              end if;
                           B.End_Box (V.Layout);

                           B.Begin_Form
                             (V.Layout, Row_Spacing => Metrics.Space_XS, Label_Gap => Metrics.Space_M);
                              B.Begin_Form_Row (V.Layout, "Mode", Label_Style => B.Muted_Text);
                                 B.Add_Label (V.Layout, M.Component_Mode_Label (P), B.Body_Text);
                              B.End_Box (V.Layout);

                              B.Begin_Form_Row (V.Layout, "Contract", Label_Style => B.Muted_Text);
                                 B.Add_Label (V.Layout, M.Component_Contract (P), B.Code_Text, Fill => True);
                              B.End_Box (V.Layout);

                              B.Begin_Form_Row (V.Layout, "Purity", Label_Style => B.Muted_Text);
                                 B.Add_Label (V.Layout, M.Component_Purity_Label (P), B.Body_Text);
                              B.End_Box (V.Layout);

                              B.Begin_Form_Row (V.Layout, "Clients", Label_Style => B.Muted_Text);
                                 B.Add_Wrapping_Label
                                   (V.Layout,
                                    M.Format_Unsigned (Unsigned_64 (P.Comp_Clients)) & "/"
                                    & M.Format_Unsigned (Unsigned_64 (P.Comp_Max_Clients)) & " ("
                                    & M.Format_Unsigned (Unsigned_64 (P.Comp_RAM_Ceiling_MB)) & " MiB)",
                                    B.Body_Text);
                              B.End_Box (V.Layout);

                              B.Begin_Form_Row (V.Layout, "Idle", Label_Style => B.Muted_Text);
                                 B.Add_Label
                                   (V.Layout,
                                    M.Format_Idle_Remaining (P.Comp_Idle_Rem_Ms, P.Comp_State_Code),
                                    B.Body_Text);
                              B.End_Box (V.Layout);
                           B.End_Box (V.Layout);
                        end if;

                        --  Live metrics.svc series for this process (wrapping names, zero truncation)
                        if P.Series_Count > 0 then
                           B.Add_Separator (V.Layout);
                           B.Add_Label (V.Layout, "Process Metrics", B.Heading_Text);
                           for S_Idx in 1 .. P.Series_Count loop
                              declare
                                 Ser : M.Metric_Sample renames P.Series (S_Idx);
                                 Val : constant String :=
                                   (if Ser.Is_Micros
                                    then M.Format_Latency (True, Ser.Value_Us)
                                    else M.Format_Unsigned (Ser.Count_Val));
                              begin
                                 B.Begin_Row
                                   (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                                    Width_Growth => B.Fill);
                                    B.Add_Wrapping_Label
                                      (V.Layout, Ser.Name (1 .. Ser.Name_Len), B.Muted_Text);
                                    B.Add_Label (V.Layout, Val, B.Body_Text);
                                 B.End_Box (V.Layout);
                              end;
                           end loop;
                        end if;
                     B.End_Box (V.Layout);

                     --  Inspector Footer Action Bar
                     B.Add_Separator (V.Layout);
                     B.Begin_Action_Bar (V.Layout, Spacing => Metrics.Space_S, Trailing => True);
                        if P.Is_Component then
                           B.Add_Button
                             (V.Layout, "Force Reap", ID_BTN_REAP,
                              Tone    => B.Button_Danger,
                              Enabled => V.Can_Reap_Components);
                        else
                           BR.Add_Button
                             (V.Layout, Freeze_Lbl, ID_BTN_FREEZE,
                              Tone     => (if Zone_Froz then B.Button_Accent else B.Button_Danger),
                              Enabled  => Can_Freeze,
                              Shortcut => (if Can_Freeze then CHORD_FREEZE else Keys.No_Chord));
                        end if;
                        BR.Add_Icon_Button
                          (V.Layout, "Copy", ID_BTN_COPY,
                           Icon_Slot => Toolbar_Slot (Icon_Copy),
                           Icon_Size => 16,
                           Shortcut  => CHORD_COPY);
                     B.End_Box (V.Layout);
                  end;
               end if;
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         ----------------------------------------------------------------------
         --  4. Quiet Status Bar
         ----------------------------------------------------------------------
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Body_Bounds);
      BR.Clamp_Scroll (V.Layout, ID_INSPECTOR_SCROLL, V.Inspector_Scroll);

      -------------------------------------------------------------------------
      --  Paint arranged tree & custom blocks
      -------------------------------------------------------------------------
      Modal_Now := Modal_Open (V);
      declare
         Extras  : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tips'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Full_Bounds      => Bounds,
            Activate_Help_ID => V.Activate_Help_ID,
            others => <>);
         Idle_St : State.UI_State;
      begin
         Current_View := V'Unchecked_Access;
         if Modal_Now then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Bounds, Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Bounds, Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Controls.NO_CONTROL;
      end;

      --  Check immediate-mode widget activations from Boxes.Render (Icon_Button & Segmented).
      if not Modal_Now then
         if BR.Activated (V.Layout, ID_BTN_PAUSE) then
            V.Model.Paused := not V.Model.Paused;
            Set_Notice (V, (if V.Model.Paused then "Live refresh paused." else "Live refresh resumed."));
         end if;
         if BR.Activated (V.Layout, ID_BTN_REFRESH) then
            Request.Kind := Action_Refresh_Now;
         end if;
         if BR.Activated (V.Layout, ID_BTN_COPY) then
            Request.Kind := Action_Copy_Selected;
         end if;
         if BR.Activated (V.Layout, ID_CAT_FIRST) then
            declare
               Cat_Idx : constant Natural := BR.Value_Of (V.Layout, ID_CAT_FIRST);
            begin
               if Cat_Idx <= M.Category_Filter'Pos (M.Category_Filter'Last) then
                  M.Set_Category (V.Model, M.Category_Filter'Val (Cat_Idx));
                  Ensure_Selection_Visible (V);
               end if;
            end;
         end if;
      end if;

      --  Summary CPU & RAM 3D progress bars and Cores activity grid.
      declare
         CPU_R : constant UI.Rect := B.Bounds (V.Layout, ID_SUMMARY_CPU_BAR);
         RAM_R : constant UI.Rect := B.Bounds (V.Layout, ID_SUMMARY_RAM_BAR);
         Cor_R : constant UI.Rect := B.Bounds (V.Layout, ID_SUMMARY_CORES);
         Tiers : UI.Activity_Tier_Array (0 .. Cores_N - 1) := [others => UI.Activity_Idle];
      begin
         if not UI.Is_Empty (CPU_R) then
            UI.Draw_Progress_Bar (C, CPU_R, Colors, 0, 100, S.CPU_Busy_Percent);
         end if;
         if not UI.Is_Empty (RAM_R) then
            UI.Draw_Progress_Bar (C, RAM_R, Colors, 0, 100, RAM_Pct);
         end if;
         if not UI.Is_Empty (Cor_R) then
            for K in 0 .. Cores_N - 1 loop
               if K + 1 <= S.Core_Count then
                  Tiers (K) := Activity_Tier_Of (S.Core_Load (K + 1));
               end if;
            end loop;
            UI.Draw_Activity_Grid
              (C, Cor_R, Colors, Tiers,
               Label          => "",
               Background     => Colors.panel,
               Use_Background => True);
         end if;
      end;

      --  Toolbar live filter text edit field.
      declare
         FR : constant UI.Rect := B.Bounds (V.Layout, ID_FILTER_FIELD);
      begin
         if not UI.Is_Empty (FR) then
            Controls.Add (Map, ID_FILTER_FIELD, FR, Bounds, UI.Pointer_Text);
            Controls.Record_Semantic
              (Map, ID_FILTER_FIELD, CuBit.UI.Accessibility.Role_Text_Field, FR,
               "Filter processes", value => Filter_Txt);
            UI.Draw_Text_Edit_Field
              (C, FR, Colors, Filter_Txt,
               Filter_Edits.Cursor (V.Filter_Edit) - 1,
               Filter_Edits.Selection_First (V.Filter_Edit) - 1,
               Filter_Edits.Selection_Last (V.Filter_Edit) - 1,
               focused     => V.Filter_Focused,
               hot         => False,
               placeholder => "Filter processes... [/]");
         end if;
      end;

      --  Left pane sortable 8-column process table.
      declare
         Table_R : constant UI.Rect := B.Bounds (V.Layout, ID_TABLE_AREA);
         Idle_St : State.UI_State;
      begin
         if Modal_Now then
            Draw_Table_Pane (V, C, Idle_St, Map, Table_R, Bounds, Colors);
         else
            Draw_Table_Pane (V, C, UI_St, Map, Table_R, Bounds, Colors);
         end if;
      end;

      --  Quiet status bar with raised shortcut keycaps and compact process count.
      declare
         Line      : SL.Line;
         Lead_Text : constant String :=
           (if V.Notice_Len > 0 then V.Notice_Buf (1 .. V.Notice_Len) else "");
         Pool_Part : constant String :=
           (if S.Pool_Active > 0
            then " · Pool " & M.Format_Unsigned (Unsigned_64 (S.Pool_Active))
            else "");
         Right_Txt : constant String :=
           M.Format_Unsigned (Unsigned_64 (V.Model.Visible_Count)) & "/"
           & M.Format_Unsigned (Unsigned_64 (V.Model.Process_Total)) & " procs"
           & Pool_Part
           & (if V.Model.Paused then " · Paused" else "");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, CHORD_FILTER, "Filter");
         SL.Add_Hint (Line, CHORD_PAUSE, (if V.Model.Paused then "Resume" else "Pause"));
         SL.Add_Hint (Line, CHORD_REFRESH, "Refresh");
         SL.Add_Hint (Line, CHORD_COPY, "Copy");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead_Text, Line, Right_Txt);
      end;

      --  Combo box fields/popups and top menu bar (drawn after content so popups layer on top).
      declare
         Zone_R   : constant UI.Rect := B.Bounds (V.Layout, ID_ZONE_SLOT);
         Preset_R : constant UI.Rect := B.Bounds (V.Layout, ID_PRESET_SLOT);
      begin
         Combo.Draw (C, Map, V.Zone_Combo, Zone_Def, ID_ZONE_COMBO, Zone_R, Colors,
                     Tips => V.Tips'Unchecked_Access);
         Combo.Draw (C, Map, V.Preset_Combo, Preset_Def, ID_PRESET_COMBO, Preset_R, Colors,
                     Tips => V.Tips'Unchecked_Access);
      end;
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      --  Modal dialogs (clear Map first so background controls never overlap modal in Audit_Layout).
      if Dialogs.Is_Open (V.Confirm) then
         Controls.Clear (Map);
         Dialogs.Draw (C, V.Confirm, Bounds, Colors, V.Pointer_X, V.Pointer_Y);
      elsif Dialogs.Is_Open (V.Help_Dialog) then
         Controls.Clear (Map);
         Dialogs.Draw (C, V.Help_Dialog, Bounds, Colors, V.Pointer_X, V.Pointer_Y);
      else
         Tooltips.Draw (C, V.Tip, V.Tips, Bounds, Colors);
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
      Tip_Dmg   : UI.Rect;
   begin
      Changed := False;
      Request := (others => <>);
      Tooltips.Dismiss (V.Tip, Tip_Dmg);
      pragma Unreferenced (Tip_Dmg);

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

      if Dialogs.Is_Open (V.Help_Dialog) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Key (V.Help_Dialog, Pressed, Ans);
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Help_Dialog);
            end if;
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

      --  Close open combo popups or filter on Escape.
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
                  Filter_Edits.Move
                    (V.Filter_Edit,
                     (if Has_Ctrl then Filter_Edits.Move_Word_Left else Filter_Edits.Move_Left),
                     Extend_Selection => Has_Shift);
                  Changed := True;
               when Keys.Right =>
                  Filter_Edits.Move
                    (V.Filter_Edit,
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
            V.Inspector_Scroll := 0;
            Changed := True;
         when Keys.Down =>
            M.Move_Selection (V.Model, 1);
            Ensure_Selection_Visible (V);
            V.Inspector_Scroll := 0;
            Changed := True;
         when Keys.Page_Up =>
            M.Move_Selection (V.Model, -Integer (V.Visible_Rows_Page));
            Ensure_Selection_Visible (V);
            V.Inspector_Scroll := 0;
            Changed := True;
         when Keys.Page_Down =>
            M.Move_Selection (V.Model, Integer (V.Visible_Rows_Page));
            Ensure_Selection_Visible (V);
            V.Inspector_Scroll := 0;
            Changed := True;
         when Keys.Home =>
            if V.Model.Visible_Count > 0 then
               M.Select_Row (V.Model, 1);
               Ensure_Selection_Visible (V);
               V.Inspector_Scroll := 0;
               Changed := True;
            end if;
         when Keys.End_Key =>
            if V.Model.Visible_Count > 0 then
               M.Select_Row (V.Model, V.Model.Visible_Count);
               Ensure_Selection_Visible (V);
               V.Inspector_Scroll := 0;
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
      elsif Dialogs.Is_Open (V.Help_Dialog) then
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
      Zone_Def  : Combo.Model;
      Pre_Def   : constant Combo.Model := Preset_Model;
      C_Changed : Boolean := False;
      C_Handled : Boolean := False;
      Tip_Dmg   : UI.Rect;
   begin
      Consumed := False;
      Changed := False;
      Request := (others => <>);
      V.Pointer_X := X;
      V.Pointer_Y := Y;

      if Action = Controls.Pointer_Press then
         Tooltips.Dismiss (V.Tip, Tip_Dmg);
      end if;
      pragma Unreferenced (Tip_Dmg);

      --  1. Modal dialogs own all pointer events while open.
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

      if Dialogs.Is_Open (V.Help_Dialog) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Pointer (V.Help_Dialog, Action, X, Y, Ans);
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Help_Dialog);
            end if;
            Consumed := True;
            Changed := True;
            return;
         end;
      end if;

      Sync_Zone_Captions (V);
      Zone_Def := Zone_Combo_Model (V);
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
                  V.Inspector_Scroll := 0;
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
      Tip_Dmg : UI.Rect;
   begin
      Changed := False;
      Tooltips.Dismiss (V.Tip, Tip_Dmg);
      pragma Unreferenced (Tip_Dmg);
      if Modal_Open (V) then
         return;
      end if;
      if Combo.Is_Open (V.Zone_Combo) then
         Sync_Zone_Captions (V);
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
      elsif B.Scroll_Target (V.Layout, X, Y) = ID_INSPECTOR_SCROLL then
         declare
            VP, SB               : UI.Rect;
            Content_H, Max_S, Cl : Natural;
            Needs_B              : Boolean;
            Px_Step              : constant Integer := (-Delta_Y) * 3 * Metrics.Default_Row_Height;
            Next                 : Integer;
         begin
            B.Scroll_Info (V.Layout, ID_INSPECTOR_SCROLL, VP, SB, Content_H, Max_S, Cl, Needs_B);
            if Needs_B and then Max_S > 0 then
               Next := Integer (V.Inspector_Scroll) + Px_Step;
               if Next < 0 then
                  Next := 0;
               elsif Next > Integer (Max_S) then
                  Next := Integer (Max_S);
               end if;
               if Natural (Next) /= V.Inspector_Scroll then
                  V.Inspector_Scroll := Natural (Next);
                  Changed := True;
               end if;
            end if;
         end;
      end if;
   end Handle_Wheel;

   procedure Pointer_Moved
     (V      : in out View_State;
      Map    : Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      if Modal_Open (V) then
         Damage := (others => 0);
         return;
      end if;
      Tooltips.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Damage);
   end Pointer_Moved;

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
     (Tooltips.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      Tooltips.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out UI.Rect) is
   begin
      Tooltips.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;

end Tasks_View;
