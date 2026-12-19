------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Zones (zones.app, CTX-002.3 Slice 1): deployment-agnostic 3D beveled Trust
--  Domain Floorplan, Domain Hierarchy tree, live Zone Inspector, config-driven
--  + New Zone modal, and live logstore.svc Audit Log drawer.
--
--  @description
--  Zero hardcoded zone names or PC-only templates: renders whatever live Trust
--  Domains procmgr reports (PC, Server, or Embedded) and populates + New Zone
--  templates dynamically from config.svc `trust.zone.*` (`template => true`).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CCL.Setting_Codecs.Trust_Policy;
with CCL.Setting_Codecs.Trust_Zone;
with Clipboard_Chords;
with CuBit.Canonical_Readers;
with CuBit.Console_Route;
with CuBit.Domain_Control_IPC;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Services;
with CuBit.Keys;
with CuBit.Log_Protocol;
with CuBit.Log_Records;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Process_Observer;
with CuBit.Settings;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Boxes;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Clipboard;
with CuBit.UI.Color_Wheel;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Input;
with CuBit.UI.Keycaps;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.Node_Graphs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with Domain_Control_ABI;
with Domain_Identities;
with Startup;
with Zones_Model;

procedure Main is
   use ASCII;
   package DCA  renames Domain_Control_ABI;
   package DCI  renames CuBit.Domain_Control_IPC;
   package DI   renames Domain_Identities;
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package PO   renames CuBit.Process_Observer;
   package LP   renames CuBit.Log_Protocol;
   package Keys renames CuBit.Keys;
   package KC   renames CuBit.UI.Keycaps;
   package CR   renames CuBit.Canonical_Readers;
   package TZ   renames CCL.Setting_Codecs.Trust_Zone;
   package TP   renames CCL.Setting_Codecs.Trust_Policy;
   package CW   renames CuBit.UI.Color_Wheel;
   package Icons renames CuBit.UI.Icons;
   package Menus renames CuBit.UI.Menus;
   package Metrics renames CuBit.UI_Metrics;
   package B    renames CuBit.UI.Boxes;
   package BR   renames CuBit.UI.Boxes.Render;
   package NG   renames CuBit.UI.Node_Graphs;
   package Tips renames CuBit.UI.Tooltips;
   package M    renames Zones_Model;

   use type Clipboard_Chords.Command, CuBit.UI.Clipboard.Outcome,
            CuBit.Settings.Outcome, CW.Picker_Part,
            Keys.Key, Keys.Chord,
            DCA.Wire_Principal_Kind, LP.Status,
            TP.Policy_Auth_Value, TZ.Zone_Network_Value, TZ.Zone_Auth_Value,
            TZ.Zone_Principal_Value;

   package Name_Edits    is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 24);
   package Subpath_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => DCA.Max_Sub_Path_Bytes);
   package Port_Edits    is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 15);

   INITIAL_WIDTH    : constant Positive := 1_080;
   INITIAL_HEIGHT   : constant Positive := 690;
   MIN_WIDTH        : constant Positive := 820;
   MIN_HEIGHT       : constant Positive := 540;
   POLL_INTERVAL_MS : constant Unsigned_64 := 1_500;

   --  Control IDs.
   CTL_NEW_ZONE       : constant CuBit.UI.Controls.Control_ID := 1;
   CTL_AUDIT_TOGGLE   : constant CuBit.UI.Controls.Control_ID := 2;
   CTL_REFRESH        : constant CuBit.UI.Controls.Control_ID := 3;
   CTL_PAUSE_RESUME   : constant CuBit.UI.Controls.Control_ID := 6;
   CTL_WIPE_ZONE      : constant CuBit.UI.Controls.Control_ID := 7;
   CTL_AUDIT_FILTER   : constant CuBit.UI.Controls.Control_ID := 8;
   CTL_ZOOM_OUT       : constant CuBit.UI.Controls.Control_ID := 10;
   CTL_ZOOM_IN        : constant CuBit.UI.Controls.Control_ID := 11;
   CTL_ZOOM_FIT       : constant CuBit.UI.Controls.Control_ID := 12;
   CTL_TIDY           : constant CuBit.UI.Controls.Control_ID := 13;
   CTL_TOGGLE_VENN    : constant CuBit.UI.Controls.Control_ID := 14;
   CTL_VIEW_DETAILS   : constant CuBit.UI.Controls.Control_ID := 15;
   CTL_COPY_CCL       : constant CuBit.UI.Controls.Control_ID := 16;
   CTL_DETAILS_CLOSE  : constant CuBit.UI.Controls.Control_ID := 32;
   CTL_DETAILS_AUDIT  : constant CuBit.UI.Controls.Control_ID := 33;
   --  Contiguous IDs for the 3-way view-mode Segmented_Control.
   CTL_VIEW_FLOORPLAN : constant CuBit.UI.Controls.Control_ID := 34;
   CTL_VIEW_TREE      : constant CuBit.UI.Controls.Control_ID := 35;
   CTL_VIEW_CCL       : constant CuBit.UI.Controls.Control_ID := 36;
   CTL_SCROLL_ROOMS   : constant CuBit.UI.Controls.Control_ID := 37;
   CTL_SCROLL_TREE    : constant CuBit.UI.Controls.Control_ID := 38;
   CTL_SCROLL_CCL     : constant CuBit.UI.Controls.Control_ID := 39;
   CTL_SCROLL_PROCS   : constant CuBit.UI.Controls.Control_ID := 40;
   CTL_SCROLL_AUDIT   : constant CuBit.UI.Controls.Control_ID := 41;
   MENU_ID_BASE       : constant Menus.ID_Base := 500; -- reserves 500..572

   --  Menu command IDs (0 = no action).
   CMD_NEW_ROOM       : constant Natural := 1;
   CMD_PAUSE_RESUME   : constant Natural := 2;
   CMD_REMOVE_ROOM    : constant Natural := 3;
   CMD_COPY_CONFIG    : constant Natural := 4;
   CMD_REFRESH        : constant Natural := 5;
   CMD_CLOSE_APP      : constant Natural := 6;
   CMD_VIEW_MAP       : constant Natural := 10;
   CMD_VIEW_LIST      : constant Natural := 11;
   CMD_VIEW_CONFIG    : constant Natural := 12;
   CMD_TOGGLE_VENN    : constant Natural := 13;
   CMD_TOGGLE_AUDIT   : constant Natural := 14;
   CMD_VIEW_DETAILS   : constant Natural := 15;
   CMD_ZOOM_IN        : constant Natural := 20;
   CMD_ZOOM_OUT       : constant Natural := 21;
   CMD_ZOOM_FIT       : constant Natural := 22;
   CMD_TIDY_MAP       : constant Natural := 23;

   --  Aliased menu bar & item captions for CuBit.UI.Menus.
   M_ROOMS_LBL    : aliased constant String := "Zones";
   M_VIEW_LBL     : aliased constant String := "View";
   M_MAP_LBL      : aliased constant String := "Map";
   MI_NEW_LBL     : aliased constant String := "New Zone...";
   MI_PAUSE_LBL   : aliased constant String := "Pause Zone";
   MI_RESUME_LBL  : aliased constant String := "Resume Zone";
   MI_REMOVE_LBL  : aliased constant String := "Remove Zone...";
   MI_COPY_LBL    : aliased constant String := "Copy Declarative Config";
   MI_REFRESH_LBL : aliased constant String := "Refresh Zones";
   MI_CLOSE_LBL   : aliased constant String := "Close";
   MI_MAP_LBL     : aliased constant String := "Zone Map";
   MI_LIST_LBL    : aliased constant String := "Zones List";
   MI_CONFIG_LBL  : aliased constant String := "Declarative Config";
   MI_VENN_LBL    : aliased constant String := "Show Boundaries";
   MI_AUDIT_LBL   : aliased constant String := "Live Audit Log";
   MI_DETAILS_LBL : aliased constant String := "Technical Details...";
   MI_ZIN_LBL     : aliased constant String := "Zoom In";
   MI_ZOUT_LBL    : aliased constant String := "Zoom Out";
   MI_FIT_LBL     : aliased constant String := "Fit to Window";
   MI_TIDY_LBL    : aliased constant String := "Tidy Layout";
   SEG_MAP_LBL    : aliased constant String := "Map";
   SEG_LIST_LBL   : aliased constant String := "List";
   SEG_CFG_LBL    : aliased constant String := "Config";

   --  Modal controls (+ New Zone and Wipe Confirmation).
   CTL_MODAL_NAME     : constant CuBit.UI.Controls.Control_ID := 20;
   CTL_MODAL_CREATE   : constant CuBit.UI.Controls.Control_ID := 21;
   CTL_MODAL_CANCEL   : constant CuBit.UI.Controls.Control_ID := 22;
   CTL_MODAL_SHIELD   : constant CuBit.UI.Controls.Control_ID := 23;
   CTL_MODAL_EPHEM    : constant CuBit.UI.Controls.Control_ID := 24;
   CTL_MODAL_HWKEY    : constant CuBit.UI.Controls.Control_ID := 25;
   CTL_MODAL_SUBDOM   : constant CuBit.UI.Controls.Control_ID := 26;
   CTL_MODAL_NET_OFF  : constant CuBit.UI.Controls.Control_ID := 27;
   CTL_MODAL_NET_WEB  : constant CuBit.UI.Controls.Control_ID := 28;
   CTL_MODAL_NET_LAN  : constant CuBit.UI.Controls.Control_ID := 29;
   CTL_WIPE_CONFIRM   : constant CuBit.UI.Controls.Control_ID := 30;
   CTL_WIPE_CANCEL    : constant CuBit.UI.Controls.Control_ID := 31;
   CTL_TMPL_FIRST     : constant CuBit.UI.Controls.Control_ID := 40; -- 40..48
   MODAL_WHEEL_ID     : constant B.Widget_Id := 49;
   Modal_Tree         : B.Tree (Capacity => 80, Text_Capacity => 3_072);
   CTL_MODAL_HEADLESS : constant CuBit.UI.Controls.Control_ID := 50;
   CTL_MODAL_READONLY : constant CuBit.UI.Controls.Control_ID := 51;
   CTL_MODAL_SUBPATH  : constant CuBit.UI.Controls.Control_ID := 52;
   CTL_MODAL_PORT     : constant CuBit.UI.Controls.Control_ID := 53;

   CTL_TREE_FIRST     : constant CuBit.UI.Controls.Control_ID := 100; -- 100..131
   CTL_ROOM_FIRST     : constant CuBit.UI.Controls.Control_ID := 200; -- 200..231

   type View_Mode is (Floorplan_View, Tree_View, CCL_View);
   type Modal_Mode is (No_Modal, New_Zone_Modal, Wipe_Confirm_Modal, Details_Modal);
   type Canvas_Drag_Mode is (Drag_None, Drag_Pan, Drag_Node);

   Win       : CuBit.UI.App.Window;
   UI        : CuBit.UI.State.UI_State;
   Controls  : CuBit.UI.Controls.Control_Map;
   Menu_St   : Menus.Menu_State;
   Tip_Table : aliased Tips.Tip_Table;
   Tip_St    : Tips.Tooltip;
   Hot_Ctl   : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
   Down_Ctl  : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;

   --  Capabilities obtained from Startup.
   Has_Control      : Boolean := False;
   Has_Observer     : Boolean := False;
   Has_Log_Observer : Boolean := False;
   Control_Endpoint : H.Endpoint := H.No_Endpoint;
   Query_Endpoint   : H.Endpoint := H.No_Endpoint;

   --  Shared reusable IPC loan buffer (1 page = 4 KiB).
   Loan_Buf   : CuBit.Memory_Loans.Buffer;
   Loan_Ready : Boolean := False;

   --  Live Trust Domains & Hierarchy state.
   Zones         : M.Zone_Array;
   Zone_Count    : M.Zone_Count := 0;
   Order         : M.Order_Array := [others => 1];
   Depths        : M.Depth_Array := [others => 0];
   Order_Count   : M.Zone_Count := 0;
   Selected_Word : Unsigned_64 := 0;
   Selected_Idx  : Natural := 0;
   Current_View  : View_Mode := Floorplan_View;
   Last_Canvas_R : CuBit.UI.Rect := (others => 0);

   --  Interactive CuBit.UI.Node_Graphs Venn & Membrane canvas state.
   Graph_View       : NG.Viewport := (Pan_X => 16, Pan_Y => 16, Zoom => 80);
   Node_Pos         : M.Node_Position_Array := [others => <>];
   Venn_Bounds      : M.Boundary_Array := [others => <>];
   Show_Venn        : Boolean := True;
   Auto_Fit_Pending : Boolean := True;
   Last_Zone_Count  : M.Zone_Count := 0;
   Saved_Words      : array (M.Zone_Index) of Unsigned_64 := [others => 0];
   Saved_Pos        : M.Node_Position_Array := [others => <>];
   Saved_Count      : M.Zone_Count := 0;

   Drag_Mode        : Canvas_Drag_Mode := Drag_None;
   Drag_Node_Idx    : Natural := 0;
   Drag_Start_SX    : Integer := 0;
   Drag_Start_SY    : Integer := 0;
   Drag_Orig_X      : Integer := 0;
   Drag_Orig_Y      : Integer := 0;
   Drag_Moved       : Boolean := False;
   Last_Pointer_X   : Natural := 0;
   Last_Pointer_Y   : Natural := 0;
   Swallow_Next_Text : Boolean := False;

   --  Config-driven templates, declared room unlock auth, & trust.policy badge.
   type Declared_Auth_Entry is record
      Label     : String (1 .. 24) := [others => ' '];
      Label_Len : Natural range 0 .. 24 := 0;
      Min_Auth  : Unsigned_8 := 0;
   end record;
   Declared_Auths      : array (1 .. 16) of Declared_Auth_Entry;
   Declared_Auth_Count : Natural range 0 .. 16 := 0;
   Templates           : M.Template_Array;
   Template_Count      : M.Template_Count := 0;
   Policy_Text         : String (1 .. 32) := [others => ' '];
   Policy_Len          : Natural range 0 .. 32 := 0;

   type Modal_Focus_Field is (Focus_Name, Focus_Subpath, Focus_Port);
   --  Modal state (+ New Zone with RGB Color Wheel & Wipe Confirm).
   Active_Modal    : Modal_Mode := No_Modal;
   Modal_Focus     : Modal_Focus_Field := Focus_Name;
   Modal_Name      : Name_Edits.Edit_State;
   Modal_Subpath   : Subpath_Edits.Edit_State;
   Modal_Port      : Port_Edits.Edit_State;
   Modal_Tmpl_Idx  : Natural := 0;  --  0 = Custom, 1..Template_Count = config template
   Modal_Hue       : CW.Hue_Degree := 175;
   Modal_Sat       : CW.Byte_Level := 233;
   Modal_Val       : CW.Byte_Level := 148;
   Last_Wheel_R    : CuBit.UI.Rect := (others => 0);
   Color_Drag_Part : CW.Picker_Part := CW.Part_None;
   Modal_Net_Mode  : Natural := 2;  --  0=Offline, 1=Public Web, 2=Standard+LAN
   Modal_Shielded  : Boolean := False;
   Modal_Ephemeral : Boolean := False;
   Modal_HWKey     : Boolean := False;
   Modal_Subdomain : Boolean := False;
   Modal_Headless  : Boolean := False;
   Modal_Read_Only : Boolean := False;
   Modal_Principal : DCA.Wire_Principal_Kind := DCA.Principal_Standard_User;
   Modal_Rank      : DCA.Wire_Rank := 0;
   Modal_Budget    : DCA.Wire_Subdomain_Depth := 2;
   Next_Seg_Id     : Unsigned_32 := 200;

   --  Audit Log drawer state (backed by logstore.svc log-observer).
   Audit_Open       : Boolean := False;
   Rooms_Scroll     : Natural := 0;
   Tree_Scroll      : Natural := 0;
   CCL_Scroll       : Natural := 0;
   Procs_Scroll     : Natural := 0;
   Audit_Scroll     : Natural := 0;
   Audit_Trust_Only : Boolean := True;
   Audit_Rows       : M.Audit_Array;
   Audit_Count      : M.Audit_Count := 0;
   Log_Reader       : CuBit.Logging.Reader := CuBit.Logging.Bound_To (Startup.Log_Observer);
   Log_Subscribed   : Boolean := False;

   --  Status bar & periodic poll timer.
   Status_Buf   : String (1 .. 140) := [others => ' '];
   Status_Len   : Natural range 0 .. 140 := 0;
   Next_Poll_Ms : Unsigned_64 := 0;

   procedure Copy_Text (Dst : out String; Dst_Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst_Len := N;
   end Copy_Text;

   procedure Set_Status (Text : String) is
   begin
      Copy_Text (Status_Buf, Status_Len, Text);
   end Set_Status;

   function Status_Text return String is (Status_Buf (1 .. Status_Len));

   procedure Set_Policy_Badge (Text : String) is
   begin
      Copy_Text (Policy_Text, Policy_Len, Text);
   end Set_Policy_Badge;

   function Deadline_After (Delta_Ms : Unsigned_64) return Unsigned_64 is
     (CuBit.Monotonic.Milliseconds + Delta_Ms);

   function Selected_Zone_Valid return Boolean is
     (Selected_Idx in 1 .. Zone_Count);

   function Zone_Label_Of (Idx : M.Zone_Index) return String is
     (if Zones (Idx).Label_Len > 0
      then Zones (Idx).Label (1 .. Zones (Idx).Label_Len)
      else "Zone");

   procedure Sync_Selected_Index is
   begin
      Selected_Idx := 0;
      if Zone_Count = 0 then Selected_Word := 0; return; end if;
      if Selected_Word /= 0 then
         for I in 1 .. Zone_Count loop
            if Zones (I).Domain_Word = Selected_Word then Selected_Idx := I; return; end if;
         end loop;
      end if;
      Selected_Idx := (if Order_Count >= 2 then Order (2) elsif Order_Count >= 1 then Order (1) else 1);
      Selected_Word := Zones (Selected_Idx).Domain_Word;
   end Sync_Selected_Index;

   procedure Step_Selection (Delta_Step : Integer) is
      Cur_Pos : Natural := 1;
      New_Pos : Integer;
   begin
      if Order_Count = 0 then return; end if;
      for K in 1 .. Order_Count loop
         if Order (K) = Selected_Idx then Cur_Pos := K; exit; end if;
      end loop;
      New_Pos := Integer'Max (1, Integer'Min (Integer (Order_Count), Integer (Cur_Pos) + Delta_Step));
      Selected_Idx := Order (M.Zone_Index (New_Pos));
      Selected_Word := Zones (Selected_Idx).Domain_Word;
   end Step_Selection;

   ---------------------------------------------------------------------------
   --  1. Config-driven Templates (`trust.zone.*`, `template => true`) &
   --     `trust.policy` badge via generated typed Startup.Settings (zero
   --     hardcoded zone names!)
   ---------------------------------------------------------------------------
   procedure Load_Trust_Config is
      function To_Wire_Principal (P : TZ.Zone_Principal_Value) return DCA.Wire_Principal_Kind is
        (case P is
            when TZ.Machine_Owner    => DCA.Principal_Machine_Owner,
            when TZ.Admin_User       => DCA.Principal_Admin_User,
            when TZ.Standard_User    => DCA.Principal_Standard_User,
            when TZ.Autonomous_Agent => DCA.Principal_Autonomous_Agent,
            when TZ.Ephemeral_Guest  => DCA.Principal_Ephemeral_Guest);

      function Auth_Code_Of (A : TZ.Zone_Auth_Value) return Unsigned_8 is
        (case A is
            when TZ.None          => 0,
            when TZ.Password      => 1,
            when TZ.Hardware_Key  => 2,
            when TZ.Federated_MFA => 3);

      procedure Visit_Zone (Member : String) is
         R : constant Startup.Settings.Trust_Zone.Reading := Startup.Settings.Trust_Zone.Read (Member);
      begin
         if R.Kind /= CuBit.Settings.Present then return; end if;
         declare
            Cfg : TZ.Trust_Zone_Value renames R.Item;
            Lbl : constant String := CR.Image (Cfg.label);
         begin
            if Lbl'Length = 0 then return; end if;
            if Cfg.template then
               if Template_Count = M.Max_Templates then return; end if;
               Template_Count := Template_Count + 1;
               declare
                  T : M.Template_Record renames Templates (Template_Count);
               begin
                  T := (Principal => To_Wire_Principal (Cfg.principal),
                        Accent_RGB => Shift_Left (Unsigned_32 (Cfg.color.red), 16)
                          or Shift_Left (Unsigned_32 (Cfg.color.green), 8) or Unsigned_32 (Cfg.color.blue),
                        Shielded => Cfg.shielded, Allow_Network => Cfg.network.profile /= TZ.None,
                        Allow_LAN => Cfg.network.profile = TZ.Standard and then Cfg.network.lan,
                        Ephemeral => Cfg.storage.ephemeral, Require_HWKey => Cfg.unlock.auth = TZ.Hardware_Key,
                        Rank => DCA.Wire_Rank (Cfg.rank),
                        Subdomain_Budget => DCA.Wire_Subdomain_Depth (Cfg.subdomains), others => <>);
                  Copy_Text (T.Label, T.Label_Len, Lbl);
               end;
            elsif Declared_Auth_Count < Declared_Auths'Last then
               Declared_Auth_Count := Declared_Auth_Count + 1;
               Copy_Text (Declared_Auths (Declared_Auth_Count).Label, Declared_Auths (Declared_Auth_Count).Label_Len, Lbl);
               Declared_Auths (Declared_Auth_Count).Min_Auth := Auth_Code_Of (Cfg.unlock.auth);
            end if;
         end;
      end Visit_Zone;

      procedure Scan_Zones is new Startup.Settings.Trust_Zone.For_Each (Visit_Zone);
      Pol_R : constant Startup.Settings.Trust_Policy.Reading :=
        Startup.Settings.Trust_Policy.Read;
      Scan_Outcome : CuBit.Settings.Outcome;
   begin
      Template_Count := 0;
      Declared_Auth_Count := 0;
      Set_Policy_Badge ("Policy: Default");

      if Pol_R.Kind = CuBit.Settings.Present then
         case Pol_R.Item.admin_min_auth is
            when TP.Password      => Set_Policy_Badge ("Admin: Password");
            when TP.Hardware_Key  => Set_Policy_Badge ("Admin: HW Key");
            when TP.Federated_MFA => Set_Policy_Badge ("Admin: SSO MFA");
         end case;
      end if;

      Scan_Zones (Scan_Outcome);
      pragma Unreferenced (Scan_Outcome);
   end Load_Trust_Config;

   ---------------------------------------------------------------------------
   --  2. Live Telemetry Queries (Op_Domain_List, Process_Observer, Authority)
   ---------------------------------------------------------------------------
   procedure Query_Zone_Authority (Idx : M.Zone_Index) is
      Enc  : constant DCA.Encoded_Control :=
        DCA.Encode_Authority_Query
          ((Target_PID    => 0,
            Target_Domain => DI.From_Word (Zones (Idx).Domain_Word)));
      Msg  : Message := DCI.To_Message (Enc);
      Tag  : MessageTag;
   begin
      if not H.Valid (Query_Endpoint) or else not Loan_Ready then
         return;
      end if;
      Tag := CuBit.Memory_Loans.Call_Lending
        (Query_Endpoint, Msg, Loan_Buf, Writable => True,
         Deadline => Deadline_After (1_000));
      if Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
         declare
            Snap : DCA.Authority_Snapshot with Import, Address => Loan_Buf.Base;
            Z    : M.Zone_Record renames Zones (Idx);
            SRL  : constant Natural := Natural'Min (Natural (Snap.Storage_Root_Len), Z.Storage_Root'Length);
            FSL  : constant Natural := Natural'Min (Natural (Snap.FS_Summary_Len), Z.FS_Summary'Length);
            BL   : constant Natural := Natural'Min (Natural (Snap.Basis_Len), Z.Basis'Length);
         begin
            Z.Auth_Flags := Snap.Flags;
            Z.Principal_Kind := Snap.Principal_Kind;
            Z.Auth_Level := Snap.Auth_Level;
            Z.Subdomain_Budget := Snap.Subdomain_Budget;
            Z.Allowed_Roles_Mask := Snap.Allowed_Roles_Mask;
            Z.Max_Connections := Snap.Max_Connections;
            Copy_Text (Z.Storage_Root, Z.Storage_Root_Len, String (Snap.Storage_Root (1 .. SRL)));
            Copy_Text (Z.FS_Summary, Z.FS_Summary_Len, String (Snap.FS_Summary (1 .. FSL)));
            Copy_Text (Z.Basis, Z.Basis_Len, String (Snap.Basis (1 .. BL)));
            Z.Authority_Loaded := True;
         end;
      end if;
   end Query_Zone_Authority;

   procedure Query_Processes_By_Zone is
      First : Unsigned_64 := 0;
      Total : Unsigned_64 := 1;

      function Read_LE (Page : Storage_Array; Off, N : Natural) return Unsigned_64 is
         V : Unsigned_64 := 0;
      begin
         for B in 0 .. N - 1 loop
            V := V or Shift_Left (Unsigned_64 (Page (Storage_Offset (Off + B + 1))), B * 8);
         end loop;
         return V;
      end Read_LE;
   begin
      for I in 1 .. Zone_Count loop
         Zones (I).Memory_KiB := 0; Zones (I).Proc_Count := 0;
      end loop;
      if not Has_Observer or else not Loan_Ready then return; end if;

      for Page_Num in 1 .. 8 loop
         exit when First >= Total;
         declare
            Req   : Message := NULL_MESSAGE;
            Reply : MessageTag;
            Page  : Storage_Array (1 .. PO.Page_Bytes) with Import, Address => Loan_Buf.Base;
         begin
            Req.tag := (label => PO.List_Label, length => PO.Paged_Request_Words,
                        protocol => 0, ipc => <>, reserved => 0);
            Req.words := [0 => 0, 1 => First, 2 => 0, 3 => 0];
            Reply := CuBit.Memory_Loans.Call_Lending
              (Startup.Process_Observer, Req, Loan_Buf, Writable => True, Deadline => Deadline_After (1_500));
            exit when Reply = NULL_TAG or else Req.words (0) /= 16#F000#;
            declare
               Written : constant Natural := Natural'Min (Natural (Req.words (1)), PO.Page_Records);
            begin
               Total := Req.words (2);
               exit when Written = 0;
               for K in 0 .. Written - 1 loop
                  declare
                     Base    : constant Natural := K * PO.Record_Bytes;
                     Pid     : constant Unsigned_64 := Read_LE (Page, Base + PO.Pid_Offset, 8);
                     Frames  : constant Unsigned_64 := Read_LE (Page, Base + PO.Frames_Offset, 4);
                     Dom_W   : constant Unsigned_64 := Read_LE (Page, Base + PO.Domain_Offset, 8);
                     NLen    : constant Natural :=
                       Natural'Min (Natural (Page (Storage_Offset (Base + PO.Name_Length_Offset + 1))), PO.Name_Bytes);
                     Eff_Dom : constant Unsigned_64 :=
                       (if Dom_W = 0 then DI.To_Word (DI.System_Domain) else Dom_W);
                  begin
                     for Z_Idx in 1 .. Zone_Count loop
                        if Zones (Z_Idx).Domain_Word = Eff_Dom then
                           Zones (Z_Idx).Memory_KiB := Zones (Z_Idx).Memory_KiB + Frames * 4;
                           declare
                              Tmp_Name : String (1 .. 20) := [others => ' '];
                           begin
                              for C in 1 .. NLen loop
                                 Tmp_Name (C) := Character'Val (Page (Storage_Offset (Base + PO.Name_Offset + C)));
                              end loop;
                              if NLen > 0 and then Tmp_Name (1 .. NLen) /= "Idle"
                                and then Zones (Z_Idx).Proc_Count < M.Max_Room_Procs
                              then
                                 Zones (Z_Idx).Proc_Count := Zones (Z_Idx).Proc_Count + 1;
                                 Zones (Z_Idx).Procs (Zones (Z_Idx).Proc_Count) :=
                                   (PID => Pid, Mem_KiB => Frames * 4, Name => Tmp_Name, Name_Len => NLen);
                              end if;
                           end;
                           exit;
                        end if;
                     end loop;
                  end;
               end loop;
               First := First + Unsigned_64 (Written);
            end;
         end;
      end loop;
   end Query_Processes_By_Zone;

   procedure Refresh_Zones is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if not H.Valid (Query_Endpoint) or else not Loan_Ready then
         Zone_Count := 0;
         Order_Count := 0;
         return;
      end if;

      Msg.tag := (label => DCA.Op_Domain_List, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Query_Endpoint, Msg, Loan_Buf, Writable => True,
         Deadline => Deadline_After (1_500));
      if Tag = NULL_TAG or else Tag.label /= DCA.Reply_Broker_OK then
         Set_Status ("procmgr Trust Map query failed.");
         return;
      end if;

      declare
         Raw_Count : constant Natural := Natural'Min (Natural (Msg.words (0)), M.Max_Zones);
         Entries   : array (1 .. M.Max_Zones) of DCA.Trust_Map_Entry
           with Import, Address => Loan_Buf.Base;
      begin
         Zone_Count := Raw_Count;
         for I in 1 .. Zone_Count loop
            declare
               E    : DCA.Trust_Map_Entry renames Entries (I);
               Z    : M.Zone_Record renames Zones (I);
               LLen : constant Natural := Natural'Min (Natural (E.Label_Len), Z.Label'Length);
            begin
               Z := (others => <>);
               Z.Domain_Word := E.Domain_Word;
               Z.Parent_Word := E.Parent_Word;
               Z.Flags := E.Flags;
               Z.Accent_RGB := (if E.Accent_RGB /= 0 then E.Accent_RGB else 16#2E7180#);
               Z.Rank := E.Rank;
               Z.Depth := E.Depth;
               Z.Process_Count := Natural (E.Process_Count);
               for J in 1 .. LLen loop
                  Z.Label (J) := E.Label (J);
               end loop;
               Z.Label_Len := LLen;
            end;
         end loop;
      end;

      M.Build_Hierarchy_Order (Zones, Zone_Count, Order, Depths, Order_Count);
      Sync_Selected_Index;
      Query_Processes_By_Zone;

      --  Fetch full 5-W authority snapshot for every active zone (<= 32 fast calls)
      --  and merge declared room Min_Auth from config.svc `trust.zone.*`.
      for I in 1 .. Zone_Count loop
         Query_Zone_Authority (I);
         declare
            Lbl : constant String := Zone_Label_Of (I);
         begin
            for D in 1 .. Declared_Auth_Count loop
               if Declared_Auths (D).Label_Len = Lbl'Length
                 and then Declared_Auths (D).Label (1 .. Declared_Auths (D).Label_Len) = Lbl
               then
                  if Declared_Auths (D).Min_Auth > Zones (I).Auth_Level then
                     Zones (I).Auth_Level := Declared_Auths (D).Min_Auth;
                  end if;
                  exit;
               end if;
            end loop;
         end;
      end loop;

      --  Compute SPARK-proved Venn layout, preserving any user-dragged node
      --  positions keyed by Domain_Word, and recompute live Venn boundaries.
      M.Compute_Venn_Layout (Zones, Order, Order_Count, Node_Pos);
      for I in 1 .. Zone_Count loop
         for S in 1 .. Saved_Count loop
            if Saved_Words (S) = Zones (I).Domain_Word and then Saved_Pos (S).Placed then
               Node_Pos (I) := Saved_Pos (S);
               exit;
            end if;
         end loop;
      end loop;
      M.Compute_Venn_Boundaries (Zones, Node_Pos, Zone_Count, Venn_Bounds);
      if Zone_Count /= Last_Zone_Count then
         Last_Zone_Count := Zone_Count;
         Auto_Fit_Pending := True;
      end if;
   end Refresh_Zones;

   procedure Save_Dragged_Positions is
   begin
      Saved_Count := Zone_Count;
      for I in 1 .. Zone_Count loop
         Saved_Words (I) := Zones (I).Domain_Word;
         Saved_Pos (I)   := Node_Pos (I);
      end loop;
   end Save_Dragged_Positions;

   procedure Reset_Tidy_Layout is
   begin
      Saved_Count := 0;
      M.Compute_Venn_Layout (Zones, Order, Order_Count, Node_Pos);
      M.Compute_Venn_Boundaries (Zones, Node_Pos, Zone_Count, Venn_Bounds);
      Auto_Fit_Pending := True;
   end Reset_Tidy_Layout;

   procedure Fit_Canvas_To_World (Bounds : CuBit.UI.Rect) is
      Has_Any : Boolean := False;
      Min_X, Min_Y : Integer := 0;
      Max_X, Max_Y : Integer := 0;
      procedure Expand (X0, Y0, X1, Y1 : Integer) is
      begin
         if not Has_Any then
            Has_Any := True;
            Min_X := X0; Min_Y := Y0; Max_X := X1; Max_Y := Y1;
         else
            if X0 < Min_X then Min_X := X0; end if;
            if Y0 < Min_Y then Min_Y := Y0; end if;
            if X1 > Max_X then Max_X := X1; end if;
            if Y1 > Max_Y then Max_Y := Y1; end if;
         end if;
      end Expand;
   begin
      for I in 1 .. Zone_Count loop
         if Node_Pos (I).Placed then
            Expand
              (Integer (Node_Pos (I).X), Integer (Node_Pos (I).Y),
               Integer (Node_Pos (I).X) + Integer (Node_Pos (I).W),
               Integer (Node_Pos (I).Y) + Integer (Node_Pos (I).H));
         end if;
      end loop;
      if Show_Venn then
         for K in M.Boundary_Kind loop
            if Venn_Bounds (K).Active then
               Expand
                 (Integer (Venn_Bounds (K).Min_X), Integer (Venn_Bounds (K).Min_Y) - 12,
                  Integer (Venn_Bounds (K).Max_X), Integer (Venn_Bounds (K).Max_Y));
            end if;
         end loop;
      end if;
      if Has_Any and then Bounds.w > 40 and then Bounds.h > 40 then
         NG.Fit_Bounds (Graph_View, Bounds, Min_X, Min_Y, Max_X, Max_Y, Padding => 20);
      end if;
   end Fit_Canvas_To_World;

   ---------------------------------------------------------------------------
   --  3. Live Audit Log Drawer (logstore.svc `log-observer`)
   ---------------------------------------------------------------------------
   function Contains_CI (Haystack, Needle : String) return Boolean is
      function Low (C : Character) return Character is
        (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
   begin
      if Needle'Length = 0 or else Needle'Length > Haystack'Length then
         return False;
      end if;
      for Start in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if Low (Haystack (Start + J)) /= Low (Needle (Needle'First + J)) then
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
   end Contains_CI;

   procedure Push_Audit_Line (Time_Ms : Unsigned_64; Sev : Unsigned_8; Msg : String) is
      Is_T : constant Boolean :=
        Contains_CI (Msg, "domain") or else Contains_CI (Msg, "trust")
        or else Contains_CI (Msg, "zone") or else Contains_CI (Msg, "membrane")
        or else Contains_CI (Msg, "withheld") or else Contains_CI (Msg, "refused")
        or else Contains_CI (Msg, "procmgr");
      N    : constant Natural := Natural'Min (Msg'Length, 120);
   begin
      if N = 0 then
         return;
      end if;
      if Audit_Count = M.Max_Audit_Rows then
         for I in 1 .. M.Max_Audit_Rows - 1 loop
            Audit_Rows (I) := Audit_Rows (I + 1);
         end loop;
      else
         Audit_Count := Audit_Count + 1;
      end if;
      Audit_Rows (Audit_Count) :=
        (Time_Ms  => Time_Ms,
         Severity => Sev,
         Is_Trust => Is_T,
         Text     => [others => ' '],
         Text_Len => N);
      Audit_Rows (Audit_Count).Text (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
   end Push_Audit_Line;

   procedure Poll_Audit_Log is
      Event   : LP.Event;
      Missing : LP.Omission;
      Tally   : LP.Source_Tally;
      Status  : LP.Status := LP.Unavailable;
      Txt_Buf : CuBit.Log_Records.Text_Buffer;
      Txt_Len : CuBit.Log_Records.Text_Count;
   begin
      if not Has_Log_Observer then
         return;
      end if;
      if not Log_Subscribed then
         CuBit.Logging.Subscribe (Log_Reader, Status, Limit_Ms => 1_000);
         if Status in LP.OK | LP.Empty | LP.Gap then
            Log_Subscribed := True;
         else
            return;
         end if;
      end if;
      for Step in 1 .. 24 loop
         CuBit.Logging.Read_Next (Log_Reader, Event, Missing, Tally, Status);
         exit when Status not in LP.OK | LP.Gap | LP.Summary;
         if Status = LP.OK then
            CuBit.Log_Records.Text_Into (Event.Data, Txt_Buf, Txt_Len);
            if Txt_Len > 0 then
               Push_Audit_Line
                 (Event.Monotonic_Ms,
                  Unsigned_8 (CuBit.Log_Records.Severity'Pos (CuBit.Log_Records.Level (Event.Data))),
                  Txt_Buf (1 .. Txt_Len));
            end if;
         end if;
      end loop;
   end Poll_Audit_Log;

   ---------------------------------------------------------------------------
   --  4. Live Zone Actions (Create, Pause/Resume, Wipe) via `domain-control`
   ---------------------------------------------------------------------------
   procedure Apply_Template_To_Modal (T_Idx : Natural) is
      Accepted : Boolean;
      pragma Warnings (Off, Accepted);
   begin
      Modal_Tmpl_Idx := T_Idx;
      if T_Idx = 0 or else T_Idx > Template_Count then
         Modal_Principal := DCA.Principal_Standard_User;
         CW.RGB_To_HSV (CW.Default_Presets (3), Modal_Hue, Modal_Sat, Modal_Val);
         Modal_Net_Mode := 2;
         Modal_Shielded := False;
         Modal_Ephemeral := False;
         Modal_HWKey := False;
         Modal_Rank := 0;
         Modal_Budget := 2;
         return;
      end if;
      declare
         T : M.Template_Record renames Templates (T_Idx);
      begin
         Modal_Principal := T.Principal;
         Modal_Shielded := T.Shielded;
         Modal_Ephemeral := T.Ephemeral;
         Modal_HWKey := T.Require_HWKey;
         Modal_Rank := T.Rank;
         Modal_Budget := T.Subdomain_Budget;
         if not T.Allow_Network then
            Modal_Net_Mode := 0;
         elsif not T.Allow_LAN then
            Modal_Net_Mode := 1;
         else
            Modal_Net_Mode := 2;
         end if;
         CW.RGB_To_HSV (CuBit.UI.Color (T.Accent_RGB), Modal_Hue, Modal_Sat, Modal_Val);
         if Name_Edits.Length (Modal_Name) = 0 then
            Name_Edits.Initialize (Modal_Name, T.Label (1 .. T.Label_Len), Accepted);
         end if;
      end;
   end Apply_Template_To_Modal;

   procedure Open_New_Zone_Modal is
      Accepted : Boolean;
      pragma Warnings (Off, Accepted);
   begin
      if not Has_Control then
         Set_Status ("Read-only mode: run Zones in an Admin/Owner zone with domain-control.");
         return;
      end if;
      Name_Edits.Initialize (Modal_Name, "", Accepted);
      Subpath_Edits.Initialize (Modal_Subpath, "", Accepted);
      Port_Edits.Initialize (Modal_Port, "", Accepted);
      Modal_Focus := Focus_Name;
      Modal_Subdomain := False;
      Modal_Headless := False;
      Modal_Read_Only := False;
      if Template_Count > 0 then
         Apply_Template_To_Modal (1);
      else
         Apply_Template_To_Modal (0);
      end if;
      Active_Modal := New_Zone_Modal;
   end Open_New_Zone_Modal;

   procedure Parse_Port_Range
     (Text  : String;
      First : out Unsigned_16;
      Last  : out Unsigned_16;
      Valid : out Boolean)
   is
      Dash : Natural := 0;
      function Parse_One (S : String; Val : out Unsigned_16) return Boolean is
         Acc : Unsigned_32 := 0;
      begin
         Val := 0;
         if S'Length = 0 or else S'Length > 5 then
            return False;
         end if;
         for C of S loop
            if C not in '0' .. '9' then
               return False;
            end if;
            Acc := Acc * 10 + Unsigned_32 (Character'Pos (C) - Character'Pos ('0'));
            if Acc > 65_535 then
               return False;
            end if;
         end loop;
         if Acc = 0 then
            return False;
         end if;
         Val := Unsigned_16 (Acc);
         return True;
      end Parse_One;
   begin
      First := 0;
      Last  := 0;
      Valid := True;
      if Text'Length = 0 then
         return;
      end if;
      for I in Text'Range loop
         if Text (I) = '-' then
            if Dash /= 0 then
               Valid := False;
               return;
            end if;
            Dash := I;
         end if;
      end loop;
      if Dash = 0 then
         if Parse_One (Text, First) then
            Last := First;
         else
            Valid := False;
         end if;
      elsif Dash = Text'First or else Dash = Text'Last then
         Valid := False;
      else
         if not Parse_One (Text (Text'First .. Dash - 1), First)
           or else not Parse_One (Text (Dash + 1 .. Text'Last), Last)
           or else First > Last
         then
            First := 0;
            Last := 0;
            Valid := False;
         end if;
      end if;
   end Parse_Port_Range;

   procedure Execute_Create_Zone is
      Name_Str   : constant String := Name_Edits.Content (Modal_Name);
      Sub_Str    : constant String := Subpath_Edits.Content (Modal_Subpath);
      Port_Str   : constant String := Port_Edits.Content (Modal_Port);
      Port_First : Unsigned_16 := 0;
      Port_Last  : Unsigned_16 := 0;
      Port_OK    : Boolean := True;
      Parent_D   : DI.Domain_Identity := DI.No_Domain;
      Net_Pol    : DCA.Net_Access_Policy := DCA.Net_Full;
      Sp         : DCA.Spawn_Sub_Spec;
      Enc        : DCA.Encoded_Control;
      Msg        : Message;
      Tag        : MessageTag;
   begin
      if not Has_Control or else not Loan_Ready then
         Set_Status ("domain-control endpoint unavailable.");
         Active_Modal := No_Modal;
         return;
      end if;
      if Name_Str'Length = 0 then
         Set_Status ("Please enter a Zone name before creating.");
         return;
      end if;

      if Modal_Net_Mode /= 0 and then Port_Str'Length > 0 then
         Parse_Port_Range (Port_Str, Port_First, Port_Last, Port_OK);
         if not Port_OK then
            Set_Status ("Invalid listen port: use a number (e.g. 8080) or range (8000-8090).");
            return;
         end if;
      end if;

      if Modal_Subdomain and then Selected_Zone_Valid
        and then not M.Is_System_Zone (Zones (Selected_Idx))
      then
         Parent_D := DI.From_Word (Zones (Selected_Idx).Domain_Word);
      end if;

      case Modal_Net_Mode is
         when 0      => Net_Pol := DCA.Net_Offline;
         when 1      => Net_Pol := DCA.Net_Web;
         when others => Net_Pol := DCA.Net_Full;
      end case;
      if Port_First > 0 and then Net_Pol.Allow_Network then
         Net_Pol.Allow_Listen := True;
      end if;

      Next_Seg_Id := Next_Seg_Id + 1;
      Sp :=
        (Parent_Domain        => Parent_D,
         Principal            => Modal_Principal,
         Network              => Net_Pol,
         Storage              =>
           (Has_Root          => True,
            Allow_Write       => not Modal_Read_Only,
            Allow_System_RO   => Modal_Net_Mode /= 0 or else not Modal_Shielded,
            Ephemeral         => Modal_Ephemeral,
            Agent_Work_Scope  => False,
            Agent_Personal_RO => False,
            Segment_Id        => Next_Seg_Id),
         Shielded             => Modal_Shielded,
         Headless             => Modal_Headless,
         Require_Hardware_Key => Modal_HWKey,
         Rank                 => Modal_Rank,
         Subdomain_Budget     => Modal_Budget);

      Enc := DCA.Encode_Spawn_Sub (Sp);
      Msg := DCI.To_Message (Enc);

      declare
         Meta : DCA.Domain_Create_Meta with Import, Address => Loan_Buf.Base;
         N    : constant Natural := Natural'Min (Name_Str'Length, DCA.Max_Label_Bytes);
         SN   : constant Natural :=
           (if Modal_Subdomain then Natural'Min (Sub_Str'Length, DCA.Max_Sub_Path_Bytes) else 0);
      begin
         Meta := (others => <>);
         Meta.Accent_RGB := Unsigned_32 (CW.HSV_To_RGB (Modal_Hue, Modal_Sat, Modal_Val));
         Meta.Label_Len := Unsigned_8 (N);
         for J in 1 .. N loop
            Meta.Label (J) := Name_Str (Name_Str'First + J - 1);
         end loop;
         Meta.Sub_Path_Len := Unsigned_8 (SN);
         for J in 1 .. SN loop
            Meta.Sub_Path (J) := Sub_Str (Sub_Str'First + J - 1);
         end loop;
         Meta.Listen_Port_First := Port_First;
         Meta.Listen_Port_Last  := Port_Last;
      end;

      Tag := CuBit.Memory_Loans.Call_Lending
        (Control_Endpoint, Msg, Loan_Buf, Writable => False,
         Deadline => Deadline_After (2_000));
      Active_Modal := No_Modal;
      if Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
         Selected_Word := Msg.words (0);
         Refresh_Zones; Auto_Fit_Pending := True;
         Set_Status ("Created Trust Zone """ & Name_Str & """.");
         Push_Audit_Line (CuBit.Monotonic.Milliseconds, 2, "zones.app: created Trust Zone " & Name_Str);
      else
         Set_Status
           (if Tag = NULL_TAG then "procmgr failed to create zone."
            elsif Tag.label = DCA.Reply_Broker_Denied then "procmgr refused zone creation (policy / subdomain attenuation)."
            elsif Tag.label = DCA.Reply_Broker_Full then "Trust Domain registry is full."
            else "procmgr failed to create zone.");
      end if;
   end Execute_Create_Zone;

   procedure Execute_Toggle_Freeze is
   begin
      if not Has_Control or else not Selected_Zone_Valid then
         Set_Status ("Read-only mode: Pause/Resume requires domain-control."); return;
      elsif M.Is_System_Zone (Zones (Selected_Idx)) then
         Set_Status ("System TCB domain cannot be paused."); return;
      end if;
      declare
         Was_Frozen : constant Boolean := M.Is_Frozen (Zones (Selected_Idx));
         Lbl        : constant String := Zone_Label_Of (Selected_Idx);
         Msg        : Message := DCI.To_Message
           (DCA.Encode_Domain_Target
              ((if Was_Frozen then DCA.Op_Domain_Unfreeze else DCA.Op_Domain_Freeze),
               DI.From_Word (Zones (Selected_Idx).Domain_Word)));
         Tag        : constant MessageTag := HIPC.Call (Control_Endpoint, Msg, Deadline_After (2_000));
      begin
         if Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
            Refresh_Zones;
            Set_Status ((if Was_Frozen then "Resumed " else "Paused ") & Lbl & " Zone.");
            Push_Audit_Line (CuBit.Monotonic.Milliseconds, 2,
                             "zones.app: " & (if Was_Frozen then "resumed " else "paused ") & Lbl);
         else
            Set_Status ("procmgr refused Freeze/Unfreeze on " & Lbl & ".");
         end if;
      end;
   end Execute_Toggle_Freeze;

   Wipe_Target_Word  : Unsigned_64 := 0;
   Wipe_Target_Label : String (1 .. 32) := [others => ' '];
   Wipe_Target_Len   : Natural range 0 .. 32 := 0;

   procedure Open_Wipe_Confirm_Modal is
   begin
      if Has_Control and then Selected_Zone_Valid
        and then not M.Is_System_Zone (Zones (Selected_Idx))
      then
         Wipe_Target_Word := Zones (Selected_Idx).Domain_Word;
         Copy_Text (Wipe_Target_Label, Wipe_Target_Len, Zone_Label_Of (Selected_Idx));
         Active_Modal := Wipe_Confirm_Modal;
      end if;
   end Open_Wipe_Confirm_Modal;

   procedure Execute_Wipe_Zone is
      Target_Word : constant Unsigned_64 := Wipe_Target_Word;
      Lbl         : constant String :=
        (if Wipe_Target_Len > 0 then Wipe_Target_Label (1 .. Wipe_Target_Len) else "Zone");
   begin
      Active_Modal := No_Modal; Wipe_Target_Word := 0; Wipe_Target_Len := 0;
      if not Has_Control or else Target_Word = 0 or else Target_Word = DI.To_Word (DI.System_Domain) then
         return;
      end if;
      declare
         Msg : Message := DCI.To_Message (DCA.Encode_Domain_Target (DCA.Op_Domain_Revoke, DI.From_Word (Target_Word)));
         Tag : constant MessageTag := HIPC.Call (Control_Endpoint, Msg, Deadline_After (2_000));
      begin
         if Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
            if Selected_Word = Target_Word then Selected_Word := 0; end if;
            Refresh_Zones;
            Auto_Fit_Pending := True;
            Set_Status ("Wiped and revoked Trust Zone """ & Lbl & """.");
            Push_Audit_Line (CuBit.Monotonic.Milliseconds, 3, "zones.app: wiped Trust Zone " & Lbl);
         else
            Set_Status ("procmgr refused Revoke on " & Lbl & ".");
         end if;
      end;
   end Execute_Wipe_Zone;

   function Zone_Slug (Lbl : String) return String is
      Buf : String (1 .. 24) := [others => ' '];
      Len : Natural := 0;
   begin
      for Ch of Lbl loop
         exit when Len >= Buf'Length;
         if Ch in 'a' .. 'z' | '0' .. '9' then
            Len := Len + 1;
            Buf (Len) := Ch;
         elsif Ch in 'A' .. 'Z' then
            Len := Len + 1;
            Buf (Len) := Character'Val (Character'Pos (Ch) + 32);
         elsif Ch in ' ' | '-' | '_' and then Len > 0 and then Buf (Len) /= '-' then
            Len := Len + 1;
            Buf (Len) := '-';
         end if;
      end loop;
      if Len = 0 then
         return "zone";
      end if;
      return Buf (1 .. Len);
   end Zone_Slug;

   function Role_Bit_Count (Mask : Unsigned_32) return Natural is
      N : Natural := 0;
      V : Unsigned_32 := Mask;
   begin
      for Bit in 0 .. 31 loop
         if (V and 1) /= 0 then
            N := N + 1;
         end if;
         V := Shift_Right (V, 1);
      end loop;
      return N;
   end Role_Bit_Count;

   function CCL_Principal_Enum (Code : Unsigned_8) return String is
     (case Code is
         when 1 => "Zone_Principal.Machine_Owner",
         when 2 => "Zone_Principal.Admin_User",
         when 3 => "Zone_Principal.Standard_User",
         when 4 => "Zone_Principal.Autonomous_Agent",
         when 5 => "Zone_Principal.Ephemeral_Guest",
         when others => "Zone_Principal.Standard_User");

   function CCL_Auth_Enum (Code : Unsigned_8) return String is
     (case Code is
         when 1 => "Zone_Auth.Password",
         when 2 => "Zone_Auth.Hardware_Key",
         when 3 => "Zone_Auth.Federated_MFA",
         when others => "Zone_Auth.None");

   function CCL_Network_Expr (Z : M.Zone_Record) return String is
     (if not M.Allows_Net (Z) then
         "(Zone_Net profile => None, lan => false)"
      elsif not M.Allows_LAN (Z) then
         "(Zone_Net profile => Public_Web, lan => false)"
      else
         "(Zone_Net profile => Standard, lan => true)");

   function Escape_CCL_String (S : String) return String is
      Out_Buf : String (1 .. S'Length * 2) := [others => ' '];
      N       : Natural := 0;
   begin
      for C of S loop
         if C = '"' or else C = '\' then
            N := N + 1;
            Out_Buf (N) := '\';
         end if;
         if C in ' ' .. '~' then
            N := N + 1;
            Out_Buf (N) := C;
         end if;
      end loop;
      return Out_Buf (1 .. N);
   end Escape_CCL_String;

   function Format_Zone_CCL (Idx : M.Zone_Index) return String is
      Z    : M.Zone_Record renames Zones (Idx);
      Lbl  : constant String := Zone_Label_Of (Idx);
      Esc_Lbl : constant String := Escape_CCL_String (Lbl);
      Slug : constant String := Zone_Slug (Lbl);
      R    : constant Natural := Natural (Shift_Right (Z.Accent_RGB, 16) and 16#FF#);
      G    : constant Natural := Natural (Shift_Right (Z.Accent_RGB, 8) and 16#FF#);
      B    : constant Natural := Natural (Z.Accent_RGB and 16#FF#);
      Root : constant String :=
        Escape_CCL_String
          ((if Z.Storage_Root_Len > 0
            then Z.Storage_Root (1 .. Z.Storage_Root_Len)
            else "@system/zones/" & Slug));
      NL   : constant String := [1 => LF];
   begin
      return
        "(setting ""trust.zone." & Slug & """" & NL &
        "  (Trust_Zone" & NL &
        "    label      => """ & Esc_Lbl & """" & NL &
        "    principal  => " & CCL_Principal_Enum (Z.Principal_Kind) & NL &
        "    rank       => " & M.Format_Natural (Natural (Z.Rank)) &
            "  subdomains => " & M.Format_Natural (Natural (Z.Subdomain_Budget)) & NL &
        "    shielded   => " & (if M.Is_Shielded (Z) then "true" else "false") & NL &
        "    color      => (RGB " & M.Format_Natural (R) & " " &
                            M.Format_Natural (G) & " " & M.Format_Natural (B) & ")" & NL &
        "    network    => " & CCL_Network_Expr (Z) & NL &
        "    storage    => (Zone_Storage" & NL &
        "                    root      => """ & Root & """" & NL &
        "                    ephemeral => " & (if M.Is_Ephemeral (Z) then "true" else "false") & ")" & NL &
        "    unlock     => (Zone_Unlock" & NL &
        "                    auth => " & CCL_Auth_Enum (Z.Auth_Level) & ")))";
   end Format_Zone_CCL;

   procedure Copy_Selected_Config (Win_Arg : CuBit.UI.App.Window) is
      Outcome : CuBit.UI.Clipboard.Outcome;
   begin
      if not Selected_Zone_Valid then
         Set_Status ("Select a zone to copy its declarative config.");
         return;
      end if;
      CuBit.UI.Clipboard.Copy_Text
        (CuBit.UI.App.Surface_ID (Win_Arg),
         Format_Zone_CCL (Selected_Idx),
         CuBit.UI.Clipboard.Ordinary,
         Outcome);
      if Outcome = CuBit.UI.Clipboard.Done then
         Set_Status ("Copied declarative config for """ & Zone_Label_Of (Selected_Idx) & """.");
      else
         Set_Status ("Clipboard copy: " & CuBit.UI.Clipboard.Image (Outcome));
      end if;
   end Copy_Selected_Config;

   function Build_Menu_Model return Menus.Model is
      Def     : Menus.Model;
      Can_Mut : constant Boolean := Has_Control and then Selected_Zone_Valid and then not M.Is_System_Zone (Zones (Selected_Idx));
      Frozen  : constant Boolean := Selected_Zone_Valid and then M.Is_Frozen (Zones (Selected_Idx));
      In_Map  : constant Boolean := Current_View = Floorplan_View;
      N       : Natural := 0;

      procedure Add
        (Parent : Positive; Caption : Menus.Text; Cmd : Natural;
         Mnem   : Character; Hint : Keys.Chord := Keys.No_Chord; Shade : KC.Tone := KC.Neutral;
         En     : Boolean := True; Chk : Boolean := False)
      is
      begin
         N := N + 1;
         Def.Items (N) := (Parent => Parent, Caption => Caption, Hint => Hint, Shade => Shade,
                           Mnemonic => Mnem, Command => Cmd, Enabled => En, Checked => Chk, others => <>);
      end Add;

      procedure Sep (Parent : Positive) is
      begin
         N := N + 1;
         Def.Items (N) := (Parent => Parent, Separator => True, others => <>);
      end Sep;
   begin
      Def.Menu_Count := 3;
      Def.Menus (1) := (Caption => M_ROOMS_LBL'Unrestricted_Access, Mnemonic => 'R');
      Def.Menus (2) := (Caption => M_VIEW_LBL'Unrestricted_Access,  Mnemonic => 'V');
      Def.Menus (3) := (Caption => M_MAP_LBL'Unrestricted_Access,   Mnemonic => 'M');

      Add (1, MI_NEW_LBL'Unrestricted_Access, CMD_NEW_ROOM, 'N', +Keys.N, KC.Accent, En => Has_Control);
      Sep (1);
      Add (1, (if Frozen then MI_RESUME_LBL'Unrestricted_Access else MI_PAUSE_LBL'Unrestricted_Access),
           CMD_PAUSE_RESUME, 'P', +Keys.P, En => Can_Mut);
      Add (1, MI_REMOVE_LBL'Unrestricted_Access, CMD_REMOVE_ROOM, 'R', +Keys.Delete, KC.Danger, En => Can_Mut);
      Sep (1);
      Add (1, MI_COPY_LBL'Unrestricted_Access, CMD_COPY_CONFIG, 'C', Keys.Ctrl + Keys.C, En => Selected_Zone_Valid);
      Add (1, MI_REFRESH_LBL'Unrestricted_Access, CMD_REFRESH, 'F', +Keys.F5);
      Sep (1);
      Add (1, MI_CLOSE_LBL'Unrestricted_Access, CMD_CLOSE_APP, 'X', +Keys.Escape);

      Add (2, MI_MAP_LBL'Unrestricted_Access, CMD_VIEW_MAP, 'M', +Keys.F, Chk => Current_View = Floorplan_View);
      Add (2, MI_LIST_LBL'Unrestricted_Access, CMD_VIEW_LIST, 'L', +Keys.T, Chk => Current_View = Tree_View);
      Add (2, MI_CONFIG_LBL'Unrestricted_Access, CMD_VIEW_CONFIG, 'C', +Keys.C, Chk => Current_View = CCL_View);
      Sep (2);
      Add (2, MI_VENN_LBL'Unrestricted_Access, CMD_TOGGLE_VENN, 'B', En => In_Map, Chk => Show_Venn);
      Add (2, MI_AUDIT_LBL'Unrestricted_Access, CMD_TOGGLE_AUDIT, 'A', +Keys.A, Chk => Audit_Open);
      Sep (2);
      Add (2, MI_DETAILS_LBL'Unrestricted_Access, CMD_VIEW_DETAILS, 'D', +Keys.D, En => Selected_Zone_Valid);

      Add (3, MI_ZIN_LBL'Unrestricted_Access, CMD_ZOOM_IN, 'I', +Keys.Equals, En => In_Map);
      Add (3, MI_ZOUT_LBL'Unrestricted_Access, CMD_ZOOM_OUT, 'O', +Keys.Minus, En => In_Map);
      Add (3, MI_FIT_LBL'Unrestricted_Access, CMD_ZOOM_FIT, 'F', +Keys.Digit_0, En => In_Map);
      Sep (3);
      Add (3, MI_TIDY_LBL'Unrestricted_Access, CMD_TIDY_MAP, 'T', En => In_Map);

      Def.Item_Count := N;
      return Def;
   end Build_Menu_Model;

   procedure Zoom_Center (Step : Integer) is
   begin
      if Current_View = Floorplan_View then
         NG.Zoom_At (Graph_View, Last_Canvas_R,
                     Last_Canvas_R.x + Last_Canvas_R.w / 2,
                     Last_Canvas_R.y + Last_Canvas_R.h / 2, Step);
      end if;
   end Zoom_Center;

   procedure Toggle_Audit_Drawer is
   begin
      Audit_Open := not Audit_Open;
      Auto_Fit_Pending := True;
      if Audit_Open then
         Poll_Audit_Log;
      end if;
   end Toggle_Audit_Drawer;

   procedure Select_Zone_Idx (Idx : Natural) is
   begin
      if Idx in 1 .. Zone_Count then
         Selected_Idx := Idx;
         Selected_Word := Zones (Idx).Domain_Word;
      end if;
   end Select_Zone_Idx;

   procedure Execute_Menu_Command
     (Win_Arg : CuBit.UI.App.Window;
      Cmd     : Natural;
      Running : in out Boolean)
   is
   begin
      case Cmd is
         when CMD_NEW_ROOM     => Open_New_Zone_Modal;
         when CMD_PAUSE_RESUME => Execute_Toggle_Freeze;
         when CMD_REMOVE_ROOM  => Open_Wipe_Confirm_Modal;
         when CMD_COPY_CONFIG  => Copy_Selected_Config (Win_Arg);
         when CMD_REFRESH      =>
            Refresh_Zones;
            Poll_Audit_Log;
            Set_Status ("Refreshed " & M.Format_Natural (Zone_Count) & " zones.");
         when CMD_CLOSE_APP    => Running := False;
         when CMD_VIEW_MAP     => Current_View := Floorplan_View;
         when CMD_VIEW_LIST    => Current_View := Tree_View;
         when CMD_VIEW_CONFIG  => Current_View := CCL_View;
         when CMD_TOGGLE_VENN  => Show_Venn := not Show_Venn;
         when CMD_TOGGLE_AUDIT => Toggle_Audit_Drawer;
         when CMD_VIEW_DETAILS =>
            if Selected_Zone_Valid then
               Active_Modal := Details_Modal;
            end if;
         when CMD_ZOOM_IN      => Zoom_Center (NG.Zoom_Step);
         when CMD_ZOOM_OUT     => Zoom_Center (-NG.Zoom_Step);
         when CMD_ZOOM_FIT     =>
            if Current_View = Floorplan_View then
               Fit_Canvas_To_World (Last_Canvas_R);
            end if;
         when CMD_TIDY_MAP     =>
            if Current_View = Floorplan_View then
               Reset_Tidy_Layout;
               Set_Status ("Arranged zones.");
            end if;
         when others           => null;
      end case;
   end Execute_Menu_Command;

   procedure Put_UI
     (C : CuBit.UI.Canvas; X, Y, W : Natural; Text : String; FG, BG : CuBit.UI.Color)
   is
      pragma Unreferenced (BG);
   begin
      CuBit.UI.Draw_UI_Text_Transparent
        (CuBit.UI.With_Clip (C, (X, Y, W, CuBit.UI.UI_Text_Height)),
         X, Y, CuBit.UI.Fit_UI_Text (Text, W), FG);
   end Put_UI;

   procedure Put_Code
     (C : CuBit.UI.Canvas; X, Y, W : Natural; Text : String; FG, BG : CuBit.UI.Color)
   is
      pragma Unreferenced (BG);
   begin
      CuBit.UI.Draw_Code_Text_Transparent
        (CuBit.UI.With_Clip (C, (X, Y, W, CuBit.UI.Code_Text_Height)),
         X, Y, CuBit.UI.Fit_Code_Text (Text, W), FG);
   end Put_Code;

   ---------------------------------------------------------------------------
   --  5. 3D Beveled Rendering & Custom Shaded 16x16 Toolbar Icons
   ---------------------------------------------------------------------------
   type Vector_Icon is
     (Vec_Zoom_Out, Vec_Zoom_In, Vec_Fit, Vec_Tidy,
      Vec_Venn, Vec_Map, Vec_Pause, Vec_Play);

   procedure Draw_Tool_Divider (C : CuBit.UI.Canvas; X, Y, H : Natural; Colors : CuBit.UI.Theme) is
   begin
      CuBit.UI.Fill_Rect (C, (X, Y, 1, H), Colors.shadow);
      CuBit.UI.Fill_Rect (C, (X + 1, Y, 1, H), Colors.highlight);
   end Draw_Tool_Divider;

   procedure Draw_Icon_Button_Chrome
     (C : CuBit.UI.Canvas; Id : CuBit.UI.Controls.Control_ID; R, Parent : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme; Enabled, Checked : Boolean; Tip : String;
      Hint : Keys.Chord := Keys.No_Chord; Shade : KC.Tone := KC.Neutral; Shift : out Natural)
   is
      Pressed : constant Boolean := Enabled and then Down_Ctl = Id;
      Style   : constant CuBit.UI.Button_Style :=
        (if not Enabled then CuBit.UI.Button_Disabled
         elsif Pressed or else Checked then CuBit.UI.Button_Pressed
         elsif Hot_Ctl = Id then CuBit.UI.Button_Hot
         else CuBit.UI.Button_Normal);
   begin
      Shift := (if Enabled and then (Pressed or else Checked) then 1 else 0);
      if Enabled then
         CuBit.UI.Controls.Add_Button (Controls, Id, R, Parent);
      end if;
      Tips.Set (Tip_Table, Id, Tip, Hint => Hint, Shade => Shade);
      CuBit.UI.Draw_Button_Frame (C, R, Colors, Style);
      if Enabled and then Checked and then R.w > 8 and then R.h > 5 then
         CuBit.UI.Fill_Rect (C, (R.x + 4, R.y + R.h - 3, R.w - 8, 2), Colors.accent);
      end if;
   end Draw_Icon_Button_Chrome;

   procedure Draw_Stock_Icon_Button
     (C : CuBit.UI.Canvas; Id : CuBit.UI.Controls.Control_ID; R, Parent : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme; Item : Icons.Icon; Tip : String;
      Hint : Keys.Chord := Keys.No_Chord; Shade : KC.Tone := KC.Neutral;
      Enabled : Boolean := True; Checked : Boolean := False)
   is
      Shift : Natural;
   begin
      Draw_Icon_Button_Chrome (C, Id, R, Parent, Colors, Enabled, Checked, Tip, Hint, Shade, Shift);
      Icons.Draw (CuBit.UI.With_Clip (C, R),
                  R.x + (if R.w > Icons.ICON_SIZE then (R.w - Icons.ICON_SIZE) / 2 else 0) + Shift,
                  R.y + (if R.h > Icons.ICON_SIZE then (R.h - Icons.ICON_SIZE) / 2 else 0) + Shift,
                  Item, Enabled);
   end Draw_Stock_Icon_Button;

   procedure Draw_Vector_Icon
     (C       : CuBit.UI.Canvas;
      X, Y    : Natural;
      Kind    : Vector_Icon;
      Colors  : CuBit.UI.Theme;
      Enabled : Boolean := True)
   is
      Dark    : constant Boolean := CuBit.UI.Is_Dark_Theme (Colors);
      Ink     : constant CuBit.UI.Color := (if Enabled then Colors.text else Colors.muted);
      Cobalt  : constant CuBit.UI.Color := (if Enabled then Colors.accent else Colors.muted);
      Sky     : constant CuBit.UI.Color :=
        (if Enabled then CuBit.UI.Blend (Colors.accent, Colors.field, (if Dark then 72 else 48))
         else Colors.face);
      Emerald : constant CuBit.UI.Color := (if Enabled then Colors.good else Colors.muted);
      Teal    : constant CuBit.UI.Color := (if Enabled then Colors.accent else Colors.muted);
      Amber   : constant CuBit.UI.Color :=
        (if not Enabled then Colors.muted elsif Dark then 16#E0982A# else 16#C67B14#);
      Crimson : constant CuBit.UI.Color := (if Enabled then Colors.danger else Colors.muted);

      procedure Px (DX, DY : Integer; Col : CuBit.UI.Color; Alpha : Unsigned_8 := 255) is
      begin
         if Integer (X) + DX >= 0 and then Integer (Y) + DY >= 0 then
            CuBit.UI.Blend_Pixel (C, Natural (Integer (X) + DX), Natural (Integer (Y) + DY), Col, Alpha);
         end if;
      end Px;

      procedure Mini_Card (DX, DY, W, H : Natural; Fill, Bar : CuBit.UI.Color) is
      begin
         CuBit.UI.Fill_Rect (C, (X + DX, Y + DY, W, H), Fill);
         CuBit.UI.Fill_Rect (C, (X + DX, Y + DY, W, 2), Bar);
         CuBit.UI.Stroke_Rect (C, (X + DX, Y + DY, W, H), Bar, Ink);
      end Mini_Card;
   begin
      case Kind is
         when Vec_Zoom_Out | Vec_Zoom_In =>
            for DY in -5 .. 5 loop
               for DX in -5 .. 5 loop
                  declare
                     D2 : constant Integer := DX * DX + DY * DY;
                  begin
                     if D2 <= 16 then
                        Px (6 + DX, 6 + DY, (if DX + DY < -2 then 16#FFFFFF# else Sky));
                     elsif D2 <= 28 then
                        Px (6 + DX, 6 + DY, Cobalt);
                     end if;
                  end;
               end loop;
            end loop;
            for K in 0 .. 4 loop
               Px (10 + K, 10 + K, Ink);
               Px (11 + K, 10 + K, 16#475569#);
               Px (10 + K, 11 + K, Ink);
            end loop;
            CuBit.UI.Fill_Rect (C, (X + 4, Y + 6, 5, 1), Ink);
            if Kind = Vec_Zoom_In then
               CuBit.UI.Fill_Rect (C, (X + 6, Y + 4, 1, 5), Ink);
            end if;

         when Vec_Fit =>
            for Corner in 0 .. 3 loop
               declare
                  CX : constant Natural := (if (Corner mod 2) = 0 then 1 else 10);
                  CY : constant Natural := (if Corner < 2 then 1 else 13);
                  VX : constant Natural := (if (Corner mod 2) = 0 then 1 else 13);
                  VY : constant Natural := (if Corner < 2 then 1 else 10);
               begin
                  CuBit.UI.Fill_Rect (C, (X + CX, Y + CY, 5, 2), Teal);
                  CuBit.UI.Fill_Rect (C, (X + VX, Y + VY, 2, 5), Teal);
               end;
            end loop;
            CuBit.UI.Fill_Rect (C, (X + 5, Y + 5, 6, 6), Sky);
            CuBit.UI.Stroke_Rect (C, (X + 5, Y + 5, 6, 6), Cobalt, Ink);

         when Vec_Tidy =>
            Mini_Card (1, 1, 6, 6, Sky, Cobalt);
            Mini_Card (9, 1, 6, 6, 16#DCFCE7#, Emerald);
            Mini_Card (1, 9, 6, 6, 16#FEF3C7#, Amber);
            Mini_Card (9, 9, 6, 6, 16#FEE2E2#, Crimson);

         when Vec_Venn =>
            for VY in 1 .. 14 loop
               for VX in 1 .. 14 loop
                  declare
                     D1 : constant Integer := (VX - 5) * (VX - 5) + (VY - 8) * (VY - 8);
                     D2 : constant Integer := (VX - 10) * (VX - 10) + (VY - 8) * (VY - 8);
                  begin
                     if D1 <= 20 and then D2 <= 20 then
                        Px (VX, VY, Teal, 190);
                     elsif D1 <= 20 then
                        Px (VX, VY, Cobalt, 95);
                     elsif D2 <= 20 then
                        Px (VX, VY, Emerald, 95);
                     end if;
                     if D1 in 17 .. 25 then Px (VX, VY, Cobalt, 235); end if;
                     if D2 in 17 .. 25 then Px (VX, VY, Emerald, 235); end if;
                  end;
               end loop;
            end loop;

         when Vec_Map =>
            CuBit.UI.Fill_Rect (C, (X + 6, Y + 4, 4, 1), Ink);
            CuBit.UI.Fill_Rect (C, (X + 7, Y + 5, 1, 6), Ink);
            CuBit.UI.Fill_Rect (C, (X + 7, Y + 11, 3, 1), Ink);
            Mini_Card (1, 2, 6, 5, Sky, Cobalt);
            Mini_Card (9, 2, 6, 5, 16#DCFCE7#, Emerald);
            Mini_Card (9, 9, 6, 5, 16#FEE2E2#, Crimson);

         when Vec_Pause =>
            for OX in 0 .. 1 loop
               CuBit.UI.Fill_Vertical_Gradient (C, (X + 3 + OX * 6, Y + 2, 4, 12), Amber, 16#B45309#);
               CuBit.UI.Stroke_Rect (C, (X + 3 + OX * 6, Y + 2, 4, 12), 16#FEF3C7#, Ink);
            end loop;

         when Vec_Play =>
            for Row in 0 .. 10 loop
               declare
                  Span : constant Natural := (if Row <= 5 then Row * 2 + 2 else (10 - Row) * 2 + 2);
               begin
                  CuBit.UI.Fill_Rect (C, (X + 3, Y + 3 + Row, Span, 1), Emerald);
                  Px (3, 3 + Row, 16#BBF7D0#);
                  Px (3 + Integer (Span), 3 + Row, Ink);
               end;
            end loop;
      end case;
   end Draw_Vector_Icon;

   procedure Draw_Vector_Icon_Button
     (C       : CuBit.UI.Canvas;
      Id      : CuBit.UI.Controls.Control_ID;
      R       : CuBit.UI.Rect;
      Parent  : CuBit.UI.Rect;
      Colors  : CuBit.UI.Theme;
      Kind    : Vector_Icon;
      Tip     : String;
      Hint    : Keys.Chord := Keys.No_Chord;
      Shade   : KC.Tone := KC.Neutral;
      Enabled : Boolean := True;
      Checked : Boolean := False)
   is
      Shift : Natural;
      IX    : constant Natural := R.x + (if R.w > 16 then (R.w - 16) / 2 else 0);
      IY    : constant Natural := R.y + (if R.h > 16 then (R.h - 16) / 2 else 0);
   begin
      Draw_Icon_Button_Chrome (C, Id, R, Parent, Colors, Enabled, Checked, Tip, Hint, Shade, Shift);
      Draw_Vector_Icon (CuBit.UI.With_Clip (C, R), IX + Shift, IY + Shift, Kind, Colors, Enabled);
   end Draw_Vector_Icon_Button;

   procedure Draw_Raised_Box (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) renames CuBit.UI.Draw_Raised_Box;
   procedure Draw_Sunken_Box (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Fill : CuBit.UI.Color; Colors : CuBit.UI.Theme) renames CuBit.UI.Draw_Sunken_Box;
   procedure Draw_Sunken_Bar
     (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Colors : CuBit.UI.Theme; Pct : Natural; Accent : CuBit.UI.Color)
   is
   begin
      CuBit.UI.Draw_Sunken_Bar (C, R, Colors, Pct, Accent, stroked => True);
   end Draw_Sunken_Bar;

   function Icon_For_Zone (Z : M.Zone_Record) return NG.Node_Icon is
     (if M.Is_System_Zone (Z) then NG.Icon_Process
      elsif M.Is_Frozen (Z) then NG.Icon_Frozen
      elsif not M.Allows_Net (Z) then NG.Icon_Lock
      elsif M.Is_Shielded (Z) then NG.Icon_Shield
      elsif Z.Auth_Level > 0 then NG.Icon_Key
      else NG.Icon_Globe);

   procedure Draw_Node_Canvas
     (C      : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Light     : constant Boolean := not CuBit.UI.Is_Dark_Theme (Colors);
      Canvas_BG : constant CuBit.UI.Color :=
        (if Light then CuBit.UI.Blend (Colors.field, Colors.panel, 180)
         else CuBit.UI.Blend (Colors.field, Colors.darkShadow, 180));
      Grid_Dot  : constant CuBit.UI.Color :=
        CuBit.UI.Blend (Colors.edge, Canvas_BG, (if Light then 190 else 110));
      Major_Dot : constant CuBit.UI.Color := (if Light then 16#B4C4D8# else 16#35475E#);
      Text_H    : constant Natural := CuBit.UI.UI_Text_Height;

      procedure Draw_One_Boundary
        (K        : M.Boundary_Kind;
         Accent   : CuBit.UI.Color;
         Style    : NG.Boundary_Style;
         Label    : String;
         Subtitle : String := "")
      is
         B : M.Boundary_Box renames Venn_Bounds (K);
      begin
         if B.Active and then B.Max_X > B.Min_X and then B.Max_Y > B.Min_Y then
            NG.Draw_Boundary_Region
              (C        => C,
               Bounds   => Bounds,
               V        => Graph_View,
               World_X  => Integer (B.Min_X),
               World_Y  => Integer (B.Min_Y),
               World_W  => Positive (Integer (B.Max_X) - Integer (B.Min_X)),
               World_H  => Positive (Integer (B.Max_Y) - Integer (B.Min_Y)),
               Accent   => Accent,
               Style    => Style,
               Label    => Label,
               Subtitle => Subtitle,
               Colors   => Colors);
         end if;
      end Draw_One_Boundary;
   begin
      if Auto_Fit_Pending then
         Fit_Canvas_To_World (Bounds);
         Auto_Fit_Pending := False;
      end if;

      --  1. Scaled major/minor CAD dot-grid background (CuBit.UI.Node_Graphs).
      NG.Draw_Background (C, Bounds, Graph_View, Canvas_BG, Grid_Dot, Major_Dot);

      --  2. Translucent overlapping Venn boundaries & solid isolation membranes.
      if Show_Venn then
         Draw_One_Boundary (M.Kind_Core,      16#475569#, NG.Boundary_Membrane, "System Core");
         Draw_One_Boundary (M.Kind_Internet,  16#2563EB#, NG.Boundary_Venn,     "Internet");
         Draw_One_Boundary (M.Kind_Protected, 16#16A34A#, NG.Boundary_Venn,     "Protected (Key)");
         Draw_One_Boundary (M.Kind_Offline,   16#DC2626#, NG.Boundary_Membrane, "Offline");
      end if;

      --  3. Compute port positions & draw cubic Bezier wires for non-System parent -> child links.
      for I in 1 .. Zone_Count loop
         if Node_Pos (I).Placed and then Zones (I).Parent_Word /= 0 then
            for P in 1 .. Zone_Count loop
               if P /= I and then Node_Pos (P).Placed
                 and then not M.Is_System_Zone (Zones (P))
                 and then Zones (P).Domain_Word = Zones (I).Parent_Word
               then
                  NG.Draw_Bezier_Wire
                    (C, Bounds,
                     NG.World_To_Screen_X (Graph_View, Bounds, Integer (Node_Pos (P).X) + Integer (Node_Pos (P).W)),
                     NG.World_To_Screen_Y (Graph_View, Bounds, Integer (Node_Pos (P).Y) + Integer (Node_Pos (P).H) / 2),
                     NG.World_To_Screen_X (Graph_View, Bounds, Integer (Node_Pos (I).X)),
                     NG.World_To_Screen_Y (Graph_View, Bounds, Integer (Node_Pos (I).Y) + Integer (Node_Pos (I).H) / 2),
                     CuBit.UI.Color (Zones (I).Accent_RGB),
                     Hot => I = Selected_Idx or else P = Selected_Idx, Show_Ports => True);
                  exit;
               end if;
            end loop;
         end if;
      end loop;

      --  4. Render every room as a themed 3D beveled Node_Graphs container.
      for K in 1 .. Order_Count loop
         declare
            Z_Idx  : constant M.Zone_Index := Order (K);
            Z      : M.Zone_Record renames Zones (Z_Idx);
            Pos    : M.Node_Position renames Node_Pos (Z_Idx);
            Frozen : constant Boolean := M.Is_Frozen (Z);
            Accent : constant CuBit.UI.Color := (if Frozen then Colors.muted else CuBit.UI.Color (Z.Accent_RGB));
            Met    : NG.Node_Metrics;
         begin
            if Pos.Placed then
               NG.Draw_Node_Container
                 (C, Bounds, Graph_View, Integer (Pos.X), Integer (Pos.Y), Pos.W, Pos.H,
                  (if Frozen then NG.Tone_Frozen else NG.Tone_Neutral), Icon_For_Zone (Z), "",
                  Zone_Label_Of (Z_Idx), M.Room_Tag (Z), Colors,
                  Selected => Z_Idx = Selected_Idx,
                  Hovered => Active_Modal = No_Modal and then
                             Hot_Ctl = CTL_ROOM_FIRST + CuBit.UI.Controls.Control_ID (Z_Idx - 1),
                  Metrics => Met, Accent_Override => Accent);
               if Met.Visible then
                  CuBit.UI.Controls.Add
                    (Controls, CTL_ROOM_FIRST + CuBit.UI.Controls.Control_ID (Z_Idx - 1), Met.Frame, Bounds);
                  declare
                     NC     : constant CuBit.UI.Canvas := Met.Node_Canvas;
                     Body_R : constant CuBit.UI.Rect := Met.Body_Area;
                     Chip_X : Natural := Body_R.x + 2;
                     Chip_Y : Natural := Body_R.y + 4;
                     Node_BG : constant CuBit.UI.Color := (if Light then 16#F8FAFD# else 16#1A212B#);
                     Pct    : constant Natural :=
                       Natural'Min (100, (if Z.Memory_KiB = 0 then 0 else Natural'Max (8, Natural (((Z.Memory_KiB / 1_024) * 100) / 512))));
                     Bar_Y  : constant Natural := (if Body_R.h > 26 then Body_R.y + Body_R.h - 24 else Body_R.y + 4);
                  begin
                     if Body_R.w > 40 and then Body_R.h > 36 then
                        if Z.Proc_Count = 0 then
                           Put_UI (NC, Body_R.x + 4, Body_R.y + 6, Body_R.w - 8,
                                   (if Frozen then "Paused"
                                    elsif not M.Allows_Net (Z) then "Offline - ready"
                                    elsif M.Is_Ephemeral (Z) then "Ready - clears on exit"
                                    else "Ready"), Colors.muted, Node_BG);
                        else
                           declare
                              Shown_Chips : Natural := 0;
                           begin
                              for P in 1 .. Z.Proc_Count loop
                                 exit when Shown_Chips >= 3;
                                 declare
                                    P_Name : constant String := Z.Procs (P).Name (1 .. Z.Procs (P).Name_Len);
                                    CW     : constant Natural := Natural'Min (CuBit.UI.UI_Text_Width (P_Name) + 12, Body_R.w - 8);
                                    CH     : constant Natural := Text_H + 2;
                                 begin
                                    if P_Name /= "Idle" then
                                       if Chip_X + CW > Body_R.x + Body_R.w - 4 then
                                          Chip_X := Body_R.x + 2;
                                          Chip_Y := Chip_Y + CH + 4;
                                       end if;
                                       exit when Chip_Y + CH + 26 > Body_R.y + Body_R.h;
                                       Draw_Raised_Box (NC, (Chip_X, Chip_Y, CW, CH), Colors);
                                       Put_UI (NC, Chip_X + 5, Chip_Y + 1, CW - 10, P_Name, Colors.text, Colors.face);
                                       Chip_X := Chip_X + CW + 4;
                                       Shown_Chips := Shown_Chips + 1;
                                    end if;
                                 end;
                              end loop;
                              if Shown_Chips = 0 then
                                 Put_UI (NC, Body_R.x + 4, Body_R.y + 6, Body_R.w - 8,
                                         "Core services active", Colors.muted, Node_BG);
                              end if;
                           end;
                        end if;
                        Put_UI (NC, Body_R.x + 4, Bar_Y - 16, Body_R.w - 8,
                                M.Format_Natural (Z.Process_Count)
                                & (if Z.Process_Count = 1 then " app" else " apps")
                                & " | " & M.Format_MiB (Z.Memory_KiB),
                                Colors.muted, (if Light then 16#F5F8FC# else 16#181F28#));
                        Draw_Sunken_Bar (NC, (Body_R.x + 4, Bar_Y + 2, Body_R.w - 20, 10), Colors, Pct, Accent);
                     end if;
                  end;
               end if;
            end if;
         end;
      end loop;
   end Draw_Node_Canvas;

   procedure Render_Details_Modal
     (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme)
   is
      Mod_R : CuBit.UI.Rect;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal
        (Modal_Tree,
         "Technical Details - " & (if Selected_Zone_Valid then Zone_Label_Of (Selected_Idx) else "Zone"),
         Min_Width => 580, Spacing => Metrics.Space_S);
         if Selected_Zone_Valid then
            declare
               Z        : M.Zone_Record renames Zones (Selected_Idx);
               Root_Str : constant String :=
                 (if Z.Storage_Root_Len > 0 then Z.Storage_Root (1 .. Z.Storage_Root_Len) else "(none)");
            begin
               B.Add_Key_Value (Modal_Tree, "WHO",
                                M.Principal_Label (Z.Principal_Kind) & " (" & M.Auth_Label (Z.Auth_Level) & ")",
                                Key_Width => 72);
               B.Add_Key_Value (Modal_Tree, "WHERE",
                                Root_Str & "  [Depth " & M.Format_Natural (Natural (Z.Depth)) & "]",
                                Key_Width => 72);
               B.Add_Key_Value (Modal_Tree, "WHEN",
                                (if M.Is_Frozen (Z) then "Frozen" else "Active") & " | "
                                & (if M.Is_Ephemeral (Z) then "Ephemeral" else "Persistent"),
                                Key_Width => 72);
               B.Add_Key_Value (Modal_Tree, "WHAT",
                                M.Network_Label (Z) & " | " &
                                M.Format_Natural (Role_Bit_Count (Z.Allowed_Roles_Mask)) & " brokers",
                                Key_Width => 72);
               B.Add_Key_Value (Modal_Tree, "WHY",
                                (if Z.Basis_Len > 0 then Z.Basis (1 .. Z.Basis_Len)
                                 else "Subdomain budget: " & M.Format_Natural (Natural (Z.Subdomain_Budget))),
                                Key_Width => 72);
               B.Begin_Panel (Modal_Tree, Sunken => True, Padding => 8, Spacing => Metrics.Space_XS);
                  B.Add_Label (Modal_Tree, "Filesystem Ceiling, Aliases & Policy", B.Heading_Text);
                  B.Add_Label (Modal_Tree,
                               (if Z.FS_Summary_Len > 0 then Z.FS_Summary (1 .. Z.FS_Summary_Len)
                                else "Standard zone ceiling"), B.Code_Text, Fill => True);
                  B.Add_Label (Modal_Tree, "Aliases: @home=" & Root_Str & "  @system=boot volume",
                               B.Code_Text, Fill => True);
                  B.Add_Label (Modal_Tree,
                               (if Policy_Len > 0 then Policy_Text (1 .. Policy_Len) else "Policy: Default")
                               & " | Control: " & (if Has_Control then "domain-control" else "read-only"),
                               B.Muted_Text, Fill => True);
               B.End_Box (Modal_Tree);
               B.Add_Label (Modal_Tree, "Switch to Config or open Audit Log for full details.", B.Muted_Text);
            end;
         end if;
         B.Begin_Row (Modal_Tree, Width_Growth => B.Fill);
            BR.Add_Button (Modal_Tree, "Audit Log", CTL_DETAILS_AUDIT, Shortcut => +Keys.A);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Close", CTL_DETAILS_CLOSE,
                           Tone => B.Button_Accent, Shortcut => +Keys.Escape);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);
   end Render_Details_Modal;

   procedure Render_New_Zone_Modal
     (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme)
   is
      Mod_R, Field_R : CuBit.UI.Rect;
      Can_Sub : constant Boolean :=
        Selected_Zone_Valid and then not M.Is_System_Zone (Zones (Selected_Idx))
        and then Zones (Selected_Idx).Subdomain_Budget > 0;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Create a New Zone", Min_Width => 520, Spacing => Metrics.Space_S);
         B.Add_Label (Modal_Tree, "Start from a preset:", B.Muted_Text);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            for T_I in 1 .. Natural'Min (Template_Count, 4) loop
               B.Add_Radio (Modal_Tree, Templates (T_I).Label (1 .. Templates (T_I).Label_Len),
                            Modal_Tmpl_Idx = T_I,
                            CTL_TMPL_FIRST + CuBit.UI.Controls.Control_ID (T_I));
            end loop;
            B.Add_Radio (Modal_Tree, "Custom", Modal_Tmpl_Idx = 0, CTL_TMPL_FIRST);
         B.End_Box (Modal_Tree);

         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Label (Modal_Tree, "Zone name:");
            B.Add_Block (Modal_Tree, CTL_MODAL_NAME,
                         B.Expand_Hint (Minimum => 200, Preferred => 360),
                         B.Fixed_Hint (Metrics.Default_Input_Height));
         B.End_Box (Modal_Tree);

         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Align => B.Align_Start, Width_Growth => B.Fill);
            B.Add_Label (Modal_Tree, "Color:");
            B.Add_Block (Modal_Tree, MODAL_WHEEL_ID,
                         B.Expand_Hint (Minimum => 220, Preferred => 360),
                         B.Fixed_Hint (114));
         B.End_Box (Modal_Tree);

         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Label (Modal_Tree, "Network:");
            B.Add_Radio (Modal_Tree, "Offline", Modal_Net_Mode = 0, CTL_MODAL_NET_OFF);
            B.Add_Radio (Modal_Tree, "Web only", Modal_Net_Mode = 1, CTL_MODAL_NET_WEB);
            B.Add_Radio (Modal_Tree, "Full network", Modal_Net_Mode = 2, CTL_MODAL_NET_LAN);
         B.End_Box (Modal_Tree);

         if Modal_Net_Mode /= 0 then
            B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
               B.Add_Label (Modal_Tree, "Listen port:");
               B.Add_Block (Modal_Tree, CTL_MODAL_PORT,
                            B.Expand_Hint (Minimum => 200, Preferred => 360),
                            B.Fixed_Hint (Metrics.Default_Input_Height));
            B.End_Box (Modal_Tree);
         end if;

         B.Add_Checkbox (Modal_Tree, "Extra isolation (hardware-shielded zone)", Modal_Shielded, CTL_MODAL_SHIELD);
         B.Add_Checkbox (Modal_Tree, "Headless service / share (no desktop UI)", Modal_Headless, CTL_MODAL_HEADLESS);
         B.Add_Checkbox (Modal_Tree, "Read-only storage (no writes)", Modal_Read_Only, CTL_MODAL_READONLY);
         B.Add_Checkbox (Modal_Tree, "Clear files automatically when closed", Modal_Ephemeral, CTL_MODAL_EPHEM);
         B.Add_Checkbox (Modal_Tree, "Require security key to unlock", Modal_HWKey, CTL_MODAL_HWKEY);
         B.Add_Checkbox (Modal_Tree,
                         (if Can_Sub then "Place inside " & Zone_Label_Of (Selected_Idx)
                          else "Create as a top-level zone"),
                         Modal_Subdomain, CTL_MODAL_SUBDOM, Enabled => Can_Sub);

         if Modal_Subdomain and then Can_Sub then
            B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
               B.Add_Label (Modal_Tree, "Sub-folder:");
               B.Add_Block (Modal_Tree, CTL_MODAL_SUBPATH,
                            B.Expand_Hint (Minimum => 200, Preferred => 360),
                            B.Fixed_Hint (Metrics.Default_Input_Height));
            B.End_Box (Modal_Tree);
         end if;

         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Cancel", CTL_MODAL_CANCEL, Shortcut => +Keys.Escape);
            BR.Add_Button (Modal_Tree, "Create Zone", CTL_MODAL_CREATE,
                           Tone => B.Button_Accent, Shortcut => +Keys.Enter);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);

      Field_R := B.Bounds (Modal_Tree, CTL_MODAL_NAME);
      CuBit.UI.Controls.Add (Controls, CTL_MODAL_NAME, Field_R, Mod_R, CuBit.UI.Pointer_Text);
      CuBit.UI.Draw_Text_Edit_Field
        (C, Field_R, Colors, Name_Edits.Content (Modal_Name),
         Name_Edits.Cursor (Modal_Name) - 1,
         Name_Edits.Selection_First (Modal_Name) - 1,
         Name_Edits.Selection_Last (Modal_Name) - 1, focused => Modal_Focus = Focus_Name, hot => False,
         placeholder => "e.g. Work or Blog");
      Last_Wheel_R := B.Bounds (Modal_Tree, MODAL_WHEEL_ID);
      CW.Draw (C, Last_Wheel_R, Colors, Modal_Hue, Modal_Sat, Modal_Val);
      if Modal_Net_Mode /= 0 then
         Field_R := B.Bounds (Modal_Tree, CTL_MODAL_PORT);
         CuBit.UI.Controls.Add (Controls, CTL_MODAL_PORT, Field_R, Mod_R, CuBit.UI.Pointer_Text);
         CuBit.UI.Draw_Text_Edit_Field
           (C, Field_R, Colors, Port_Edits.Content (Modal_Port),
            Port_Edits.Cursor (Modal_Port) - 1,
            Port_Edits.Selection_First (Modal_Port) - 1,
            Port_Edits.Selection_Last (Modal_Port) - 1,
            focused => Modal_Focus = Focus_Port, hot => False,
            placeholder => "Optional: e.g. 8080 or 8000-8090");
      end if;
      if Modal_Subdomain and then Can_Sub then
         Field_R := B.Bounds (Modal_Tree, CTL_MODAL_SUBPATH);
         CuBit.UI.Controls.Add (Controls, CTL_MODAL_SUBPATH, Field_R, Mod_R, CuBit.UI.Pointer_Text);
         CuBit.UI.Draw_Text_Edit_Field
           (C, Field_R, Colors, Subpath_Edits.Content (Modal_Subpath),
            Subpath_Edits.Cursor (Modal_Subpath) - 1,
            Subpath_Edits.Selection_First (Modal_Subpath) - 1,
            Subpath_Edits.Selection_Last (Modal_Subpath) - 1,
            focused => Modal_Focus = Focus_Subpath, hot => False,
            placeholder => "Optional: e.g. Shared/Dave or Blog/public");
      end if;
   end Render_New_Zone_Modal;

   procedure Render_Wipe_Modal
     (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme)
   is
      Mod_R : CuBit.UI.Rect;
      Lbl   : constant String :=
        (if Wipe_Target_Len > 0 then Wipe_Target_Label (1 .. Wipe_Target_Len) else "Zone");
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Remove Zone?", Danger => True, Min_Width => 400);
         B.Add_Wrapping_Label (Modal_Tree, "Close and remove """ & Lbl & """?");
         B.Add_Wrapping_Label (Modal_Tree, "Any apps running inside this zone will be closed.", B.Muted_Text);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Cancel", CTL_WIPE_CANCEL, Shortcut => +Keys.Escape);
            BR.Add_Button (Modal_Tree, "Remove Zone", CTL_WIPE_CONFIRM,
                           Tone => B.Button_Danger, Shortcut => +Keys.Enter);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);
   end Render_Wipe_Modal;

   procedure Render
     (Win_Arg : in out CuBit.UI.App.Window;
      Damage  : CuBit.UI.Rect)
   is
      pragma Unreferenced (Damage);
      C         : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg);
      Full_R    : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors    : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Menu_H    : constant Natural := Metrics.Menu_Bar_Height;
      Toolbar_H : constant Natural := 38;
      Status_H  : constant Natural := Metrics.Compact_Row_Height;
      Btn_H_Std : constant Natural := Metrics.Default_Button_Height;
      Dark      : constant Boolean := CuBit.UI.Is_Dark_Theme (Colors);
      Drawer_H  : constant Natural := (if Audit_Open then 148 else 0);
      Work_Y    : constant Natural := Full_R.y + Menu_H + Toolbar_H;
      Work_H    : constant Natural :=
        (if Full_R.h > Menu_H + Toolbar_H + Status_H + Drawer_H
         then Full_R.h - Menu_H - Toolbar_H - Status_H - Drawer_H else 100);
      Left_W    : constant Natural := Natural'Min (196, Full_R.w / 4);
      Right_W   : constant Natural := Natural'Min (256, Full_R.w / 3);
      Center_W  : constant Natural :=
        (if Full_R.w > Left_W + Right_W + 16 then Full_R.w - Left_W - Right_W - 16 else 220);

      Menu_R    : constant CuBit.UI.Rect := (Full_R.x, Full_R.y, Full_R.w, Menu_H);
      Tool_R    : constant CuBit.UI.Rect := (Full_R.x, Full_R.y + Menu_H, Full_R.w, Toolbar_H);
      Left_R    : constant CuBit.UI.Rect := (Full_R.x + 6, Work_Y + 6, Left_W - 6, Work_H - 12);
      Center_R  : constant CuBit.UI.Rect := (Full_R.x + Left_W + 8, Work_Y + 6, Center_W, Work_H - 12);
      Right_R   : constant CuBit.UI.Rect := (Center_R.x + Center_R.w + 8, Work_Y + 6, Right_W - 8, Work_H - 12);
      Drawer_R  : constant CuBit.UI.Rect := (Full_R.x + 6, Work_Y + Work_H, Full_R.w - 12, Drawer_H);
      Status_R  : constant CuBit.UI.Rect := (Full_R.x, Full_R.y + Full_R.h - Status_H, Full_R.w, Status_H);
      Res       : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
   begin
      CuBit.UI.State.Begin_Frame (UI);
      CuBit.UI.Controls.Clear (Controls);
      Tips.Clear (Tip_Table);
      CuBit.UI.Fill_Rect (C, Full_R, Colors.face);

      --  1. Top 3D Beveled Icon Toolbar.
      CuBit.UI.Widgets.Toolbar (C, Tool_R, Colors);
      declare
         Btn_W    : constant Natural := 28;
         Btn_H    : constant Natural := 26;
         Gap      : constant Natural := 4;
         TX       : Natural := Tool_R.x + 8;
         TY       : constant Natural := Tool_R.y + 4;
         Right_X  : Natural := Tool_R.x + Tool_R.w - 8;

         procedure Push_Stock
           (Id : CuBit.UI.Controls.Control_ID; Item : Icons.Icon; Tip : String;
            Hint : Keys.Chord := Keys.No_Chord; Shade : KC.Tone := KC.Neutral;
            Enabled : Boolean := True; Checked : Boolean := False)
         is
         begin
            Draw_Stock_Icon_Button (C, Id, (TX, TY, Btn_W, Btn_H), Tool_R, Colors, Item, Tip, Hint, Shade, Enabled, Checked);
            TX := TX + Btn_W + Gap;
         end Push_Stock;

         procedure Push_Vec
           (Id : CuBit.UI.Controls.Control_ID; Kind : Vector_Icon; Tip : String;
            Hint : Keys.Chord := Keys.No_Chord; Checked : Boolean := False)
         is
         begin
            Draw_Vector_Icon_Button (C, Id, (TX, TY, Btn_W, Btn_H), Tool_R, Colors, Kind, Tip, Hint, Checked => Checked);
            TX := TX + Btn_W + Gap;
         end Push_Vec;
      begin
         Push_Stock (CTL_NEW_ZONE, Icons.Add, "New Zone", +Keys.N, KC.Accent, Enabled => Has_Control);
         Push_Stock (CTL_REFRESH, Icons.Refresh, "Refresh Zones", +Keys.F5);
         TX := TX + 4;
         Draw_Tool_Divider (C, TX, TY + 2, Btn_H - 4, Colors);
         TX := TX + 8;

         if Current_View = Floorplan_View then
            Push_Vec (CTL_ZOOM_OUT, Vec_Zoom_Out, "Zoom Out", +Keys.Minus);
            declare
               Zoom_S : constant String := M.Format_Natural (Natural (Graph_View.Zoom)) & "%";
               ZW     : constant Natural := CuBit.UI.UI_Text_Width (Zoom_S);
               ZX     : constant Natural := TX + (if 44 > ZW then (44 - ZW) / 2 else 0);
            begin
               CuBit.UI.Widgets.Label (C, (ZX, TY, (if TX + 44 > ZX then TX + 44 - ZX else 0), Btn_H),
                                       Colors, Zoom_S, muted => True);
            end;
            TX := TX + 44 + Gap;
            Push_Vec (CTL_ZOOM_IN, Vec_Zoom_In, "Zoom In", +Keys.Equals);
            TX := TX + 2;
            Push_Vec (CTL_ZOOM_FIT, Vec_Fit, "Fit to Window", +Keys.Digit_0);
            Push_Vec (CTL_TIDY, Vec_Tidy, "Tidy Layout");
            Push_Vec (CTL_TOGGLE_VENN, Vec_Venn, "Show Boundaries", Checked => Show_Venn);
            TX := TX + 4;
            Draw_Tool_Divider (C, TX, TY + 2, Btn_H - 4, Colors);
            TX := TX + 8;
         end if;

         Push_Stock (CTL_AUDIT_TOGGLE, Icons.Drawer, "Live Audit Log", +Keys.A, Checked => Audit_Open);
         Push_Stock (CTL_VIEW_DETAILS, Icons.Properties, "Technical Details", +Keys.D, Enabled => Selected_Zone_Valid);

         declare
            Seg_Labels : constant CuBit.UI.Widgets.Tab_Title_List :=
              [SEG_MAP_LBL'Unrestricted_Access, SEG_LIST_LBL'Unrestricted_Access, SEG_CFG_LBL'Unrestricted_Access];
            Seg_W : constant Natural :=
              Natural'Max (180,
                CuBit.UI.UI_Text_Width ("Map") + CuBit.UI.UI_Text_Width ("List") +
                CuBit.UI.UI_Text_Width ("Config") + 78);
            View_Idx : Natural := View_Mode'Pos (Current_View);
            View_Changed : Boolean := False;
         begin
            if Right_X > TX + Seg_W + 8 then
               Right_X := Right_X - Seg_W;
               CuBit.UI.Widgets.Segmented_Control
                 (C, UI, Controls, CTL_VIEW_FLOORPLAN, (Right_X, TY, Seg_W, Btn_H), Tool_R, Colors,
                  Seg_Labels, View_Idx, View_Changed);
               Tips.Set (Tip_Table, CTL_VIEW_FLOORPLAN, "Zone Map", Hint => +Keys.F);
               Tips.Set (Tip_Table, CTL_VIEW_TREE, "Rooms List", Hint => +Keys.T);
               Tips.Set (Tip_Table, CTL_VIEW_CCL, "Declarative Config", Hint => +Keys.C);
               if View_Changed and then View_Idx <= View_Mode'Pos (View_Mode'Last) then
                  Current_View := View_Mode'Val (View_Idx);
               end if;
            end if;
         end;
      end;

      --  2. Left Pane: Clean Scrollable Rooms list + Boundaries Legend.
      declare
         Left_In  : CuBit.UI.Rect;
         Row_Y    : Natural;
         Row_H    : constant Natural := 28;
         Foot_H   : constant Natural := 106;
         List_H   : constant Natural :=
           (if Left_R.h > Foot_H + 56 then Left_R.h - Foot_H - 34 else 110);
         List_R   : CuBit.UI.Rect;
         Clip     : CuBit.UI.Canvas;
      begin
         CuBit.UI.Widgets.Group_Box (C, Left_R, Colors, "Rooms", Left_In, padding => 6);
         List_R := (Left_In.x, Left_In.y, Left_In.w, Natural'Min (List_H, Left_In.h));
         Draw_Sunken_Box (C, List_R, Colors.field, Colors);
         declare
            Vis_N   : constant Positive := Positive'Max (1, (if List_R.h > 8 then (List_R.h - 8) / Row_H else 1));
            Need_SB : constant Boolean := Order_Count > Vis_N;
            SB_W    : constant Natural := (if Need_SB then 16 else 0);
            Max_Top : constant Natural := (if Order_Count > Vis_N then Order_Count - Vis_N else 0);
            Inner_W : constant Natural := (if List_R.w > 4 + SB_W then List_R.w - 4 - SB_W else 0);
         begin
            if Rooms_Scroll > Max_Top then
               Rooms_Scroll := Max_Top;
            end if;
            if Need_SB then
               CuBit.UI.Widgets.Vertical_Scrollbar
                 (C, UI, Controls, CTL_SCROLL_ROOMS,
                  (List_R.x + List_R.w - 2 - SB_W, List_R.y + 2, SB_W, List_R.h - 4),
                  Left_R, Colors, 0, Max_Top, Rooms_Scroll, Res,
                  pageSize => Vis_N, wheelArea => List_R);
            end if;
            Clip := CuBit.UI.With_Clip (C, (List_R.x + 2, List_R.y + 2, Inner_W, (if List_R.h > 4 then List_R.h - 4 else 0)));
            Row_Y := List_R.y + 4;

            for K in Rooms_Scroll + 1 .. Order_Count loop
               exit when Row_Y + Row_H > List_R.y + List_R.h - 2;
               declare
                  Z_Idx  : constant M.Zone_Index := Order (K);
                  Z      : M.Zone_Record renames Zones (Z_Idx);
                  Indent : constant Natural := Depths (K) * 14;
                  Row_R  : constant CuBit.UI.Rect := (List_R.x + 3, Row_Y, (if Inner_W > 2 then Inner_W - 2 else 0), Row_H - 2);
                  CID    : constant CuBit.UI.Controls.Control_ID :=
                    CTL_TREE_FIRST + CuBit.UI.Controls.Control_ID (Z_Idx - 1);
                  Is_Sel : constant Boolean := Z_Idx = Selected_Idx;
                  FG     : constant CuBit.UI.Color := (if Is_Sel then Colors.selectionText else Colors.text);
                  Sw_Col : constant CuBit.UI.Color :=
                    (if M.Is_Frozen (Z) then Colors.muted else CuBit.UI.Color (Z.Accent_RGB));
                  Count_Txt : constant String := M.Format_Natural (Z.Process_Count);
                  Count_W   : constant Natural := (if Z.Process_Count > 0 then CuBit.UI.UI_Text_Width (Count_Txt) + 12 else 6);
               begin
                  CuBit.UI.Controls.Add (Controls, CID, Row_R, Left_R);
                  if Is_Sel then
                     CuBit.UI.Fill_Rect (Clip, Row_R, Colors.selection);
                  elsif Active_Modal = No_Modal and then CuBit.UI.State.Region_Hit (UI, Row_R) then
                     CuBit.UI.Fill_Rect (Clip, Row_R, Colors.panel);
                  end if;
                  CuBit.UI.Fill_Rect (Clip, (Row_R.x + 6 + Indent, Row_R.y + 7, 11, 11), Sw_Col);
                  CuBit.UI.Stroke_Rect (Clip, (Row_R.x + 6 + Indent, Row_R.y + 7, 11, 11), Colors.highlight, Colors.darkShadow);
                  Put_UI (Clip, Row_R.x + 22 + Indent, Row_R.y + 3,
                          (if Row_R.w > 26 + Indent + Count_W then Row_R.w - 26 - Indent - Count_W else 24),
                          Zone_Label_Of (Z_Idx) & (if M.Is_Frozen (Z) then " (Paused)" else ""), FG, Colors.field);
                  if Z.Process_Count > 0 then
                     CuBit.UI.Draw_UI_Text_Transparent
                       (Clip, Row_R.x + Row_R.w - CuBit.UI.UI_Text_Width (Count_Txt) - 6,
                        Row_R.y + 3, Count_Txt, (if Is_Sel then FG else Colors.muted));
                  end if;
               end;
               Row_Y := Row_Y + Row_H;
            end loop;
         end;

         declare
            LY : Natural := List_R.y + List_R.h + 8;
            procedure Draw_Key_Item (Col : CuBit.UI.Color; Solid : Boolean; Name : String) is
            begin
               if LY + 18 <= Left_In.y + Left_In.h - 2 then
                  if Solid then
                     CuBit.UI.Fill_Rect (C, (Left_In.x + 2, LY + 4, 12, 10), Col);
                     CuBit.UI.Stroke_Rect (C, (Left_In.x + 2, LY + 4, 12, 10), Colors.highlight, Colors.darkShadow);
                  else
                     CuBit.UI.Stroke_Rect (C, (Left_In.x + 2, LY + 4, 12, 10), Col, Col);
                     CuBit.UI.Fill_Rect (C, (Left_In.x + 4, LY + 6, 8, 6), Colors.panel);
                  end if;
                  Put_UI (C, Left_In.x + 19, LY, Left_In.w - 22, Name, Colors.muted, Colors.panel);
                  LY := LY + 19;
               end if;
            end Draw_Key_Item;
         begin
            if LY + 20 <= Left_In.y + Left_In.h - 4 then
               CuBit.UI.Draw_Emphasis_Text_Transparent (C, Left_In.x + 2, LY, "Boundaries", Colors.text);
               LY := LY + 20;
               Draw_Key_Item (16#2563EB#, False, "Internet");
               Draw_Key_Item (16#16A34A#, False, "Protected (Key)");
               Draw_Key_Item (16#DC2626#, True,  "Offline");
               Draw_Key_Item (16#475569#, True,  "System Core");
            end if;
         end;
      end;

      --  3. Center Pane: Interactive Node & Venn-Boundary Canvas / List / Config.
      declare
         Mid_In : CuBit.UI.Rect;
         Clip   : CuBit.UI.Canvas;
         Title  : constant String :=
           (case Current_View is
               when Floorplan_View => "Zone Map (" & M.Format_Natural (Zone_Count) & " zones) - Drag to pan or rearrange",
               when Tree_View      => "Zones Overview (" & M.Format_Natural (Zone_Count) & " active)",
               when CCL_View       => "Declarative Config");
      begin
         CuBit.UI.Widgets.Group_Box (C, Center_R, Colors, Title, Mid_In, padding => 6);
         Draw_Sunken_Box (C, Mid_In, Colors.field, Colors);
         Last_Canvas_R := (Mid_In.x + 2, Mid_In.y + 2,
                           (if Mid_In.w > 4 then Mid_In.w - 4 else 1),
                           (if Mid_In.h > 4 then Mid_In.h - 4 else 1));
         Clip := CuBit.UI.With_Clip (C, Last_Canvas_R);

         if Current_View = Floorplan_View then
            Draw_Node_Canvas (Clip, Last_Canvas_R, Colors);
         elsif Current_View = Tree_View then
            declare
               Hdr_H   : constant Natural := Metrics.Compact_Row_Height;
               Row_H   : constant Natural := 26;
               Hdr_R   : constant CuBit.UI.Rect := (Mid_In.x + 2, Mid_In.y + 2, Mid_In.w - 4, Hdr_H);
               List_Y  : constant Natural := Hdr_R.y + Hdr_R.h;
               List_H  : constant Natural := (if Mid_In.y + Mid_In.h > List_Y + 2 then Mid_In.y + Mid_In.h - List_Y - 2 else 0);
               Vis_N   : constant Positive := Positive'Max (1, List_H / Row_H);
               Need_SB : constant Boolean := Order_Count > Vis_N;
               SB_W    : constant Natural := (if Need_SB then 16 else 0);
               Max_Top : constant Natural := (if Order_Count > Vis_N then Order_Count - Vis_N else 0);
               Inner_W : constant Natural := (if Hdr_R.w > SB_W then Hdr_R.w - SB_W else 0);
               --  Responsive proportional columns so Apps / RAM never clips off at MIN_WIDTH
               Col_Room : constant Natural := (Inner_W * 22) / 100;
               Col_Acc  : constant Natural := (Inner_W * 34) / 100;
               Col_Net  : constant Natural := (Inner_W * 24) / 100;
               Col_Ram  : constant Natural :=
                 (if Inner_W > Col_Room + Col_Acc + Col_Net then Inner_W - Col_Room - Col_Acc - Col_Net else 48);
               X_Room : constant Natural := Hdr_R.x;
               X_Acc  : constant Natural := X_Room + Col_Room;
               X_Net  : constant Natural := X_Acc + Col_Acc;
               X_Ram  : constant Natural := X_Net + Col_Net;
               Hdr_Top : constant CuBit.UI.Color :=
                 CuBit.UI.Blend (Colors.highlight, Colors.panel, (if Dark then 22 else 115));
               Hdr_Bot : constant CuBit.UI.Color :=
                 CuBit.UI.Blend (Colors.shadow, Colors.panel, (if Dark then 28 else 22));
               Text_H  : constant Natural := CuBit.UI.UI_Text_Height;
               TY      : Natural := List_Y;
               Row_Clip : constant CuBit.UI.Canvas :=
                 CuBit.UI.With_Clip (C, (Hdr_R.x, List_Y, Inner_W, List_H));
            begin
               if Tree_Scroll > Max_Top then
                  Tree_Scroll := Max_Top;
               end if;
               CuBit.UI.Fill_Vertical_Gradient (Clip, Hdr_R, Hdr_Top, Hdr_Bot);
               CuBit.UI.Fill_Rect (Clip, (Hdr_R.x, Hdr_R.y + Hdr_R.h - 1, Hdr_R.w, 1), Colors.edge);
               Put_UI (Clip, X_Room + 8, Hdr_R.y + (Hdr_H - Text_H) / 2, (if Col_Room > 12 then Col_Room - 12 else 0), "Zone", Colors.text, Hdr_Top);
               Put_UI (Clip, X_Acc + 8, Hdr_R.y + (Hdr_H - Text_H) / 2, (if Col_Acc > 12 then Col_Acc - 12 else 0), "Access", Colors.text, Hdr_Top);
               Put_UI (Clip, X_Net + 8, Hdr_R.y + (Hdr_H - Text_H) / 2, (if Col_Net > 12 then Col_Net - 12 else 0), "Network", Colors.text, Hdr_Top);
               declare
                  Ram_Hdr : constant String := "Apps / RAM";
                  RW : constant Natural := CuBit.UI.UI_Text_Width (Ram_Hdr);
                  RX : constant Natural := (if Col_Ram > RW + 16 then X_Ram + Col_Ram - RW - 8 else X_Ram + 4);
               begin
                  Put_UI (Clip, RX, Hdr_R.y + (Hdr_H - Text_H) / 2, (if Col_Ram > 8 then Col_Ram - 8 else 0), Ram_Hdr, Colors.text, Hdr_Top);
               end;

               if Need_SB then
                  CuBit.UI.Widgets.Vertical_Scrollbar
                    (C, UI, Controls, CTL_SCROLL_TREE,
                     (Hdr_R.x + Inner_W, List_Y, SB_W, List_H),
                     Center_R, Colors, 0, Max_Top, Tree_Scroll, Res,
                     pageSize => Vis_N, wheelArea => (Hdr_R.x, List_Y, Hdr_R.w, List_H));
               end if;

               for K in Tree_Scroll + 1 .. Order_Count loop
                  exit when TY + Row_H > List_Y + List_H;
                  declare
                     Z_Idx  : constant M.Zone_Index := Order (K);
                     Z      : M.Zone_Record renames Zones (Z_Idx);
                     RR     : constant CuBit.UI.Rect := (Hdr_R.x, TY, Inner_W, Row_H);
                     Is_Sel : constant Boolean := Z_Idx = Selected_Idx;
                     Is_Hot : constant Boolean := Active_Modal = No_Modal and then CuBit.UI.State.Region_Hit (UI, RR);
                     BG     : constant CuBit.UI.Color :=
                       (if Is_Sel then Colors.selection
                        elsif Is_Hot then Colors.edge
                        elsif K mod 2 = 0 then Colors.panel
                        else Colors.field);
                     FG     : constant CuBit.UI.Color := (if Is_Sel then Colors.selectionText else Colors.text);
                     Text_Y : constant Natural := RR.y + (Row_H - Text_H) / 2;
                     Ram_S  : constant String := M.Format_Natural (Z.Process_Count) & " | " & M.Format_MiB (Z.Memory_KiB);
                     Ram_W  : constant Natural := CuBit.UI.UI_Text_Width (Ram_S);
                     Ram_X  : constant Natural := (if Col_Ram > Ram_W + 16 then X_Ram + Col_Ram - Ram_W - 8 else X_Ram + 4);
                  begin
                     CuBit.UI.Controls.Add (Controls, CTL_ROOM_FIRST + CuBit.UI.Controls.Control_ID (Z_Idx - 1), RR, Center_R);
                     CuBit.UI.Fill_Rect (Row_Clip, RR, BG);
                     CuBit.UI.Fill_Rect (Row_Clip, (RR.x, RR.y + RR.h - 1, RR.w, 1), Colors.edge);
                     Put_UI (Row_Clip, X_Room + 8, Text_Y, (if Col_Room > 14 then Col_Room - 14 else 0), Zone_Label_Of (Z_Idx), FG, BG);
                     Put_UI (Row_Clip, X_Acc + 8, Text_Y, (if Col_Acc > 14 then Col_Acc - 14 else 0), M.Access_Summary (Z), FG, BG);
                     Put_UI (Row_Clip, X_Net + 8, Text_Y, (if Col_Net > 14 then Col_Net - 14 else 0), M.Network_Summary (Z), FG, BG);
                     Put_UI (Row_Clip, Ram_X, Text_Y, (if Col_Ram > 8 then Col_Ram - 8 else 0), Ram_S, FG, BG);
                  end;
                  TY := TY + Row_H;
               end loop;
            end;
         else
            declare
               Hdr_H       : constant Natural := 32;
               Hdr_R       : constant CuBit.UI.Rect := (Mid_In.x + 2, Mid_In.y + 2, Mid_In.w - 4, Hdr_H);
               Copy_W      : constant Natural := CuBit.UI.Widgets.Button_Width ("Copy", Keys.Ctrl + Keys.C);
               Code_H      : constant Natural := CuBit.UI.Code_Text_Height;
               Line_Step   : constant Natural := Code_H + 2;
               Foot_H      : constant Natural := 76;
               Code_Top    : constant Natural := Hdr_R.y + Hdr_R.h + 4;
               Code_Bottom : constant Natural :=
                 (if Mid_In.h > Foot_H + 80 then Mid_In.y + Mid_In.h - Foot_H - 6 else Mid_In.y + Mid_In.h - 4);
               Code_Area_H : constant Natural := (if Code_Bottom > Code_Top then Code_Bottom - Code_Top else 0);
               Hdr_Top     : constant CuBit.UI.Color :=
                 CuBit.UI.Blend (Colors.highlight, Colors.panel, (if Dark then 22 else 115));
               Hdr_Bot     : constant CuBit.UI.Color :=
                 CuBit.UI.Blend (Colors.shadow, Colors.panel, (if Dark then 28 else 22));
            begin
               CuBit.UI.Fill_Vertical_Gradient (Clip, Hdr_R, Hdr_Top, Hdr_Bot);
               CuBit.UI.Fill_Rect (Clip, (Hdr_R.x, Hdr_R.y + Hdr_R.h - 1, Hdr_R.w, 1), Colors.edge);
               Put_UI (Clip, Hdr_R.x + 8, Hdr_R.y + (Hdr_H - CuBit.UI.UI_Text_Height) / 2,
                       (if Hdr_R.w > Copy_W + 24 then Hdr_R.w - Copy_W - 24 else 40),
                       (if Selected_Zone_Valid then "trust.zone." & Zone_Slug (Zone_Label_Of (Selected_Idx))
                        else "Select a zone to inspect its declarative config"), Colors.text, Hdr_Top);
               if Selected_Zone_Valid and then Hdr_R.w > Copy_W + 16 then
                  CuBit.UI.Widgets.Button
                    (C, UI, Controls, CTL_COPY_CCL,
                     (Hdr_R.x + Hdr_R.w - Copy_W - 4, Hdr_R.y + 3, Copy_W, Hdr_H - 6),
                     Center_R, Colors, "Copy", Res, retainedInput => True, hint => Keys.Ctrl + Keys.C);
               end if;
               if Selected_Zone_Valid then
                  declare
                     CCL_Text  : constant String := Format_Zone_CCL (Selected_Idx);
                     Total_L   : Natural := 1;
                     Vis_L     : constant Positive := Positive'Max (1, Code_Area_H / Line_Step);
                     Need_SB   : Boolean;
                     SB_W      : Natural;
                     Max_Top   : Natural;
                     Inner_W   : Natural;
                     Pos       : Positive := CCL_Text'First;
                     Line_End  : Natural;
                     Line_Idx  : Natural := 0;
                     CY        : Natural := Code_Top;
                     Code_Clip : CuBit.UI.Canvas;
                  begin
                     for Ch of CCL_Text loop
                        if Ch = LF then Total_L := Total_L + 1; end if;
                     end loop;
                     Need_SB := Total_L > Vis_L;
                     SB_W := (if Need_SB then 16 else 0);
                     Max_Top := (if Total_L > Vis_L then Total_L - Vis_L else 0);
                     if CCL_Scroll > Max_Top then
                        CCL_Scroll := Max_Top;
                     end if;
                     Inner_W := (if Mid_In.w > 4 + SB_W then Mid_In.w - 4 - SB_W else 0);
                     if Need_SB then
                        CuBit.UI.Widgets.Vertical_Scrollbar
                          (C, UI, Controls, CTL_SCROLL_CCL,
                           (Mid_In.x + Mid_In.w - 2 - SB_W, Code_Top, SB_W, Code_Area_H),
                           Center_R, Colors, 0, Max_Top, CCL_Scroll, Res,
                           pageSize => Vis_L, wheelArea => (Mid_In.x + 2, Code_Top, Mid_In.w - 4, Code_Area_H));
                     end if;
                     Code_Clip := CuBit.UI.With_Clip (C, (Mid_In.x + 2, Code_Top, Inner_W, Code_Area_H));
                     while Pos <= CCL_Text'Last loop
                        Line_End := Pos;
                        while Line_End <= CCL_Text'Last and then CCL_Text (Line_End) /= LF loop
                           Line_End := Line_End + 1;
                        end loop;
                        if Line_Idx >= CCL_Scroll and then CY + Code_H <= Code_Bottom then
                           Put_Code (Code_Clip, Mid_In.x + 10, CY,
                                     (if Inner_W > 16 then Inner_W - 16 else 0),
                                     (if Line_End > Pos then CCL_Text (Pos .. Line_End - 1) else ""),
                                     Colors.text, Colors.field);
                           CY := CY + Line_Step;
                        end if;
                        Line_Idx := Line_Idx + 1;
                        exit when Line_End >= CCL_Text'Last;
                        Pos := Line_End + 1;
                     end loop;
                  end;
               end if;
               if Mid_In.h > Foot_H + 80 then
                  declare
                     FR : constant CuBit.UI.Rect := (Mid_In.x + 6, Code_Bottom + 4, Mid_In.w - 12, Foot_H - 2);
                     FY : Natural := FR.y + 4;
                  begin
                     Draw_Raised_Box (Clip, FR, Colors);
                     CuBit.UI.Draw_Emphasis_Text_Transparent (Clip, FR.x + 8, FY, "CCL Console CLI:", Colors.text);
                     FY := FY + CuBit.UI.UI_Text_Height + 2;
                     Put_Code (Clip, FR.x + 8, FY, FR.w - 16, "zones | zone ""Home"" | zone-export ""Home""", Colors.muted, Colors.face);
                     Put_Code (Clip, FR.x + 8, FY + Code_H, FR.w - 16, "zone-create ""Ingress"" web shielded | zone-wipe", Colors.muted, Colors.face);
                  end;
               end if;
            end;
         end if;
      end;

      --  4. Right Pane: Selected Room Summary (overlap-free even with Audit Drawer open).
      declare
         Right_In : CuBit.UI.Rect;
         Y        : Natural;
         Text_H   : constant Natural := CuBit.UI.UI_Text_Height;
         Tight    : Boolean;
         Card_H   : Natural;
         Card_Gap : Natural;

         procedure Draw_Info_Card (Lbl, Val : String) is
            Card_R : constant CuBit.UI.Rect := (Right_In.x, Y, Right_In.w, Card_H);
         begin
            Draw_Sunken_Box (C, Card_R, Colors.field, Colors);
            CuBit.UI.Draw_UI_Text_Transparent (C, Card_R.x + 8, Card_R.y + 2, Lbl, Colors.muted);
            Put_UI (C, Card_R.x + 8, Card_R.y + (if Tight then 17 else 21), Card_R.w - 16, Val, Colors.text, Colors.field);
            Y := Y + Card_H + Card_Gap;
         end Draw_Info_Card;
      begin
         CuBit.UI.Widgets.Group_Box
           (C, Right_R, Colors, (if Selected_Zone_Valid then Zone_Label_Of (Selected_Idx) else "Zone"), Right_In, padding => 8);
         Y := Right_In.y;
         Tight := Right_In.h < 330;
         Card_H := (if Tight then 38 else 44);
         Card_Gap := (if Tight then 4 else 6);

         if Selected_Zone_Valid then
            declare
               Z       : M.Zone_Record renames Zones (Selected_Idx);
               Frozen  : constant Boolean := M.Is_Frozen (Z);
               Is_Sys  : constant Boolean := M.Is_System_Zone (Z);
               Mem_Pct : constant Natural :=
                 Natural'Min (100, (if Z.Memory_KiB = 0 then 0 else Natural'Max (8, Natural (((Z.Memory_KiB / 1_024) * 100) / 512))));
            begin
               if Frozen then
                  CuBit.UI.Widgets.Badge
                    (C, (Right_In.x, Y, Right_In.w, Metrics.Default_Badge_Height), Colors,
                     "Paused", style => CuBit.UI.Widgets.Badge_Danger);
               else
                  CuBit.UI.Widgets.Metadata_Item
                    (C, (Right_In.x, Y, Right_In.w, Metrics.Default_Badge_Height), Colors,
                     (if Is_Sys then "System Core"
                      elsif M.Is_Shielded (Z) then "Active - Extra Isolation" else "Active"),
                     dot_color => (if Is_Sys then Colors.muted else Colors.good),
                     with_dot => True, muted => Is_Sys);
               end if;
               Y := Y + Metrics.Default_Badge_Height + 6;
               Draw_Info_Card ("Access",  M.Access_Summary (Z));
               Draw_Info_Card ("Network", M.Network_Summary (Z));
               Draw_Info_Card ("Storage", M.Storage_Summary (Z));

               CuBit.UI.Widgets.Label (C, (Right_In.x, Y, Right_In.w, Text_H), Colors,
                                       "Memory: " & M.Format_MiB (Z.Memory_KiB), muted => True);
               Draw_Sunken_Bar (C, (Right_In.x, Y + Text_H + 2, Right_In.w, 10), Colors, Mem_Pct,
                                (if Frozen then Colors.muted else CuBit.UI.Color (Z.Accent_RGB)));
               Y := Y + Text_H + 16;

               declare
                  Btn_Y   : constant Natural := Right_In.y + Right_In.h - Btn_H_Std;
                  Well_Y  : constant Natural := Y + Text_H + 2;
                  Well_H  : constant Natural :=
                    (if Btn_Y > Well_Y + 8 then Btn_Y - Well_Y - 8 else 0);
                  Well_R  : constant CuBit.UI.Rect := (Right_In.x, Well_Y, Right_In.w, Well_H);
                  Row_Step : constant Natural := Text_H + 2;
                  Vis_P   : constant Positive := Positive'Max (1, (if Well_H > 8 then (Well_H - 8) / Row_Step else 1));
                  Need_SB : constant Boolean := Well_H >= 28 and then Z.Proc_Count > Vis_P;
                  SB_W    : constant Natural := (if Need_SB then 16 else 0);
                  Max_Top : constant Natural := (if Z.Proc_Count > Vis_P then Z.Proc_Count - Vis_P else 0);
                  Inner_W : constant Natural := (if Well_R.w > 4 + SB_W then Well_R.w - 4 - SB_W else 0);
                  W_Clip  : constant CuBit.UI.Canvas :=
                    CuBit.UI.With_Clip (C, (Well_R.x + 2, Well_R.y + 2, Inner_W, (if Well_H > 4 then Well_H - 4 else 0)));
                  PY      : Natural := Well_R.y + 5;
                  Third_W : constant Natural := (Right_In.w - 12) / 3;
                  Can_Mut : constant Boolean := Has_Control and then not Is_Sys;
               begin
                  if Procs_Scroll > Max_Top then
                     Procs_Scroll := Max_Top;
                  end if;
                  if Well_H >= 24 then
                     CuBit.UI.Widgets.Label (C, (Right_In.x, Y, Right_In.w, Text_H), Colors,
                                             "Running Apps (" & M.Format_Natural (Z.Process_Count) & ")", muted => True);
                     Draw_Sunken_Box (C, Well_R, Colors.field, Colors);
                     if Need_SB then
                        CuBit.UI.Widgets.Vertical_Scrollbar
                          (C, UI, Controls, CTL_SCROLL_PROCS,
                           (Well_R.x + Well_R.w - 2 - SB_W, Well_R.y + 2, SB_W, Well_H - 4),
                           Right_R, Colors, 0, Max_Top, Procs_Scroll, Res,
                           pageSize => Vis_P, wheelArea => Well_R);
                     end if;
                     if Z.Proc_Count = 0 then
                        Put_UI (W_Clip, Well_R.x + 8, PY, (if Inner_W > 12 then Inner_W - 12 else 0),
                                "No apps open in this zone.", Colors.muted, Colors.field);
                     else
                        for P in Procs_Scroll + 1 .. Z.Proc_Count loop
                           exit when PY + Text_H > Well_R.y + Well_R.h - 2;
                           Put_UI (W_Clip, Well_R.x + 8, PY, (if Inner_W > 12 then Inner_W - 12 else 0),
                                   Z.Procs (P).Name (1 .. Z.Procs (P).Name_Len) & "  (" & M.Format_MiB (Z.Procs (P).Mem_KiB) & ")",
                                   Colors.text, Colors.field);
                           PY := PY + Row_Step;
                        end loop;
                     end if;
                  end if;
                  Draw_Vector_Icon_Button (C, CTL_PAUSE_RESUME, (Right_In.x, Btn_Y, Third_W, Btn_H_Std), Right_R, Colors,
                                           (if Frozen then Vec_Play else Vec_Pause),
                                           (if Frozen then "Resume Room" else "Pause Room"), +Keys.P, Enabled => Can_Mut);
                  Draw_Stock_Icon_Button (C, CTL_COPY_CCL, (Right_In.x + Third_W + 6, Btn_Y, Third_W, Btn_H_Std), Right_R, Colors,
                                          Icons.Copy, "Copy Declarative Config", Keys.Ctrl + Keys.C);
                  Draw_Stock_Icon_Button (C, CTL_WIPE_ZONE, (Right_In.x + 2 * (Third_W + 6), Btn_Y, Right_In.w - 2 * (Third_W + 6), Btn_H_Std),
                                          Right_R, Colors, Icons.Trash, "Remove Room", +Keys.Delete, KC.Danger, Enabled => Can_Mut);
               end;
            end;
         else
            CuBit.UI.Widgets.Label (C, (Right_In.x, Y, Right_In.w, 22), Colors, "Select a zone to inspect.", muted => True);
         end if;
      end;

      --  5. Optional Bottom 3D Scrollable Audit Log Drawer.
      if Audit_Open and then Drawer_H > 32 then
         declare
            D_In     : CuBit.UI.Rect;
            Clip     : CuBit.UI.Canvas;
            AY       : Natural;
            F_Lbl    : constant String := (if Audit_Trust_Only then "Filter: Trust Events" else "Filter: All Logs");
            FW       : constant Natural := CuBit.UI.Widgets.Button_Width (F_Lbl);
            Log_R    : CuBit.UI.Rect;
            Row_Step : constant Natural := CuBit.UI.Code_Text_Height + 1;
            Matched  : Natural := 0;
            Vis_A    : Positive;
            Need_SB  : Boolean;
            SB_W     : Natural;
            Max_Top  : Natural;
            Inner_W  : Natural;
            Seen     : Natural := 0;
         begin
            CuBit.UI.Widgets.Group_Box (C, Drawer_R, Colors, "Audit Log", D_In, padding => 6);
            CuBit.UI.Widgets.Button (C, UI, Controls, CTL_AUDIT_FILTER, (D_In.x + D_In.w - FW, D_In.y, FW, 24), Drawer_R, Colors,
                                     F_Lbl, Res, retainedInput => True);
            Log_R := (D_In.x, D_In.y + 28, D_In.w, (if D_In.h > 30 then D_In.h - 30 else 24));
            Draw_Sunken_Box (C, Log_R, Colors.field, Colors);
            if Has_Log_Observer then
               for I in 1 .. Audit_Count loop
                  if not Audit_Trust_Only or else Audit_Rows (I).Is_Trust then
                     Matched := Matched + 1;
                  end if;
               end loop;
            end if;
            Vis_A := Positive'Max (1, (if Log_R.h > 8 then (Log_R.h - 8) / Row_Step else 1));
            Need_SB := Matched > Vis_A;
            SB_W := (if Need_SB then 16 else 0);
            Max_Top := (if Matched > Vis_A then Matched - Vis_A else 0);
            if Audit_Scroll > Max_Top then
               Audit_Scroll := Max_Top;
            end if;
            Inner_W := (if Log_R.w > 4 + SB_W then Log_R.w - 4 - SB_W else 0);
            if Need_SB then
               CuBit.UI.Widgets.Vertical_Scrollbar
                 (C, UI, Controls, CTL_SCROLL_AUDIT,
                  (Log_R.x + Log_R.w - 2 - SB_W, Log_R.y + 2, SB_W, Log_R.h - 4),
                  Drawer_R, Colors, 0, Max_Top, Audit_Scroll, Res,
                  pageSize => Vis_A, wheelArea => Log_R);
            end if;
            Clip := CuBit.UI.With_Clip (C, (Log_R.x + 2, Log_R.y + 2, Inner_W, (if Log_R.h > 4 then Log_R.h - 4 else 0)));
            AY := Log_R.y + 4;
            if not Has_Log_Observer or else Matched = 0 then
               Put_UI (Clip, Log_R.x + 8, AY, (if Inner_W > 12 then Inner_W - 12 else 0),
                       (if not Has_Log_Observer then "Audit log is not enabled in this room."
                        else "Waiting for audit entries..."), Colors.muted, Colors.field);
            else
               for I in reverse 1 .. Audit_Count loop
                  if not Audit_Trust_Only or else Audit_Rows (I).Is_Trust then
                     if Seen >= Audit_Scroll then
                        exit when AY + CuBit.UI.Code_Text_Height > Log_R.y + Log_R.h - 2;
                        Put_Code (Clip, Log_R.x + 6, AY, (if Inner_W > 12 then Inner_W - 12 else 0),
                                  Audit_Rows (I).Text (1 .. Audit_Rows (I).Text_Len),
                                  (if Audit_Rows (I).Severity >= 3 then Colors.danger else Colors.text), Colors.field);
                        AY := AY + Row_Step;
                     end if;
                     Seen := Seen + 1;
                  end if;
               end loop;
            end if;
         end;
      end if;

      --  6. Clean Status Bar.
      CuBit.UI.Draw_Status_Parts
        (C, Status_R, Colors,
         left  => Status_Text,
         right => M.Format_Natural (Zone_Count) & (if Zone_Count = 1 then " room" else " rooms"));

      --  7. Native CuBit Menubar + Dropdown Popups (drawn after content so popup hits win).
      declare
         Def : constant Menus.Model := Build_Menu_Model;
         PW  : constant Positive := Positive'Max (230, Menus.Required_Width (Def));
      begin
         Menus.Draw (C, Controls, Menu_St, Def, MENU_ID_BASE, Menu_R, Colors, Popup_Width => PW);
      end;

      --  8. Active 3D Modal Overlay (drawn last so it wins hits & keyboard).
      if Active_Modal = New_Zone_Modal then
         Render_New_Zone_Modal (C, Full_R, Colors);
      elsif Active_Modal = Wipe_Confirm_Modal then
         Render_Wipe_Modal (C, Full_R, Colors);
      elsif Active_Modal = Details_Modal then
         Render_Details_Modal (C, Full_R, Colors);
      end if;

      --  9. Hover Tooltips (floats above chrome & icon buttons).
      Tips.Draw (C, Tip_St, Tip_Table, Full_R, Colors);

      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   ---------------------------------------------------------------------------
   --  6. Input Handling (Node Drag, Canvas Pan, Zoom & Shortcuts)
   ---------------------------------------------------------------------------
   procedure Dispatch_Menu_Pointer
     (Win_Arg : CuBit.UI.App.Window;
      Hit_Id  : CuBit.UI.Controls.Control_ID;
      Kind    : CuBit.UI.Controls.Pointer_Action;
      Running : in out Boolean;
      Handled : out Boolean)
   is
      Cmd : Natural := 0;
   begin
      Menus.Handle_Pointer (Menu_St, Build_Menu_Model, Controls, MENU_ID_BASE, Hit_Id, Kind, Cmd, Handled);
      if Handled and then Cmd /= 0 then
         Execute_Menu_Command (Win_Arg, Cmd, Running);
      end if;
   end Dispatch_Menu_Pointer;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Hit : CuBit.UI.Controls.Control_ID;
      Menu_Hit : Boolean;
   begin
      if Event.kind = CuBit.UI.App.INPUT_TEXT and then Active_Modal = New_Zone_Modal then
         if Swallow_Next_Text then
            Swallow_Next_Text := False; return;
         end if;
         if Event.payload0 in 32 .. 126 then
            declare
               Changed : Boolean := False;
               Ch      : constant Character := Character'Val (Event.payload0);
            begin
               case Modal_Focus is
                  when Focus_Name =>
                     Name_Edits.Insert (Modal_Name, [1 => Ch], Changed);
                  when Focus_Subpath =>
                     Subpath_Edits.Insert (Modal_Subpath, [1 => Ch], Changed);
                  when Focus_Port =>
                     if Ch in '0' .. '9' | '-' then
                        Port_Edits.Insert (Modal_Port, [1 => Ch], Changed);
                     end if;
               end case;
               if Changed then Dirty := CuBit.UI.App.Full_Rect (Win_Arg); end if;
            end;
         end if;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_KEY_UP then
         declare
            Was_Cues : constant Boolean := Menus.Cues_Shown (Menu_St);
         begin
            Menus.Set_Alt_Held (Menu_St, CuBit.UI.Input.Modifiers_Of (Event) (Keys.Alt));
            if Menus.Cues_Shown (Menu_St) /= Was_Cues then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
            Chord   : constant Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
            Changed : Boolean;
            Tip_Dmg : CuBit.UI.Rect;
         begin
            Tips.Dismiss (Tip_St, Tip_Dmg);
            Menus.Set_Alt_Held (Menu_St, Chord.Modifiers (Keys.Alt));
            if not CuBit.UI.Is_Empty (Tip_Dmg) then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
            if Active_Modal = New_Zone_Modal then
               declare
                  Shift_Held : constant Boolean := Chord.Modifiers (Keys.Shift);
                  Ctrl_Held  : constant Boolean := Chord.Modifiers (Keys.Ctrl);
                  Can_Sub_F  : constant Boolean :=
                    Modal_Subdomain and then Selected_Zone_Valid
                    and then not M.Is_System_Zone (Zones (Selected_Idx))
                    and then Zones (Selected_Idx).Subdomain_Budget > 0;
                  Can_Port_F : constant Boolean := Modal_Net_Mode /= 0;
               begin
                  if Pressed = Keys.Tab then
                     if Shift_Held then
                        case Modal_Focus is
                           when Focus_Name    => Modal_Focus := (if Can_Sub_F then Focus_Subpath elsif Can_Port_F then Focus_Port else Focus_Name);
                           when Focus_Port    => Modal_Focus := Focus_Name;
                           when Focus_Subpath => Modal_Focus := (if Can_Port_F then Focus_Port else Focus_Name);
                        end case;
                     else
                        case Modal_Focus is
                           when Focus_Name    => Modal_Focus := (if Can_Port_F then Focus_Port elsif Can_Sub_F then Focus_Subpath else Focus_Name);
                           when Focus_Port    => Modal_Focus := (if Can_Sub_F then Focus_Subpath else Focus_Name);
                           when Focus_Subpath => Modal_Focus := Focus_Name;
                        end case;
                     end if;
                  elsif Ctrl_Held and then Pressed = Keys.A then
                     case Modal_Focus is
                        when Focus_Name    => Name_Edits.Select_All (Modal_Name);
                        when Focus_Subpath => Subpath_Edits.Select_All (Modal_Subpath);
                        when Focus_Port    => Port_Edits.Select_All (Modal_Port);
                     end case;
                  else
                     case Pressed is
                        when Keys.Escape    => Active_Modal := No_Modal;
                        when Keys.Enter     => Execute_Create_Zone;
                        when Keys.Backspace =>
                           case Modal_Focus is
                              when Focus_Name    => Name_Edits.Backspace (Modal_Name, Changed);
                              when Focus_Subpath => Subpath_Edits.Backspace (Modal_Subpath, Changed);
                              when Focus_Port    => Port_Edits.Backspace (Modal_Port, Changed);
                           end case;
                        when Keys.Delete    =>
                           case Modal_Focus is
                              when Focus_Name    => Name_Edits.Delete_Forward (Modal_Name, Changed);
                              when Focus_Subpath => Subpath_Edits.Delete_Forward (Modal_Subpath, Changed);
                              when Focus_Port    => Port_Edits.Delete_Forward (Modal_Port, Changed);
                           end case;
                        when Keys.Left      =>
                           case Modal_Focus is
                              when Focus_Name =>
                                 Name_Edits.Move (Modal_Name, (if Ctrl_Held then Name_Edits.Move_Word_Left else Name_Edits.Move_Left), Extend_Selection => Shift_Held);
                              when Focus_Subpath =>
                                 Subpath_Edits.Move (Modal_Subpath, (if Ctrl_Held then Subpath_Edits.Move_Word_Left else Subpath_Edits.Move_Left), Extend_Selection => Shift_Held);
                              when Focus_Port =>
                                 Port_Edits.Move (Modal_Port, (if Ctrl_Held then Port_Edits.Move_Word_Left else Port_Edits.Move_Left), Extend_Selection => Shift_Held);
                           end case;
                        when Keys.Right     =>
                           case Modal_Focus is
                              when Focus_Name =>
                                 Name_Edits.Move (Modal_Name, (if Ctrl_Held then Name_Edits.Move_Word_Right else Name_Edits.Move_Right), Extend_Selection => Shift_Held);
                              when Focus_Subpath =>
                                 Subpath_Edits.Move (Modal_Subpath, (if Ctrl_Held then Subpath_Edits.Move_Word_Right else Subpath_Edits.Move_Right), Extend_Selection => Shift_Held);
                              when Focus_Port =>
                                 Port_Edits.Move (Modal_Port, (if Ctrl_Held then Port_Edits.Move_Word_Right else Port_Edits.Move_Right), Extend_Selection => Shift_Held);
                           end case;
                        when Keys.Home      =>
                           case Modal_Focus is
                              when Focus_Name    => Name_Edits.Move (Modal_Name, Name_Edits.Move_Start, Extend_Selection => Shift_Held);
                              when Focus_Subpath => Subpath_Edits.Move (Modal_Subpath, Subpath_Edits.Move_Start, Extend_Selection => Shift_Held);
                              when Focus_Port    => Port_Edits.Move (Modal_Port, Port_Edits.Move_Start, Extend_Selection => Shift_Held);
                           end case;
                        when Keys.End_Key   =>
                           case Modal_Focus is
                              when Focus_Name    => Name_Edits.Move (Modal_Name, Name_Edits.Move_End, Extend_Selection => Shift_Held);
                              when Focus_Subpath => Subpath_Edits.Move (Modal_Subpath, Subpath_Edits.Move_End, Extend_Selection => Shift_Held);
                              when Focus_Port    => Port_Edits.Move (Modal_Port, Port_Edits.Move_End, Extend_Selection => Shift_Held);
                           end case;
                        when others         => return;
                     end case;
                  end if;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end;
               return;
            elsif Active_Modal = Wipe_Confirm_Modal then
               if Pressed = Keys.Escape then Active_Modal := No_Modal;
               elsif Pressed = Keys.Enter then Execute_Wipe_Zone;
               else return;
               end if;
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            elsif Active_Modal = Details_Modal then
               if Pressed in Keys.Escape | Keys.Enter | Keys.D then Active_Modal := No_Modal;
               elsif Pressed = Keys.A then Active_Modal := No_Modal; Toggle_Audit_Drawer;
               else return;
               end if;
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            end if;

            declare
               Menu_Cmd : Natural := 0;
            begin
               Menus.Handle_Chord (Menu_St, Build_Menu_Model, Chord, Menu_Cmd, Menu_Hit);
               if Menu_Hit then
                  if Menu_Cmd /= 0 then Execute_Menu_Command (Win_Arg, Menu_Cmd, Running); end if;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               end if;
            end;

            if CuBit.UI.Clipboard.Command_Of (Event) = Clipboard_Chords.Copy_Command
              and then Selected_Zone_Valid
            then
               Copy_Selected_Config (Win_Arg);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            end if;

            case Pressed is
               when Keys.Escape      => Execute_Menu_Command (Win_Arg, CMD_CLOSE_APP, Running);
               when Keys.Up | Keys.Left    => Step_Selection (-1);
               when Keys.Down | Keys.Right => Step_Selection (1);
               when Keys.F | Keys.M  => Execute_Menu_Command (Win_Arg, CMD_VIEW_MAP, Running);
               when Keys.T           => Execute_Menu_Command (Win_Arg, CMD_VIEW_LIST, Running);
               when Keys.C           => Execute_Menu_Command (Win_Arg, CMD_VIEW_CONFIG, Running);
               when Keys.D           => Execute_Menu_Command (Win_Arg, CMD_VIEW_DETAILS, Running);
               when Keys.A           => Execute_Menu_Command (Win_Arg, CMD_TOGGLE_AUDIT, Running);
               when Keys.N           =>
                  Execute_Menu_Command (Win_Arg, CMD_NEW_ROOM, Running);
                  if Active_Modal = New_Zone_Modal then Swallow_Next_Text := True; end if;
               when Keys.P           => Execute_Menu_Command (Win_Arg, CMD_PAUSE_RESUME, Running);
               when Keys.Delete      =>
                  if Has_Control and then Selected_Zone_Valid and then not M.Is_System_Zone (Zones (Selected_Idx)) then
                     Execute_Menu_Command (Win_Arg, CMD_REMOVE_ROOM, Running);
                  else
                     Set_Status ("Select a removable room first.");
                  end if;
               when Keys.F5          => Execute_Menu_Command (Win_Arg, CMD_REFRESH, Running);
               when Keys.Equals | Keys.Keypad_Plus  => Execute_Menu_Command (Win_Arg, CMD_ZOOM_IN, Running);
               when Keys.Minus  | Keys.Keypad_Minus => Execute_Menu_Command (Win_Arg, CMD_ZOOM_OUT, Running);
               when Keys.Digit_0 | Keys.Keypad_0    => Execute_Menu_Command (Win_Arg, CMD_ZOOM_FIT, Running);
               when others => return;
            end case;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL
        and then Current_View = Floorplan_View and then Active_Modal = No_Modal
      then
         declare
            Delta_Y : constant Integer := CuBit.UI.App.Pointer_Wheel_Delta (Event);
            In_Canv : constant Boolean :=
              Last_Pointer_X >= Last_Canvas_R.x and then Last_Pointer_X < Last_Canvas_R.x + Last_Canvas_R.w
              and then Last_Pointer_Y >= Last_Canvas_R.y and then Last_Pointer_Y < Last_Canvas_R.y + Last_Canvas_R.h;
            CX : constant Natural := (if In_Canv then Last_Pointer_X else Last_Canvas_R.x + Last_Canvas_R.w / 2);
            CY : constant Natural := (if In_Canv then Last_Pointer_Y else Last_Canvas_R.y + Last_Canvas_R.h / 2);
         begin
            if Delta_Y /= 0 then
               NG.Zoom_At (Graph_View, Last_Canvas_R, CX, CY, (if Delta_Y > 0 then NG.Zoom_Step else -NG.Zoom_Step));
            end if;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         declare
            PX      : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            PY      : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Tip_Dmg : CuBit.UI.Rect;
            Part    : CW.Picker_Part;
            Sw_Idx  : Natural;
            Changed : Boolean;
         begin
            Last_Pointer_X := PX; Last_Pointer_Y := PY;
            if Active_Modal = New_Zone_Modal then
               Hit := CuBit.UI.Controls.Hit (Controls, PX, PY);
               if Hit = CTL_MODAL_NAME then
                  Modal_Focus := Focus_Name;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               elsif Hit = CTL_MODAL_SUBPATH then
                  Modal_Focus := Focus_Subpath;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               elsif Hit = CTL_MODAL_PORT then
                  Modal_Focus := Focus_Port;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               end if;
               CW.Hit_Test (Last_Wheel_R, PX, PY, Part, Sw_Idx);
               if Part = CW.Part_Swatch and then Sw_Idx in 1 .. 6 then
                  CW.RGB_To_HSV (CW.Default_Presets (Sw_Idx), Modal_Hue, Modal_Sat, Modal_Val);
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               elsif Part in CW.Part_Wheel | CW.Part_Value_Bar then
                  Color_Drag_Part := Part;
                  CW.Apply_Pointer (Last_Wheel_R, Part, PX, PY, Modal_Hue, Modal_Sat, Modal_Val, Changed);
                  if Changed then Dirty := CuBit.UI.App.Full_Rect (Win_Arg); end if;
               end if;
               return;
            elsif Active_Modal /= No_Modal then
               return;
            end if;

            Tips.Dismiss (Tip_St, Tip_Dmg);
            Hit := CuBit.UI.Controls.Hit (Controls, PX, PY);
            Dispatch_Menu_Pointer (Win_Arg, Hit, CuBit.UI.Controls.Pointer_Press, Running, Menu_Hit);
            if Menu_Hit then Dirty := CuBit.UI.App.Full_Rect (Win_Arg); return; end if;
            Down_Ctl := Hit;
            if Hit /= CuBit.UI.Controls.NO_CONTROL then Dirty := CuBit.UI.App.Full_Rect (Win_Arg); end if;

            if Current_View = Floorplan_View
              and then PX >= Last_Canvas_R.x and then PX < Last_Canvas_R.x + Last_Canvas_R.w
              and then PY >= Last_Canvas_R.y and then PY < Last_Canvas_R.y + Last_Canvas_R.h
            then
               Drag_Start_SX := Integer (PX); Drag_Start_SY := Integer (PY); Drag_Moved := False;
               if Hit >= CTL_ROOM_FIRST and then Hit < CTL_ROOM_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Zones) then
                  declare
                     Idx : constant Natural := Natural (Hit - CTL_ROOM_FIRST) + 1;
                  begin
                     if Idx <= Zone_Count then
                        Select_Zone_Idx (Idx);
                        Drag_Mode := Drag_Node; Drag_Node_Idx := Idx;
                        Drag_Orig_X := Integer (Node_Pos (Idx).X); Drag_Orig_Y := Integer (Node_Pos (Idx).Y);
                        Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                     end if;
                  end;
               else
                  Drag_Mode := Drag_Pan; Drag_Orig_X := Graph_View.Pan_X; Drag_Orig_Y := Graph_View.Pan_Y;
               end if;
            end if;
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         declare
            PX_Nat  : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            PY_Nat  : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Tip_Dmg : CuBit.UI.Rect;
         begin
            Last_Pointer_X := PX_Nat; Last_Pointer_Y := PY_Nat;
            if Active_Modal = No_Modal then
               Hit := CuBit.UI.Controls.Hit (Controls, PX_Nat, PY_Nat);
               declare
                  Old_Hot  : constant Natural := Menus.Hot_Title (Menu_St);
                  Old_Sel  : constant Natural := Menus.Selected_Item (Menu_St);
                  Old_Open : constant Natural := Menus.Open_Menu (Menu_St);
               begin
                  Dispatch_Menu_Pointer (Win_Arg, Hit, CuBit.UI.Controls.Pointer_Move, Running, Menu_Hit);
                  if Menu_Hit or else Menus.Hot_Title (Menu_St) /= Old_Hot
                    or else Menus.Selected_Item (Menu_St) /= Old_Sel
                    or else Menus.Open_Menu (Menu_St) /= Old_Open
                  then
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               end;
               if Hit /= Hot_Ctl then Hot_Ctl := Hit; Dirty := CuBit.UI.App.Full_Rect (Win_Arg); end if;
               if not Menus.Is_Open (Menu_St) and then Drag_Mode = Drag_None then
                  Tips.Pointer_At (Tip_St, Tip_Table, Controls, PX_Nat, PY_Nat, CuBit.Monotonic.Milliseconds, Tip_Dmg);
                  if not CuBit.UI.Is_Empty (Tip_Dmg) then Dirty := CuBit.UI.App.Full_Rect (Win_Arg); end if;
               end if;
            end if;
            if Active_Modal = New_Zone_Modal and then Color_Drag_Part /= CW.Part_None then
               declare
                  Changed : Boolean;
               begin
                  CW.Apply_Pointer (Last_Wheel_R, Color_Drag_Part, PX_Nat, PY_Nat, Modal_Hue, Modal_Sat, Modal_Val, Changed);
                  if Changed then Dirty := CuBit.UI.App.Full_Rect (Win_Arg); end if;
               end;
            elsif Drag_Mode /= Drag_None then
               declare
                  DX : constant Integer := Integer (PX_Nat) - Drag_Start_SX;
                  DY : constant Integer := Integer (PY_Nat) - Drag_Start_SY;
               begin
                  if abs DX > 2 or else abs DY > 2 then Drag_Moved := True; end if;
                  if Drag_Mode = Drag_Pan then
                     Graph_View.Pan_X := Drag_Orig_X + DX; Graph_View.Pan_Y := Drag_Orig_Y + DY;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  elsif Drag_Mode = Drag_Node and then Drag_Node_Idx in 1 .. Zone_Count then
                     Node_Pos (Drag_Node_Idx).X := M.World_Coord (Integer'Max (-10_000, Integer'Min (10_000, Drag_Orig_X + (DX * 100) / Integer (Graph_View.Zoom))));
                     Node_Pos (Drag_Node_Idx).Y := M.World_Coord (Integer'Max (-10_000, Integer'Min (10_000, Drag_Orig_Y + (DY * 100) / Integer (Graph_View.Zoom))));
                     M.Compute_Venn_Boundaries (Zones, Node_Pos, Zone_Count, Venn_Bounds);
                     Save_Dragged_Positions;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               end;
            end if;
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         Down_Ctl := CuBit.UI.Controls.NO_CONTROL;
         if Color_Drag_Part /= CW.Part_None then
            Color_Drag_Part := CW.Part_None; Dirty := CuBit.UI.App.Full_Rect (Win_Arg); return;
         end if;
         if Drag_Mode /= Drag_None then
            Drag_Mode := Drag_None;
            if Drag_Moved then Drag_Moved := False; Dirty := CuBit.UI.App.Full_Rect (Win_Arg); return; end if;
         end if;
         Hit := CuBit.UI.Controls.Hit (Controls, CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event));
         if Active_Modal = No_Modal then
            Dispatch_Menu_Pointer (Win_Arg, Hit, CuBit.UI.Controls.Pointer_Release, Running, Menu_Hit);
            if Menu_Hit then Dirty := CuBit.UI.App.Full_Rect (Win_Arg); return; end if;
         else
            if CuBit.UI.Controls.Take_Activated (Controls, Hit) then
               if Active_Modal = New_Zone_Modal then
                  if Hit = CTL_MODAL_CREATE then Execute_Create_Zone;
                  elsif Hit = CTL_MODAL_CANCEL then Active_Modal := No_Modal;
                  elsif Hit = CTL_MODAL_NET_OFF then Modal_Net_Mode := 0;
                  elsif Hit = CTL_MODAL_NET_WEB then Modal_Net_Mode := 1;
                  elsif Hit = CTL_MODAL_NET_LAN then Modal_Net_Mode := 2;
                  elsif Hit = CTL_MODAL_SHIELD then Modal_Shielded := not Modal_Shielded;
                  elsif Hit = CTL_MODAL_EPHEM then Modal_Ephemeral := not Modal_Ephemeral;
                  elsif Hit = CTL_MODAL_HWKEY then Modal_HWKey := not Modal_HWKey;
                  elsif Hit = CTL_MODAL_SUBDOM then Modal_Subdomain := not Modal_Subdomain;
                  elsif Hit >= CTL_TMPL_FIRST and then Hit <= CTL_TMPL_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Templates) then
                     Apply_Template_To_Modal (Natural (Hit - CTL_TMPL_FIRST));
                  end if;
               elsif Active_Modal = Wipe_Confirm_Modal then
                  if Hit = CTL_WIPE_CONFIRM then Execute_Wipe_Zone;
                  elsif Hit = CTL_WIPE_CANCEL then Active_Modal := No_Modal;
                  end if;
               elsif Active_Modal = Details_Modal then
                  if Hit = CTL_DETAILS_CLOSE then Active_Modal := No_Modal;
                  elsif Hit = CTL_DETAILS_AUDIT then Active_Modal := No_Modal; Toggle_Audit_Drawer;
                  end if;
               end if;
            end if;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            return;
         end if;

         if Hit = CTL_AUDIT_FILTER and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            Audit_Trust_Only := not Audit_Trust_Only;
         elsif Hit >= CTL_TREE_FIRST and then Hit < CTL_TREE_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Zones) then
            Select_Zone_Idx (Natural (Hit - CTL_TREE_FIRST) + 1);
         elsif Hit >= CTL_ROOM_FIRST and then Hit < CTL_ROOM_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Zones) then
            Select_Zone_Idx (Natural (Hit - CTL_ROOM_FIRST) + 1);
         elsif CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            declare
               Cmd : constant Natural :=
                 (case Hit is
                     when CTL_NEW_ZONE       => CMD_NEW_ROOM,
                     when CTL_REFRESH        => CMD_REFRESH,
                     when CTL_AUDIT_TOGGLE   => CMD_TOGGLE_AUDIT,
                     when CTL_COPY_CCL       => CMD_COPY_CONFIG,
                     when CTL_ZOOM_OUT       => CMD_ZOOM_OUT,
                     when CTL_ZOOM_IN        => CMD_ZOOM_IN,
                     when CTL_ZOOM_FIT       => CMD_ZOOM_FIT,
                     when CTL_TIDY           => CMD_TIDY_MAP,
                     when CTL_TOGGLE_VENN    => CMD_TOGGLE_VENN,
                     when CTL_VIEW_DETAILS   => CMD_VIEW_DETAILS,
                     when CTL_VIEW_FLOORPLAN => CMD_VIEW_MAP,
                     when CTL_VIEW_TREE      => CMD_VIEW_LIST,
                     when CTL_VIEW_CCL       => CMD_VIEW_CONFIG,
                     when CTL_PAUSE_RESUME   => CMD_PAUSE_RESUME,
                     when CTL_WIPE_ZONE      => CMD_REMOVE_ROOM,
                     when others             => 0);
            begin
               if Cmd /= 0 then Execute_Menu_Command (Win_Arg, Cmd, Running); end if;
            end;
         end if;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Tip_Due : constant Unsigned_64 := Tips.Next_Deadline (Tip_St);
   begin
      if Tip_Due /= 0 and then Tip_Due < Next_Poll_Ms then
         return Tip_Due;
      end if;
      return Next_Poll_Ms;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      Tips.Tick (Tip_St, Tip_Table, Now_Ms, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if Now_Ms >= Next_Poll_Ms then
         Refresh_Zones;
         if Audit_Open then
            Poll_Audit_Log;
         end if;
         Next_Poll_Ms := Now_Ms + POLL_INTERVAL_MS;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end On_Deadline;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Activity_Wait => True);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   Win_Flags    : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Logging.Announce ("zones.app: started", Announced, Startup.Logstore);

   declare
      DC_Opt : constant CuBit.Handles.Services.Process_Manager.Optional_Endpoint := Startup.Domain_Control;
      LO_Opt : constant CuBit.Handles.Services.Log_Observer.Optional_Endpoint := Startup.Log_Observer;
   begin
      Has_Control := DC_Opt.Present;
      if DC_Opt.Present then
         Control_Endpoint := CuBit.Handles.Services.Process_Manager.Handle (DC_Opt.Value);
      end if;
      Has_Observer := H.Valid (Startup.Process_Observer);
      Has_Log_Observer := LO_Opt.Present;
      Query_Endpoint := (if Has_Control then Control_Endpoint else Startup.Process_Observer);
   end;

   CuBit.Memory_Loans.Create_Mapped (1, Loan_Buf, Loan_Ready);
   Load_Trust_Config;
   Refresh_Zones;
   Poll_Audit_Log;

   Set_Status
     (M.Format_Natural (Zone_Count) & " rooms active.");
   Next_Poll_Ms := CuBit.Monotonic.Milliseconds + POLL_INTERVAL_MS;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Win_Flags, Open_Outcome,
      title            => "Zones",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);
   if Open_Outcome not in CuBit.UI.App.Opened then
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
