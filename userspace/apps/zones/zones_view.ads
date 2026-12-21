------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view for zones.app: interactive Trust Zone
--  Venn Map with CuBit Isometric icons, Zones hierarchy & overview table,
--  aligned Precision Form inspector & modals, contextual help, and quiet
--  status chrome.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Color_Wheel;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.Node_Graphs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with Domain_Control_ABI;
with Zones_Model;

package Zones_View is
   package DCA   renames Domain_Control_ABI;
   package M     renames Zones_Model;
   package B     renames CuBit.UI.Boxes;
   package CW    renames CuBit.UI.Color_Wheel;
   package Keys  renames CuBit.Keys;
   package Menus renames CuBit.UI.Menus;
   package NG    renames CuBit.UI.Node_Graphs;
   package Tips  renames CuBit.UI.Tooltips;

   package Name_Edits    is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 24);
   package Subpath_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => DCA.Max_Sub_Path_Bytes);
   package Port_Edits    is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 15);

   --  Control IDs (preserved for main.adb event dispatch).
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
   CTL_COPY_CCL_HDR   : constant CuBit.UI.Controls.Control_ID := 17;

   --  Modal controls (+ New Zone, Technical Details, Remove Zone).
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

   CTL_TMPL_FIRST     : constant CuBit.UI.Controls.Control_ID := 42; -- 42..50
   MODAL_WHEEL_ID     : constant B.Widget_Id := 51;
   CTL_MODAL_HEADLESS : constant CuBit.UI.Controls.Control_ID := 52;
   CTL_MODAL_READONLY : constant CuBit.UI.Controls.Control_ID := 53;
   CTL_MODAL_SUBPATH  : constant CuBit.UI.Controls.Control_ID := 54;
   CTL_MODAL_PORT     : constant CuBit.UI.Controls.Control_ID := 55;
   CTL_MODAL_ROLE_USR : constant CuBit.UI.Controls.Control_ID := 56;
   CTL_MODAL_ROLE_ADM : constant CuBit.UI.Controls.Control_ID := 57;
   CTL_MODAL_ROLE_AGT : constant CuBit.UI.Controls.Control_ID := 58;
   CTL_MODAL_ROLE_GST : constant CuBit.UI.Controls.Control_ID := 59;

   --  Contextual help bubbles & layout placeholder IDs.
   CTL_HELP_ZONES     : constant CuBit.UI.Controls.Control_ID := 60;
   CTL_HELP_BOUNDS    : constant CuBit.UI.Controls.Control_ID := 61;
   CTL_HELP_CLI       : constant CuBit.UI.Controls.Control_ID := 62;
   CTL_HELP_ISOLATION : constant CuBit.UI.Controls.Control_ID := 63;
   LYT_MENUBAR        : constant B.Widget_Id := 70;
   LYT_SEG_CTRL       : constant B.Widget_Id := 71;
   LYT_ZONES_LIST     : constant B.Widget_Id := 72;
   LYT_BOUNDS_LEGEND  : constant B.Widget_Id := 73;
   LYT_CENTER_BODY    : constant B.Widget_Id := 74;
   LYT_MEM_BAR        : constant B.Widget_Id := 75;
   LYT_PROCS_LIST     : constant B.Widget_Id := 76;
   LYT_AUDIT_LOG      : constant B.Widget_Id := 77;
   LYT_STATUS_BAR     : constant B.Widget_Id := 78;

   CTL_TREE_FIRST     : constant CuBit.UI.Controls.Control_ID := 100; -- 100..131
   CTL_ROOM_FIRST     : constant CuBit.UI.Controls.Control_ID := 200; -- 200..231
   MENU_ID_BASE       : constant Menus.ID_Base := 500;                -- 500..572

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

   type View_Mode is (Floorplan_View, Tree_View, CCL_View);
   type Modal_Mode is (No_Modal, New_Zone_Modal, Wipe_Confirm_Modal, Details_Modal);
   type Modal_Focus_Field is (Focus_Name, Focus_Subpath, Focus_Port);

   type Zone_Icon_Kind is
     (ZI_System,
      ZI_Paused,
      ZI_Offline,
      ZI_Shielded,
      ZI_Key,
      ZI_Web);

   type Action_Icon_Kind is
     (AI_New_Zone,
      AI_Refresh,
      AI_Audit,
      AI_Details,
      AI_Copy,
      AI_Pause,
      AI_Resume,
      AI_Remove);

   type Action_Icon_Array is array (Action_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);
   type Zone_Small_Icon_Array is array (Zone_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);
   type Zone_Map_Icon_Array is array (Zone_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (20);
   type Zone_Detail_Icon_Array is array (Zone_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);

   type View_State is limited record
      --  Authority flags & policy summary
      Has_Control      : Boolean := False;
      Has_Log_Observer : Boolean := False;
      Policy_Text      : String (1 .. 32) := [others => ' '];
      Policy_Len       : Natural range 0 .. 32 := 0;

      --  Live zones & hierarchy
      Zones            : M.Zone_Array;
      Zone_Count       : M.Zone_Count := 0;
      Order            : M.Order_Array := [others => 1];
      Depths           : M.Depth_Array := [others => 0];
      Order_Count      : M.Zone_Count := 0;
      Selected_Word    : Unsigned_64 := 0;
      Selected_Idx     : Natural := 0;
      Current_View     : View_Mode := Floorplan_View;

      --  Zone Map viewport & layout
      Graph_View       : NG.Viewport := (Pan_X => 16, Pan_Y => 16, Zoom => 80);
      Node_Pos         : M.Node_Position_Array := [others => <>];
      Venn_Bounds      : M.Boundary_Array := [others => <>];
      Show_Venn        : Boolean := True;
      Auto_Fit_Pending : Boolean := True;
      Last_Canvas_R    : CuBit.UI.Rect := (others => 0);

      --  Templates & modal state
      Templates        : M.Template_Array;
      Template_Count   : M.Template_Count := 0;
      Active_Modal     : Modal_Mode := No_Modal;
      Modal_Focus      : Modal_Focus_Field := Focus_Name;
      Modal_Name       : Name_Edits.Edit_State;
      Modal_Subpath    : Subpath_Edits.Edit_State;
      Modal_Port       : Port_Edits.Edit_State;
      Modal_Tmpl_Idx   : Natural := 0;
      Modal_Hue        : CW.Hue_Degree := 175;
      Modal_Sat        : CW.Byte_Level := 233;
      Modal_Val        : CW.Byte_Level := 148;
      Last_Wheel_R     : CuBit.UI.Rect := (others => 0);
      Modal_Net_Mode   : Natural := 2;
      Modal_Shielded   : Boolean := False;
      Modal_Ephemeral  : Boolean := False;
      Modal_HWKey      : Boolean := False;
      Modal_Subdomain  : Boolean := False;
      Modal_Headless   : Boolean := False;
      Modal_Read_Only  : Boolean := False;
      Modal_Principal  : DCA.Wire_Principal_Kind := DCA.Principal_Standard_User;
      Modal_Rank       : DCA.Wire_Rank := 0;
      Modal_Budget     : DCA.Wire_Subdomain_Depth := 2;

      Wipe_Target_Word  : Unsigned_64 := 0;
      Wipe_Target_Label : String (1 .. 24) := [others => ' '];
      Wipe_Target_Len   : Natural range 0 .. 24 := 0;

      --  Audit drawer & scroll positions
      Audit_Open       : Boolean := False;
      Audit_Trust_Only : Boolean := True;
      Audit_Rows       : M.Audit_Array;
      Audit_Count      : M.Audit_Count := 0;
      Rooms_Scroll     : Natural := 0;
      Tree_Scroll      : Natural := 0;
      CCL_Scroll       : Natural := 0;
      Procs_Scroll     : Natural := 0;
      Audit_Scroll     : Natural := 0;

      --  Menus, chrome, transient status & help
      Menu_St          : Menus.Menu_State;
      Hot_Ctl          : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
      Notice           : String (1 .. 140) := [others => ' '];
      Notice_Len       : Natural range 0 .. 140 := 0;

      Main_Tree        : B.Tree (Capacity => 240, Text_Capacity => 6_144);
      Modal_Tree       : B.Tree (Capacity => 128, Text_Capacity => 4_096);
      Tip_Table        : aliased Tips.Tip_Table;
      Tip_St           : Tips.Tooltip;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;

      --  Cached CuBit Isometric icons
      Action_Icons     : Action_Icon_Array;
      Small_Icons      : Zone_Small_Icon_Array;
      Map_Icons        : Zone_Map_Icon_Array;
      Detail_Icons     : Zone_Detail_Icon_Array;
      Initialized      : Boolean := False;
   end record;

   procedure Initialize (V : in out View_State);

   function Selected_Zone_Valid (V : View_State) return Boolean is
     (V.Selected_Idx >= 1 and then V.Selected_Idx <= V.Zone_Count);

   function Zone_Label_Of (V : View_State; Idx : M.Zone_Index) return String;
   function Zone_Icon_Of (Z : M.Zone_Record) return Zone_Icon_Kind;
   function Zone_Slug (Lbl : String) return String;
   function Role_Bit_Count (Mask : Unsigned_32) return Natural;
   function Format_Zone_CCL (V : View_State; Idx : M.Zone_Index) return String;

   procedure Set_Notice (V : in out View_State; Text : String);
   procedure Clear_Notice (V : in out View_State);

   procedure Fit_Canvas_To_World (V : in out View_State; Bounds : CuBit.UI.Rect);
   function Build_Menu_Model (V : View_State) return Menus.Model;

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full_R : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme);

end Zones_View;
