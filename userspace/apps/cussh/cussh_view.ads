------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuSSH native 3D-beveled CuBit.UI workstation view and session controller.
--
--  @description
--  Integrates CuBit.UI.Tab_Strips, CuBit.UI.Splits, CuBit.UI.Drawers,
--  CuBit.UI.Popup_Menus, CuBit.UI.Widgets, CuBit.UI.Keycaps, and
--  CuBit.UI.Terminal with multiplexed FIPS/PQC SSH-2 sessions, live
--  CWD-synced SFTP Files Drawer, optional stock `tmux -CC` persistence,
--  and automatic push-back remote editing via CuBit Text (`text.app`).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with CuBit.Handles;
with CuBit.Keys;
with CuBit.Memory_Loans;
with CuBit.Net_Channels;
with HWKey_Protocol;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.Drawers;
with CuBit.UI.Editor;
with CuBit.UI.Menus;
with CuBit.UI.Popup_Menus;
with CuBit.UI.Splits;
with CuBit.UI.State;
with CuBit.UI.Terminal;
with CuBit.UI.Tooltips;
with VT_Screen;
with SSH_Session;
with CuSSH_SFTP_Client;
with CuSSH_SFTP_Pane;
with CuSSH_Tmux_CC;
with CuSSH_Remote_Edit;

package CuSSH_View is

   Max_Tabs : constant := 8;
   subtype Tab_Slot is Positive range 1 .. Max_Tabs;

   type Pane_State is record
      Active      : Boolean := False;
      Channel     : SSH_Session.Channel_Ref := SSH_Session.No_Channel;
      Tmux_Pane   : Integer := -1;
      Screen      : VT_Screen.Screen;
      Selection   : CuBit.UI.Terminal.Selection_Range;
      Dragging    : Boolean := False;
      Last_Cols   : Positive := 80;
      Last_Rows   : Positive := 24;
      Last_CWD    : String (1 .. 256) := [others => ' '];
      Last_CW_Len : Natural range 0 .. 256 := 0;
   end record;
   type Pane_Access is access Pane_State;
   type Pane_Array is array (1 .. 2) of Pane_Access;
   type Pane_Rect_Array is array (1 .. 2) of Rect;

   type Tmux_Block_Kind is
     (Blk_Ignore,
      Blk_List_Panes,
      Blk_Capture_Pane_1,
      Blk_Capture_Pane_2);
   type Tmux_Block_Queue is array (1 .. 16) of Tmux_Block_Kind;
   type Tmux_Pane_ID_Pair is array (1 .. 2) of Integer;

   Max_Recent_Hosts : constant := 6;
   type Recent_Host_Entry is record
      Spec : String (1 .. 192) := [others => ' '];
      Len  : Natural range 0 .. 192 := 0;
   end record;
   type Recent_Host_Array is array (1 .. Max_Recent_Hosts) of Recent_Host_Entry;

   type Net_Phase is
     (Net_Disconnected,
      Net_Connecting_TCP,
      Net_SSH_Handshaking,
      Net_Connected,
      Net_Error);

   type Workspace_Layout is (WS_Vertical, WS_Horizontal, WS_Single);
   type Card_View_Mode is (Card_Term, Card_Split, Card_Files);
   type Card_Mode_Rects_Array is array (Card_View_Mode) of Rect;

   type Host_Tab;
   type Host_Tab_Access is access Host_Tab;

   type Host_Tab is limited record
      Used         : Boolean := False;
      View_Mode    : Card_View_Mode := Card_Split;
      Title        : String (1 .. 64) := [others => ' '];
      Title_Len   : Natural range 0 .. 64 := 0;
      Host        : String (1 .. 128) := [others => ' '];
      Host_Len    : Natural range 0 .. 128 := 0;
      Port        : Unsigned_16 := 22;
      User        : String (1 .. 64) := [others => ' '];
      User_Len    : Natural range 0 .. 64 := 0;
      Use_Tmux_CC : Boolean := False;
      Use_FIDO2   : Boolean := False;

      --  FIDO2 hardware security key signing state (SK_PIN wiped immediately
      --  after Op_FIDO2_Sign_SSH or on Close_Tab).
      SK_Pending_Sign   : Boolean := False;
      SK_Prompt_Painted : Boolean := False;
      SK_PIN            : String (1 .. HWKey_Protocol.Max_FIDO2_PIN_Len) := [others => ' '];
      SK_PIN_Len        : Natural range 0 .. HWKey_Protocol.Max_FIDO2_PIN_Len := 0;
      SK_RP_ID          : String (1 .. HWKey_Protocol.Max_FIDO2_RP_Len) := [others => ' '];
      SK_RP_Len         : Natural range 0 .. HWKey_Protocol.Max_FIDO2_RP_Len := 0;
      SK_Cred_ID        : HWKey_Protocol.Byte_256 := [others => 0];
      SK_Cred_ID_Len    : Natural range 0 .. HWKey_Protocol.Max_FIDO2_Cred_ID := 0;
      SK_Challenge      : HWKey_Protocol.Byte_32 := [others => 0];

      --  Zero-exposure vault SSH key (ssh-sign.app) secret name:
      Vault_Secret_Name : String (1 .. 64) := [others => ' '];
      Vault_Secret_Len  : Natural range 0 .. 64 := 0;

      Net         : Net_Phase := Net_Disconnected;
      Stream      : CuBit.Net_Channels.Stream;
      Stream_Buf  : Natural := 0;

      SSH              : SSH_Session.Session;
      SFTP             : CuSSH_SFTP_Client.Client;
      Tmux             : CuSSH_Tmux_CC.Parser;
      Tmux_Ch          : SSH_Session.Channel_Ref := SSH_Session.No_Channel;
      Tmux_Initialized   : Boolean := False;
      Tmux_Cur_Block     : Tmux_Block_Kind := Blk_Ignore;
      Tmux_Cap_Lines     : Natural := 0;
      Tmux_Cap_Blanks    : Natural := 0;
      Tmux_Found_Count   : Natural range 0 .. 2 := 0;
      Tmux_Found_IDs     : Tmux_Pane_ID_Pair := [others => -1];

      Pane_Count       : Natural range 0 .. 2 := 0;
      Active_Pane      : Positive range 1 .. 2 := 1;
      Panes            : Pane_Array := [others => null];
      Card_Rect        : Rect := (others => 0);
      Card_Hdr_Rect    : Rect := (others => 0);
      Card_Close_Rect  : Rect := (others => 0);
      Card_Mode_Rects  : Card_Mode_Rects_Array := [others => (others => 0)];
      Card_Body_Rect   : Rect := (others => 0);
      Files_Rect       : Rect := (others => 0);
      Split_Pane_Rects : CuBit.UI.Splits.Rect_Table := [others => (others => 0)];
      Split_Div_Rects  : CuBit.UI.Splits.Rect_Table := [others => (others => 0)];
      Term_Area_Rect   : Rect := (others => 0);
      Pane_Full_Rects  : Pane_Rect_Array := [others => (others => 0)];
      Pane_Hdr_Rects   : Pane_Rect_Array := [others => (others => 0)];
      Pane_Body_Rects  : Pane_Rect_Array := [others => (others => 0)];
      Pane_Foot_Rects  : Pane_Rect_Array := [others => (others => 0)];
      Pane_Close_Rects : Pane_Rect_Array := [others => (others => 0)];
      Split_Stacked    : Boolean := False;   --  False = Left|Right, True = Top/Bottom
      Pane_Split_Pos   : Natural := 0;       --  0 = auto 50/50 split
      Start_Dir        : String (1 .. 256) := [others => ' '];
      Start_Dir_Len    : Natural range 0 .. 256 := 0;
      Files_Pane           : CuSSH_SFTP_Pane.Pane_State;
      Files_On_Left        : Boolean := False;
      Last_Listed_Dir      : String (1 .. 1024) := [others => ' '];
      Last_Listed_Len      : Natural range 0 .. 1024 := 0;
      Enter_Refresh_Due_Ms : Unsigned_64 := 0;
      Last_SFTP_Refresh_Ms : Unsigned_64 := 0;
      Split_W              : CuBit.UI.Splits.Weights := [1 => 650, 2 => 350, others => 0];
   end record;
   type Tab_Array is array (Tab_Slot) of Host_Tab_Access;

   type Auth_Method_Choice is (Auth_Choice_Password, Auth_Choice_FIDO2, Auth_Choice_Vault_Key);

   type Connect_Field is
     (Field_Host, Field_Port, Field_User, Field_Tmux, Field_Submit, Field_Cancel);

   type Connect_Modal_State is record
      Open        : Boolean := False;
      Focus       : Connect_Field := Field_Host;
      Host_Ed     : CuBit.UI.Editor.Edit_State;
      Port_Ed     : CuBit.UI.Editor.Edit_State;
      User_Ed     : CuBit.UI.Editor.Edit_State;
      Use_Tmux    : Boolean := True;
      Dragging    : Boolean := False;
      Box_Rect    : Rect := (others => 0);
      Close_Rect  : Rect := (others => 0);
      Host_Rect   : Rect := (others => 0);
      Port_Rect   : Rect := (others => 0);
      User_Rect   : Rect := (others => 0);
      Tmux_Rect   : Rect := (others => 0);
      OK_Rect     : Rect := (others => 0);
      Cancel_Rect : Rect := (others => 0);
   end record;

   type Auth_Modal_Field is (Auth_Field_Mode, Auth_Field_Secret, Auth_Field_OK, Auth_Field_Cancel);

   type Auth_Modal_State is record
      Open            : Boolean := False;
      Target_Tab      : Natural range 0 .. Max_Tabs := 0;
      Focus           : Auth_Modal_Field := Auth_Field_Secret;
      Auth_Mode       : Auth_Method_Choice := Auth_Choice_Password;
      Allow_FIDO2     : Boolean := False;
      Allow_Vault_Key : Boolean := False;
      Allow_Password  : Boolean := False;
      Secret_Ed       : CuBit.UI.Editor.Edit_State;
      Dragging        : Boolean := False;
      Note            : String (1 .. 128) := [others => ' '];
      Note_Len        : Natural range 0 .. 128 := 0;
      Box_Rect        : Rect := (others => 0);
      Close_Rect      : Rect := (others => 0);
      Auth_FIDO2_Rect : Rect := (others => 0);
      Auth_Vault_Rect : Rect := (others => 0);
      Auth_Pass_Rect  : Rect := (others => 0);
      Secret_Rect     : Rect := (others => 0);
      OK_Rect         : Rect := (others => 0);
      Cancel_Rect     : Rect := (others => 0);
   end record;

   type Drag_Kind is (Drag_None, Drag_Card, Drag_Pane, Drag_Files_Pane, Drag_SFTP_File);

   type Upload_Target_Row is record
      Host_Tab  : Host_Tab_Access := null;
      Selected  : Boolean := True;
      Host_Lbl  : String (1 .. 96) := [others => ' '];
      Host_Len  : Natural range 0 .. 96 := 0;
      Dir_Path  : String (1 .. 512) := [others => ' '];
      Dir_Len   : Natural range 0 .. 512 := 0;
      Row_Rect  : Rect := (others => 0);
   end record;
   type Upload_Target_Array is array (1 .. Max_Tabs) of Upload_Target_Row;

   type Broadcast_Upload_Modal is record
      Open         : Boolean := False;
      From_Remote  : Boolean := False;
      Src_Tab      : Host_Tab_Access := null;
      Src_Path     : String (1 .. 1024) := [others => ' '];
      Src_Path_Len : Natural range 0 .. 1024 := 0;
      File_Name    : String (1 .. 256) := [others => ' '];
      File_Len     : Natural range 0 .. 256 := 0;
      Local_Ed     : CuBit.UI.Editor.Edit_State;
      Targets      : Upload_Target_Array;
      Target_Count : Natural range 0 .. Max_Tabs := 0;
      Box_Rect     : Rect := (others => 0);
      Close_Rect   : Rect := (others => 0);
      Local_Rect   : Rect := (others => 0);
      OK_Rect      : Rect := (others => 0);
      Cancel_Rect  : Rect := (others => 0);
   end record;

   type Relay_Target is record
      Dst_Tab  : Host_Tab_Access := null;
      Dst_Path : String (1 .. 1024) := [others => ' '];
      Dst_Len  : Natural range 0 .. 1024 := 0;
   end record;
   type Relay_Target_Array is array (1 .. Max_Tabs) of Relay_Target;
   type Relay_Buf_Access is access Byte_Seq;

   type App_State is limited record
      Width        : Natural := 1024;
      Height       : Natural := 680;

      Has_Net        : Boolean := False;
      Net_EP         : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Arena          : CuBit.Net_Channels.Arena;
      Arena_Ready    : Boolean := False;

      Has_HWKey      : Boolean := False;
      HWKey_EP       : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      HWKey_Loan     : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      HWKey_Loan_OK  : Boolean := False;
      FIDO2_Detected : Boolean := False;

      Has_Procmgr    : Boolean := False;
      Procmgr_EP     : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;

      Remote_Edit  : CuSSH_Remote_Edit.Manager;

      --  Outbox for main.adb to launch CuBit Text on a staged remote file
      Launch_Text_Pending : Boolean := False;
      Launch_Text_Path    : String (1 .. 256) := [others => ' '];
      Launch_Text_Len     : Natural range 0 .. 256 := 0;

      --  Outbox for main.adb to spawn a new independent CuSSH window
      Launch_Win_Pending  : Boolean := False;
      Launch_Win_Spec     : String (1 .. 256) := [others => ' '];
      Launch_Win_Len      : Natural range 0 .. 256 := 0;
      Launch_Win_CWD      : String (1 .. 256) := [others => ' '];
      Launch_Win_CWD_Len  : Natural range 0 .. 256 := 0;

      --  Drag-and-drop card/pane reorganization + cross-host SFTP file transfer state
      Drag_Mode           : Drag_Kind := Drag_None;
      Drag_Card_Slot      : Natural range 0 .. Max_Tabs := 0;
      Drag_Source         : Natural := 0;
      Drag_Start_X        : Natural := 0;
      Drag_Start_Y        : Natural := 0;
      Drag_Active         : Boolean := False;
      Drag_Src_Tab        : Host_Tab_Access := null;
      Drag_File_Path      : String (1 .. 1024) := [others => ' '];
      Drag_File_Path_Len  : Natural range 0 .. 1024 := 0;
      Drag_File_Name      : String (1 .. 256) := [others => ' '];
      Drag_File_Name_Len  : Natural range 0 .. 256 := 0;

      --  Zero-disk RAM-streamed 1-to-1 & Broadcast SFTP file copy relay
      Relay_Active        : Boolean := False;
      Relay_Downloading   : Boolean := False;
      Relay_Src_Tab       : Host_Tab_Access := null;
      Relay_Src_Path      : String (1 .. 1024) := [others => ' '];
      Relay_Src_Len       : Natural range 0 .. 1024 := 0;
      Relay_File_Name     : String (1 .. 256) := [others => ' '];
      Relay_File_Len      : Natural range 0 .. 256 := 0;
      Relay_Buf           : Relay_Buf_Access := null;
      Relay_Data_Len      : N32 := 0;
      Relay_Targets       : Relay_Target_Array;
      Relay_Target_Count  : Natural range 0 .. Max_Tabs := 0;
      Relay_Next_Idx      : Natural range 0 .. Max_Tabs := 0;
      Relay_In_Flight_Tab : Host_Tab_Access := null;
      Relay_Done_Count    : Natural := 0;

      --  Host Cards deck layout (Columns/Grid, Stacked Top-Bottom, Focus Active Card)
      WS_Layout           : Workspace_Layout := WS_Vertical;
      WS_Split_Pos        : Natural := 0;

      Tabs         : Tab_Array := [others => null];
      Tab_Count    : Natural range 0 .. Max_Tabs := 0;
      Active_Tab   : Natural range 0 .. Max_Tabs := 0;

      --  Left collapsible SFTP Files & Saved Hosts Drawer
      Recent_Hosts : Recent_Host_Array;
      Recent_Count : Natural range 0 .. Max_Recent_Hosts := 0;
      Drawer       : CuBit.UI.Drawers.Drawer_State;
      Drawer_List  : CuBit.UI.Drawers.Shortcut_List;
      Drawer_Sel   : CuBit.UI.Drawers.Row_Count := 0;
      Drawer_Hot   : CuBit.UI.Drawers.Row_Count := 0;

      --  Context popup menu + target path for right-click actions
      Popup_Model  : CuBit.UI.Popup_Menus.Model;
      Popup_State  : CuBit.UI.Popup_Menus.Popup_State;
      Ctx_Path     : String (1 .. 1024) := [others => ' '];
      Ctx_Path_Len : Natural range 0 .. 1024 := 0;
      Ctx_Is_Dir   : Boolean := False;

      --  Native Menu Bar (Connection / Edit / Panes / Files / View) & Tooltips
      Menu_Model   : CuBit.UI.Menus.Model;
      Menu_State   : CuBit.UI.Menus.Menu_State;
      Tips         : CuBit.UI.Tooltips.Tip_Table;
      Tip          : CuBit.UI.Tooltips.Tooltip;

      --  Connect / Auth / About / Broadcast Upload 3D modals
      Modal            : Connect_Modal_State;
      Auth_Modal       : Auth_Modal_State;
      Upload_Modal     : Broadcast_Upload_Modal;
      About_Open       : Boolean := False;
      About_Box_Rect   : Rect := (others => 0);
      About_Close_Rect : Rect := (others => 0);
      About_OK_Rect    : Rect := (others => 0);

      --  Cached layout rectangles for pointer hit-testing
      Menu_Rect           : Rect := (others => 0);
      Bar_Rect            : Rect := (others => 0);
      Drawer_Rect         : Rect := (others => 0);
      Edge_Rect           : Rect := (others => 0);
      Work_Rect           : Rect := (others => 0);
      Add_Card_Rect       : Rect := (others => 0);
      Status_Rect         : Rect := (others => 0);

      --  Pointer hover tracking
      Hover_X      : Natural := 0;
      Hover_Y      : Natural := 0;
      Hover_Valid  : Boolean := False;

      --  Status bar message
      Status_Text  : String (1 .. 160) := [others => ' '];
      Status_Len   : Natural range 0 .. 160 := 0;

      --  Clipboard outbox (main.adb publishes to CuBit.UI.Clipboard)
      Copy_Out     : String (1 .. 4096) := [others => ' '];
      Copy_Len     : Natural range 0 .. 4096 := 0;
      Copy_Pending : Boolean := False;
      Paste_Req    : Boolean := False;

      --  Monotonic clock snapshot + edit-poll throttle counter
      Now_Ms            : Unsigned_64 := 0;
      Last_Edit_Poll_Ms : Unsigned_64 := 0;
      Quit_Flag         : Boolean := False;
   end record;

   procedure Initialize
     (App         : in out App_State;
      Has_Net     : in     Boolean;
      Net_EP      : in     CuBit.Handles.Endpoint;
      Has_FS      : in     Boolean;
      FS_EP       : in     CuBit.Handles.Endpoint;
      Has_HWKey   : in     Boolean := False;
      HWKey_EP    : in     CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Has_Procmgr : in     Boolean := False;
      Procmgr_EP  : in     CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint);

   --  Open a session immediately from a command-line target spec
   --  ([term:][user@]host[:port]) and optional initial remote directory.
   procedure Open_From_Target_Arg
     (App       : in out App_State;
      Spec      : in     String;
      Start_Dir : in     String := "");

   procedure Shutdown (App : in out App_State);

   procedure Resize (App : in out App_State; W, H : Natural);

   --  Advance all active TCP streams, SSH sessions, SFTP transfers, tmux -CC
   --  events, and remote-edit save watches. Sets Dirty_Flag when repaint needed.
   procedure Pump
     (App        : in out App_State;
      Now_Ms     : in     Unsigned_64;
      Dirty_Flag : out    Boolean);

   --  Render the complete 3D-beveled CuBit.UI workstation.
   procedure Render
     (App      : in out App_State;
      C        : in     Canvas;
      UI       : in out CuBit.UI.State.UI_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Damage   : in     Rect);

   --  Input handlers
   procedure On_Key
     (App        : in out App_State;
      Key        : in     CuBit.Keys.Key;
      Codepoint  : in     Unsigned_32;
      Shift      : in     Boolean;
      Ctrl       : in     Boolean;
      Alt        : in     Boolean;
      Dirty_Flag : out    Boolean);

   procedure On_Key_Up
     (App        : in out App_State;
      Key        : in     CuBit.Keys.Key;
      Alt        : in     Boolean;
      Dirty_Flag : out    Boolean);

   procedure On_Text
     (App        : in out App_State;
      Codepoint  : in     Unsigned_32;
      Dirty_Flag : out    Boolean);

      --  Handle pointer input (buttons, tabs, drawer, SFTP table, splits, selection, popup).
      --  Consumes retained widget activations from Controls before custom hit-testing.
   procedure On_Pointer
     (App        : in out App_State;
      Controls   : in out CuBit.UI.Controls.Control_Map;
      Action     : in     CuBit.UI.Controls.Pointer_Action;
      X, Y       : in     Natural;
      Secondary  : in     Boolean;
      Dirty_Flag : out    Boolean);

   procedure On_Wheel
     (App        : in out App_State;
      Steps      : in     Integer;
      X, Y       : in     Natural;
      Dirty_Flag : out    Boolean);

   --  Deliver pasted clipboard text into the active terminal pane (or modal field).
   procedure Deliver_Paste
     (App        : in out App_State;
      Text       : in     String;
      Dirty_Flag : out    Boolean);

   function Any_Active_Session (App : App_State) return Boolean;

   function Next_Tooltip_Deadline (App : App_State) return Unsigned_64;

end CuSSH_View;
