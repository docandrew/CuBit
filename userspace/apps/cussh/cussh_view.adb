------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with CuBit.Foundation.Contracts.HWKey;
with CuBit.HWKey.Client;
with CuBit.Login_Helper_Client;
with CuBit.Login_Helper_Protocol;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Net_Channel_Layout;
with CuBit.Secure_Zero;
with CuBit.UI_Metrics;
with CuBit.UI.Icons;
with CuBit.UI.Keycaps;
with CuBit.UI.Menus;
with CuBit.UI.Tooltips;
with CuBit.UI.Widgets;
with SSH_SFTP;
with SSH_Wire;
with VT_Scanner;

package body CuSSH_View is

   package M       renames CuBit.UI_Metrics;
   package Ed      renames CuBit.UI.Editor;
   package Icons   renames CuBit.UI.Icons;
   package Keys    renames CuBit.Keys;
   package Keycaps renames CuBit.UI.Keycaps;
   package Menus   renames CuBit.UI.Menus;
   package Splits  renames CuBit.UI.Splits;
   package Drawers renames CuBit.UI.Drawers;
   package Popups  renames CuBit.UI.Popup_Menus;
   package Tips    renames CuBit.UI.Tooltips;
   package Widgets renames CuBit.UI.Widgets;
   package Term    renames CuBit.UI.Terminal;
   package NCL     renames CuBit.Net_Channel_Layout;
   package HP      renames HWKey_Protocol;
   package CH      renames CuBit.Foundation.Contracts.HWKey;
   package HWC     renames CuBit.HWKey.Client;
   package LHC     renames CuBit.Login_Helper_Client;
   package LHP     renames CuBit.Login_Helper_Protocol;

   use type HWC.Outcome_Kind;

   use type CuBit.UI.Controls.Pointer_Action;
   use type CuBit.UI.Controls.Control_ID;
   use type Ed.Sensitivity;
   use type LHP.Login_Outcome;
   use type SSH_Session.Event_Kind;
   use type SSH_Session.Session_Phase;
   use type SSH_Wire.KEX_Algo;
   use type SSH_Wire.Cipher_Algo;
   use type CuSSH_SFTP_Client.SFTP_Event_Kind;
   use type CuSSH_SFTP_Client.Dir_Array_Access;
   use type CuSSH_SFTP_Client.Transfer_Buf_Access;
   use type CuSSH_Tmux_CC.CC_Event_Kind;
   use type Keys.Key;

   type Edit_Buf_Access is access Byte_Seq;
   procedure Free_Edit_Buf  is new Ada.Unchecked_Deallocation (Byte_Seq, Edit_Buf_Access);
   procedure Free_Relay_Buf is new Ada.Unchecked_Deallocation (Byte_Seq, Relay_Buf_Access);

   procedure Free_Pane is new Ada.Unchecked_Deallocation (Pane_State, Pane_Access);
   procedure Free_Tab  is new Ada.Unchecked_Deallocation (Host_Tab, Host_Tab_Access);

   --  Stable, strictly non-overlapping Control_IDs for CuBit.UI widgets
   ID_TOOL_CONNECT  : constant CuBit.UI.Controls.Control_ID := 10;
   ID_TOOL_NEW_WIN  : constant CuBit.UI.Controls.Control_ID := 11;
   ID_TOOL_POPOUT   : constant CuBit.UI.Controls.Control_ID := 12;
   ID_TOOL_SPLIT_R  : constant CuBit.UI.Controls.Control_ID := 13;
   ID_TOOL_SPLIT_D  : constant CuBit.UI.Controls.Control_ID := 14;
   ID_TOOL_SWAP     : constant CuBit.UI.Controls.Control_ID := 15;
   ID_TOOL_HOSTS    : constant CuBit.UI.Controls.Control_ID := 16;
   ID_TOOL_FILES    : constant CuBit.UI.Controls.Control_ID := 17;
   ID_TOOL_REFRESH  : constant CuBit.UI.Controls.Control_ID := 18;
   ID_TOOL_ABOUT    : constant CuBit.UI.Controls.Control_ID := 19;
   ID_DRAWER_EDGE   : constant CuBit.UI.Controls.Control_ID := 20;
   ID_DRAWER_LIST   : constant CuBit.UI.Controls.Control_ID := 21;
   ID_TOOL_WS_V     : constant CuBit.UI.Controls.Control_ID := 22;
   ID_TOOL_WS_H     : constant CuBit.UI.Controls.Control_ID := 23;
   ID_WS_SPLIT      : constant CuBit.UI.Controls.Control_ID := 25;
   ID_TOOL_BCAST_UP : constant CuBit.UI.Controls.Control_ID := 26;
   ID_ADD_CARD      : constant CuBit.UI.Controls.Control_ID := 27;
   ID_SPLIT_BASE    : constant CuBit.UI.Controls.Control_ID := 30;  --  reserves 30 .. 37
   ID_PANE_SPLIT    : constant CuBit.UI.Controls.Control_ID := 38;
   ID_SPLIT_BASE_2  : constant CuBit.UI.Controls.Control_ID := 40;  --  reserves 40 .. 47
   ID_PANE_SPLIT_2  : constant CuBit.UI.Controls.Control_ID := 48;
   ID_MOD_HOST      : constant CuBit.UI.Controls.Control_ID := 50;
   ID_MOD_PORT      : constant CuBit.UI.Controls.Control_ID := 51;
   ID_MOD_USER      : constant CuBit.UI.Controls.Control_ID := 52;
   ID_MOD_TMUX      : constant CuBit.UI.Controls.Control_ID := 54;
   ID_MOD_OK        : constant CuBit.UI.Controls.Control_ID := 55;
   ID_MOD_CANCEL    : constant CuBit.UI.Controls.Control_ID := 56;
   ID_MOD_SHIELD    : constant CuBit.UI.Controls.Control_ID := 57;
   ID_AUTH_SECRET   : constant CuBit.UI.Controls.Control_ID := 60;
   ID_AUTH_FIDO2    : constant CuBit.UI.Controls.Control_ID := 61;
   ID_AUTH_PASS     : constant CuBit.UI.Controls.Control_ID := 62;
   ID_AUTH_OK       : constant CuBit.UI.Controls.Control_ID := 63;
   ID_AUTH_CANCEL   : constant CuBit.UI.Controls.Control_ID := 64;
   ID_AUTH_SHIELD   : constant CuBit.UI.Controls.Control_ID := 65;
   ID_AUTH_VAULT    : constant CuBit.UI.Controls.Control_ID := 72;
   ID_ABOUT_SHIELD  : constant CuBit.UI.Controls.Control_ID := 66;
   ID_ABOUT_OK      : constant CuBit.UI.Controls.Control_ID := 67;
   ID_UP_SHIELD     : constant CuBit.UI.Controls.Control_ID := 68;
   ID_UP_LOCAL      : constant CuBit.UI.Controls.Control_ID := 69;
   ID_UP_OK         : constant CuBit.UI.Controls.Control_ID := 70;
   ID_UP_CANCEL     : constant CuBit.UI.Controls.Control_ID := 71;
   ID_SFTP_HDR      : constant CuBit.UI.Controls.Control_ID := 80;  --  reserves 80 .. 95
   ID_SFTP_HDR_2    : constant CuBit.UI.Controls.Control_ID := 100; --  reserves 100 .. 115
   ID_SPLIT_BASE_3  : constant CuBit.UI.Controls.Control_ID := 120; --  reserves 120 .. 127
   ID_PANE_SPLIT_3  : constant CuBit.UI.Controls.Control_ID := 128;
   ID_SPLIT_BASE_4  : constant CuBit.UI.Controls.Control_ID := 130; --  reserves 130 .. 137
   ID_PANE_SPLIT_4  : constant CuBit.UI.Controls.Control_ID := 138;
   ID_SFTP_HDR_3    : constant CuBit.UI.Controls.Control_ID := 140; --  reserves 140 .. 155
   ID_SFTP_HDR_4    : constant CuBit.UI.Controls.Control_ID := 160; --  reserves 160 .. 175
   ID_MENU_BASE     : constant Menus.ID_Base := 200;                --  reserves 200 .. 272
   ID_POPUP_BASE    : constant CuBit.UI.Controls.Control_ID := 300; --  reserves 300 .. 364

   Max_Visible_Cards : constant := 4;
   Card_Header_Height : constant Natural := 28;

   --  Menu Bar command IDs
   MCMD_NEW_CONN      : constant Natural := 1;
   MCMD_NEW_WIN       : constant Natural := 2;
   MCMD_POPOUT        : constant Natural := 3;
   MCMD_CLOSE_TAB     : constant Natural := 4;
   MCMD_ABOUT         : constant Natural := 5;
   MCMD_QUIT          : constant Natural := 6;
   MCMD_COPY          : constant Natural := 7;
   MCMD_PASTE         : constant Natural := 8;
   MCMD_CLEAR         : constant Natural := 9;
   MCMD_SPLIT_R       : constant Natural := 10;
   MCMD_SPLIT_D       : constant Natural := 11;
   MCMD_SWAP_PANES    : constant Natural := 12;
   MCMD_TOGGLE_ORIENT : constant Natural := 13;
   MCMD_CLOSE_PANE    : constant Natural := 14;
   MCMD_TOGGLE_FILES  : constant Natural := 15;
   MCMD_FOLLOW_CWD    : constant Natural := 16;
   MCMD_DOCK_LEFT     : constant Natural := 17;
   MCMD_REFRESH_FILES : constant Natural := 18;
   MCMD_PARENT_DIR    : constant Natural := 19;
   MCMD_TOGGLE_HOSTS  : constant Natural := 20;
   MCMD_WS_SINGLE     : constant Natural := 22;
   MCMD_WS_VERTICAL   : constant Natural := 23;
   MCMD_WS_HORIZONTAL : constant Natural := 24;
   MCMD_BROADCAST_UP  : constant Natural := 26;

   --  Static menu bar labels (zero allocation for CuBit.UI.Menus.Text)
   MT_Conn    : aliased constant String := "Connection";
   MT_Edit    : aliased constant String := "Edit";
   MT_Panes   : aliased constant String := "Panes";
   MT_Files   : aliased constant String := "Files";
   MT_View    : aliased constant String := "View";
   MI_NewConn : aliased constant String := "New Host Card...";
   MI_NewWin  : aliased constant String := "New Window";
   MI_PopOut  : aliased constant String := "Pop Out Active Terminal";
   MI_ClsTab  : aliased constant String := "Close Host Card";
   MI_About   : aliased constant String := "About / Security Info...";
   MI_Quit    : aliased constant String := "Quit";
   MI_Copy    : aliased constant String := "Copy";
   MI_Paste   : aliased constant String := "Paste";
   MI_Clear   : aliased constant String := "Clear Terminal";
   MI_SplitR  : aliased constant String := "Split Right";
   MI_SplitD  : aliased constant String := "Split Down";
   MI_Swap    : aliased constant String := "Swap Panes";
   MI_Orient  : aliased constant String := "Toggle Split Orientation";
   MI_ClsPane : aliased constant String := "Close Active Pane";
   MI_ShFiles : aliased constant String := "Show Session Files";
   MI_Follow  : aliased constant String := "Follow Active Terminal CWD";
   MI_DockL   : aliased constant String := "Dock Files on Left";
   MI_RefFil  : aliased constant String := "Refresh Files";
   MI_Parent  : aliased constant String := "Parent Directory";
   MI_ShHosts : aliased constant String := "Show Connections Sidebar";
   MI_WS1     : aliased constant String := "Focus Active Card (Zoom)";
   MI_WSV     : aliased constant String := "Side-by-Side / Grid Cards";
   MI_WSH     : aliased constant String := "Stack Cards Top / Bottom";
   MI_BcastUp : aliased constant String := "Upload to Multiple Hosts...";

   --  Shared shortcut chords (used by menus, tooltips, and key handlers)
   Chord_Connect : constant Keys.Chord :=
     (Pressed => Keys.N, Modifiers => [Keys.Ctrl | Keys.Shift => True, others => False]);
   Chord_Close_Tab : constant Keys.Chord :=
     (Pressed => Keys.W, Modifiers => [Keys.Ctrl => True, others => False]);
   Chord_Quit : constant Keys.Chord :=
     (Pressed => Keys.Q, Modifiers => [Keys.Ctrl => True, others => False]);
   Chord_Copy : constant Keys.Chord :=
     (Pressed => Keys.C, Modifiers => [Keys.Ctrl | Keys.Shift => True, others => False]);
   Chord_Paste : constant Keys.Chord :=
     (Pressed => Keys.V, Modifiers => [Keys.Ctrl | Keys.Shift => True, others => False]);
   Chord_Clear : constant Keys.Chord :=
     (Pressed => Keys.L, Modifiers => [Keys.Ctrl => True, others => False]);
   Chord_Split_R : constant Keys.Chord :=
     (Pressed => Keys.T, Modifiers => [Keys.Ctrl | Keys.Shift => True, others => False]);
   Chord_Split_D : constant Keys.Chord :=
     (Pressed => Keys.D, Modifiers => [Keys.Ctrl | Keys.Shift => True, others => False]);
   Chord_Files : constant Keys.Chord :=
     (Pressed => Keys.B, Modifiers => [Keys.Ctrl => True, others => False]);
   Chord_Refresh : constant Keys.Chord :=
     (Pressed => Keys.F5, Modifiers => Keys.No_Modifiers);

   --  Context menu command IDs
   CMD_COPY          : constant Popups.Command := 1;
   CMD_PASTE         : constant Popups.Command := 2;
   CMD_SPLIT_HERE    : constant Popups.Command := 3;
   CMD_EDIT_REMOTE   : constant Popups.Command := 4;
   CMD_DOWNLOAD_FILE : constant Popups.Command := 5;
   CMD_BROWSE_DIR    : constant Popups.Command := 6;
   CMD_TERM_IN_DIR   : constant Popups.Command := 7;
   CMD_REFRESH_SFTP  : constant Popups.Command := 8;
   CMD_POPOUT_WIN    : constant Popups.Command := 9;
   CMD_SPLIT_DOWN    : constant Popups.Command := 10;
   CMD_BROADCAST_UP  : constant Popups.Command := 11;

   --  Left Connections drawer row value encodings
   VAL_QUICK_QEMU  : constant Natural := 10_000;
   VAL_QUICK_NEW   : constant Natural := 10_001;
   VAL_RECENT_BASE : constant Natural := 20_001;
   VAL_ACTIVE_BASE : constant Natural := 30_001;

   Toolbar_Height     : constant Natural := M.Control_Height + 6;
   Status_Height      : constant Natural := M.Row_Height + 6;
   Pane_Header_Height : constant Natural := 24;
   Pane_Footer_Height : constant Natural := 20;
   Ring_Size          : constant := 32_768;

   procedure Set_Status (App : in out App_State; Msg : String) is
      N : constant Natural := Natural'Min (Msg'Length, App.Status_Text'Length);
   begin
      App.Status_Text := [others => ' '];
      App.Status_Text (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
      App.Status_Len := N;
   end Set_Status;

   procedure Set_Auth_Note (App : in out App_State; Msg : String) is
      N : constant Natural := Natural'Min (Msg'Length, App.Auth_Modal.Note'Length);
   begin
      App.Auth_Modal.Note := [others => ' '];
      if N > 0 then
         App.Auth_Modal.Note (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
      end if;
      App.Auth_Modal.Note_Len := N;
   end Set_Auth_Note;

   procedure Wipe_Tab_SK_PIN (T : Host_Tab_Access) is
   begin
      if T /= null then
         T.SK_PIN := [others => ' '];
         T.SK_PIN_Len := 0;
         pragma Inspection_Point (T);
      end if;
   end Wipe_Tab_SK_PIN;

   procedure Refresh_HWKey_Status (App : in out App_State) is
      Flags, Gen, Auth, Removals : Unsigned_64 := 0;
      Outcome : HWC.Call_Outcome;
   begin
      App.FIDO2_Detected := False;
      if not App.Has_HWKey or else not CuBit.Handles.Valid (App.HWKey_EP) then
         return;
      end if;
      HWC.Get_Status
        (Target      => App.HWKey_EP,
         Flags       => Flags,
         Generation  => Gen,
         Auth_Info   => Auth,
         Removals    => Removals,
         Outcome     => Outcome,
         Deadline_Ms => 150);
      pragma Unreferenced (Gen, Auth, Removals);
      if HWC.Succeeded (Outcome) then
         App.FIDO2_Detected :=
           (Flags and (HP.Flag_FIDO2_Present or HP.Flag_FIDO2_Ready))
             = (HP.Flag_FIDO2_Present or HP.Flag_FIDO2_Ready);
      end if;
   end Refresh_HWKey_Status;

   procedure Open_Connect_Modal
     (App   : in out App_State;
      Focus : Connect_Field := Field_Host)
   is
   begin
      Refresh_HWKey_Status (App);
      App.Modal.Open := True;
      App.Modal.Focus := Focus;
   end Open_Connect_Modal;

   procedure Open_Auth_Modal
     (App   : in out App_State;
      Slot  : Tab_Slot;
      Note  : String := "")
   is
      T : constant Host_Tab_Access := App.Tabs (Slot);
      Has_PK, Has_PW : Boolean := False;
   begin
      if T = null then
         return;
      end if;
      Refresh_HWKey_Status (App);
      Has_PK := SSH_Session.Server_Accepts_Method (T.SSH, "publickey");
      Has_PW := SSH_Session.Server_Accepts_Method (T.SSH, "password")
        or else SSH_Session.Server_Accepts_Method (T.SSH, "keyboard-interactive");
      if not Has_PK and then not Has_PW then
         Has_PW := True;
      end if;
      Ed.Wipe (App.Auth_Modal.Secret_Ed);
      App.Auth_Modal.Target_Tab := Slot;
      App.Auth_Modal.Allow_FIDO2 := Has_PK;
      App.Auth_Modal.Allow_Vault_Key := Has_PK and then App.Has_Procmgr;
      App.Auth_Modal.Allow_Password := Has_PW;
      if Has_PK and then App.FIDO2_Detected then
         App.Auth_Modal.Auth_Mode := Auth_Choice_FIDO2;
      elsif Has_PK and then App.Auth_Modal.Allow_Vault_Key and then not Has_PW then
         App.Auth_Modal.Auth_Mode := Auth_Choice_Vault_Key;
      elsif Has_PK and then not Has_PW then
         App.Auth_Modal.Auth_Mode := Auth_Choice_FIDO2;
      else
         App.Auth_Modal.Auth_Mode := Auth_Choice_Password;
      end if;
      App.Auth_Modal.Focus := Auth_Field_Secret;
      App.Auth_Modal.Dragging := False;
      Set_Auth_Note (App, Note);
      App.Auth_Modal.Open := True;
   end Open_Auth_Modal;

   procedure HWKey_List_SSH_Keys
     (App          : in out App_State;
      PIN          : in     String;
      Keys_Out     : out    HP.SSH_Key_Wire_List;
      Key_Count    : out    Natural;
      Retries_Left : out    Natural;
      Status_Code  : out    Unsigned_64)
   is
      Reply_W : CuBit.Messages.MessageWords;
      Outcome : HWC.Call_Outcome;
   begin
      Keys_Out := [others => (others => <>)];
      Key_Count := 0;
      Retries_Left := 0;
      Status_Code := HP.FIDO2_No_Key;
      if not App.Has_HWKey or else not CuBit.Handles.Valid (App.HWKey_EP)
        or else not App.HWKey_Loan_OK
      then
         return;
      end if;
      if PIN'Length < 4 or else PIN'Length > HP.Max_FIDO2_PIN_Len then
         Status_Code := HP.FIDO2_Bad_PIN;
         return;
      end if;
      CuBit.Secure_Zero.Wipe_Span
        (App.HWKey_Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (App.HWKey_Loan)));
      declare
         Loan_PIN : String (1 .. PIN'Length)
           with Import, Address => App.HWKey_Loan.Base;
      begin
         Loan_PIN := PIN;
      end;
      HWC.Call_Contract
        (Target      => App.HWKey_EP,
         Op          => CH.Op_FIDO2_List_Keys,
         Words       => [0 => Unsigned_64 (PIN'Length), others => 0],
         Word_Count  => 1,
         Loan        => App.HWKey_Loan,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => 15_000,
         Wipe_After  => False);
      if Outcome.Kind /= HWC.Done then
         CuBit.Secure_Zero.Wipe_Span
           (App.HWKey_Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (App.HWKey_Loan)));
         Status_Code := HP.FIDO2_Transport_Err;
         return;
      end if;
      Status_Code := Reply_W (0);
      Key_Count := Natural (Unsigned_64'Min (Reply_W (1), Unsigned_64 (HP.Max_FIDO2_SSH_Keys)));
      Retries_Left := Natural (Unsigned_64'Min (Reply_W (2), 99));
      if Status_Code = HP.FIDO2_OK and then Key_Count > 0 then
         declare
            Wire : HP.SSH_Key_Wire_List with Import, Address => App.HWKey_Loan.Base;
         begin
            Keys_Out := Wire;
         end;
      end if;
      CuBit.Secure_Zero.Wipe_Span
        (App.HWKey_Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (App.HWKey_Loan)));
   end HWKey_List_SSH_Keys;

   procedure HWKey_Sign_SSH
     (App          : in out App_State;
      PIN          : in     String;
      RP_ID        : in     String;
      Challenge    : in     HP.Byte_32;
      Cred_ID      : in     HP.Byte_256;
      Cred_ID_Len  : in     Natural;
      Sig_Out      : out    HP.Byte_64;
      Flags_Out    : out    Unsigned_8;
      Counter_Out  : out    Unsigned_32;
      Retries_Left : out    Natural;
      Status_Code  : out    Unsigned_64)
   is
      Reply_W : CuBit.Messages.MessageWords;
      Outcome : HWC.Call_Outcome;
   begin
      Sig_Out := [others => 0];
      Flags_Out := 0;
      Counter_Out := 0;
      Retries_Left := 0;
      Status_Code := HP.FIDO2_No_Key;
      if not App.Has_HWKey or else not CuBit.Handles.Valid (App.HWKey_EP)
        or else not App.HWKey_Loan_OK
        or else PIN'Length < 4 or else PIN'Length > HP.Max_FIDO2_PIN_Len
        or else RP_ID'Length = 0 or else RP_ID'Length > HP.Max_FIDO2_RP_Len
        or else Cred_ID_Len = 0 or else Cred_ID_Len > HP.Max_FIDO2_Cred_ID
      then
         return;
      end if;
      CuBit.Secure_Zero.Wipe_Span
        (App.HWKey_Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (App.HWKey_Loan)));
      declare
         Wire : HP.SSH_Sign_Wire_Buffer with Import, Address => App.HWKey_Loan.Base;
      begin
         Wire.RP_Len := Unsigned_16 (RP_ID'Length);
         Wire.RP_ID := [others => ' '];
         Wire.RP_ID (1 .. RP_ID'Length) := RP_ID;
         Wire.PIN := [others => ' '];
         Wire.PIN (1 .. PIN'Length) := PIN;
         Wire.Challenge := Challenge;
         Wire.Cred_ID := Cred_ID;
         Wire.Signature := [others => 0];
      end;
      --  Allow generous 35 seconds for physical YubiKey touch.
      HWC.Call_Contract
        (Target      => App.HWKey_EP,
         Op          => CH.Op_FIDO2_Sign_SSH,
         Words       =>
           [0 => Unsigned_64 (PIN'Length),
            1 => Unsigned_64 (Cred_ID_Len),
            others => 0],
         Word_Count  => 2,
         Loan        => App.HWKey_Loan,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => 35_000,
         Wipe_After  => False);
      if Outcome.Kind = HWC.Done then
         Status_Code := Reply_W (0);
         if Status_Code = HP.FIDO2_OK then
            declare
               Wire : HP.SSH_Sign_Wire_Buffer with Import, Address => App.HWKey_Loan.Base;
            begin
               Sig_Out := Wire.Signature;
            end;
            Flags_Out := Unsigned_8 (Reply_W (1) and 16#FF#);
            Counter_Out := Unsigned_32 (Reply_W (2) and 16#FFFF_FFFF#);
         else
            Retries_Left := Natural (Unsigned_64'Min (Reply_W (1), 99));
         end if;
      else
         Status_Code := HP.FIDO2_Transport_Err;
      end if;
      CuBit.Secure_Zero.Wipe_Span
        (App.HWKey_Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (App.HWKey_Loan)));
   end HWKey_Sign_SSH;

   function FIDO2_Error_Text (St : Unsigned_64; Retries : Natural) return String is
   begin
      if St = HP.FIDO2_Bad_PIN then
         if Retries > 0 then
            declare
               R_Img : constant String := Natural'Image (Retries);
            begin
               return "Incorrect FIDO2 PIN (" & R_Img (R_Img'First + 1 .. R_Img'Last) & " tries left)";
            end;
         else
            return "Incorrect FIDO2 PIN";
         end if;
      elsif St = HP.FIDO2_PIN_Blocked then
         return "Security key PIN blocked — replug key";
      elsif St = HP.FIDO2_PIN_Not_Set then
         return "No FIDO2 PIN set on security key";
      elsif St = HP.FIDO2_No_Key then
         return "No FIDO2 security key detected — plug in key";
      elsif St = HP.FIDO2_No_Credentials then
         return "No resident 'ssh:' Ed25519 key found on security key";
      elsif St = HP.FIDO2_Touch_Timeout then
         return "Touch timed out — retry and tap your security key";
      else
         return "Security key error — check key and retry";
      end if;
   end FIDO2_Error_Text;

   function Session_Of (T : Host_Tab_Access) return Host_Tab_Access is
   begin
      return T;
   end Session_Of;

   procedure Rebuild_Drawer_List (App : in out App_State);

   procedure Swap_Cards (App : in out App_State; A, B : Tab_Slot) is
      Tmp : Host_Tab_Access;
   begin
      if A = B or else A > App.Tab_Count or else B > App.Tab_Count then
         return;
      end if;
      Tmp := App.Tabs (A);
      App.Tabs (A) := App.Tabs (B);
      App.Tabs (B) := Tmp;
      if App.Active_Tab = A then
         App.Active_Tab := B;
      elsif App.Active_Tab = B then
         App.Active_Tab := A;
      end if;
      if App.Auth_Modal.Open then
         if App.Auth_Modal.Target_Tab = A then
            App.Auth_Modal.Target_Tab := B;
         elsif App.Auth_Modal.Target_Tab = B then
            App.Auth_Modal.Target_Tab := A;
         end if;
      end if;
      Rebuild_Drawer_List (App);
   end Swap_Cards;

   procedure Select_Tab (App : in out App_State; Slot : Tab_Slot) is
   begin
      if Slot <= App.Tab_Count and then App.Tabs (Slot) /= null then
         if Slot > Max_Visible_Cards and then App.WS_Layout /= WS_Single then
            Swap_Cards (App, Max_Visible_Cards, Slot);
            App.Active_Tab := Max_Visible_Cards;
         else
            App.Active_Tab := Slot;
         end if;
      end if;
   end Select_Tab;

   function Is_Card_Visible (App : App_State; Slot : Tab_Slot) return Boolean is
   begin
      if Slot > App.Tab_Count or else App.Tabs (Slot) = null then
         return False;
      end if;
      if App.WS_Layout = WS_Single then
         return Slot = App.Active_Tab;
      end if;
      return Slot <= Max_Visible_Cards;
   end Is_Card_Visible;

   function Active_Tab_Ptr (App : App_State) return Host_Tab_Access is
   begin
      if App.Active_Tab in Tab_Slot then
         return App.Tabs (App.Active_Tab);
      end if;
      return null;
   end Active_Tab_Ptr;

   function Active_Session_Ptr (App : App_State) return Host_Tab_Access is
   begin
      return Session_Of (Active_Tab_Ptr (App));
   end Active_Session_Ptr;

   function Active_Pane_Ptr (T : Host_Tab_Access) return Pane_Access is
   begin
      if T /= null and then T.Pane_Count >= 1 and then T.Active_Pane <= T.Pane_Count then
         return T.Panes (T.Active_Pane);
      end if;
      return null;
   end Active_Pane_Ptr;

   function Contains (R : Rect; X, Y : Natural) return Boolean is
   begin
      return R.w > 0 and then R.h > 0
        and then X >= R.x and then X < R.x + R.w
        and then Y >= R.y and then Y < R.y + R.h;
   end Contains;

   procedure Parse_Target_Spec
     (Spec     : in  String;
      Host_Out : out String;
      Host_Len : out Natural;
      Port_Out : out Unsigned_16;
      User_Out : out String;
      User_Len : out Natural;
      OK       : out Boolean)
   is
      At_Pos    : Natural := 0;
      Colon_Pos : Natural := 0;
      Host_First, Host_Last : Natural;
      Port_Num  : Natural := 22;
   begin
      Host_Out := [others => ' '];
      Host_Len := 0;
      Port_Out := 22;
      User_Out := [others => ' '];
      User_Len := 0;
      OK := False;
      if Spec'Length = 0 then
         return;
      end if;
      for I in Spec'Range loop
         if Spec (I) = '@' and then At_Pos = 0 then
            At_Pos := I;
         elsif Spec (I) = ':' then
            Colon_Pos := I;
         end if;
      end loop;
      if Colon_Pos > 0 and then At_Pos > 0 and then Colon_Pos < At_Pos then
         Colon_Pos := 0;
      end if;

      if At_Pos > Spec'First then
         declare
            U : constant String := Spec (Spec'First .. At_Pos - 1);
            N : constant Natural := Natural'Min (U'Length, User_Out'Length);
         begin
            User_Out (User_Out'First .. User_Out'First + N - 1) := U (U'First .. U'First + N - 1);
            User_Len := N;
         end;
         Host_First := At_Pos + 1;
      else
         User_Out (User_Out'First .. User_Out'First + 2) := "doc";
         User_Len := 3;
         Host_First := Spec'First;
      end if;

      if Colon_Pos > Host_First and then Colon_Pos < Spec'Last then
         Host_Last := Colon_Pos - 1;
         Port_Num := 0;
         for I in Colon_Pos + 1 .. Spec'Last loop
            if Spec (I) in '0' .. '9' then
               Port_Num := Port_Num * 10 + (Character'Pos (Spec (I)) - Character'Pos ('0'));
               exit when Port_Num > 65_535;
            end if;
         end loop;
         if Port_Num = 0 or else Port_Num > 65_535 then
            Port_Num := 22;
         end if;
      else
         Host_Last := Spec'Last;
      end if;

      if Host_First > Host_Last then
         return;
      end if;

      declare
         H : constant String := Spec (Host_First .. Host_Last);
         N : constant Natural := Natural'Min (H'Length, Host_Out'Length);
      begin
         Host_Out (Host_Out'First .. Host_Out'First + N - 1) := H (H'First .. H'First + N - 1);
         Host_Len := N;
      end;
      Port_Out := Unsigned_16 (Port_Num);
      OK := Host_Len > 0 and then User_Len > 0;
   end Parse_Target_Spec;

   procedure Rebuild_Drawer_List (App : in out App_State) is
   begin
      Drawers.Clear (App.Drawer_List);
      Drawers.Add_Section (App.Drawer_List, "CONNECTIONS");
      Drawers.Add_Shortcut (App.Drawer_List, "New SSH Connection...", Icons.Network, VAL_QUICK_NEW);
      for I in 1 .. App.Recent_Count loop
         if App.Recent_Hosts (I).Len > 0 then
            Drawers.Add_Shortcut
              (App.Drawer_List,
               App.Recent_Hosts (I).Spec (1 .. App.Recent_Hosts (I).Len),
               Icons.Network, VAL_RECENT_BASE + I - 1);
         end if;
      end loop;
      Drawers.Add_Shortcut (App.Drawer_List, "QEMU Host (10.0.2.2)", Icons.Drive, VAL_QUICK_QEMU);

      if App.Tab_Count > 0 then
         Drawers.Add_Section (App.Drawer_List, "ACTIVE SESSIONS");
         for I in 1 .. App.Tab_Count loop
            if App.Tabs (I) /= null then
               Drawers.Add_Shortcut
                 (App.Drawer_List,
                  App.Tabs (I).Title (1 .. App.Tabs (I).Title_Len),
                  Icons.Drive, VAL_ACTIVE_BASE + I - 1,
                  Pinned => (I = App.Active_Tab));
            end if;
         end loop;
      end if;
   end Rebuild_Drawer_List;

   procedure Load_Recent_Hosts (App : in out App_State) is
      Buf : String (1 .. 1536) := [others => ' '];
      Len : Natural := 0;
      OK  : Boolean := False;
      Pos : Positive := 1;
   begin
      App.Recent_Count := 0;
      CuSSH_Remote_Edit.Load_Recent_Hosts (App.Remote_Edit, Buf, Len, OK);
      if not OK or else Len = 0 then
         return;
      end if;
      while Pos <= Len and then App.Recent_Count < Max_Recent_Hosts loop
         declare
            Line_Start : constant Positive := Pos;
            Line_End   : Natural := Pos - 1;
         begin
            while Pos <= Len and then Buf (Pos) /= ASCII.LF and then Buf (Pos) /= ASCII.CR loop
               Line_End := Pos;
               Pos := Pos + 1;
            end loop;
            while Pos <= Len and then (Buf (Pos) = ASCII.LF or else Buf (Pos) = ASCII.CR) loop
               Pos := Pos + 1;
            end loop;
            if Line_End >= Line_Start then
               declare
                  S : constant String := Buf (Line_Start .. Line_End);
                  N : constant Natural := Natural'Min (S'Length, App.Recent_Hosts (1).Spec'Length);
               begin
                  if N > 0 then
                     App.Recent_Count := App.Recent_Count + 1;
                     App.Recent_Hosts (App.Recent_Count).Spec := [others => ' '];
                     App.Recent_Hosts (App.Recent_Count).Spec (1 .. N) := S (S'First .. S'First + N - 1);
                     App.Recent_Hosts (App.Recent_Count).Len := N;
                  end if;
               end;
            end if;
         end;
      end loop;
   end Load_Recent_Hosts;

   procedure Record_Recent_Host (App : in out App_State; Spec : String) is
      N     : constant Natural := Natural'Min (Spec'Length, App.Recent_Hosts (1).Spec'Length);
      Match : Natural := 0;
      Out_S : String (1 .. 1536) := [others => ' '];
      Out_L : Natural := 0;
      OK    : Boolean;
   begin
      if N = 0 then
         return;
      end if;
      declare
         Clean : constant String := Spec (Spec'First .. Spec'First + N - 1);
      begin
         for I in 1 .. App.Recent_Count loop
            if App.Recent_Hosts (I).Len = N
              and then App.Recent_Hosts (I).Spec (1 .. N) = Clean
            then
               Match := I;
               exit;
            end if;
         end loop;

         if Match = 0 then
            if App.Recent_Count < Max_Recent_Hosts then
               App.Recent_Count := App.Recent_Count + 1;
            end if;
            Match := App.Recent_Count;
         end if;

         for I in reverse 2 .. Match loop
            App.Recent_Hosts (I) := App.Recent_Hosts (I - 1);
         end loop;
         App.Recent_Hosts (1).Spec := [others => ' '];
         App.Recent_Hosts (1).Spec (1 .. N) := Clean;
         App.Recent_Hosts (1).Len := N;
      end;

      for I in 1 .. App.Recent_Count loop
         declare
            L : constant Natural := App.Recent_Hosts (I).Len;
         begin
            if L > 0 and then Out_L + L + 1 <= Out_S'Length then
               Out_S (Out_L + 1 .. Out_L + L) := App.Recent_Hosts (I).Spec (1 .. L);
               Out_L := Out_L + L + 1;
               Out_S (Out_L) := ASCII.LF;
            end if;
         end;
      end loop;
      if Out_L > 0 then
         CuSSH_Remote_Edit.Save_Recent_Hosts (App.Remote_Edit, Out_S (1 .. Out_L), OK);
      end if;
      Rebuild_Drawer_List (App);
   end Record_Recent_Host;

   procedure Write_Local_Banner (P : Pane_Access; Text : String) is
   begin
      if P = null or else Text'Length = 0 then
         return;
      end if;
      VT_Screen.Write_String (P.Screen, Text);
   end Write_Local_Banner;

   function Crypto_Badge_Text (T : Host_Tab_Access) return String is
   begin
      if T = null or else T.Net /= Net_Connected then
         return "";
      end if;
      declare
         KEX_Str : constant String :=
           (case T.SSH.Negotiated.KEX is
               when SSH_Wire.KEX_MLKEM768_P256_SHA256 => "ML-KEM-768+P256",
               when SSH_Wire.KEX_ECDH_P384_SHA384     => "ECDH-P384",
               when SSH_Wire.KEX_ECDH_P256_SHA256     => "ECDH-P256",
               when SSH_Wire.KEX_None                 => "?");
         Ciph_Str : constant String :=
           (case T.SSH.Negotiated.Cipher_C2S is
               when SSH_Wire.Cipher_AES256_GCM => "AES-256-GCM",
               when SSH_Wire.Cipher_AES128_GCM => "AES-128-GCM",
               when SSH_Wire.Cipher_None       => "?");
         Mode_Str : constant String := (if T.Use_Tmux_CC then " · tmux-CC" else "");
      begin
         return KEX_Str & " · " & Ciph_Str & Mode_Str;
      end;
   end Crypto_Badge_Text;

   procedure Build_Menu_Model (App : in out App_State) is
      Mdl : Menus.Model;
      Idx : Natural := 0;

      procedure Add_Item
        (Parent    : Positive;
         Caption   : Menus.Text;
         Mnemonic  : Character;
         Command   : Natural;
         Hint      : Keys.Chord := Keys.No_Chord;
         Shade     : Keycaps.Tone := Keycaps.Neutral;
         Separator : Boolean := False)
      is
      begin
         Idx := Idx + 1;
         Mdl.Items (Idx) :=
           (Parent    => Parent,
            Caption   => Caption,
            Hint      => Hint,
            Shade     => Shade,
            Mnemonic  => Mnemonic,
            Command   => Command,
            Enabled   => True,
            Checked   => False,
            Separator => Separator);
      end Add_Item;

      procedure Add_Sep (Parent : Positive) is
      begin
         Add_Item (Parent, null, ' ', 0, Separator => True);
      end Add_Sep;
   begin
      Mdl.Menu_Count := 5;
      Mdl.Menus (1) := (Caption => MT_Conn'Access,  Mnemonic => 'C');
      Mdl.Menus (2) := (Caption => MT_Edit'Access,  Mnemonic => 'E');
      Mdl.Menus (3) := (Caption => MT_Panes'Access, Mnemonic => 'P');
      Mdl.Menus (4) := (Caption => MT_Files'Access, Mnemonic => 'F');
      Mdl.Menus (5) := (Caption => MT_View'Access,  Mnemonic => 'V');

      --  1. Connection
      Add_Item (1, MI_NewConn'Access, 'N', MCMD_NEW_CONN, Chord_Connect, Keycaps.Accent);
      Add_Item (1, MI_NewWin'Access,  'W', MCMD_NEW_WIN);
      Add_Item (1, MI_PopOut'Access,  'P', MCMD_POPOUT);
      Add_Item (1, MI_ClsTab'Access,  'C', MCMD_CLOSE_TAB, Chord_Close_Tab);
      Add_Sep  (1);
      Add_Item (1, MI_About'Access,   'A', MCMD_ABOUT);
      Add_Sep  (1);
      Add_Item (1, MI_Quit'Access,    'Q', MCMD_QUIT, Chord_Quit);

      --  2. Edit
      Add_Item (2, MI_Copy'Access,  'C', MCMD_COPY,  Chord_Copy);
      Add_Item (2, MI_Paste'Access, 'P', MCMD_PASTE, Chord_Paste);
      Add_Sep  (2);
      Add_Item (2, MI_Clear'Access, 'L', MCMD_CLEAR, Chord_Clear);

      --  3. Panes
      Add_Item (3, MI_SplitR'Access,  'R', MCMD_SPLIT_R, Chord_Split_R);
      Add_Item (3, MI_SplitD'Access,  'D', MCMD_SPLIT_D, Chord_Split_D);
      Add_Sep  (3);
      Add_Item (3, MI_Swap'Access,    'S', MCMD_SWAP_PANES);
      Add_Item (3, MI_Orient'Access,  'O', MCMD_TOGGLE_ORIENT);
      Add_Item (3, MI_ClsPane'Access, 'C', MCMD_CLOSE_PANE);

      --  4. Files
      Add_Item (4, MI_ShFiles'Access, 'S', MCMD_TOGGLE_FILES, Chord_Files);
      Add_Item (4, MI_BcastUp'Access, 'U', MCMD_BROADCAST_UP);
      Add_Item (4, MI_Follow'Access,  'F', MCMD_FOLLOW_CWD);
      Add_Item (4, MI_DockL'Access,   'L', MCMD_DOCK_LEFT);
      Add_Sep  (4);
      Add_Item (4, MI_RefFil'Access,  'R', MCMD_REFRESH_FILES, Chord_Refresh);
      Add_Item (4, MI_Parent'Access,  'P', MCMD_PARENT_DIR);

      --  5. View
      Add_Item (5, MI_ShHosts'Access, 'C', MCMD_TOGGLE_HOSTS);
      Add_Sep  (5);
      Add_Item (5, MI_WSV'Access,     'L', MCMD_WS_VERTICAL);
      Add_Item (5, MI_WSH'Access,     'T', MCMD_WS_HORIZONTAL);
      Add_Item (5, MI_WS1'Access,     'F', MCMD_WS_SINGLE);

      Mdl.Item_Count := Idx;
      App.Menu_Model := Mdl;
   end Build_Menu_Model;

   procedure Initialize
     (App         : in out App_State;
      Has_Net     : in     Boolean;
      Net_EP      : in     CuBit.Handles.Endpoint;
      Has_FS      : in     Boolean;
      FS_EP       : in     CuBit.Handles.Endpoint;
      Has_HWKey   : in     Boolean := False;
      HWKey_EP    : in     CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Has_Procmgr : in     Boolean := False;
      Procmgr_EP  : in     CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint)
   is
      Arena_OK : Boolean := False;
   begin
      App.Has_Net := Has_Net;
      App.Net_EP := Net_EP;
      App.Has_HWKey := Has_HWKey;
      App.HWKey_EP := HWKey_EP;
      App.Has_Procmgr := Has_Procmgr;
      App.Procmgr_EP := Procmgr_EP;
      if Has_HWKey then
         CuBit.Memory_Loans.Create_Mapped (1, App.HWKey_Loan, App.HWKey_Loan_OK);
      end if;
      App.Drawer.Open := True;
      App.Drawer.Width := 16 * M.Base_Em;
      App.Drawer.Minimum := 10 * M.Base_Em;
      App.Drawer.Maximum := 30 * M.Base_Em;

      CuSSH_Remote_Edit.Initialize (App.Remote_Edit, FS_EP, Has_FS);

      if Has_Net then
         CuBit.Net_Channels.Create_Arena
           (App.Arena, Net_EP, Ring_Size, Ring_Size, Max_Tabs, Arena_OK);
         App.Arena_Ready := Arena_OK;
      end if;

      --  Initialize native CuBit.UI.Editor line fields (Auth_Modal.Secret_Ed is Sensitive).
      --  Pre-fill from most recently connected host if saved so reconnecting is 1 keypress!
      Load_Recent_Hosts (App);
      declare
         Acc  : Boolean;
         H_S  : String (1 .. 128);
         H_L  : Natural := 0;
         U_S  : String (1 .. 64);
         U_L  : Natural := 0;
         P_N  : Unsigned_16 := 22;
         OK_P : Boolean := False;
      begin
         if App.Recent_Count > 0 then
            Parse_Target_Spec
              (App.Recent_Hosts (1).Spec (1 .. App.Recent_Hosts (1).Len),
               H_S, H_L, P_N, U_S, U_L, OK_P);
         end if;
         if OK_P then
            declare
               P_Img : constant String := Unsigned_16'Image (P_N);
            begin
               Ed.Initialize (App.Modal.Host_Ed, H_S (1 .. H_L), Acc, Ed.Ordinary);
               Ed.Initialize (App.Modal.Port_Ed, P_Img (P_Img'First + 1 .. P_Img'Last), Acc, Ed.Ordinary);
               Ed.Initialize (App.Modal.User_Ed, U_S (1 .. U_L), Acc, Ed.Ordinary);
            end;
         else
            Ed.Initialize (App.Modal.Host_Ed, "10.0.2.2", Acc, Ed.Ordinary);
            Ed.Initialize (App.Modal.Port_Ed, "22", Acc, Ed.Ordinary);
            Ed.Initialize (App.Modal.User_Ed, "doc", Acc, Ed.Ordinary);
         end if;
         Ed.Initialize (App.Auth_Modal.Secret_Ed, "", Acc, Ed.Sensitive);
         Ed.Initialize (App.Upload_Modal.Local_Ed, "@nvme:0/Documents/notes.txt", Acc, Ed.Ordinary);
         if not Acc then
            null;
         end if;
      end;

      --  Keep the Connections sidebar collapsed by default so Host Cards get full width!
      App.Drawer.Open := False;
      Build_Menu_Model (App);
      --  Open the Connect modal on launch so daily driving starts in 1 keypress!
      Open_Connect_Modal (App, Field_Host);
      Rebuild_Drawer_List (App);
      Set_Status
        (App,
         (if App.Arena_Ready
          then (if App.FIDO2_Detected
                then "Ready · FIDO2 security key detected"
                else "Ready · Press Enter to connect")
          else "Offline preview (no network endpoint granted)"));
   end Initialize;

   procedure Clear_Relay (App : in out App_State) is
   begin
      if App.Relay_Buf /= null then
         Free_Relay_Buf (App.Relay_Buf);
      end if;
      App.Relay_Active := False;
      App.Relay_Downloading := False;
      App.Relay_Src_Tab := null;
      App.Relay_Src_Len := 0;
      App.Relay_File_Len := 0;
      App.Relay_Data_Len := 0;
      App.Relay_Target_Count := 0;
      App.Relay_Next_Idx := 0;
      App.Relay_In_Flight_Tab := null;
      App.Relay_Done_Count := 0;
   end Clear_Relay;

   function Effective_Remote_Dir (T : Host_Tab_Access) return String is
      H : constant Host_Tab_Access := Session_Of (T);
      P : constant Pane_Access := Active_Pane_Ptr (H);
   begin
      if H = null then
         return "/";
      end if;
      if H.Files_Pane.Follow_CWD and then P /= null and then P.Last_CW_Len > 0 then
         return P.Last_CWD (1 .. P.Last_CW_Len);
      elsif H.SFTP.Ready and then CuSSH_SFTP_Client.Dir_Path (H.SFTP)'Length > 0 then
         return CuSSH_SFTP_Client.Dir_Path (H.SFTP);
      elsif P /= null and then P.Last_CW_Len > 0 then
         return P.Last_CWD (1 .. P.Last_CW_Len);
      end if;
      return "/";
   end Effective_Remote_Dir;

   function Basename_Of (Path : String) return String is
      Start : Positive := Path'First;
   begin
      for I in reverse Path'Range loop
         if Path (I) = '/' then
            Start := (if I < Path'Last then I + 1 else Path'First);
            exit;
         end if;
      end loop;
      if Start > Path'Last or else Path (Start .. Path'Last)'Length = 0 then
         return "file";
      end if;
      return Path (Start .. Path'Last);
   end Basename_Of;

   procedure Advance_Relay (App : in out App_State) is
      OK : Boolean;
   begin
      if not App.Relay_Active or else App.Relay_Downloading or else App.Relay_In_Flight_Tab /= null then
         return;
      end if;
      if App.Relay_Buf = null then
         Clear_Relay (App);
         return;
      end if;

      while App.Relay_Next_Idx in 1 .. App.Relay_Target_Count loop
         declare
            Idx : constant Positive := App.Relay_Next_Idx;
            Dst : constant Host_Tab_Access := App.Relay_Targets (Idx).Dst_Tab;
            DL  : constant Natural := App.Relay_Targets (Idx).Dst_Len;
         begin
            if Dst /= null and then Dst.Net = Net_Connected and then Dst.SFTP.Ready and then DL > 0 then
               if CuSSH_SFTP_Client.Is_Busy (Dst.SFTP) then
                  return;  --  wait for destination SFTP to go idle next pump tick
               end if;
               if App.Relay_Data_Len > 0 then
                  CuSSH_SFTP_Client.Request_Upload_Atomic
                    (Dst.SFTP, Dst.SSH,
                     App.Relay_Targets (Idx).Dst_Path (1 .. DL),
                     App.Relay_Buf (0 .. App.Relay_Data_Len - 1), OK);
               else
                  declare
                     Empty : constant Byte_Seq (0 .. -1) := [];
                  begin
                     CuSSH_SFTP_Client.Request_Upload_Atomic
                       (Dst.SFTP, Dst.SSH,
                        App.Relay_Targets (Idx).Dst_Path (1 .. DL), Empty, OK);
                  end;
               end if;
               App.Relay_Next_Idx := App.Relay_Next_Idx + 1;
               if OK then
                  App.Relay_In_Flight_Tab := Dst;
                  Set_Status
                    (App,
                     "Uploading " & App.Relay_File_Name (1 .. App.Relay_File_Len)
                     & " -> " & Dst.Title (1 .. Dst.Title_Len)
                     & ":" & App.Relay_Targets (Idx).Dst_Path (1 .. DL));
                  return;
               end if;
            else
               App.Relay_Next_Idx := App.Relay_Next_Idx + 1;
            end if;
         end;
      end loop;

      declare
         FN : constant String := App.Relay_File_Name (1 .. App.Relay_File_Len);
         Cnt : constant Natural := App.Relay_Done_Count;
      begin
         Clear_Relay (App);
         if Cnt > 0 then
            Set_Status
              (App, "Uploaded " & FN & " to" & Natural'Image (Cnt)
               & (if Cnt = 1 then " host" else " hosts"));
         else
            Set_Status (App, "Upload skipped (no ready target hosts)");
         end if;
      end;
   end Advance_Relay;

   procedure Start_Single_Relay
     (App       : in out App_State;
      Src_Tab   : in     Host_Tab_Access;
      Src_Path  : in     String;
      File_Name : in     String;
      Dst_Tab   : in     Host_Tab_Access;
      Dst_Dir   : in     String)
   is
      SH   : constant Host_Tab_Access := Session_Of (Src_Tab);
      DH   : constant Host_Tab_Access := Session_Of (Dst_Tab);
      Full : String (1 .. SSH_SFTP.Max_Path_Bytes);
      FLen : Natural := 0;
      OK   : Boolean := False;
   begin
      if SH = null or else DH = null or else not SH.SFTP.Ready or else not DH.SFTP.Ready then
         Set_Status (App, "Both source and target SFTP sessions must be connected");
         return;
      end if;
      if App.Relay_Active or else CuSSH_SFTP_Client.Is_Busy (SH.SFTP) then
         Set_Status (App, "Another SFTP transfer is already in progress");
         return;
      end if;

      CuSSH_SFTP_Client.Resolve_Path (Dst_Dir, File_Name, Full, FLen);
      if FLen = 0 or else (SH = DH and then Full (1 .. FLen) = Src_Path) then
         Set_Status (App, "Source and destination paths are identical");
         return;
      end if;

      Clear_Relay (App);
      App.Relay_Active := True;
      App.Relay_Downloading := True;
      App.Relay_Src_Tab := SH;
      declare
         SN : constant Natural := Natural'Min (Src_Path'Length, App.Relay_Src_Path'Length);
         FN : constant Natural := Natural'Min (File_Name'Length, App.Relay_File_Name'Length);
      begin
         App.Relay_Src_Path (1 .. SN) := Src_Path (Src_Path'First .. Src_Path'First + SN - 1);
         App.Relay_Src_Len := SN;
         App.Relay_File_Name (1 .. FN) := File_Name (File_Name'First .. File_Name'First + FN - 1);
         App.Relay_File_Len := FN;
      end;
      App.Relay_Target_Count := 1;
      App.Relay_Next_Idx := 1;
      App.Relay_Targets (1).Dst_Tab := DH;
      App.Relay_Targets (1).Dst_Path (1 .. FLen) := Full (1 .. FLen);
      App.Relay_Targets (1).Dst_Len := FLen;

      CuSSH_SFTP_Client.Request_Download (SH.SFTP, SH.SSH, Src_Path, For_Edit => False, OK => OK);
      if OK then
         Set_Status
           (App,
            "Copying " & File_Name & " -> " & DH.Title (1 .. DH.Title_Len) & ":" & Full (1 .. FLen) & "...");
      else
         Clear_Relay (App);
         Set_Status (App, "Failed to start cross-host copy");
      end if;
   end Start_Single_Relay;

   function Trim_Port (Port : Unsigned_16) return String;

   procedure Open_Broadcast_Upload_Modal
     (App         : in out App_State;
      From_Remote : in     Boolean;
      Src_Tab     : in     Host_Tab_Access := null;
      Src_Path    : in     String := "";
      File_Name   : in     String := "")
   is
      SH : constant Host_Tab_Access := Session_Of (Src_Tab);
   begin
      App.Upload_Modal.Open := True;
      App.Upload_Modal.From_Remote := From_Remote and then SH /= null and then Src_Path'Length > 0;
      App.Upload_Modal.Src_Tab := SH;
      App.Upload_Modal.Src_Path := [others => ' '];
      App.Upload_Modal.Src_Path_Len := 0;
      App.Upload_Modal.File_Name := [others => ' '];
      App.Upload_Modal.File_Len := 0;
      if App.Upload_Modal.From_Remote then
         declare
            SN : constant Natural := Natural'Min (Src_Path'Length, App.Upload_Modal.Src_Path'Length);
            BN : constant String := (if File_Name'Length > 0 then File_Name else Basename_Of (Src_Path));
            FN : constant Natural := Natural'Min (BN'Length, App.Upload_Modal.File_Name'Length);
         begin
            App.Upload_Modal.Src_Path (1 .. SN) := Src_Path (Src_Path'First .. Src_Path'First + SN - 1);
            App.Upload_Modal.Src_Path_Len := SN;
            App.Upload_Modal.File_Name (1 .. FN) := BN (BN'First .. BN'First + FN - 1);
            App.Upload_Modal.File_Len := FN;
         end;
      end if;

      --  Collect UNIQUE connected remote machines (deduplicated by user@host:port!)
      --  along with each machine's explicit live destination CWD.
      App.Upload_Modal.Target_Count := 0;
      for I in 1 .. App.Tab_Count loop
         declare
            T : constant Host_Tab_Access := App.Tabs (I);
         begin
            if T /= null
              and then T.Net = Net_Connected and then T.SFTP.Ready
            then
               declare
                  Lbl : constant String :=
                    T.User (1 .. T.User_Len) & "@" & T.Host (1 .. T.Host_Len)
                    & ":" & Trim_Port (T.Port);
                  Dup : Boolean := False;
               begin
                  for K in 1 .. App.Upload_Modal.Target_Count loop
                     if App.Upload_Modal.Targets (K).Host_Len = Lbl'Length
                       and then App.Upload_Modal.Targets (K).Host_Lbl (1 .. Lbl'Length) = Lbl
                     then
                        Dup := True;
                        exit;
                     end if;
                  end loop;
                  if not Dup and then App.Upload_Modal.Target_Count < Max_Tabs then
                     App.Upload_Modal.Target_Count := App.Upload_Modal.Target_Count + 1;
                     declare
                        Row : Upload_Target_Row renames App.Upload_Modal.Targets (App.Upload_Modal.Target_Count);
                        Dir : constant String := Effective_Remote_Dir (T);
                        LN  : constant Natural := Natural'Min (Lbl'Length, Row.Host_Lbl'Length);
                        DN  : constant Natural := Natural'Min (Dir'Length, Row.Dir_Path'Length);
                     begin
                        Row := (others => <>);
                        Row.Host_Tab := T;
                        Row.Host_Lbl (1 .. LN) := Lbl (Lbl'First .. Lbl'First + LN - 1);
                        Row.Host_Len := LN;
                        Row.Dir_Path (1 .. DN) := Dir (Dir'First .. Dir'First + DN - 1);
                        Row.Dir_Len := DN;
                        --  Check all connected machines except the source machine itself
                        Row.Selected := (not App.Upload_Modal.From_Remote) or else (T /= SH);
                     end;
                  end if;
               end;
            end if;
         end;
      end loop;
   end Open_Broadcast_Upload_Modal;

   procedure Submit_Broadcast_Upload_Modal (App : in out App_State) is
      Loc_Path : constant String := Ed.Content (App.Upload_Modal.Local_Ed);
      FN_Str   : constant String :=
        (if App.Upload_Modal.From_Remote
         then App.Upload_Modal.File_Name (1 .. App.Upload_Modal.File_Len)
         else Basename_Of (Loc_Path));
      Count    : Natural := 0;
   begin
      App.Upload_Modal.Open := False;
      if FN_Str'Length = 0 then
         Set_Status (App, "No source file specified for upload");
         return;
      end if;
      if App.Relay_Active then
         Set_Status (App, "Another SFTP transfer is already in progress");
         return;
      end if;

      Clear_Relay (App);
      for I in 1 .. App.Upload_Modal.Target_Count loop
         if App.Upload_Modal.Targets (I).Selected
           and then App.Upload_Modal.Targets (I).Host_Tab /= null
         then
            declare
               Full : String (1 .. SSH_SFTP.Max_Path_Bytes);
               FLen : Natural := 0;
            begin
               CuSSH_SFTP_Client.Resolve_Path
                 (App.Upload_Modal.Targets (I).Dir_Path (1 .. App.Upload_Modal.Targets (I).Dir_Len),
                  FN_Str, Full, FLen);
               if FLen > 0 and then Count < Max_Tabs then
                  Count := Count + 1;
                  App.Relay_Targets (Count).Dst_Tab := App.Upload_Modal.Targets (I).Host_Tab;
                  App.Relay_Targets (Count).Dst_Path (1 .. FLen) := Full (1 .. FLen);
                  App.Relay_Targets (Count).Dst_Len := FLen;
               end if;
            end;
         end if;
      end loop;

      if Count = 0 then
         Set_Status (App, "No target hosts selected for upload");
         return;
      end if;

      declare
         FN : constant Natural := Natural'Min (FN_Str'Length, App.Relay_File_Name'Length);
      begin
         App.Relay_File_Name (1 .. FN) := FN_Str (FN_Str'First .. FN_Str'First + FN - 1);
         App.Relay_File_Len := FN;
      end;
      App.Relay_Target_Count := Count;
      App.Relay_Next_Idx := 1;
      App.Relay_Active := True;

      if App.Upload_Modal.From_Remote then
         declare
            SH : constant Host_Tab_Access := App.Upload_Modal.Src_Tab;
            SP : constant String := App.Upload_Modal.Src_Path (1 .. App.Upload_Modal.Src_Path_Len);
            OK : Boolean := False;
         begin
            if SH = null or else not SH.SFTP.Ready or else CuSSH_SFTP_Client.Is_Busy (SH.SFTP) then
               Clear_Relay (App);
               Set_Status (App, "Source host SFTP is busy or disconnected");
               return;
            end if;
            App.Relay_Downloading := True;
            App.Relay_Src_Tab := SH;
            App.Relay_Src_Path (1 .. SP'Length) := SP;
            App.Relay_Src_Len := SP'Length;
            CuSSH_SFTP_Client.Request_Download (SH.SFTP, SH.SSH, SP, For_Edit => False, OK => OK);
            if OK then
               Set_Status (App, "Fetching " & FN_Str & " to broadcast to" & Natural'Image (Count) & " hosts...");
            else
               Clear_Relay (App);
               Set_Status (App, "Failed to read source remote file");
            end if;
         end;
      else
         declare
            Buf    : constant Relay_Buf_Access :=
              new Byte_Seq'(0 .. CuSSH_Remote_Edit.Max_Edit_Bytes - 1 => 0);
            Got    : N32 := 0;
            Rd_OK  : Boolean := False;
         begin
            CuSSH_Remote_Edit.Read_Local_File (App.Remote_Edit, Loc_Path, Buf.all, Got, Rd_OK);
            if not Rd_OK then
               declare
                  Tmp : Relay_Buf_Access := Buf;
               begin
                  Free_Relay_Buf (Tmp);
               end;
               Clear_Relay (App);
               Set_Status (App, "Cannot read local file: " & Loc_Path);
               return;
            end if;
            App.Relay_Buf := Buf;
            App.Relay_Data_Len := Got;
            App.Relay_Downloading := False;
            Advance_Relay (App);
         end;
      end if;
   end Submit_Broadcast_Upload_Modal;

   procedure Close_Tab (App : in out App_State; Slot : Tab_Slot) is
      T : Host_Tab_Access := App.Tabs (Slot);
   begin
      if T = null then
         return;
      end if;

      if App.Relay_Active then
         declare
            Hit : Boolean := (App.Relay_Src_Tab = T or else App.Relay_In_Flight_Tab = T);
         begin
            for K in 1 .. App.Relay_Target_Count loop
               if App.Relay_Targets (K).Dst_Tab = T then
                  Hit := True;
               end if;
            end loop;
            if Hit then
               Clear_Relay (App);
            end if;
         end;
      end if;
      if App.Upload_Modal.Open and then App.Upload_Modal.Src_Tab = T then
         App.Upload_Modal.Open := False;
         App.Upload_Modal.Src_Tab := null;
      end if;
      if App.Drag_Src_Tab = T then
         App.Drag_Src_Tab := null;
         App.Drag_Mode := Drag_None;
         App.Drag_Active := False;
      end if;

      if App.Auth_Modal.Open and then App.Auth_Modal.Target_Tab = Slot then
         Ed.Wipe (App.Auth_Modal.Secret_Ed);
         App.Auth_Modal.Open := False;
         App.Auth_Modal.Target_Tab := 0;
      elsif App.Auth_Modal.Open and then App.Auth_Modal.Target_Tab > Slot then
         App.Auth_Modal.Target_Tab := App.Auth_Modal.Target_Tab - 1;
      end if;
      Wipe_Tab_SK_PIN (T);
      if T.Net = Net_Connected and then T.Use_Tmux_CC
        and then T.Tmux_Ch /= SSH_Session.No_Channel
        and then App.Has_Net
      then
         declare
            Cmd      : Byte_Seq (0 .. 63);
            CLen     : N32;
            OK       : Boolean;
            TX_Chunk : Byte_Seq (0 .. 4095);
            Taken    : N32;
            Put_N    : Natural;
         begin
            CuSSH_Tmux_CC.Encode_Detach (Cmd, CLen);
            SSH_Session.Send_Channel_Data
              (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. CLen - 1), OK);
            while SSH_Session.Has_TX (T.SSH) loop
               SSH_Session.Take_TX (T.SSH, TX_Chunk, Taken);
               exit when Taken = 0;
               CuBit.Net_Channels.Write (T.Stream, TX_Chunk'Address, Natural (Taken), Put_N);
               exit when Put_N = 0;
            end loop;
         end;
      end if;
      if T.Net /= Net_Disconnected and then App.Has_Net then
         CuBit.Net_Channels.Close (T.Stream, App.Net_EP);
      end if;
      SSH_Session.Shutdown (T.SSH);
      CuSSH_SFTP_Client.Shutdown (T.SFTP);
      CuSSH_Tmux_CC.Shutdown (T.Tmux);
      for I in 1 .. 2 loop
         if T.Panes (I) /= null then
            VT_Screen.Reset (T.Panes (I).Screen);
            Free_Pane (T.Panes (I));
         end if;
      end loop;

      Free_Tab (T);
      for I in Slot .. App.Tab_Count - 1 loop
         App.Tabs (I) := App.Tabs (I + 1);
      end loop;
      App.Tabs (App.Tab_Count) := null;
      App.Tab_Count := App.Tab_Count - 1;
      if App.Tab_Count = 0 then
         App.Active_Tab := 0;
      elsif App.Active_Tab > App.Tab_Count then
         App.Active_Tab := App.Tab_Count;
      elsif App.Active_Tab = 0 then
         App.Active_Tab := 1;
      end if;
      Rebuild_Drawer_List (App);
   end Close_Tab;

   procedure Set_Workspace_Layout
     (App  : in out App_State;
      Mode : Workspace_Layout)
   is
   begin
      if App.WS_Layout /= Mode then
         App.WS_Layout := Mode;
         App.WS_Split_Pos := 0;
      end if;
      case Mode is
         when WS_Vertical =>
            Set_Status (App, "Host Cards: side by side / grid");
         when WS_Horizontal =>
            Set_Status (App, "Host Cards: stacked Top / Bottom");
         when WS_Single =>
            Set_Status (App, "Host Cards: focused active card");
      end case;
   end Set_Workspace_Layout;

   procedure Shutdown (App : in out App_State) is
   begin
      Ed.Wipe (App.Auth_Modal.Secret_Ed);
      while App.Tab_Count > 0 loop
         Close_Tab (App, 1);
      end loop;
      if App.Arena_Ready and then App.Has_Net then
         declare
            OK : Boolean;
         begin
            CuBit.Net_Channels.Release_Arena (App.Arena, App.Net_EP, OK);
         end;
         App.Arena_Ready := False;
      end if;
   end Shutdown;

   procedure Resize (App : in out App_State; W, H : Natural) is
   begin
      App.Width := W;
      App.Height := H;
   end Resize;

   function Trim_Port (Port : Unsigned_16) return String is
      Img : constant String := Unsigned_16'Image (Port);
   begin
      return Img (Img'First + 1 .. Img'Last);
   end Trim_Port;

   procedure Queue_New_Window
     (App  : in out App_State;
      Spec : String := "";
      CWD  : String := "")
   is
      N  : constant Natural := Natural'Min (Spec'Length, App.Launch_Win_Spec'Length);
      CN : constant Natural := Natural'Min (CWD'Length, App.Launch_Win_CWD'Length);
   begin
      App.Launch_Win_Spec := [others => ' '];
      if N > 0 then
         App.Launch_Win_Spec (1 .. N) := Spec (Spec'First .. Spec'First + N - 1);
      end if;
      App.Launch_Win_Len := N;
      App.Launch_Win_CWD := [others => ' '];
      if CN > 0 then
         App.Launch_Win_CWD (1 .. CN) := CWD (CWD'First .. CWD'First + CN - 1);
      end if;
      App.Launch_Win_CWD_Len := CN;
      App.Launch_Win_Pending := True;
      if N > 5 and then App.Launch_Win_Spec (1 .. 5) = "term:" then
         Set_Status (App, "Popping out terminal for " & App.Launch_Win_Spec (6 .. N) & "...");
      elsif N > 0 then
         Set_Status (App, "Opening " & App.Launch_Win_Spec (1 .. N) & " in a new CuSSH window...");
      else
         Set_Status (App, "Opening new CuSSH window...");
      end if;
   end Queue_New_Window;

   procedure Queue_Tab_In_New_Window (App : in out App_State; T : Host_Tab_Access) is
      AP : constant Pane_Access := Active_Pane_Ptr (T);
   begin
      if T = null then
         Queue_New_Window (App, "", "");
      else
         Queue_New_Window
           (App,
            "term:" & T.User (1 .. T.User_Len) & "@" & T.Host (1 .. T.Host_Len)
            & ":" & Trim_Port (T.Port),
            (if AP /= null and then AP.Last_CW_Len > 0
             then AP.Last_CWD (1 .. AP.Last_CW_Len) else ""));
      end if;
   end Queue_Tab_In_New_Window;

   procedure Sync_SFTP_To_Active_Pane (T : Host_Tab_Access) is
      P  : constant Pane_Access := Active_Pane_Ptr (T);
      OK : Boolean;
   begin
      if T = null or else P = null or else not T.SFTP.Ready
        or else not T.Files_Pane.Follow_CWD
        or else CuSSH_SFTP_Client.Is_Busy (T.SFTP)
      then
         return;
      end if;
      if P.Last_CW_Len > 0 then
         declare
            CWD : constant String := P.Last_CWD (1 .. P.Last_CW_Len);
         begin
            if CWD /= CuSSH_SFTP_Client.Dir_Path (T.SFTP) then
               CuSSH_SFTP_Client.Request_List_Dir (T.SFTP, T.SSH, CWD, OK);
            end if;
         end;
      end if;
   end Sync_SFTP_To_Active_Pane;

   procedure Close_Split_Pane
     (App : in out App_State;
      T   : Host_Tab_Access;
      Idx : Positive)
   is
   begin
      if T = null or else T.Pane_Count < 2 or else Idx > 2 then
         return;
      end if;
      if T.Use_Tmux_CC and then T.Tmux_Ch /= SSH_Session.No_Channel
        and then T.Panes (Idx) /= null and then T.Panes (Idx).Tmux_Pane >= 0
      then
         declare
            Cmd  : Byte_Seq (0 .. 127);
            CLen : N32;
            OK   : Boolean;
         begin
            CuSSH_Tmux_CC.Encode_Kill_Pane (Natural (T.Panes (Idx).Tmux_Pane), Cmd, CLen);
            SSH_Session.Send_Channel_Data
              (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. CLen - 1), OK);
         end;
      end if;
      if T.Panes (Idx) /= null then
         VT_Screen.Reset (T.Panes (Idx).Screen);
         Free_Pane (T.Panes (Idx));
      end if;
      if Idx = 1 then
         T.Panes (1) := T.Panes (2);
         T.Panes (2) := null;
      end if;
      T.Pane_Count := 1;
      T.Active_Pane := 1;
      Sync_SFTP_To_Active_Pane (T);
      Set_Status (App, "Closed split pane");
   end Close_Split_Pane;

   procedure Swap_Panes (App : in out App_State; T : Host_Tab_Access) is
      Tmp : Pane_Access;
   begin
      if T = null or else T.Pane_Count < 2 then
         return;
      end if;
      Tmp := T.Panes (1);
      T.Panes (1) := T.Panes (2);
      T.Panes (2) := Tmp;
      T.Active_Pane := (if T.Active_Pane = 1 then 2 else 1);
      Set_Status (App, "Swapped terminal panes");
   end Swap_Panes;

   procedure Set_Files_Side
     (App     : in out App_State;
      T       : Host_Tab_Access;
      On_Left : Boolean)
   is
      W : Splits.Weights;
   begin
      if T = null or else T.Files_On_Left = On_Left then
         return;
      end if;
      W := T.Split_W;
      if T.Files_Pane.Open then
         T.Split_W (1) := W (2);
         T.Split_W (2) := W (1);
      end if;
      T.Files_On_Left := On_Left;
      Set_Status (App, (if On_Left then "Docked Session Files on left" else "Docked Session Files on right"));
   end Set_Files_Side;

   procedure Set_Card_View_Mode
     (App  : in out App_State;
      T    : in     Host_Tab_Access;
      Mode : in     Card_View_Mode)
   is
      H : constant Host_Tab_Access := Session_Of (T);
   begin
      if H = null then
         return;
      end if;
      H.View_Mode := Mode;
      H.Files_Pane.Open := (Mode /= Card_Term);
      if Mode /= Card_Term and then H.Files_Pane.Follow_CWD then
         Sync_SFTP_To_Active_Pane (H);
      end if;
      case Mode is
         when Card_Term  => Set_Status (App, H.Title (1 .. H.Title_Len) & ": Terminal view");
         when Card_Split => Set_Status (App, H.Title (1 .. H.Title_Len) & ": Terminal + Files view");
         when Card_Files => Set_Status (App, H.Title (1 .. H.Title_Len) & ": Files view");
      end case;
   end Set_Card_View_Mode;

   type Pane_Drop_Kind is
     (Drop_None, Drop_Top, Drop_Bottom, Drop_Left, Drop_Right, Drop_Swap,
      Drop_Flip_Left, Drop_Flip_Right);

   procedure Compute_Pane_Drop
     (App        : in  App_State;
      T          : in  Host_Tab_Access;
      Source_Idx : in  Positive;
      X, Y       : in  Natural;
      Zone_Rect  : out Rect;
      Zone_Kind  : out Pane_Drop_Kind)
   is
      A : Rect;
   begin
      Zone_Rect := (others => 0);
      Zone_Kind := Drop_None;
      if T = null or else T.Pane_Count = 0 or else Source_Idx > T.Pane_Count then
         return;
      end if;

      --  Dragging a terminal pane onto the Session Files side flips Terminals <-> Files!
      if T.View_Mode = Card_Split and then Contains (T.Files_Rect, X, Y) then
         Zone_Rect := T.Files_Rect;
         Zone_Kind := (if T.Files_On_Left then Drop_Flip_Left else Drop_Flip_Right);
         return;
      end if;

      if T.Pane_Count < 2 then
         return;
      end if;

      A := T.Term_Area_Rect;
      if not Contains (A, X, Y) or else A.w < 40 or else A.h < 40 then
         return;
      end if;
      declare
         Rel_X : constant Natural := X - A.x;
         Rel_Y : constant Natural := Y - A.y;
         Top_B : constant Natural := A.h / 4;
         Bot_B : constant Natural := A.h - A.h / 4;
         Lft_B : constant Natural := A.w / 4;
         Rgt_B : constant Natural := A.w - A.w / 4;
         Other : constant Positive := (if Source_Idx = 1 then 2 else 1);
      begin
         if Rel_Y < Top_B then
            Zone_Kind := Drop_Top;
            Zone_Rect := (A.x, A.y, A.w, A.h / 2);
         elsif Rel_Y >= Bot_B then
            Zone_Kind := Drop_Bottom;
            Zone_Rect := (A.x, A.y + A.h / 2, A.w, A.h - A.h / 2);
         elsif Rel_X < Lft_B then
            Zone_Kind := Drop_Left;
            Zone_Rect := (A.x, A.y, A.w / 2, A.h);
         elsif Rel_X >= Rgt_B then
            Zone_Kind := Drop_Right;
            Zone_Rect := (A.x + A.w / 2, A.y, A.w - A.w / 2, A.h);
         elsif Contains (T.Pane_Full_Rects (Other), X, Y) then
            Zone_Kind := Drop_Swap;
            Zone_Rect := T.Pane_Full_Rects (Other);
         end if;
      end;
   end Compute_Pane_Drop;

   procedure Apply_Pane_Drop
     (App        : in out App_State;
      T          : in     Host_Tab_Access;
      Source_Idx : in     Positive;
      Zone_Kind  : in     Pane_Drop_Kind)
   is
      Old_Stacked : Boolean;
      Tmp         : Pane_Access;
   begin
      if T = null or else T.Pane_Count = 0 or else Source_Idx > T.Pane_Count then
         return;
      end if;
      if Zone_Kind = Drop_Flip_Left then
         Set_Files_Side (App, T, On_Left => False);
         return;
      elsif Zone_Kind = Drop_Flip_Right then
         Set_Files_Side (App, T, On_Left => True);
         return;
      end if;
      if T.Pane_Count < 2 or else Source_Idx > 2 then
         return;
      end if;
      Old_Stacked := T.Split_Stacked;
      case Zone_Kind is
         when Drop_Top =>
            T.Split_Stacked := True;
            if Source_Idx = 2 then
               Tmp := T.Panes (1); T.Panes (1) := T.Panes (2); T.Panes (2) := Tmp;
            end if;
            T.Active_Pane := 1;
            if not Old_Stacked then T.Pane_Split_Pos := 0; end if;
            Set_Status (App, "Stacked panes vertically (Top / Bottom)");
         when Drop_Bottom =>
            T.Split_Stacked := True;
            if Source_Idx = 1 then
               Tmp := T.Panes (1); T.Panes (1) := T.Panes (2); T.Panes (2) := Tmp;
            end if;
            T.Active_Pane := 2;
            if not Old_Stacked then T.Pane_Split_Pos := 0; end if;
            Set_Status (App, "Stacked panes vertically (Top / Bottom)");
         when Drop_Left =>
            T.Split_Stacked := False;
            if Source_Idx = 2 then
               Tmp := T.Panes (1); T.Panes (1) := T.Panes (2); T.Panes (2) := Tmp;
            end if;
            T.Active_Pane := 1;
            if Old_Stacked then T.Pane_Split_Pos := 0; end if;
            Set_Status (App, "Arranged panes side by side (Left | Right)");
         when Drop_Right =>
            T.Split_Stacked := False;
            if Source_Idx = 1 then
               Tmp := T.Panes (1); T.Panes (1) := T.Panes (2); T.Panes (2) := Tmp;
            end if;
            T.Active_Pane := 2;
            if Old_Stacked then T.Pane_Split_Pos := 0; end if;
            Set_Status (App, "Arranged panes side by side (Left | Right)");
         when Drop_Swap =>
            Swap_Panes (App, T);
         when Drop_Flip_Left | Drop_Flip_Right | Drop_None =>
            null;
      end case;
   end Apply_Pane_Drop;

   function Term_Part_Index (T : Host_Tab_Access) return Positive is
     (if T /= null and then T.Files_Pane.Open and then T.Files_On_Left
      then 2 else 1);

   function Files_Part_Index (T : Host_Tab_Access) return Positive is
     (if T /= null and then T.Files_On_Left then 1 else 2);

   procedure Start_Connection
     (App        : in out App_State;
      Host       : String;
      Port       : Unsigned_16;
      User       : String;
      Use_Tmux   : Boolean;
      Files_Open : Boolean := True;
      Start_Dir  : String := "")
   is
      T       : Host_Tab_Access;
      P       : Pane_Access;
      Target  : constant String := "@net:tcp:" & Host & ":" & Trim_Port (Port);
      Started : Boolean := False;
      Buf_Idx : Natural := 0;
   begin
      if App.Tab_Count >= Max_Tabs or else Host'Length = 0 or else User'Length = 0 then
         Set_Status (App, "Cannot open connection (check host/user or max 8 cards)");
         return;
      end if;

      --  Pick first unused netstack arena stream slot in 0 .. Max_Tabs - 1
      for Cand in 0 .. Max_Tabs - 1 loop
         declare
            In_Use : Boolean := False;
         begin
            for K in 1 .. App.Tab_Count loop
               if App.Tabs (K) /= null and then App.Tabs (K).Stream_Buf = Cand then
                  In_Use := True;
                  exit;
               end if;
            end loop;
            if not In_Use then
               Buf_Idx := Cand;
               exit;
            end if;
         end;
      end loop;

      T := new Host_Tab;
      T.Used := True;
      T.View_Mode := (if Files_Open then Card_Split else Card_Term);
      declare
         HN  : constant Natural := Natural'Min (Host'Length, T.Host'Length);
         UN  : constant Natural := Natural'Min (User'Length, T.User'Length);
         Lbl : constant String := User & "@" & Host;
         LN  : constant Natural := Natural'Min (Lbl'Length, T.Title'Length);
         DN  : constant Natural := Natural'Min (Start_Dir'Length, T.Start_Dir'Length);
      begin
         T.Host (1 .. HN) := Host (Host'First .. Host'First + HN - 1);
         T.Host_Len := HN;
         T.Port := Port;
         T.User (1 .. UN) := User (User'First .. User'First + UN - 1);
         T.User_Len := UN;
         T.Title (1 .. LN) := Lbl (Lbl'First .. Lbl'First + LN - 1);
         T.Title_Len := LN;
         T.Use_Tmux_CC := Use_Tmux;
         if DN > 0 then
            T.Start_Dir (1 .. DN) := Start_Dir (Start_Dir'First .. Start_Dir'First + DN - 1);
            T.Start_Dir_Len := DN;
         end if;
      end;

      P := new Pane_State;
      P.Active := True;
      VT_Screen.Initialize (P.Screen, 80, 24);
      T.Panes (1) := P;
      T.Pane_Count := 1;
      T.Active_Pane := 1;
      CuSSH_SFTP_Pane.Initialize (T.Files_Pane);
      T.Files_Pane.Open := Files_Open;

      App.Tab_Count := App.Tab_Count + 1;
      App.Tabs (App.Tab_Count) := T;
      T.Stream_Buf := Buf_Idx;
      Select_Tab (App, App.Tab_Count);

      Write_Local_Banner
        (P,
         ASCII.ESC & "[1;36mCuSSH" & ASCII.ESC & "[0m - Connecting to "
         & User & "@" & Host & ":" & Trim_Port (Port) & "..."
         & ASCII.CR & ASCII.LF);

      if not App.Arena_Ready then
         T.Net := Net_Error;
         Write_Local_Banner
           (P,
            ASCII.ESC & "[1;31mNetwork unavailable:" & ASCII.ESC
            & "[0m netstack.svc endpoint not granted." & ASCII.CR & ASCII.LF);
         Set_Status (App, "Offline: no network endpoint");
         return;
      end if;

      SSH_Session.Initialize_Interactive (T.SSH, User);
      SSH_Session.Set_Host_Name (T.SSH, Host);
      if Use_Tmux then
         CuSSH_Tmux_CC.Initialize (T.Tmux);
      end if;

      CuBit.Net_Channels.Prepare
        (T.Stream, App.Arena, T.Stream_Buf,
         CuBit.Net_Channels.Wait_Bit (T.Stream_Buf), App.Net_EP);
      CuBit.Net_Channels.Start_Open (T.Stream, App.Net_EP, Target, Started);
      if Started then
         T.Net := Net_Connecting_TCP;
         CuBit.Net_Channels.Want
           (T.Stream, NCL.Want_Readable or NCL.Want_Writable);
         Set_Status (App, "Connecting TCP to " & Host & ":" & Trim_Port (Port) & "...");
      else
         T.Net := Net_Error;
         Write_Local_Banner
           (P, ASCII.ESC & "[1;31mTCP open refused by netstack policy." & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
         Set_Status (App, "TCP open refused for " & Host);
      end if;
      Rebuild_Drawer_List (App);
   end Start_Connection;

   procedure Open_From_Target_Arg
     (App       : in out App_State;
      Spec      : in     String;
      Start_Dir : in     String := "")
   is
      Term_Only : constant Boolean :=
        Spec'Length > 5 and then Spec (Spec'First .. Spec'First + 4) = "term:";
      Clean     : constant String :=
        (if Term_Only then Spec (Spec'First + 5 .. Spec'Last) else Spec);
      H_S       : String (1 .. 128);
      H_L       : Natural := 0;
      U_S       : String (1 .. 64);
      U_L       : Natural := 0;
      P_N       : Unsigned_16 := 22;
      OK_P      : Boolean := False;
      Acc       : Boolean;
   begin
      Parse_Target_Spec (Clean, H_S, H_L, P_N, U_S, U_L, OK_P);
      if not OK_P then
         return;
      end if;
      declare
         Host_Str : constant String := H_S (1 .. H_L);
         User_Str : constant String := U_S (1 .. U_L);
         Port_Str : constant String := Trim_Port (P_N);
      begin
         Ed.Initialize (App.Modal.Host_Ed, Host_Str, Acc, Ed.Ordinary);
         Ed.Initialize (App.Modal.Port_Ed, Port_Str, Acc, Ed.Ordinary);
         Ed.Initialize (App.Modal.User_Ed, User_Str, Acc, Ed.Ordinary);
         App.Modal.Open := False;
         if Term_Only then
            App.Drawer.Open := False;
            Start_Connection
              (App, Host_Str, P_N, User_Str,
               Use_Tmux   => False,
               Files_Open => False,
               Start_Dir  => Start_Dir);
         else
            Start_Connection
              (App, Host_Str, P_N, User_Str,
               Use_Tmux   => App.Modal.Use_Tmux,
               Files_Open => True,
               Start_Dir  => Start_Dir);
         end if;
      end;
   end Open_From_Target_Arg;

   procedure Open_Split_Pane
     (App       : in out App_State;
      T         : Host_Tab_Access;
      Stacked   : Boolean := False;
      Start_Dir : String := "")
   is
      P      : Pane_Access;
      Cur_AP : constant Pane_Access := Active_Pane_Ptr (T);
      Src_ID : constant Natural :=
        (if Cur_AP /= null and then Cur_AP.Tmux_Pane >= 0
         then Natural (Cur_AP.Tmux_Pane) else 0);
   begin
      if T = null then
         return;
      end if;
      if T.Pane_Count >= 2 then
         if T.Split_Stacked /= Stacked then
            T.Split_Stacked := Stacked;
            T.Pane_Split_Pos := 0;
            Set_Status
              (App,
               (if Stacked then "Switched split to stacked (Top / Bottom)"
                else "Switched split to side by side (Left | Right)"));
         end if;
         return;
      end if;
      if T.Net /= Net_Connected then
         return;
      end if;
      P := new Pane_State;
      P.Active := True;
      VT_Screen.Initialize (P.Screen, 80, 24);
      T.Pane_Count := 2;
      T.Panes (2) := P;
      T.Active_Pane := 2;
      T.Split_Stacked := Stacked;
      T.Pane_Split_Pos := 0;

      if T.Use_Tmux_CC and then T.Tmux_Ch /= SSH_Session.No_Channel then
         declare
            Cmd : Byte_Seq (0 .. 1023);
            Len : N32;
            OK  : Boolean;
         begin
            CuSSH_Tmux_CC.Encode_Split_Pane (Src_ID, not Stacked, Start_Dir, Cmd, Len);
            SSH_Session.Send_Channel_Data
              (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. Len - 1), OK);
            CuSSH_Tmux_CC.Encode_List_Panes ("__CWD__", Cmd, Len);
            SSH_Session.Send_Channel_Data
              (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. Len - 1), OK);
         end;
      elsif Start_Dir'Length > 0 then
         SSH_Session.Open_Exec_PTY
           (T.SSH, "cd '" & Start_Dir & "' && exec ${SHELL:-/bin/sh} -l",
            P.Last_Cols, P.Last_Rows, P.Channel);
      else
         SSH_Session.Open_Shell (T.SSH, P.Last_Cols, P.Last_Rows, P.Channel);
      end if;
      Set_Status
        (App,
         (if Stacked then "Split pane down (Top / Bottom) on "
          else "Split pane right (Left | Right) on ")
         & T.Title (1 .. T.Title_Len));
   end Open_Split_Pane;

   procedure Send_To_Pane (T : Host_Tab_Access; Pane_Idx : Positive; Bytes : Byte_Seq) is
      P  : Pane_Access;
      OK : Boolean;
   begin
      if T = null or else T.Net /= Net_Connected or else Pane_Idx > T.Pane_Count
        or else Bytes'Length = 0
      then
         return;
      end if;
      P := T.Panes (Pane_Idx);
      if P = null then
         return;
      end if;
      if T.Use_Tmux_CC and then T.Tmux_Ch /= SSH_Session.No_Channel then
         declare
            Cmd  : Byte_Seq (0 .. 4095);
            CLen : N32;
            PID  : constant Natural := (if P.Tmux_Pane >= 0 then Natural (P.Tmux_Pane) else 0);
         begin
            CuSSH_Tmux_CC.Encode_Send_Keys_Hex (PID, Bytes, Cmd, CLen);
            SSH_Session.Send_Channel_Data
              (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. CLen - 1), OK);
         end;
      elsif P.Channel /= SSH_Session.No_Channel then
         SSH_Session.Send_Channel_Data
           (T.SSH, SSH_Session.Channel_Slot (P.Channel), Bytes, OK);
      end if;
   end Send_To_Pane;

   procedure Send_To_Active_Pane (T : Host_Tab_Access; Bytes : Byte_Seq) is
   begin
      if T /= null and then T.Pane_Count >= 1 then
         Send_To_Pane (T, T.Active_Pane, Bytes);
      end if;
   end Send_To_Active_Pane;

   procedure Process_Pane_VT_Effects (T : Host_Tab_Access; Pane_Idx : Positive) is
      P  : Pane_Access;
      OK : Boolean;
   begin
      if T = null or else Pane_Idx > T.Pane_Count then
         return;
      end if;
      P := T.Panes (Pane_Idx);
      if P = null then
         return;
      end if;
      --  Reply immediately to DA1 / DA2 / DSR / CPR terminal queries (fish, neovim, tmux).
      if P.Screen.Reply_Len > 0 then
         declare
            Rep_Str : String (1 .. 256);
            Rep_Len : Natural := 0;
         begin
            VT_Screen.Take_Reply (P.Screen, Rep_Str, Rep_Len);
            if Rep_Len > 0 then
               declare
                  RB : Byte_Seq (0 .. N32 (Rep_Len) - 1);
               begin
                  for R_Idx in 1 .. Rep_Len loop
                     RB (N32 (R_Idx - 1)) := Byte (Character'Pos (Rep_Str (R_Idx)));
                  end loop;
                  Send_To_Pane (T, Pane_Idx, RB);
               end;
            end if;
         end;
      end if;
      --  Track per-pane OSC 7 CWD; auto-sync SFTP only when Follow_CWD is on and active.
      if P.Screen.CWD_Len > 0 then
         declare
            CWD : constant String := VT_Screen.Current_CWD (P.Screen);
         begin
            if CWD'Length /= P.Last_CW_Len
              or else CWD /= P.Last_CWD (1 .. P.Last_CW_Len)
            then
               declare
                  N : constant Natural := Natural'Min (CWD'Length, P.Last_CWD'Length);
               begin
                  P.Last_CWD (1 .. N) := CWD (CWD'First .. CWD'First + N - 1);
                  P.Last_CW_Len := N;
               end;
               if T.SFTP.Ready and then T.Files_Pane.Follow_CWD
                 and then Pane_Idx = T.Active_Pane
                 and then not CuSSH_SFTP_Client.Is_Busy (T.SFTP)
               then
                  CuSSH_SFTP_Client.Request_List_Dir (T.SFTP, T.SSH, CWD, OK);
               end if;
            end if;
         end;
      end if;
   end Process_Pane_VT_Effects;

   procedure Handle_Tmux_Pane_Line
     (T       : Host_Tab_Access;
      Line    : String;
      Is_Init : Boolean)
   is
      --  Expected format after tag + space: "%<id> <0|1> <cwd>"
      Pos : Positive := Line'First;
      PID : Integer := -1;
      Act : Boolean := False;
      Slot : Natural := 0;
      OK  : Boolean;
   begin
      if T = null or else Pos > Line'Last or else Line (Pos) /= '%' then
         return;
      end if;
      Pos := Pos + 1;
      PID := 0;
      while Pos <= Line'Last and then Line (Pos) in '0' .. '9' loop
         if PID < 1_000_000 then
            PID := PID * 10 + (Character'Pos (Line (Pos)) - Character'Pos ('0'));
         end if;
         Pos := Pos + 1;
      end loop;
      if Pos > Line'Last or else Line (Pos) /= ' ' then
         return;
      end if;
      Pos := Pos + 1;
      if Pos <= Line'Last then
         Act := (Line (Pos) = '1');
         Pos := Pos + 1;
      end if;
      if Pos <= Line'Last and then Line (Pos) = ' ' then
         Pos := Pos + 1;
      end if;

      declare
         CWD : constant String := (if Pos <= Line'Last then Line (Pos .. Line'Last) else "");
      begin
         if Is_Init then
            if T.Tmux_Found_Count >= 2 then
               return;
            end if;
            T.Tmux_Found_Count := T.Tmux_Found_Count + 1;
            Slot := T.Tmux_Found_Count;
            T.Tmux_Found_IDs (Slot) := PID;
            if Slot = 2 and then T.Pane_Count < 2 then
               declare
                  NP : constant Pane_Access := new Pane_State;
               begin
                  NP.Active := True;
                  VT_Screen.Initialize (NP.Screen, 80, 24);
                  T.Panes (2) := NP;
                  T.Pane_Count := 2;
               end;
            end if;
            if T.Panes (Slot) /= null then
               T.Panes (Slot).Tmux_Pane := PID;
            end if;
            if Act then
               T.Active_Pane := Slot;
            end if;
         else
            for I in 1 .. T.Pane_Count loop
               if T.Panes (I) /= null and then T.Panes (I).Tmux_Pane = PID then
                  Slot := I;
                  exit;
               end if;
            end loop;
            if Slot = 0 then
               for I in 1 .. T.Pane_Count loop
                  if T.Panes (I) /= null and then T.Panes (I).Tmux_Pane < 0 then
                     T.Panes (I).Tmux_Pane := PID;
                     Slot := I;
                     exit;
                  end if;
               end loop;
            end if;
            if Slot = 0 and then T.Pane_Count = 1 and then T.Panes (1) /= null then
               T.Panes (1).Tmux_Pane := PID;
               Slot := 1;
            end if;
         end if;

         if Slot in 1 .. T.Pane_Count and then T.Panes (Slot) /= null and then CWD'Length > 0 then
            declare
               N : constant Natural := Natural'Min (CWD'Length, T.Panes (Slot).Last_CWD'Length);
            begin
               if N /= T.Panes (Slot).Last_CW_Len
                 or else CWD (CWD'First .. CWD'First + N - 1)
                         /= T.Panes (Slot).Last_CWD (1 .. T.Panes (Slot).Last_CW_Len)
               then
                  T.Panes (Slot).Last_CWD (1 .. N) := CWD (CWD'First .. CWD'First + N - 1);
                  T.Panes (Slot).Last_CW_Len := N;
                  if T.SFTP.Ready and then T.Files_Pane.Follow_CWD
                    and then Slot = T.Active_Pane
                    and then not CuSSH_SFTP_Client.Is_Busy (T.SFTP)
                  then
                     CuSSH_SFTP_Client.Request_List_Dir (T.SFTP, T.SSH, CWD, OK);
                  end if;
               end if;
            end;
         end if;
      end;
   end Handle_Tmux_Pane_Line;

   procedure Open_Token_Popup
     (App      : in out App_State;
      X, Y     : Natural;
      Path     : String;
      Exists   : Boolean;
      Is_Dir   : Boolean;
      Is_Reg   : Boolean;
      Line_No  : Natural)
   is
      pragma Unreferenced (Line_No);
      N : constant Natural := Natural'Min (Path'Length, App.Ctx_Path'Length);
   begin
      App.Ctx_Path := [others => ' '];
      if N > 0 then
         App.Ctx_Path (1 .. N) := Path (Path'First .. Path'First + N - 1);
      end if;
      App.Ctx_Path_Len := N;
      App.Ctx_Is_Dir := Is_Dir;

      Popups.Clear (App.Popup_Model);
      if Exists and then Is_Reg then
         Popups.Add (App.Popup_Model, Popups.ROOT, "Edit in CuBit Text (Auto-Push)",
                     CMD_EDIT_REMOTE, Has_Icon => True, Picture => Icons.Document_File);
         Popups.Add (App.Popup_Model, Popups.ROOT, "Upload to Multiple Hosts...",
                     CMD_BROADCAST_UP, Has_Icon => True, Picture => Icons.Network);
         Popups.Add (App.Popup_Model, Popups.ROOT, "Download to Documents",
                     CMD_DOWNLOAD_FILE, Has_Icon => True, Picture => Icons.Copy);
         Popups.Add_Separator (App.Popup_Model, Popups.ROOT);
      elsif Exists and then Is_Dir then
         Popups.Add (App.Popup_Model, Popups.ROOT, "Open Terminal Here",
                     CMD_TERM_IN_DIR, Has_Icon => True, Picture => Icons.Add_Pane);
         Popups.Add (App.Popup_Model, Popups.ROOT, "Browse in Files Drawer",
                     CMD_BROWSE_DIR, Has_Icon => True, Picture => Icons.Folder);
         Popups.Add_Separator (App.Popup_Model, Popups.ROOT);
      end if;

      Popups.Add (App.Popup_Model, Popups.ROOT, "Copy Selection", CMD_COPY,
                  Has_Icon => True, Picture => Icons.Copy);
      Popups.Add (App.Popup_Model, Popups.ROOT, "Paste", CMD_PASTE,
                  Has_Icon => True, Picture => Icons.Paste);
      Popups.Add_Separator (App.Popup_Model, Popups.ROOT);
      Popups.Add (App.Popup_Model, Popups.ROOT, "Split Pane Right", CMD_SPLIT_HERE,
                  Has_Icon => True, Picture => Icons.Add_Pane);
      Popups.Add (App.Popup_Model, Popups.ROOT, "Split Pane Down", CMD_SPLIT_DOWN,
                  Has_Icon => True, Picture => Icons.Add_Pane);
      Popups.Add (App.Popup_Model, Popups.ROOT, "Pop Out Terminal", CMD_POPOUT_WIN,
                  Has_Icon => True, Picture => Icons.New_Tab);
      Popups.Add (App.Popup_Model, Popups.ROOT, "Refresh Files Drawer", CMD_REFRESH_SFTP,
                  Has_Icon => True, Picture => Icons.Refresh);

      Popups.Open (App.Popup_State, App.Popup_Model, X, Y, (0, 0, App.Width, App.Height));
   end Open_Token_Popup;

   procedure Execute_Popup_Command (App : in out App_State; Cmd : Popups.Command) is
      T  : constant Host_Tab_Access := Active_Session_Ptr (App);
      P  : constant Pane_Access := Active_Pane_Ptr (T);
      OK : Boolean;
   begin
      case Cmd is
         when CMD_COPY =>
            if P /= null and then P.Selection.Active then
               Term.Extract_Selection (P.Screen, P.Selection, App.Copy_Out, App.Copy_Len);
               if App.Copy_Len > 0 then
                  App.Copy_Pending := True;
                  Set_Status (App, "Copied selection to clipboard");
               end if;
            end if;

         when CMD_PASTE =>
            App.Paste_Req := True;

         when CMD_SPLIT_HERE =>
            if T /= null then
               Open_Split_Pane (App, T, Stacked => False);
            end if;

         when CMD_SPLIT_DOWN =>
            if T /= null then
               Open_Split_Pane (App, T, Stacked => True);
            end if;

         when CMD_EDIT_REMOTE =>
            if T /= null and then App.Ctx_Path_Len > 0 then
               CuSSH_SFTP_Client.Request_Download
                 (T.SFTP, T.SSH, App.Ctx_Path (1 .. App.Ctx_Path_Len), True, OK);
               Set_Status (App, "Downloading " & App.Ctx_Path (1 .. App.Ctx_Path_Len) & " for CuBit Text...");
            end if;

         when CMD_DOWNLOAD_FILE =>
            if T /= null and then App.Ctx_Path_Len > 0 then
               CuSSH_SFTP_Client.Request_Download
                 (T.SFTP, T.SSH, App.Ctx_Path (1 .. App.Ctx_Path_Len), False, OK);
               Set_Status (App, "Downloading " & App.Ctx_Path (1 .. App.Ctx_Path_Len) & "...");
            end if;

         when CMD_BROADCAST_UP =>
            if T /= null and then App.Ctx_Path_Len > 0 then
               Open_Broadcast_Upload_Modal
                 (App, From_Remote => True, Src_Tab => T,
                  Src_Path => App.Ctx_Path (1 .. App.Ctx_Path_Len));
            end if;

         when CMD_BROWSE_DIR =>
            if T /= null and then App.Ctx_Path_Len > 0 then
               if T.View_Mode = Card_Term then
                  T.View_Mode := Card_Split;
               end if;
               T.Files_Pane.Open := True;
               T.Files_Pane.Follow_CWD := False;
               CuSSH_SFTP_Client.Request_List_Dir
                 (T.SFTP, T.SSH, App.Ctx_Path (1 .. App.Ctx_Path_Len), OK);
            end if;

         when CMD_TERM_IN_DIR =>
            if T /= null and then App.Ctx_Path_Len > 0 then
               if T.Pane_Count < 2 then
                  Open_Split_Pane (App, T, Stacked => False, Start_Dir => App.Ctx_Path (1 .. App.Ctx_Path_Len));
               else
                  declare
                     Line : constant String :=
                       "cd '" & App.Ctx_Path (1 .. App.Ctx_Path_Len) & "'" & ASCII.CR;
                     B    : Byte_Seq (0 .. N32 (Line'Length) - 1);
                  begin
                     for I in Line'Range loop
                        B (N32 (I - Line'First)) := Byte (Character'Pos (Line (I)));
                     end loop;
                     Send_To_Active_Pane (T, B);
                  end;
               end if;
            end if;

         when CMD_REFRESH_SFTP =>
            if T /= null and then T.SFTP.Ready then
               CuSSH_SFTP_Client.Request_List_Dir
                 (T.SFTP, T.SSH, CuSSH_SFTP_Client.Dir_Path (T.SFTP), OK);
            end if;

         when CMD_POPOUT_WIN =>
            Queue_Tab_In_New_Window (App, T);

         when others =>
            null;
      end case;
   end Execute_Popup_Command;

   procedure Sync_Menu_Model (App : in out App_State) is
      Raw_T     : constant Host_Tab_Access := Active_Tab_Ptr (App);
      T         : constant Host_Tab_Access := Session_Of (Raw_T);
      Has_Tab   : constant Boolean := Raw_T /= null;
      Has_Sess  : constant Boolean := T /= null;
      Connected : constant Boolean := Has_Sess and then T.Net = Net_Connected;
      Has_Split : constant Boolean := Has_Sess and then T.Pane_Count >= 2;
      Can_Split : constant Boolean := Has_Sess and then T.Pane_Count < 2;
      SFTP_OK   : constant Boolean := Has_Sess and then T.SFTP.Ready;
   begin
      for I in 1 .. App.Menu_Model.Item_Count loop
         case App.Menu_Model.Items (I).Command is
            when MCMD_POPOUT =>
               App.Menu_Model.Items (I).Enabled := Has_Sess;
            when MCMD_CLOSE_TAB =>
               App.Menu_Model.Items (I).Enabled := Has_Tab;
            when MCMD_COPY | MCMD_PASTE | MCMD_CLEAR =>
               App.Menu_Model.Items (I).Enabled := Connected;
            when MCMD_SPLIT_R | MCMD_SPLIT_D =>
               App.Menu_Model.Items (I).Enabled := Can_Split;
            when MCMD_SWAP_PANES | MCMD_TOGGLE_ORIENT | MCMD_CLOSE_PANE =>
               App.Menu_Model.Items (I).Enabled := Has_Split;
            when MCMD_TOGGLE_FILES =>
               App.Menu_Model.Items (I).Enabled := Has_Sess;
               App.Menu_Model.Items (I).Checked := Has_Sess and then T.View_Mode /= Card_Term;
            when MCMD_BROADCAST_UP =>
               App.Menu_Model.Items (I).Enabled := True;
            when MCMD_FOLLOW_CWD =>
               App.Menu_Model.Items (I).Enabled := Has_Sess;
               App.Menu_Model.Items (I).Checked := Has_Sess and then T.Files_Pane.Follow_CWD;
            when MCMD_DOCK_LEFT =>
               App.Menu_Model.Items (I).Enabled := Has_Sess;
               App.Menu_Model.Items (I).Checked := Has_Sess and then T.Files_On_Left;
            when MCMD_REFRESH_FILES | MCMD_PARENT_DIR =>
               App.Menu_Model.Items (I).Enabled := SFTP_OK;
            when MCMD_TOGGLE_HOSTS =>
               App.Menu_Model.Items (I).Enabled := True;
               App.Menu_Model.Items (I).Checked := App.Drawer.Open;
            when MCMD_WS_SINGLE =>
               App.Menu_Model.Items (I).Enabled := True;
               App.Menu_Model.Items (I).Checked := (App.WS_Layout = WS_Single);
            when MCMD_WS_VERTICAL =>
               App.Menu_Model.Items (I).Enabled := True;
               App.Menu_Model.Items (I).Checked := (App.WS_Layout = WS_Vertical);
            when MCMD_WS_HORIZONTAL =>
               App.Menu_Model.Items (I).Enabled := True;
               App.Menu_Model.Items (I).Checked := (App.WS_Layout = WS_Horizontal);
            when others =>
               null;
         end case;
      end loop;
   end Sync_Menu_Model;

   procedure Execute_Menu_Command (App : in out App_State; Cmd : Natural) is
      Raw_T : constant Host_Tab_Access := Active_Tab_Ptr (App);
      T     : constant Host_Tab_Access := Session_Of (Raw_T);
      OK    : Boolean;
   begin
      case Cmd is
         when MCMD_NEW_CONN =>
            Open_Connect_Modal (App, Field_Host);
         when MCMD_NEW_WIN =>
            Queue_New_Window (App, "");
         when MCMD_POPOUT =>
            Queue_Tab_In_New_Window (App, T);
         when MCMD_CLOSE_TAB =>
            if App.Active_Tab in 1 .. App.Tab_Count then
               Close_Tab (App, App.Active_Tab);
            end if;
         when MCMD_ABOUT =>
            App.About_Open := True;
         when MCMD_QUIT =>
            App.Quit_Flag := True;
         when MCMD_COPY =>
            Execute_Popup_Command (App, CMD_COPY);
         when MCMD_PASTE =>
            App.Paste_Req := True;
         when MCMD_CLEAR =>
            if T /= null and then T.Net = Net_Connected then
               Send_To_Active_Pane (T, [0 => 16#0C#]);  --  Ctrl+L
            end if;
         when MCMD_SPLIT_R =>
            if T /= null then
               Open_Split_Pane (App, T, Stacked => False);
            end if;
         when MCMD_SPLIT_D =>
            if T /= null then
               Open_Split_Pane (App, T, Stacked => True);
            end if;
         when MCMD_SWAP_PANES =>
            Swap_Panes (App, T);
         when MCMD_TOGGLE_ORIENT =>
            if T /= null and then T.Pane_Count >= 2 then
               T.Split_Stacked := not T.Split_Stacked;
               T.Pane_Split_Pos := 0;
               Set_Status
                 (App,
                  (if T.Split_Stacked then "Stacked panes vertically (Top / Bottom)"
                   else "Arranged panes side by side (Left | Right)"));
            end if;
         when MCMD_CLOSE_PANE =>
            if T /= null and then T.Pane_Count >= 2 then
               Close_Split_Pane (App, T, T.Active_Pane);
            end if;
         when MCMD_TOGGLE_FILES =>
            if T /= null then
               if T.View_Mode = Card_Term then
                  Set_Card_View_Mode (App, T, Card_Split);
               else
                  Set_Card_View_Mode (App, T, Card_Term);
               end if;
            end if;
         when MCMD_BROADCAST_UP =>
            --  If a remote file is currently selected in active host's Files pane,
            --  pre-select it as the remote broadcast source; otherwise open local picker!
            if T /= null and then T.SFTP.Ready and then T.SFTP.Entries /= null
              and then T.Files_Pane.Selected >= 2
              and then T.Files_Pane.Selected - 1 <= T.SFTP.Entry_Count
              and then not T.SFTP.Entries (T.Files_Pane.Selected - 1).Is_Dir
            then
               declare
                  E    : CuSSH_SFTP_Client.Dir_Entry renames T.SFTP.Entries (T.Files_Pane.Selected - 1);
                  Full : String (1 .. SSH_SFTP.Max_Path_Bytes);
                  FLen : Natural := 0;
               begin
                  CuSSH_SFTP_Client.Resolve_Path
                    (CuSSH_SFTP_Client.Dir_Path (T.SFTP), E.Name (1 .. E.Name_Len), Full, FLen);
                  Open_Broadcast_Upload_Modal
                    (App, From_Remote => True, Src_Tab => T,
                     Src_Path => Full (1 .. FLen), File_Name => E.Name (1 .. E.Name_Len));
               end;
            else
               Open_Broadcast_Upload_Modal (App, From_Remote => False);
            end if;
         when MCMD_FOLLOW_CWD =>
            if T /= null then
               T.Files_Pane.Follow_CWD := not T.Files_Pane.Follow_CWD;
               if T.Files_Pane.Follow_CWD then
                  Sync_SFTP_To_Active_Pane (T);
                  Set_Status (App, "Session Files now following active terminal CWD");
               else
                  Set_Status (App, "Session Files CWD following paused");
               end if;
            end if;
         when MCMD_DOCK_LEFT =>
            if T /= null then
               Set_Files_Side (App, T, On_Left => not T.Files_On_Left);
            end if;
         when MCMD_REFRESH_FILES =>
            if T /= null and then T.SFTP.Ready and then not CuSSH_SFTP_Client.Is_Busy (T.SFTP) then
               CuSSH_SFTP_Client.Request_List_Dir
                 (T.SFTP, T.SSH, CuSSH_SFTP_Client.Dir_Path (T.SFTP), OK);
            end if;
         when MCMD_PARENT_DIR =>
            if T /= null and then T.SFTP.Ready and then not CuSSH_SFTP_Client.Is_Busy (T.SFTP) then
               declare
                  Up : String (1 .. SSH_SFTP.Max_Path_Bytes);
                  UL : Natural;
               begin
                  T.Files_Pane.Follow_CWD := False;
                  CuSSH_SFTP_Client.Resolve_Path
                    (CuSSH_SFTP_Client.Dir_Path (T.SFTP), "..", Up, UL);
                  CuSSH_SFTP_Client.Request_List_Dir (T.SFTP, T.SSH, Up (1 .. UL), OK);
               end;
            end if;
         when MCMD_TOGGLE_HOSTS =>
            App.Drawer.Open := not App.Drawer.Open;
         when MCMD_WS_SINGLE =>
            Set_Workspace_Layout (App, WS_Single);
         when MCMD_WS_VERTICAL =>
            Set_Workspace_Layout (App, WS_Vertical);
         when MCMD_WS_HORIZONTAL =>
            Set_Workspace_Layout (App, WS_Horizontal);
         when others =>
            null;
      end case;
   end Execute_Menu_Command;

   Hex_Tab : constant array (0 .. 15) of Character := "0123456789abcdef";

   function Short_FP (FP : Bytes_32) return String is
      Out_S : String (1 .. 23) := [others => ':'];
      P     : Positive := 1;
   begin
      for I in N32 range 0 .. 7 loop
         Out_S (P)     := Hex_Tab (Natural (Shift_Right (FP (I), 4)));
         Out_S (P + 1) := Hex_Tab (Natural (FP (I) and 16#0F#));
         P := P + 3;
      end loop;
      return "SHA256:" & Out_S & "...";
   end Short_FP;

   procedure Pump_Tab
     (App        : in out App_State;
      T          : Host_Tab_Access;
      Is_Active  : Boolean;
      Dirty_Flag : in out Boolean)
   is
      RX_Chunk : Byte_Seq (0 .. 16_383);
      TX_Chunk : Byte_Seq (0 .. 16_383);
      Got      : Natural;
      Put_N    : Natural;
      Acc      : N32;
      Taken    : N32;
      Evt      : SSH_Session.Event;
      SE       : CuSSH_SFTP_Client.SFTP_Event;
      OK       : Boolean;
   begin
      if T = null or else T.Net = Net_Disconnected or else T.Net = Net_Error then
         return;
      end if;

      --  0. Execute deferred FIDO2 security key touch signing ONLY AFTER
      --  Render has painted and presented the "Touch Your Security Key" prompt!
      if T.SK_Pending_Sign and then T.SK_Prompt_Painted then
         T.SK_Pending_Sign := False;
         T.SK_Prompt_Painted := False;
         declare
            Sig     : HP.Byte_64 := [others => 0];
            Flags   : Unsigned_8 := 0;
            Counter : Unsigned_32 := 0;
            Retries : Natural := 0;
            FIDO_St : Unsigned_64 := HP.FIDO2_Transport_Err;
            S_Sig   : Bytes_64 := [others => 0];
         begin
            HWKey_Sign_SSH
              (App          => App,
               PIN          => T.SK_PIN (1 .. T.SK_PIN_Len),
               RP_ID        => T.SK_RP_ID (1 .. T.SK_RP_Len),
               Challenge    => T.SK_Challenge,
               Cred_ID      => T.SK_Cred_ID,
               Cred_ID_Len  => T.SK_Cred_ID_Len,
               Sig_Out      => Sig,
               Flags_Out    => Flags,
               Counter_Out  => Counter,
               Retries_Left => Retries,
               Status_Code  => FIDO_St);
            Wipe_Tab_SK_PIN (T);
            if FIDO_St = HP.FIDO2_OK then
               for I in 0 .. 63 loop
                  S_Sig (N32 (I)) := Byte (Sig (I));
               end loop;
               SSH_Session.Complete_FIDO2_Sign (T.SSH, S_Sig, Byte (Flags), Counter);
               Write_Local_Banner
                 (T.Panes (1),
                  ASCII.ESC & "[32mHardware key signed challenge — completing authentication..."
                  & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
               if Is_Active then
                  Set_Status (App, "Security key signed — authenticating...");
               end if;
            else
               declare
                  Reason : constant String := FIDO2_Error_Text (FIDO_St, Retries);
               begin
                  Write_Local_Banner
                    (T.Panes (1),
                     ASCII.ESC & "[1;31mFIDO2 sign failed: " & Reason
                     & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
                  if Is_Active then
                     Set_Status (App, "FIDO2 sign failed: " & Reason);
                  end if;
                  if T.SSH.Interactive_Auth then
                     T.SSH.Phase := SSH_Session.Phase_Wait_Auth_Choice;
                     for S_Idx in 1 .. App.Tab_Count loop
                        if App.Tabs (S_Idx) = T then
                           Open_Auth_Modal (App, S_Idx, Reason);
                           exit;
                        end if;
                     end loop;
                  else
                     T.Net := Net_Error;
                  end if;
               end;
               Dirty_Flag := True;
               return;
            end if;
         end;
         Dirty_Flag := True;
      end if;

      --  1. Check TCP connection state
      if T.Net = Net_Connecting_TCP then
         declare
            St : constant Unsigned_32 := CuBit.Net_Channels.Status (T.Stream);
         begin
            if St = NCL.Status_Open then
               T.Net := Net_SSH_Handshaking;
               SSH_Session.Start (T.SSH);
               Dirty_Flag := True;
            elsif St >= NCL.Status_Reset then
               T.Net := Net_Error;
               Write_Local_Banner
                 (T.Panes (1),
                  ASCII.ESC & "[1;31mTCP connection failed." & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
               Set_Status (App, "TCP connection failed to " & T.Host (1 .. T.Host_Len));
               Dirty_Flag := True;
               return;
            end if;
         end;
      end if;

      --  2. Read available bytes from netstack ring into SSH_Session
      loop
         CuBit.Net_Channels.Read (T.Stream, RX_Chunk'Address, RX_Chunk'Length, Got);
         exit when Got = 0;
         SSH_Session.Feed_RX (T.SSH, RX_Chunk (0 .. N32 (Got) - 1), Acc);
         Dirty_Flag := True;
      end loop;

      --  3. Advance SSH_Session state machine
      loop
         SSH_Session.Poll_Event (T.SSH, Evt);
         exit when Evt.Kind = SSH_Session.Evt_None;
         Dirty_Flag := True;

         case Evt.Kind is
            when SSH_Session.Evt_Connected =>
               T.Net := Net_Connected;
               Record_Recent_Host
                 (App,
                  T.User (1 .. T.User_Len) & "@" & T.Host (1 .. T.Host_Len)
                  & ":" & Trim_Port (T.Port));
               Write_Local_Banner
                 (T.Panes (1),
                  ASCII.ESC & "[32mVerified host key " & Short_FP (T.SSH.Host_Key_FP)
                  & " | " & Crypto_Badge_Text (T) & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
               if T.Use_Tmux_CC then
                  T.Panes (1).Tmux_Pane := -1;
                  T.Tmux_Initialized := False;
                  T.Tmux_Cur_Block := Blk_Ignore;
                  T.Tmux_Found_Count := 0;
                  SSH_Session.Open_Exec_PTY
                    (T.SSH,
                     "stty -echo 2>/dev/null; "
                     & "if command -v tmux >/dev/null 2>&1; then "
                     & "exec tmux -CC new-session -A -s cussh; "
                     & "else printf '__CUSSH_PLAIN__\n'; stty echo 2>/dev/null; "
                     & "exec ${SHELL:-/bin/sh} -l; fi",
                     T.Panes (1).Last_Cols, T.Panes (1).Last_Rows, T.Tmux_Ch);
               elsif T.Start_Dir_Len > 0 then
                  SSH_Session.Open_Exec_PTY
                    (T.SSH,
                     "cd '" & T.Start_Dir (1 .. T.Start_Dir_Len) & "' && exec ${SHELL:-/bin/sh} -l",
                     T.Panes (1).Last_Cols, T.Panes (1).Last_Rows, T.Panes (1).Channel);
               else
                  SSH_Session.Open_Shell
                    (T.SSH, T.Panes (1).Last_Cols, T.Panes (1).Last_Rows, T.Panes (1).Channel);
               end if;
               --  Automatically open sibling SFTP v3 channel on the SAME SSH connection!
               declare
                  SFTP_Ch : SSH_Session.Channel_Ref;
               begin
                  SSH_Session.Open_SFTP (T.SSH, SFTP_Ch);
                  T.SFTP.Channel := SFTP_Ch;
               end;
               if Is_Active then
                  Set_Status (App, "Connected · " & Crypto_Badge_Text (T));
               end if;

            when SSH_Session.Evt_Channel_Open =>
               if Evt.Channel = T.SFTP.Channel and then T.SFTP.Channel /= SSH_Session.No_Channel then
                  CuSSH_SFTP_Client.Start (T.SFTP, T.SSH, SSH_Session.Channel_Slot (T.SFTP.Channel));
               end if;

            when SSH_Session.Evt_Channel_Data =>
               if Evt.Channel = T.SFTP.Channel then
                  CuSSH_SFTP_Client.Feed_Data
                    (T.SFTP, T.SSH.Event_Data (0 .. Evt.Data_Len - 1));
               elsif T.Use_Tmux_CC and then Evt.Channel = T.Tmux_Ch then
                  --  Route through stock tmux -CC control-mode parser (with
                  --  reattach restore, live CWD sync, and plain-shell fallback).
                  declare
                     CC_Evt : CuSSH_Tmux_CC.CC_Event;
                     Ready  : Boolean;
                     Cmd    : Byte_Seq (0 .. 511);
                     CLen   : N32;
                  begin
                     for I in 0 .. Evt.Data_Len - 1 loop
                        CuSSH_Tmux_CC.Feed_Byte (T.Tmux, T.SSH.Event_Data (I), CC_Evt, Ready);
                        if Ready then
                           case CC_Evt.Kind is
                              when CuSSH_Tmux_CC.CC_Plain_Fallback =>
                                 --  Remote host does not have tmux: switch seamlessly to direct shell!
                                 T.Use_Tmux_CC := False;
                                 T.Panes (1).Channel := T.Tmux_Ch;
                                 T.Tmux_Ch := SSH_Session.No_Channel;
                                 CuSSH_Tmux_CC.Reset (T.Tmux);
                                 if Is_Active then
                                    Set_Status (App, "Connected (no remote tmux — using plain shell)");
                                 end if;
                                 --  Flush any remaining bytes in this SSH packet directly to Pane 1.
                                 if I + 1 < Evt.Data_Len then
                                    declare
                                       Rem_Len  : constant Natural := Natural (Evt.Data_Len - (I + 1));
                                       VT_Bytes : VT_Scanner.Byte_Array (0 .. Rem_Len - 1);
                                    begin
                                       for K in VT_Bytes'Range loop
                                          VT_Bytes (K) := Unsigned_8 (T.SSH.Event_Data (I + 1 + N32 (K)));
                                       end loop;
                                       VT_Screen.Write (T.Panes (1).Screen, VT_Bytes);
                                       Process_Pane_VT_Effects (T, 1);
                                    end;
                                 end if;
                                 exit;

                              when CuSSH_Tmux_CC.CC_Session_Changed =>
                                 if not T.Tmux_Initialized then
                                    T.Tmux_Initialized := True;
                                    T.Tmux_Found_Count := 0;
                                    CuSSH_Tmux_CC.Encode_Resize_Client
                                      (T.Panes (1).Last_Cols, T.Panes (1).Last_Rows, Cmd, CLen);
                                    SSH_Session.Send_Channel_Data
                                      (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. CLen - 1), OK);
                                    CuSSH_Tmux_CC.Encode_Enable_Passthrough (Cmd, CLen);
                                    SSH_Session.Send_Channel_Data
                                      (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. CLen - 1), OK);
                                    CuSSH_Tmux_CC.Encode_List_Panes ("__INIT__", Cmd, CLen);
                                    SSH_Session.Send_Channel_Data
                                      (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. CLen - 1), OK);
                                 end if;

                              when CuSSH_Tmux_CC.CC_Block_Begin =>
                                 T.Tmux_Cur_Block := Blk_Ignore;
                                 T.Tmux_Cap_Lines := 0;
                                 T.Tmux_Cap_Blanks := 0;

                              when CuSSH_Tmux_CC.CC_Block_Line =>
                                 declare
                                    L : constant Natural := Natural (CC_Evt.Output_Len);
                                    S : String (1 .. L);
                                 begin
                                    for K in 1 .. L loop
                                       S (K) := Character'Val (Natural (T.Tmux.Output (N32 (K - 1))));
                                    end loop;
                                    if L >= 9 and then S (1 .. 9) = "__INIT__ " then
                                       T.Tmux_Cur_Block := Blk_List_Panes;
                                       Handle_Tmux_Pane_Line (T, S (10 .. L), Is_Init => True);
                                    elsif L >= 8 and then S (1 .. 8) = "__CWD__ " then
                                       Handle_Tmux_Pane_Line (T, S (9 .. L), Is_Init => False);
                                    elsif S = "__CAP_1__" then
                                       T.Tmux_Cur_Block := Blk_Capture_Pane_1;
                                       T.Tmux_Cap_Lines := 0;
                                       T.Tmux_Cap_Blanks := 0;
                                    elsif S = "__CAP_2__" then
                                       T.Tmux_Cur_Block := Blk_Capture_Pane_2;
                                       T.Tmux_Cap_Lines := 0;
                                       T.Tmux_Cap_Blanks := 0;
                                    elsif T.Tmux_Cur_Block in Blk_Capture_Pane_1 | Blk_Capture_Pane_2 then
                                       declare
                                          Slot : constant Positive :=
                                            (if T.Tmux_Cur_Block = Blk_Capture_Pane_1 then 1 else 2);
                                       begin
                                          if Slot <= T.Pane_Count and then T.Panes (Slot) /= null then
                                             if L = 0 then
                                                T.Tmux_Cap_Blanks := T.Tmux_Cap_Blanks + 1;
                                             else
                                                if T.Tmux_Cap_Lines = 0 then
                                                   VT_Screen.Write_String
                                                     (T.Panes (Slot).Screen,
                                                      ASCII.ESC & "[2J" & ASCII.ESC & "[H");
                                                else
                                                   for B_Idx in 1 .. T.Tmux_Cap_Blanks + 1 loop
                                                      pragma Unreferenced (B_Idx);
                                                      VT_Screen.Write_String
                                                        (T.Panes (Slot).Screen, ASCII.CR & ASCII.LF);
                                                   end loop;
                                                end if;
                                                T.Tmux_Cap_Blanks := 0;
                                                declare
                                                   VT_Bytes : VT_Scanner.Byte_Array (0 .. L - 1);
                                                begin
                                                   for K in VT_Bytes'Range loop
                                                      VT_Bytes (K) := Unsigned_8 (T.Tmux.Output (N32 (K)));
                                                   end loop;
                                                   VT_Screen.Write (T.Panes (Slot).Screen, VT_Bytes);
                                                end;
                                                T.Tmux_Cap_Lines := T.Tmux_Cap_Lines + 1;
                                             end if;
                                          end if;
                                       end;
                                    end if;
                                 end;

                              when CuSSH_Tmux_CC.CC_Block_End =>
                                 if T.Tmux_Cur_Block = Blk_List_Panes and then T.Tmux_Found_Count > 0 then
                                    if T.Tmux_Found_IDs (1) >= 0 then
                                       CuSSH_Tmux_CC.Encode_Capture_Pane
                                         ("__CAP_1__", Natural (T.Tmux_Found_IDs (1)), Cmd, CLen);
                                       SSH_Session.Send_Channel_Data
                                         (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. CLen - 1), OK);
                                    end if;
                                    if T.Tmux_Found_Count >= 2 and then T.Tmux_Found_IDs (2) >= 0 then
                                       CuSSH_Tmux_CC.Encode_Capture_Pane
                                         ("__CAP_2__", Natural (T.Tmux_Found_IDs (2)), Cmd, CLen);
                                       SSH_Session.Send_Channel_Data
                                         (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. CLen - 1), OK);
                                    end if;
                                    T.Tmux_Found_Count := 0;
                                    Sync_SFTP_To_Active_Pane (T);
                                 end if;
                                 T.Tmux_Cur_Block := Blk_Ignore;

                              when CuSSH_Tmux_CC.CC_Output =>
                                 if CC_Evt.Output_Len > 0 then
                                    declare
                                       Target_Idx : Positive := 1;
                                       VT_Bytes   : VT_Scanner.Byte_Array (0 .. Natural (CC_Evt.Output_Len) - 1);
                                    begin
                                       if T.Panes (1) /= null and then T.Panes (1).Tmux_Pane < 0 then
                                          T.Panes (1).Tmux_Pane := CC_Evt.Pane_ID;
                                       elsif T.Pane_Count = 2 and then T.Panes (2) /= null
                                         and then T.Panes (2).Tmux_Pane = CC_Evt.Pane_ID
                                       then
                                          Target_Idx := 2;
                                       elsif T.Pane_Count = 2 and then T.Panes (2) /= null
                                         and then T.Panes (2).Tmux_Pane < 0
                                         and then CC_Evt.Pane_ID /= T.Panes (1).Tmux_Pane
                                       then
                                          T.Panes (2).Tmux_Pane := CC_Evt.Pane_ID;
                                          Target_Idx := 2;
                                       end if;
                                       for K in VT_Bytes'Range loop
                                          VT_Bytes (K) := Unsigned_8 (T.Tmux.Output (N32 (K)));
                                       end loop;
                                       if T.Panes (Target_Idx) /= null then
                                          VT_Screen.Write (T.Panes (Target_Idx).Screen, VT_Bytes);
                                          Process_Pane_VT_Effects (T, Target_Idx);
                                       end if;
                                    end;
                                 end if;

                              when others =>
                                 null;
                           end case;
                        end if;
                     end loop;
                  end;
               else
                  --  Direct multiplexed shell channel -> matching pane VT_Screen!
                  for I in 1 .. T.Pane_Count loop
                     if T.Panes (I) /= null and then T.Panes (I).Channel = Evt.Channel then
                        declare
                           VT_Bytes : VT_Scanner.Byte_Array (0 .. Natural (Evt.Data_Len) - 1);
                        begin
                           for K in VT_Bytes'Range loop
                              VT_Bytes (K) := Unsigned_8 (T.SSH.Event_Data (N32 (K)));
                           end loop;
                           VT_Screen.Write (T.Panes (I).Screen, VT_Bytes);
                           Process_Pane_VT_Effects (T, I);
                        end;
                        exit;
                     end if;
                  end loop;
               end if;

            when SSH_Session.Evt_Need_Host_Key =>
               Write_Local_Banner
                 (T.Panes (1),
                  ASCII.ESC & "[33mNew host key " & Short_FP (T.SSH.Host_Key_FP)
                  & " for " & T.Host (1 .. T.Host_Len)
                  & " approved and pinned in this session" & ASCII.ESC & "[0m"
                  & ASCII.CR & ASCII.LF);
               SSH_Session.Complete_Host_Key_Approval (T.SSH, True);

            when SSH_Session.Evt_Need_Auth =>
               declare
                  Methods : constant String := SSH_Session.Server_Auth_Methods (T.SSH);
               begin
                  Write_Local_Banner
                    (T.Panes (1),
                     ASCII.ESC & "[32mHandshake complete" & ASCII.ESC & "[0m · Host key "
                     & Short_FP (T.SSH.Host_Key_FP)
                     & " · Server accepts: "
                     & (if Methods'Length > 0 then Methods else "password")
                     & ASCII.CR & ASCII.LF);
                  if Is_Active then
                     Set_Status
                       (App,
                        "Authenticate to " & T.Title (1 .. T.Title_Len)
                        & " (" & (if Methods'Length > 0 then Methods else "password") & ")");
                  end if;
                  for S_Idx in 1 .. App.Tab_Count loop
                     if App.Tabs (S_Idx) = T then
                        Open_Auth_Modal (App, S_Idx);
                        exit;
                     end if;
                  end loop;
               end;

            when SSH_Session.Evt_Need_SK_Sign =>
               declare
                  Ch : constant Bytes_32 := SSH_Session.SK_Challenge_Hash (T.SSH);
               begin
                  for I in 0 .. 31 loop
                     T.SK_Challenge (I) := Unsigned_8 (Ch (N32 (I)));
                  end loop;
               end;
               T.SK_Pending_Sign := True;
               T.SK_Prompt_Painted := False;
               Write_Local_Banner
                 (T.Panes (1),
                  ASCII.ESC & "[1;33m>>> TOUCH YOUR HARDWARE SECURITY KEY NOW to sign in... <<<"
                  & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
               if Is_Active then
                  Set_Status (App, "TOUCH YOUR SECURITY KEY NOW to sign in to " & T.Host (1 .. T.Host_Len));
               end if;
               return;

            when SSH_Session.Evt_Need_External_Sign =>
               declare
                  TS_B    : Byte_Seq (0 .. 1023) := [others => 0];
                  Got_Len : N32 := 0;
                  Sig_Raw : LHC.SSH_Signature_Bytes := [others => 0];
                  Sig     : Bytes_64 := [others => 0];
                  Outcome : LHP.Login_Outcome := LHP.Helper_Unavailable;
               begin
                  SSH_Session.Copy_External_To_Sign (T.SSH, TS_B, Got_Len);
                  if App.Has_Procmgr and then T.Vault_Secret_Len > 0
                    and then Got_Len > 0 and then Natural (Got_Len) <= LHP.SSH_Max_To_Sign_Bytes
                  then
                     declare
                        TS_U8 : LHC.SSH_Byte_Array (0 .. Natural (Got_Len) - 1);
                     begin
                        for I in 0 .. Natural (Got_Len) - 1 loop
                           TS_U8 (I) := Unsigned_8 (TS_B (N32 (I)));
                        end loop;
                        LHC.SSH_Sign_Userauth
                          (Procmgr_EP  => App.Procmgr_EP,
                           Secret_Name => T.Vault_Secret_Name (1 .. T.Vault_Secret_Len),
                           To_Sign     => TS_U8,
                           Signature   => Sig_Raw,
                           Outcome     => Outcome);
                     end;
                  end if;
                  if Outcome = LHP.Authenticated then
                     for I in 0 .. 63 loop
                        Sig (N32 (I)) := Byte (Sig_Raw (I));
                     end loop;
                     SSH_Session.Complete_External_Ed25519_Sign (T.SSH, Sig);
                     Write_Local_Banner
                       (T.Panes (1),
                        ASCII.ESC & "[32mVault key signed via ssh-sign.app — completing authentication..."
                        & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
                  else
                     declare
                        Reason : constant String := LHP.Outcome_Name (Outcome);
                     begin
                        Write_Local_Banner
                          (T.Panes (1),
                           ASCII.ESC & "[1;31mVault key sign failed: " & Reason
                           & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
                        if T.SSH.Interactive_Auth then
                           T.SSH.Phase := SSH_Session.Phase_Wait_Auth_Choice;
                           for S_Idx in 1 .. App.Tab_Count loop
                              if App.Tabs (S_Idx) = T then
                                 Open_Auth_Modal (App, S_Idx, "Vault key: " & Reason);
                                 exit;
                              end if;
                           end loop;
                        else
                           T.Net := Net_Error;
                        end if;
                     end;
                  end if;
               end;

            when SSH_Session.Evt_Auth_Failed =>
               declare
                  Detail : constant String := SSH_Session.Error_Text (T.SSH);
               begin
                  Write_Local_Banner
                    (T.Panes (1),
                     ASCII.ESC & "[1;31m"
                     & (if Detail'Length > 0 then Detail else "Authentication failed.")
                     & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
                  if Is_Active then
                     Set_Status
                       (App,
                        (if Detail'Length > 0 then Detail else "SSH authentication failed"));
                  end if;
                  if T.SSH.Interactive_Auth and then T.SSH.Phase = SSH_Session.Phase_Wait_Auth_Choice then
                     for S_Idx in 1 .. App.Tab_Count loop
                        if App.Tabs (S_Idx) = T then
                           Open_Auth_Modal
                             (App, S_Idx,
                              (if Detail'Length > 0 then Detail else "Authentication rejected — try again"));
                           exit;
                        end if;
                     end loop;
                  else
                     T.Net := Net_Error;
                  end if;
               end;

            when SSH_Session.Evt_Error =>
               T.Net := Net_Error;
               Write_Local_Banner
                 (T.Panes (1),
                  ASCII.ESC & "[1;31mSSH error: " & SSH_Session.Error_Text (T.SSH)
                  & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
               if Is_Active then
                  Set_Status (App, "SSH error: " & SSH_Session.Error_Text (T.SSH));
               end if;

            when others =>
               null;
         end case;
      end loop;

      --  4. Advance SFTP client events
      loop
         CuSSH_SFTP_Client.Poll_Event (T.SFTP, T.SSH, SE);
         exit when SE.Kind = CuSSH_SFTP_Client.SE_None;
         Dirty_Flag := True;

         case SE.Kind is
            when CuSSH_SFTP_Client.SE_Ready =>
               declare
                  AP : constant Pane_Access := Active_Pane_Ptr (T);
               begin
                  if T.Files_Pane.Follow_CWD and then AP /= null and then AP.Last_CW_Len > 0 then
                     CuSSH_SFTP_Client.Request_List_Dir
                       (T.SFTP, T.SSH, AP.Last_CWD (1 .. AP.Last_CW_Len), OK);
                  else
                     CuSSH_SFTP_Client.Request_List_Dir
                       (T.SFTP, T.SSH, CuSSH_SFTP_Client.Dir_Path (T.SFTP), OK);
                  end if;
               end;

            when CuSSH_SFTP_Client.SE_Dir_Listed =>
               CuSSH_SFTP_Pane.Apply_Sort (T.Files_Pane, T.SFTP);
               declare
                  Same_Dir : constant Boolean :=
                    SE.Path_Len = T.Last_Listed_Len
                    and then (SE.Path_Len = 0
                              or else SE.Path (1 .. SE.Path_Len) = T.Last_Listed_Dir (1 .. T.Last_Listed_Len));
                  N : constant Natural := Natural'Min (SE.Path_Len, T.Last_Listed_Dir'Length);
               begin
                  if Same_Dir then
                     --  Preserve scroll and selection across automatic same-dir refreshes!
                     if T.Files_Pane.Selected > T.SFTP.Entry_Count + 1 then
                        T.Files_Pane.Selected := 0;
                     end if;
                  else
                     T.Files_Pane.Scroll_Row := 0;
                     T.Files_Pane.Selected := 0;
                     T.Last_Listed_Dir := [others => ' '];
                     if N > 0 then
                        T.Last_Listed_Dir (1 .. N) := SE.Path (1 .. N);
                     end if;
                     T.Last_Listed_Len := N;
                  end if;
               end;
               T.Last_SFTP_Refresh_Ms := App.Now_Ms;
               T.Enter_Refresh_Due_Ms := 0;

            when CuSSH_SFTP_Client.SE_Token_Stat =>
               if Is_Active then
                  Open_Token_Popup
                    (App, SE.Screen_X, SE.Screen_Y,
                     SE.Path (1 .. SE.Path_Len),
                     SE.Exists,
                     SSH_SFTP.Is_Directory (SE.Attrs),
                     SSH_SFTP.Is_Regular_File (SE.Attrs),
                     SE.Line_No);
               end if;

            when CuSSH_SFTP_Client.SE_Download_Done =>
               declare
                  Local_Path : String (1 .. 256);
                  Local_Len  : Natural := 0;
                  Stage_OK   : Boolean := False;
                  RPath      : constant String := SE.Path (1 .. SE.Path_Len);
               begin
                  if T.SFTP.Xfer_Buf /= null then
                     if App.Relay_Active and then App.Relay_Downloading and then App.Relay_Src_Tab = T then
                        --  Zero-disk RAM handoff to 1-to-1 / Broadcast SFTP upload queue!
                        if App.Relay_Buf /= null then
                           Free_Relay_Buf (App.Relay_Buf);
                        end if;
                        declare
                           DL : constant N32 := SE.Data_Len;
                        begin
                           App.Relay_Buf := new Byte_Seq'(0 .. (if DL > 0 then DL - 1 else 0) => 0);
                           if DL > 0 then
                              for K in N32 range 0 .. DL - 1 loop
                                 App.Relay_Buf (K) := T.SFTP.Xfer_Buf (K);
                              end loop;
                           end if;
                           App.Relay_Data_Len := DL;
                           App.Relay_Downloading := False;
                           Advance_Relay (App);
                        end;
                     elsif SE.For_Edit then
                        CuSSH_Remote_Edit.Stage_For_Edit
                          (App.Remote_Edit, RPath,
                           T.SFTP.Xfer_Buf (0 .. SE.Data_Len - 1),
                           Local_Path, Local_Len, Stage_OK);
                        if Stage_OK then
                           App.Launch_Text_Path (1 .. Local_Len) := Local_Path (1 .. Local_Len);
                           App.Launch_Text_Len := Local_Len;
                           App.Launch_Text_Pending := True;
                           Set_Status (App, "Editing in CuBit Text (auto-push armed): " & RPath);
                        else
                           Set_Status (App, "Failed to stage local edit copy");
                        end if;
                     else
                        CuSSH_Remote_Edit.Save_Download
                          (App.Remote_Edit, RPath,
                           T.SFTP.Xfer_Buf (0 .. SE.Data_Len - 1),
                           Local_Path, Local_Len, Stage_OK);
                        Set_Status
                          (App,
                           (if Stage_OK then "Downloaded to " & Local_Path (1 .. Local_Len)
                            else "Download save failed"));
                     end if;
                  end if;
               end;

            when CuSSH_SFTP_Client.SE_Upload_Done =>
               if App.Relay_Active and then App.Relay_In_Flight_Tab = T then
                  App.Relay_In_Flight_Tab := null;
                  App.Relay_Done_Count := App.Relay_Done_Count + 1;
                  if not CuSSH_SFTP_Client.Is_Busy (T.SFTP) then
                     CuSSH_SFTP_Client.Request_List_Dir
                       (T.SFTP, T.SSH, CuSSH_SFTP_Client.Dir_Path (T.SFTP), OK);
                  end if;
                  Advance_Relay (App);
               else
                  debugPrint
                    ("cussh: auto-pushed " & SE.Path (1 .. SE.Path_Len)
                     & " (" & N32'Image (SE.Data_Len) & " B)" & ASCII.LF);
                  Set_Status
                    (App, "Auto-pushed " & SE.Path (1 .. SE.Path_Len)
                     & " (" & N32'Image (SE.Data_Len) & " B)");
                  if T.Files_Pane.Open and then not CuSSH_SFTP_Client.Is_Busy (T.SFTP) then
                     CuSSH_SFTP_Client.Request_List_Dir
                       (T.SFTP, T.SSH, CuSSH_SFTP_Client.Dir_Path (T.SFTP), OK);
                  end if;
               end if;

            when CuSSH_SFTP_Client.SE_Error =>
               Set_Status (App, SE.Detail (1 .. SE.Detail_Len));

            when CuSSH_SFTP_Client.SE_None =>
               null;
         end case;
      end loop;

      --  5. Flush outbound SSH ciphertext into netstack TX ring
      while SSH_Session.Has_TX (T.SSH) loop
         SSH_Session.Take_TX (T.SSH, TX_Chunk, Taken);
         exit when Taken = 0;
         CuBit.Net_Channels.Write (T.Stream, TX_Chunk'Address, Natural (Taken), Put_N);
         exit when Put_N = 0;
      end loop;

      CuBit.Net_Channels.Want (T.Stream, NCL.Want_Readable);
   end Pump_Tab;

   procedure Pump
     (App        : in out App_State;
      Now_Ms     : in     Unsigned_64;
      Dirty_Flag : out    Boolean)
   is
   begin
      App.Now_Ms := Now_Ms;
      Dirty_Flag := False;
      for I in 1 .. App.Tab_Count loop
         Pump_Tab (App, App.Tabs (I), I = App.Active_Tab, Dirty_Flag);
      end loop;

      if App.Relay_Active then
         Advance_Relay (App);
         Dirty_Flag := True;
      end if;

      --  Auto-refresh visible Host Cards' SFTP listings (~350ms after pressing
      --  Enter in the terminal, plus a gentle 5s periodic refresh while open)
      --  and query tmux pane CWDs after Enter so Follow CWD works on all shells.
      for Slot in 1 .. App.Tab_Count loop
         if Is_Card_Visible (App, Slot) then
            declare
               T  : constant Host_Tab_Access := App.Tabs (Slot);
               OK : Boolean;
            begin
               if T /= null and then T.Net = Net_Connected
                 and then not Popups.Is_Open (App.Popup_State)
                 and then App.Drag_Mode = Drag_None
                 and then not App.Relay_Active
               then
                  declare
                     Files_Vis    : constant Boolean := T.View_Mode /= Card_Term;
                     Enter_Due    : constant Boolean :=
                       T.Enter_Refresh_Due_Ms > 0 and then Now_Ms >= T.Enter_Refresh_Due_Ms;
                     Periodic_Due : constant Boolean :=
                       T.Last_SFTP_Refresh_Ms > 0 and then Now_Ms >= T.Last_SFTP_Refresh_Ms + 5_000;
                  begin
                     if Enter_Due then
                        T.Enter_Refresh_Due_Ms := 0;
                        if T.Use_Tmux_CC and then T.Tmux_Initialized
                          and then T.Tmux_Ch /= SSH_Session.No_Channel
                        then
                           declare
                              Cmd  : Byte_Seq (0 .. 255);
                              CLen : N32;
                           begin
                              CuSSH_Tmux_CC.Encode_List_Panes ("__CWD__", Cmd, CLen);
                              SSH_Session.Send_Channel_Data
                                (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. CLen - 1), OK);
                           end;
                        end if;
                        if Files_Vis and then T.SFTP.Ready
                          and then not CuSSH_SFTP_Client.Is_Busy (T.SFTP)
                        then
                           T.Last_SFTP_Refresh_Ms := Now_Ms;
                           CuSSH_SFTP_Client.Request_List_Dir
                             (T.SFTP, T.SSH, CuSSH_SFTP_Client.Dir_Path (T.SFTP), OK);
                        end if;
                     elsif Periodic_Due and then Files_Vis and then T.SFTP.Ready
                       and then not CuSSH_SFTP_Client.Is_Busy (T.SFTP)
                     then
                        T.Last_SFTP_Refresh_Ms := Now_Ms;
                        CuSSH_SFTP_Client.Request_List_Dir
                          (T.SFTP, T.SSH, CuSSH_SFTP_Client.Dir_Path (T.SFTP), OK);
                     end if;
                  end;
               end if;
            end;
         end if;
      end loop;

      --  Every 750ms, poll locally staged CuBit Text files for saves -> auto-push over SFTP!
      if CuSSH_Remote_Edit.Active_Count (App.Remote_Edit) > 0
        and then Now_Ms >= App.Last_Edit_Poll_Ms + 750
      then
         App.Last_Edit_Poll_Ms := Now_Ms;
         declare
            T : Host_Tab_Access := Active_Tab_Ptr (App);
         begin
            if T = null or else not T.SFTP.Ready then
               for K in 1 .. App.Tab_Count loop
                  if App.Tabs (K) /= null and then App.Tabs (K).SFTP.Ready then
                     T := App.Tabs (K);
                     exit;
                  end if;
               end loop;
            end if;
            if T /= null and then T.SFTP.Ready and then not CuSSH_SFTP_Client.Is_Busy (T.SFTP) then
               declare
                  RPath   : String (1 .. SSH_SFTP.Max_Path_Bytes);
                  RLen    : Natural := 0;
                  Buf     : Edit_Buf_Access := new Byte_Seq'(0 .. CuSSH_Remote_Edit.Max_Edit_Bytes - 1 => 0);
                  BLen    : N32 := 0;
                  Changed : Boolean := False;
                  UL_OK   : Boolean := False;
               begin
                  CuSSH_Remote_Edit.Poll_Modified
                    (App.Remote_Edit, RPath, RLen, Buf.all, BLen, Changed);
                  if Changed and then RLen > 0 then
                     CuSSH_SFTP_Client.Request_Upload_Atomic
                       (T.SFTP, T.SSH, RPath (1 .. RLen), Buf (0 .. BLen - 1), UL_OK);
                     if UL_OK then
                        Set_Status (App, "Pushing saved edits to " & RPath (1 .. RLen) & "...");
                        Dirty_Flag := True;
                     end if;
                  end if;
                  Free_Edit_Buf (Buf);
               end;
            end if;
         end;
      end if;

      --  Advance hover tooltip timer
      declare
         Tip_Dmg : Rect;
      begin
         Tips.Tick (App.Tip, App.Tips, Now_Ms, Tip_Dmg);
         if not Is_Empty (Tip_Dmg) then
            Dirty_Flag := True;
         end if;
      end;
   end Pump;

   procedure Sync_Pane_Sizes (T : Host_Tab_Access) is
   begin
      if T = null then
         return;
      end if;
      for I in 1 .. T.Pane_Count loop
         if T.Panes (I) /= null
           and then T.Pane_Body_Rects (I).w > 32
           and then T.Pane_Body_Rects (I).h > 32
         then
            declare
               Cols, Rows : Positive;
            begin
               Term.Grid_Dimensions (T.Pane_Body_Rects (I), Cols, Rows);
               if Cols /= T.Panes (I).Last_Cols or else Rows /= T.Panes (I).Last_Rows then
                  T.Panes (I).Last_Cols := Cols;
                  T.Panes (I).Last_Rows := Rows;
                  VT_Screen.Resize (T.Panes (I).Screen, Cols, Rows);
                  if T.Net = Net_Connected then
                     if T.Use_Tmux_CC and then T.Tmux_Ch /= SSH_Session.No_Channel then
                        declare
                           Cmd : Byte_Seq (0 .. 127);
                           Len : N32;
                           OK  : Boolean;
                        begin
                           CuSSH_Tmux_CC.Encode_Resize_Client (Cols, Rows, Cmd, Len);
                           SSH_Session.Send_Channel_Data
                             (T.SSH, SSH_Session.Channel_Slot (T.Tmux_Ch), Cmd (0 .. Len - 1), OK);
                        end;
                     elsif T.Panes (I).Channel /= SSH_Session.No_Channel then
                        SSH_Session.Resize_PTY
                          (T.SSH, SSH_Session.Channel_Slot (T.Panes (I).Channel), Cols, Rows);
                     end if;
                  end if;
               end if;
            end;
         end if;
      end loop;
   end Sync_Pane_Sizes;

   procedure Draw_Drop_Outline (C : Canvas; Box : Rect; Colors : Theme; Label : String := "") is
   begin
      if Box.w < 6 or else Box.h < 6 then
         return;
      end if;
      Stroke_Rect (C, Box, Colors.accent, Colors.accent);
      Stroke_Rect (C, (Box.x + 1, Box.y + 1, Box.w - 2, Box.h - 2), Colors.highlight, Colors.accent);
      Stroke_Rect (C, (Box.x + 2, Box.y + 2, Box.w - 4, Box.h - 4), Colors.accent, Colors.accent);
      if Label'Length > 0 then
         declare
            BW : constant Natural := Natural'Min (Box.w - 12, UI_Text_Width (Label) + 22);
            BH : constant Natural := M.Control_Height;
            BX : constant Natural := Box.x + (if Box.w > BW then (Box.w - BW) / 2 else 0);
            BY : constant Natural := Box.y + (if Box.h > BH then (Box.h - BH) / 2 else 0);
         begin
            if BW > 24 and then Box.h > BH + 8 then
               Widgets.Badge (C, (BX, BY, BW, BH), Colors, Label, Widgets.Badge_Good);
            end if;
         end;
      end if;
   end Draw_Drop_Outline;

   procedure Draw_Pane_Header
     (C            : in     Canvas;
      Box          : in     Rect;
      Colors       : in     Theme;
      Pane_Idx     : in     Positive;
      Pane_Count   : in     Positive;
      Host_Title   : in     String;
      P            : in     Pane_Access;
      Is_Active    : in     Boolean;
      Is_Following : in     Boolean;
      Close_Rect   : out    Rect;
      Hover_X      : in     Natural;
      Hover_Y      : in     Natural;
      Hover_Valid  : in     Boolean)
   is
      Top_Col  : constant Color := (if Is_Active then Colors.activeTitleTop else Colors.inactiveTitleTop);
      Bot_Col  : constant Color := (if Is_Active then Colors.activeTitleBottom else Colors.inactiveTitleBottom);
      Ink_Col  : constant Color := (if Is_Active then Colors.selectionText else Colors.text);
      P_Name   : constant String := (if Pane_Idx = 1 then "Pane 1" else "Pane 2");
      CWD_Part : constant String :=
        (if P /= null and then P.Last_CW_Len > 0
         then " · " & P.Last_CWD (1 .. P.Last_CW_Len)
         elsif Host_Title'Length > 0
         then " · " & Host_Title
         else "");
      Full_Lbl : constant String := P_Name & CWD_Part;
      Right_X  : Natural := Box.x + Box.w - 4;
      TY       : constant Natural := Box.y + (if Box.h > UI_Text_Height then (Box.h - UI_Text_Height) / 2 else 0);
   begin
      Close_Rect := (others => 0);
      if Box.w < 8 or else Box.h < 8 then
         return;
      end if;

      Fill_Vertical_Gradient (C, Box, Top_Col, Bot_Col);
      Stroke_Rect (C, Box, Colors.highlight, Colors.shadow);

      if Pane_Count > 1 and then Box.w >= 26 then
         Close_Rect := (Box.x + Box.w - 22, Box.y + (Box.h - 20) / 2, 20, 20);
         Icons.Draw_Tool_Button
           (C, Close_Rect, Colors, Icons.Close, Enabled => True,
            Hot => Hover_Valid and then Contains (Close_Rect, Hover_X, Hover_Y),
            Pressed => False);
         Right_X := (if Close_Rect.x > 4 then Close_Rect.x - 4 else Box.x);
      end if;

      if Is_Following and then Right_X > Box.x + Icons.ICON_SIZE + 28 then
         declare
            IX : constant Natural := Right_X - Icons.ICON_SIZE - 2;
            IY : constant Natural :=
              Box.y + (if Box.h > Icons.ICON_SIZE then (Box.h - Icons.ICON_SIZE) / 2 else 0);
         begin
            Icons.Draw (C, IX, IY, Icons.Folder, Enabled => True);
            Right_X := (if IX > 6 then IX - 6 else Box.x);
         end;
      end if;

      declare
         Txt_X : constant Natural := Box.x + 8;
         Txt_W : constant Natural := (if Right_X > Txt_X then Right_X - Txt_X else 0);
      begin
         if Txt_W > 0 then
            if Is_Active then
               Draw_Emphasis_Text_Transparent
                 (With_Clip (C, Box), Txt_X, TY, Fit_UI_Text (Full_Lbl, Txt_W), Ink_Col);
            else
               Draw_UI_Text_Transparent
                 (With_Clip (C, Box), Txt_X, TY, Fit_UI_Text (Full_Lbl, Txt_W), Ink_Col);
            end if;
         end if;
      end;
   end Draw_Pane_Header;

   function Trim_Nat (N : Natural) return String is
      Img : constant String := Natural'Image (N);
   begin
      if Img'Length > 1 and then Img (Img'First) = ' ' then
         return Img (Img'First + 1 .. Img'Last);
      end if;
      return Img;
   end Trim_Nat;

   procedure Draw_Pane_Footer
     (C      : in Canvas;
      Box    : in Rect;
      Colors : in Theme;
      T      : in Host_Tab_Access;
      P      : in Pane_Access)
   is
      TY      : constant Natural := Box.y + (if Box.h > UI_Text_Height then (Box.h - UI_Text_Height) / 2 else 0);
      Dim_Str : constant String :=
        (if P /= null then Trim_Nat (P.Last_Cols) & "x" & Trim_Nat (P.Last_Rows) else "");
      Dim_W   : constant Natural := UI_Text_Width (Dim_Str);
      Right_X : Natural := Box.x + Box.w - 8;
      Dot_Col : Color := Colors.shadow;
      Ink_Col : Color := Colors.muted;
      Emph    : Boolean := False;
      Info    : constant String :=
        (if T = null then ""
         elsif T.Net = Net_Connected then Crypto_Badge_Text (T)
         elsif T.Net = Net_Connecting_TCP then "Connecting..."
         elsif T.Net = Net_SSH_Handshaking then "Handshaking..."
         else "Disconnected");
   begin
      if Box.w < 16 or else Box.h < 10 then
         return;
      end if;

      Fill_Rect (C, Box, Colors.panel);
      Stroke_Rect (C, Box, Colors.highlight, Colors.shadow);

      if T /= null then
         case T.Net is
            when Net_Connected =>
               Dot_Col := Colors.good;
               Ink_Col := Colors.good;
               Emph    := True;
            when Net_SSH_Handshaking =>
               Dot_Col := Colors.accent;
            when Net_Error =>
               Dot_Col := Colors.danger;
               Ink_Col := Colors.danger;
            when Net_Connecting_TCP | Net_Disconnected =>
               Dot_Col := Colors.shadow;
         end case;
      end if;

      --  Right-aligned grid size (Cols x Rows)
      if Dim_Str'Length > 0 and then Box.w > Dim_W + 48 then
         Draw_UI_Text_Transparent
           (With_Clip (C, Box), Box.x + Box.w - Dim_W - 8, TY, Dim_Str, Colors.muted);
         Right_X := Box.x + Box.w - Dim_W - 16;
      end if;

      --  Left status indicator dot + negotiated cipher suite / state
      if Box.h >= 8 and then Box.w >= 24 then
         declare
            DY : constant Natural := Box.y + (Box.h - 6) / 2;
         begin
            Fill_Rect (C, (Box.x + 7, DY, 6, 6), Dot_Col);
            Stroke_Rect (C, (Box.x + 7, DY, 6, 6), Colors.shadow, Colors.highlight);
         end;
      end if;

      declare
         Txt_X : constant Natural := Box.x + 18;
         Txt_W : constant Natural := (if Right_X > Txt_X then Right_X - Txt_X else 0);
      begin
         if Txt_W > 0 and then Info'Length > 0 then
            if Emph then
               Draw_Emphasis_Text_Transparent
                 (With_Clip (C, Box), Txt_X, TY, Fit_UI_Text (Info, Txt_W), Ink_Col);
            else
               Draw_UI_Text_Transparent
                 (With_Clip (C, Box), Txt_X, TY, Fit_UI_Text (Info, Txt_W), Ink_Col);
            end if;
         end if;
      end;
   end Draw_Pane_Footer;

   procedure Place_Caret_At_X
     (Field   : in out Ed.Edit_State;
      Box     : in     Rect;
      Click_X : in     Natural;
      Masked  : in     Boolean := False;
      Extend  : in     Boolean := False)
   is
      Text   : constant String := Ed.Content (Field);
      Rel_X  : constant Natural := (if Click_X > Box.x + 6 then Click_X - (Box.x + 6) else 0);
      Mask_W : constant Natural := Natural'Max (1, UI_Text_Width ("*"));
   begin
      if Text'Length = 0 then
         Ed.Place_Cursor (Field, 1, Extend_Selection => Extend);
         return;
      end if;
      if Masked then
         declare
            Idx : constant Natural := Natural'Min (Text'Length, (Rel_X + Mask_W / 2) / Mask_W);
         begin
            Ed.Place_Cursor (Field, Ed.Text_Position (Idx + 1), Extend_Selection => Extend);
         end;
         return;
      end if;
      declare
         Pos : constant Natural := Natural'Min (Text'Length, UI_Text_Position_At (Text, Rel_X));
      begin
         Ed.Place_Cursor (Field, Ed.Text_Position (Pos + 1), Extend_Selection => Extend);
      end;
   end Place_Caret_At_X;

   procedure Draw_Modal_Edit_Field
     (C        : Canvas;
      UI       : CuBit.UI.State.UI_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      ID       : CuBit.UI.Controls.Control_ID;
      Box      : Rect;
      Damage   : Rect;
      Colors   : Theme;
      Field    : Ed.Edit_State;
      Focused  : Boolean;
      Masked   : Boolean := False)
   is
      Hot : constant Boolean := UI.pointer.enabled and then Point_In_Rect (UI.pointer.x, UI.pointer.y, Box);
   begin
      CuBit.UI.Controls.Add (Controls, ID, Input_Rect (C, Box), Damage, cursor => Pointer_Text);
      Draw_Text_Edit_Field
        (C              => C,
         r              => Box,
         colors         => Colors,
         text           => Ed.Content (Field),
         cursor         => Ed.Cursor (Field) - 1,
         selectionStart => Ed.Selection_First (Field) - 1,
         selectionEnd   => Ed.Selection_Last (Field) - 1,
         focused        => Focused,
         hot            => Hot,
         masked         => Masked,
         mask           => Per_Character);
   end Draw_Modal_Edit_Field;

   procedure Draw_Dialog_Frame
     (C           : in  Canvas;
      Box         : in  Rect;
      Colors      : in  Theme;
      Title       : in  String;
      Title_H     : in  Natural;
      Has_Close   : in  Boolean;
      Close_Rect  : out Rect;
      Hover_X     : in  Natural;
      Hover_Y     : in  Natural;
      Hover_Valid : in  Boolean)
   is
      Title_Box : constant Rect :=
        (Box.x + 2, Box.y + 2,
         (if Box.w > 4 then Box.w - 4 else 0),
         (if Box.h > 4 then Natural'Min (Title_H, Box.h - 4) else 0));
      Txt_X : constant Natural := Title_Box.x + Icons.ICON_SIZE + 14;
      Right : Natural := Title_Box.x + Title_Box.w - 6;
      TY    : constant Natural :=
        Title_Box.y + (if Title_Box.h > UI_Text_Height then (Title_Box.h - UI_Text_Height) / 2 else 0);
   begin
      Close_Rect := (others => 0);
      if Box.w < 12 or else Box.h < 12 then
         return;
      end if;

      --  Drop shadow + 3D raised dialog frame
      Fill_Rect (C, (Box.x + 3, Box.y + 3, Box.w, Box.h), Colors.darkShadow);
      Fill_Rect (C, Box, Colors.panel);
      Stroke_Rect (C, Box, Colors.highlight, Colors.darkShadow);
      Stroke_Rect (C, (Box.x + 1, Box.y + 1, Box.w - 2, Box.h - 2), Colors.edge, Colors.shadow);

      --  Themed 3D gradient titlebar
      if Title_Box.w > 0 and then Title_Box.h > 0 then
         Fill_Vertical_Gradient (C, Title_Box, Colors.activeTitleTop, Colors.activeTitleBottom);
         if Title_Box.h > 1 then
            Fill_Rect (C, (Title_Box.x, Title_Box.y + Title_Box.h - 1, Title_Box.w, 1), Colors.shadow);
         end if;
         Icons.Draw
           (C, Title_Box.x + 8,
            Title_Box.y + (if Title_Box.h > Icons.ICON_SIZE then (Title_Box.h - Icons.ICON_SIZE) / 2 else 0),
            Icons.Network);
         if Has_Close and then Title_Box.w >= 28 then
            Close_Rect :=
              (Title_Box.x + Title_Box.w - 24,
               Title_Box.y + (if Title_Box.h > 20 then (Title_Box.h - 20) / 2 else 0),
               20, 20);
            Icons.Draw_Tool_Button
              (C, Close_Rect, Colors, Icons.Close, Enabled => True,
               Hot => Hover_Valid and then Contains (Close_Rect, Hover_X, Hover_Y),
               Pressed => False);
            Right := (if Close_Rect.x > 6 then Close_Rect.x - 6 else Title_Box.x);
         end if;
         if Right > Txt_X then
            Draw_Emphasis_Text_Transparent
              (With_Clip (C, Title_Box), Txt_X, TY,
               Fit_UI_Text (Title, Right - Txt_X), Colors.selectionText);
         end if;
      end if;
   end Draw_Dialog_Frame;

   procedure Draw_Connect_Modal
     (App      : in out App_State;
      C        : Canvas;
      UI       : in out CuBit.UI.State.UI_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Damage   : Rect)
   is
      Colors      : constant Theme := Current_Theme;
      Title_H     : constant Natural := M.Title_Bar_Height;
      Pad         : constant Natural := 14;
      Row_Gap     : constant Natural := 8;
      Field_H     : constant Natural := M.Control_Height;
      Row_H       : constant Natural := Field_H + Row_Gap;
      Enter_Chord : constant Keys.Chord := (Pressed => Keys.Enter, Modifiers => Keys.No_Modifiers);
      Esc_Chord   : constant Keys.Chord := (Pressed => Keys.Escape, Modifiers => Keys.No_Modifiers);
      W_OK        : constant Natural := Widgets.Button_Width ("Connect", Enter_Chord) + 12;
      W_Cancel    : constant Natural := Widgets.Button_Width ("Cancel", Esc_Chord) + 12;
      Btn_H       : constant Natural := M.Control_Height + 2;
      Lbl_W       : constant Natural := Natural'Max (96, UI_Text_Width ("Username:") + 14);
      Min_W       : constant Natural := Natural'Max (400, W_OK + W_Cancel + Pad * 3 + 24);
      MW          : constant Natural := Natural'Min (540, Natural'Max (Min_W, App.Width - 64));
      MH          : constant Natural := 2 + Title_H + Pad + Row_H * 4 + 10 + Btn_H + Pad;
      MX          : constant Natural := (if App.Width > MW then (App.Width - MW) / 2 else 8);
      MY          : constant Natural := (if App.Height > MH then (App.Height - MH) / 3 else 8);
      Box         : constant Rect := (x => MX, y => MY, w => MW, h => MH);
      Inner_X     : constant Natural := Box.x + Pad;
      Inner_W     : constant Natural := (if Box.w > Pad * 2 then Box.w - Pad * 2 else 0);
      Field_W     : constant Natural := (if Inner_W > Lbl_W then Inner_W - Lbl_W else 0);
      Y           : Natural := Box.y + 2 + Title_H + Pad;
      Res         : Widget_Result;
   begin
      App.Modal.Box_Rect := Box;

      --  Native CuBit dialog drop shadow + 3D beveled frame with themed gradient titlebar
      Draw_Dialog_Frame
        (C, Box, Colors, "New SSH Connection", Title_H,
         Has_Close => True, Close_Rect => App.Modal.Close_Rect,
         Hover_X => App.Hover_X, Hover_Y => App.Hover_Y, Hover_Valid => App.Hover_Valid);

      --  Host (native CuBit.UI.Editor + Draw_Text_Edit_Field)
      Widgets.Label (C, (Inner_X, Y + (Field_H - UI_Text_Height) / 2, Lbl_W, Field_H), Colors, "Host / IP:");
      App.Modal.Host_Rect := (Inner_X + Lbl_W, Y, Field_W, Field_H);
      Draw_Modal_Edit_Field
        (C, UI, Controls, ID_MOD_HOST, App.Modal.Host_Rect, Damage, Colors,
         App.Modal.Host_Ed, Focused => (App.Modal.Focus = Field_Host));
      Y := Y + Row_H;

      --  Port
      Widgets.Label (C, (Inner_X, Y + (Field_H - UI_Text_Height) / 2, Lbl_W, Field_H), Colors, "Port:");
      App.Modal.Port_Rect := (Inner_X + Lbl_W, Y, Natural'Min (110, Field_W), Field_H);
      Draw_Modal_Edit_Field
        (C, UI, Controls, ID_MOD_PORT, App.Modal.Port_Rect, Damage, Colors,
         App.Modal.Port_Ed, Focused => (App.Modal.Focus = Field_Port));
      Y := Y + Row_H;

      --  Username
      Widgets.Label (C, (Inner_X, Y + (Field_H - UI_Text_Height) / 2, Lbl_W, Field_H), Colors, "Username:");
      App.Modal.User_Rect := (Inner_X + Lbl_W, Y, Field_W, Field_H);
      Draw_Modal_Edit_Field
        (C, UI, Controls, ID_MOD_USER, App.Modal.User_Rect, Damage, Colors,
         App.Modal.User_Ed, Focused => (App.Modal.Focus = Field_User));
      Y := Y + Row_H;

      --  tmux -CC checkbox (native Draw_Checkbox; full row clickable, single-toggle in On_Pointer)
      declare
         CB  : constant Rect := (Inner_X + Lbl_W, Y + (Field_H - 18) / 2, 18, 18);
         Hot : constant Boolean := UI.pointer.enabled and then Point_In_Rect (UI.pointer.x, UI.pointer.y, (Inner_X + Lbl_W, Y, Field_W, Field_H));
         Act : constant Boolean := Hot and then UI.pointer.down;
      begin
         App.Modal.Tmux_Rect := (Inner_X + Lbl_W, Y, Field_W, Field_H);
         CuBit.UI.Controls.Add (Controls, ID_MOD_TMUX, Input_Rect (C, App.Modal.Tmux_Rect), Damage);
         Draw_Checkbox (C, CB, Colors, checked => App.Modal.Use_Tmux, hot => Hot, active => Act);
         Widgets.Label
           (C, (CB.x + 26, Y + (Field_H - UI_Text_Height) / 2,
                (if Field_W > 28 then Field_W - 28 else 0), Field_H), Colors,
            "Resume / persist remote session (tmux -CC)");
         if App.Modal.Focus = Field_Tmux then
            Draw_Focus_Ring (C, (CB.x - 2, CB.y - 2, 22, 22), Colors);
         end if;
      end;
      Y := Y + Row_H + 10;

      --  Action buttons with native retained hover/pressed bevels and Keycaps hints
      App.Modal.OK_Rect := (Inner_X + Inner_W - W_OK, Y, W_OK, Btn_H);
      App.Modal.Cancel_Rect := (App.Modal.OK_Rect.x - W_Cancel - 8, Y, W_Cancel, Btn_H);
      Widgets.Button
        (C, UI, Controls, ID_MOD_CANCEL, App.Modal.Cancel_Rect, Damage, Colors,
         "Cancel", Res, retainedInput => True, hint => Esc_Chord);
      if App.Modal.Focus = Field_Cancel then
         Draw_Focus_Ring (C, App.Modal.Cancel_Rect, Colors);
      end if;
      Widgets.Button
        (C, UI, Controls, ID_MOD_OK, App.Modal.OK_Rect, Damage, Colors,
         "Connect", Res, retainedInput => True, hint => Enter_Chord, shade => Keycaps.Accent);
      if App.Modal.Focus = Field_Submit then
         Draw_Focus_Ring (C, App.Modal.OK_Rect, Colors);
      end if;
   end Draw_Connect_Modal;

   procedure Draw_Auth_Modal
     (App      : in out App_State;
      C        : Canvas;
      UI       : in out CuBit.UI.State.UI_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Damage   : Rect)
   is
      Colors      : constant Theme := Current_Theme;
      T           : constant Host_Tab_Access :=
        (if App.Auth_Modal.Target_Tab in 1 .. App.Tab_Count
         then App.Tabs (App.Auth_Modal.Target_Tab) else null);
      Mode_Count  : constant Natural :=
        (if App.Auth_Modal.Allow_FIDO2 then 1 else 0)
        + (if App.Auth_Modal.Allow_Vault_Key then 1 else 0)
        + (if App.Auth_Modal.Allow_Password then 1 else 0);
      Multi_Modes : constant Boolean := Mode_Count > 1;
      Title_H     : constant Natural := M.Title_Bar_Height;
      Pad         : constant Natural := 14;
      Row_Gap     : constant Natural := 8;
      Field_H     : constant Natural := M.Control_Height;
      Row_H       : constant Natural := Field_H + Row_Gap;
      Line_H      : constant Natural := UI_Text_Height + 6;
      Enter_Chord : constant Keys.Chord := (Pressed => Keys.Enter, Modifiers => Keys.No_Modifiers);
      Esc_Chord   : constant Keys.Chord := (Pressed => Keys.Escape, Modifiers => Keys.No_Modifiers);
      OK_Label    : constant String :=
        (case App.Auth_Modal.Auth_Mode is
            when Auth_Choice_FIDO2     => "Unlock Key",
            when Auth_Choice_Vault_Key => "Use Vault Key",
            when Auth_Choice_Password  => "Sign In");
      W_OK        : constant Natural := Widgets.Button_Width (OK_Label, Enter_Chord) + 12;
      W_Cancel    : constant Natural := Widgets.Button_Width ("Cancel", Esc_Chord) + 12;
      Btn_H       : constant Natural := M.Control_Height + 2;
      Lbl_W       : constant Natural := Natural'Max (84, UI_Text_Width ("Key Name:") + 14);
      FIDO_Lbl    : constant String :=
        (if App.FIDO2_Detected then "Security Key (ready)"
         else "Security Key");
      Vault_Lbl   : constant String := "Vault Key";
      Pass_Rad_W  : constant Natural := UI_Text_Width ("Password") + 32;
      Vault_Rad_W : constant Natural := UI_Text_Width (Vault_Lbl) + 32;
      FIDO_Rad_W  : constant Natural := UI_Text_Width (FIDO_Lbl) + 32;
      Mode_Need_W : constant Natural :=
        Lbl_W
        + (if App.Auth_Modal.Allow_FIDO2 then FIDO_Rad_W + 8 else 0)
        + (if App.Auth_Modal.Allow_Vault_Key then Vault_Rad_W + 8 else 0)
        + (if App.Auth_Modal.Allow_Password then Pass_Rad_W + 8 else 0)
        + Pad * 2;
      Note_H      : constant Natural := (if App.Auth_Modal.Note_Len > 0 then UI_Text_Height + 8 else 0);
      Min_W       : constant Natural := Natural'Max (Natural'Max (430, Mode_Need_W), W_OK + W_Cancel + Pad * 3 + 24);
      MW          : constant Natural := Natural'Min (620, Natural'Max (Min_W, App.Width - 64));
      MH          : constant Natural := 2 + Title_H + Pad + Line_H * 2 + 4 + Row_H * 2 + Note_H + 10 + Btn_H + Pad;
      MX          : constant Natural := (if App.Width > MW then (App.Width - MW) / 2 else 8);
      MY          : constant Natural := (if App.Height > MH then (App.Height - MH) / 3 else 8);
      Box         : constant Rect := (x => MX, y => MY, w => MW, h => MH);
      Inner_X     : constant Natural := Box.x + Pad;
      Inner_W     : constant Natural := (if Box.w > Pad * 2 then Box.w - Pad * 2 else 0);
      Field_W     : constant Natural := (if Inner_W > Lbl_W then Inner_W - Lbl_W else 0);
      Y           : Natural := Box.y + 2 + Title_H + Pad;
      Res         : Widget_Result;
   begin
      App.Auth_Modal.Box_Rect := Box;
      App.Auth_Modal.Auth_FIDO2_Rect := (others => 0);
      App.Auth_Modal.Auth_Vault_Rect := (others => 0);
      App.Auth_Modal.Auth_Pass_Rect := (others => 0);

      Draw_Dialog_Frame
        (C, Box, Colors, "SSH Authentication", Title_H,
         Has_Close => True, Close_Rect => App.Auth_Modal.Close_Rect,
         Hover_X => App.Hover_X, Hover_Y => App.Hover_Y, Hover_Valid => App.Hover_Valid);

      if T /= null then
         declare
            Methods : constant String := SSH_Session.Server_Auth_Methods (T.SSH);
         begin
            Draw_UI_Text_Transparent
              (With_Clip (C, Box), Inner_X, Y,
               T.Title (1 .. T.Title_Len) & " · Host key " & Short_FP (T.SSH.Host_Key_FP),
               Colors.text);
            Y := Y + Line_H;
            Draw_UI_Text_Transparent
              (With_Clip (C, Box), Inner_X, Y,
               "Server accepts: " & (if Methods'Length > 0 then Methods else "password"),
               Colors.muted);
            Y := Y + Line_H + 4;
         end;
      else
         Y := Y + Line_H * 2 + 4;
      end if;

      --  Auth method row (interactive radios when multiple methods are available)
      Widgets.Label (C, (Inner_X, Y + (Field_H - UI_Text_Height) / 2, Lbl_W, Field_H), Colors, "Method:");
      if Multi_Modes then
         declare
            Cur_X : Natural := Inner_X + Lbl_W;
            Rem_W : Natural := Field_W;
            FR, VR, PR : Rect := (others => 0);
         begin
            if App.Auth_Modal.Allow_FIDO2 then
               declare
                  W : constant Natural := Natural'Min (FIDO_Rad_W, Rem_W);
                  Hot : constant Boolean := UI.pointer.enabled and then Point_In_Rect (UI.pointer.x, UI.pointer.y, (Cur_X, Y, W, Field_H));
               begin
                  FR := (Cur_X, Y, W, Field_H);
                  App.Auth_Modal.Auth_FIDO2_Rect := FR;
                  CuBit.UI.Controls.Add (Controls, ID_AUTH_FIDO2, Input_Rect (C, FR), Damage);
                  Draw_Radio_Button
                    (C, FR, Colors,
                     selected => (App.Auth_Modal.Auth_Mode = Auth_Choice_FIDO2),
                     hot      => Hot,
                     active   => Hot and then UI.pointer.down,
                     label    => FIDO_Lbl);
                  Cur_X := Cur_X + W + 8;
                  Rem_W := (if Rem_W > W + 8 then Rem_W - W - 8 else 0);
               end;
            end if;
            if App.Auth_Modal.Allow_Vault_Key then
               declare
                  W : constant Natural := Natural'Min (Vault_Rad_W, Rem_W);
                  Hot : constant Boolean := UI.pointer.enabled and then Point_In_Rect (UI.pointer.x, UI.pointer.y, (Cur_X, Y, W, Field_H));
               begin
                  VR := (Cur_X, Y, W, Field_H);
                  App.Auth_Modal.Auth_Vault_Rect := VR;
                  CuBit.UI.Controls.Add (Controls, ID_AUTH_VAULT, Input_Rect (C, VR), Damage);
                  Draw_Radio_Button
                    (C, VR, Colors,
                     selected => (App.Auth_Modal.Auth_Mode = Auth_Choice_Vault_Key),
                     hot      => Hot,
                     active   => Hot and then UI.pointer.down,
                     label    => Vault_Lbl);
                  Cur_X := Cur_X + W + 8;
                  Rem_W := (if Rem_W > W + 8 then Rem_W - W - 8 else 0);
               end;
            end if;
            if App.Auth_Modal.Allow_Password then
               declare
                  W : constant Natural := Natural'Min (Pass_Rad_W, Rem_W);
                  Hot : constant Boolean := UI.pointer.enabled and then Point_In_Rect (UI.pointer.x, UI.pointer.y, (Cur_X, Y, W, Field_H));
               begin
                  PR := (Cur_X, Y, W, Field_H);
                  App.Auth_Modal.Auth_Pass_Rect := PR;
                  CuBit.UI.Controls.Add (Controls, ID_AUTH_PASS, Input_Rect (C, PR), Damage);
                  Draw_Radio_Button
                    (C, PR, Colors,
                     selected => (App.Auth_Modal.Auth_Mode = Auth_Choice_Password),
                     hot      => Hot,
                     active   => Hot and then UI.pointer.down,
                     label    => "Password");
               end;
            end if;
            if App.Auth_Modal.Focus = Auth_Field_Mode then
               Draw_Focus_Ring
                 (C,
                  (case App.Auth_Modal.Auth_Mode is
                      when Auth_Choice_FIDO2     => FR,
                      when Auth_Choice_Vault_Key => VR,
                      when Auth_Choice_Password  => PR),
                  Colors);
            end if;
         end;
      else
         Draw_UI_Text_Transparent
           (With_Clip (C, Box), Inner_X + Lbl_W, Y + (Field_H - UI_Text_Height) / 2,
            (case App.Auth_Modal.Auth_Mode is
                when Auth_Choice_FIDO2 =>
                  (if App.FIDO2_Detected
                   then "Hardware Security Key (FIDO2 · ready)"
                   else "Hardware Security Key (insert FIDO2 key)"),
                when Auth_Choice_Vault_Key => "Vault SSH Key",
                when Auth_Choice_Password  => "Password"),
            (if App.Auth_Modal.Auth_Mode = Auth_Choice_FIDO2 and then App.FIDO2_Detected
             then Colors.good else Colors.text));
      end if;
      Y := Y + Row_H;

      --  Secret input (masked FIDO2 PIN / SSH Password, or unmasked ssh/* Vault Key name)
      Widgets.Label
        (C, (Inner_X, Y + (Field_H - UI_Text_Height) / 2, Lbl_W, Field_H), Colors,
         (case App.Auth_Modal.Auth_Mode is
             when Auth_Choice_FIDO2     => "Key PIN:",
             when Auth_Choice_Vault_Key => "Key Name:",
             when Auth_Choice_Password  => "Password:"));
      App.Auth_Modal.Secret_Rect := (Inner_X + Lbl_W, Y, Field_W, Field_H);
      Draw_Modal_Edit_Field
        (C, UI, Controls, ID_AUTH_SECRET, App.Auth_Modal.Secret_Rect, Damage, Colors,
         App.Auth_Modal.Secret_Ed,
         Focused => (App.Auth_Modal.Focus = Auth_Field_Secret),
         Masked  => (App.Auth_Modal.Auth_Mode /= Auth_Choice_Vault_Key));
      Y := Y + Row_H;

      if App.Auth_Modal.Note_Len > 0 then
         Draw_UI_Text_Transparent
           (With_Clip (C, Box), Inner_X, Y + 2,
            App.Auth_Modal.Note (1 .. App.Auth_Modal.Note_Len), Colors.danger);
         Y := Y + Note_H;
      end if;
      Y := Y + 10;

      App.Auth_Modal.OK_Rect := (Inner_X + Inner_W - W_OK, Y, W_OK, Btn_H);
      App.Auth_Modal.Cancel_Rect := (App.Auth_Modal.OK_Rect.x - W_Cancel - 8, Y, W_Cancel, Btn_H);
      Widgets.Button
        (C, UI, Controls, ID_AUTH_CANCEL, App.Auth_Modal.Cancel_Rect, Damage, Colors,
         "Cancel", Res, retainedInput => True, hint => Esc_Chord);
      if App.Auth_Modal.Focus = Auth_Field_Cancel then
         Draw_Focus_Ring (C, App.Auth_Modal.Cancel_Rect, Colors);
      end if;
      Widgets.Button
        (C, UI, Controls, ID_AUTH_OK, App.Auth_Modal.OK_Rect, Damage, Colors,
         OK_Label, Res, retainedInput => True, hint => Enter_Chord, shade => Keycaps.Accent);
      if App.Auth_Modal.Focus = Auth_Field_OK then
         Draw_Focus_Ring (C, App.Auth_Modal.OK_Rect, Colors);
      end if;
   end Draw_Auth_Modal;

   procedure Draw_Touch_Banner
     (App : App_State;
      T   : Host_Tab_Access;
      C   : Canvas)
   is
      Colors  : constant Theme := Current_Theme;
      Title_H : constant Natural := M.Title_Bar_Height;
      Pad     : constant Natural := 16;
      Line1   : constant String := "Touch your hardware security key now to sign in";
      Line2   : constant String :=
        "Host: " & T.Title (1 .. T.Title_Len)
        & " · Key RP: " & T.SK_RP_ID (1 .. T.SK_RP_Len);
      Need_W  : constant Natural := Natural'Max (UI_Text_Width (Line1), UI_Text_Width (Line2)) + Pad * 2 + 12;
      MW      : constant Natural := Natural'Min (560, Natural'Max (380, Need_W));
      MH      : constant Natural := 2 + Title_H + Pad + UI_Text_Height * 2 + 10 + Pad;
      MX      : constant Natural := (if App.Width > MW then (App.Width - MW) / 2 else 8);
      MY      : constant Natural := (if App.Height > MH then (App.Height - MH) / 3 else 8);
      Box     : constant Rect := (x => MX, y => MY, w => MW, h => MH);
      Ign_Cls : Rect;
   begin
      Draw_Dialog_Frame
        (C, Box, Colors, "Confirm on Security Key", Title_H,
         Has_Close => False, Close_Rect => Ign_Cls,
         Hover_X => 0, Hover_Y => 0, Hover_Valid => False);
      Draw_UI_Text_Transparent
        (With_Clip (C, Box), Box.x + Pad, Box.y + 2 + Title_H + Pad, Line1, Colors.accent);
      Draw_UI_Text_Transparent
        (With_Clip (C, Box), Box.x + Pad, Box.y + 2 + Title_H + Pad + UI_Text_Height + 8,
         Line2, Colors.muted);
   end Draw_Touch_Banner;

   procedure Draw_About_Modal
     (App      : in out App_State;
      C        : Canvas;
      UI       : in out CuBit.UI.State.UI_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Damage   : Rect)
   is
      Colors    : constant Theme := Current_Theme;
      T         : constant Host_Tab_Access := Active_Session_Ptr (App);
      Title_H   : constant Natural := M.Title_Bar_Height;
      Pad       : constant Natural := 16;
      Line_H    : constant Natural := UI_Text_Height + 6;
      Esc_Chord : constant Keys.Chord := (Pressed => Keys.Escape, Modifiers => Keys.No_Modifiers);
      W_OK      : constant Natural := Widgets.Button_Width ("Close", Esc_Chord) + 12;
      Btn_H     : constant Natural := M.Control_Height + 2;
      MW        : constant Natural := Natural'Min (580, Natural'Max (460, App.Width - 64));
      MH        : constant Natural := 2 + Title_H + Pad + Line_H * 7 + 16 + Btn_H + Pad;
      MX        : constant Natural := (if App.Width > MW then (App.Width - MW) / 2 else 8);
      MY        : constant Natural := (if App.Height > MH then (App.Height - MH) / 3 else 8);
      Box       : constant Rect := (x => MX, y => MY, w => MW, h => MH);
      Inner_X   : constant Natural := Box.x + Pad;
      Inner_W   : constant Natural := (if Box.w > Pad * 2 then Box.w - Pad * 2 else 0);
      Y         : Natural := Box.y + 2 + Title_H + Pad;
      Res       : Widget_Result;

      KEX_Name : constant String :=
        (if T = null or else T.Net /= Net_Connected then "Not connected"
         else (case T.SSH.Negotiated.KEX is
                  when SSH_Wire.KEX_MLKEM768_P256_SHA256 => "ML-KEM-768 + NIST P-256 (FIPS 203 PQC)",
                  when SSH_Wire.KEX_ECDH_P384_SHA384     => "ECDH NIST P-384 / SHA-384",
                  when SSH_Wire.KEX_ECDH_P256_SHA256     => "ECDH NIST P-256 / SHA-256",
                  when SSH_Wire.KEX_None                 => "None"));
      HK_Name : constant String :=
        (if T = null or else T.Net /= Net_Connected then "--"
         else (case T.SSH.Negotiated.Host_Key is
                  when SSH_Wire.HK_ECDSA_P384 => "ECDSA NIST P-384",
                  when SSH_Wire.HK_ED25519    => "Ed25519 (FIPS 186-5)",
                  when SSH_Wire.HK_ECDSA_P256 => "ECDSA NIST P-256",
                  when SSH_Wire.HK_None       => "None"));
      Ciph_Name : constant String :=
        (if T = null or else T.Net /= Net_Connected then "--"
         else (case T.SSH.Negotiated.Cipher_C2S is
                  when SSH_Wire.Cipher_AES256_GCM => "AES-256-GCM (AEAD)",
                  when SSH_Wire.Cipher_AES128_GCM => "AES-128-GCM (AEAD)",
                  when SSH_Wire.Cipher_None       => "None"));
      Sess_Line : constant String :=
        (if T /= null and then T.Net = Net_Connected
         then T.Title (1 .. T.Title_Len) & (if T.Use_Tmux_CC then "  (tmux -CC)" else "  (Direct PTY)")
         else "No active SSH connection");
   begin
      App.About_Box_Rect := Box;
      Draw_Dialog_Frame
        (C, Box, Colors, "About CuSSH — Connection & Security", Title_H,
         Has_Close => True, Close_Rect => App.About_Close_Rect,
         Hover_X => App.Hover_X, Hover_Y => App.Hover_Y, Hover_Valid => App.Hover_Valid);

      Draw_Emphasis_Text_Transparent
        (With_Clip (C, Box), Inner_X, Y, "Active Connection", Colors.text);
      Y := Y + Line_H;
      Draw_UI_Text_Transparent
        (With_Clip (C, Box), Inner_X + 8, Y, Fit_UI_Text ("Session: " & Sess_Line, Inner_W - 8),
         (if T /= null and then T.Net = Net_Connected then Colors.good else Colors.muted));
      Y := Y + Line_H;
      Draw_UI_Text_Transparent
        (With_Clip (C, Box), Inner_X + 8, Y, Fit_UI_Text ("Key Exchange: " & KEX_Name, Inner_W - 8), Colors.text);
      Y := Y + Line_H;
      Draw_UI_Text_Transparent
        (With_Clip (C, Box), Inner_X + 8, Y, Fit_UI_Text ("Cipher / Host Key: " & Ciph_Name & " · " & HK_Name, Inner_W - 8),
         Colors.text);
      Y := Y + Line_H + 8;

      Draw_Emphasis_Text_Transparent
        (With_Clip (C, Box), Inner_X, Y, "Cryptographic Engine", Colors.text);
      Y := Y + Line_H;
      Draw_UI_Text_Transparent
        (With_Clip (C, Box), Inner_X + 8, Y,
         Fit_UI_Text ("SPARKTLS / SPARKTLSCrypto · FIPS 140-3 HMAC-DRBG + AES-256-GCM", Inner_W - 8),
         Colors.muted);
      Y := Y + Line_H;
      Draw_UI_Text_Transparent
        (With_Clip (C, Box), Inner_X + 8, Y,
         Fit_UI_Text ("Post-Quantum ML-KEM-768+P256 (FIPS 203) · FIDO2 Security Key Auth", Inner_W - 8),
         Colors.muted);
      Y := Y + Line_H + 8;

      App.About_OK_Rect := (Inner_X + Inner_W - W_OK, Y, W_OK, Btn_H);
      Widgets.Button
        (C, UI, Controls, ID_ABOUT_OK, App.About_OK_Rect, Damage, Colors,
         "Close", Res, retainedInput => True, hint => Esc_Chord, shade => Keycaps.Accent);
   end Draw_About_Modal;

   procedure Draw_Broadcast_Upload_Modal
     (App      : in out App_State;
      C        : Canvas;
      UI       : in out CuBit.UI.State.UI_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Damage   : Rect)
   is
      Colors      : constant Theme := Current_Theme;
      Title_H     : constant Natural := M.Title_Bar_Height;
      Pad         : constant Natural := 14;
      Field_H     : constant Natural := M.Control_Height;
      Row_H       : constant Natural := M.Control_Height + 4;
      Line_H      : constant Natural := UI_Text_Height + 6;
      Enter_Chord : constant Keys.Chord := (Pressed => Keys.Enter, Modifiers => Keys.No_Modifiers);
      Esc_Chord   : constant Keys.Chord := (Pressed => Keys.Escape, Modifiers => Keys.No_Modifiers);
      W_OK        : constant Natural := Widgets.Button_Width ("Upload", Enter_Chord) + 12;
      W_Cancel    : constant Natural := Widgets.Button_Width ("Cancel", Esc_Chord) + 12;
      Btn_H       : constant Natural := M.Control_Height + 2;
      Lbl_W       : constant Natural := Natural'Max (88, UI_Text_Width ("Local File:") + 12);
      Shown_Rows  : constant Natural := Natural'Max (1, App.Upload_Modal.Target_Count);
      List_H      : constant Natural := Shown_Rows * Row_H + 8;
      MW          : constant Natural := Natural'Min (640, Natural'Max (480, App.Width - 64));
      MH          : constant Natural :=
        2 + Title_H + Pad + Field_H + 10 + Line_H + 4 + List_H + 12 + Btn_H + Pad;
      MX          : constant Natural := (if App.Width > MW then (App.Width - MW) / 2 else 8);
      MY          : constant Natural := (if App.Height > MH then (App.Height - MH) / 3 else 8);
      Box         : constant Rect := (x => MX, y => MY, w => MW, h => MH);
      Inner_X     : constant Natural := Box.x + Pad;
      Inner_W     : constant Natural := (if Box.w > Pad * 2 then Box.w - Pad * 2 else 0);
      Field_W     : constant Natural := (if Inner_W > Lbl_W then Inner_W - Lbl_W else 0);
      Y           : Natural := Box.y + 2 + Title_H + Pad;
      Res         : Widget_Result;
      Sel_Count   : Natural := 0;
   begin
      App.Upload_Modal.Box_Rect := Box;
      App.Upload_Modal.Local_Rect := (others => 0);

      Draw_Dialog_Frame
        (C, Box, Colors, "Upload to Multiple Hosts", Title_H,
         Has_Close => True, Close_Rect => App.Upload_Modal.Close_Rect,
         Hover_X => App.Hover_X, Hover_Y => App.Hover_Y, Hover_Valid => App.Hover_Valid);

      --  Source file header (either selected remote file or local CuBit file path)
      if App.Upload_Modal.From_Remote and then App.Upload_Modal.Src_Tab /= null then
         Widgets.Label
           (C, (Inner_X, Y + (Field_H - UI_Text_Height) / 2, Lbl_W, Field_H), Colors, "Source:");
         declare
            Src_Str : constant String :=
              App.Upload_Modal.Src_Tab.Title (1 .. App.Upload_Modal.Src_Tab.Title_Len)
              & ":" & App.Upload_Modal.Src_Path (1 .. App.Upload_Modal.Src_Path_Len);
            Well    : constant Rect := (Inner_X + Lbl_W, Y, Field_W, Field_H);
         begin
            Fill_Rect (C, Well, Colors.field);
            Stroke_Rect (C, Well, Colors.shadow, Colors.highlight);
            Draw_UI_Text_Transparent
              (With_Clip (C, Well), Well.x + 6,
               Well.y + (if Well.h > UI_Text_Height then (Well.h - UI_Text_Height) / 2 else 0),
               Fit_UI_Text_Tail (Src_Str, (if Well.w > 12 then Well.w - 12 else 0)),
               Colors.text);
         end;
      else
         Widgets.Label
           (C, (Inner_X, Y + (Field_H - UI_Text_Height) / 2, Lbl_W, Field_H), Colors, "Local File:");
         App.Upload_Modal.Local_Rect := (Inner_X + Lbl_W, Y, Field_W, Field_H);
         Draw_Modal_Edit_Field
           (C, UI, Controls, ID_UP_LOCAL, App.Upload_Modal.Local_Rect, Damage, Colors,
            App.Upload_Modal.Local_Ed, Focused => True);
      end if;
      Y := Y + Field_H + 10;

      --  Unique target machines + explicit destination CWD checklist
      Draw_Emphasis_Text_Transparent
        (With_Clip (C, Box), Inner_X, Y,
         "Target Machines & Destination Directories (CWD):", Colors.text);
      Y := Y + Line_H + 4;

      declare
         List_Box : constant Rect := (Inner_X, Y, Inner_W, List_H);
         RY       : Natural := List_Box.y + 4;
      begin
         Fill_Rect (C, List_Box, Colors.field);
         Stroke_Rect (C, List_Box, Colors.shadow, Colors.highlight);

         if App.Upload_Modal.Target_Count = 0 then
            Draw_UI_Text_Transparent
              (With_Clip (C, List_Box), List_Box.x + 10,
               RY + (if Row_H > UI_Text_Height then (Row_H - UI_Text_Height) / 2 else 0),
               "No connected remote hosts with SFTP ready.", Colors.muted);
         else
            for I in 1 .. App.Upload_Modal.Target_Count loop
               declare
                  Row    : Upload_Target_Row renames App.Upload_Modal.Targets (I);
                  RR     : constant Rect := (List_Box.x + 4, RY, (if List_Box.w > 8 then List_Box.w - 8 else 0), Row_H);
                  CB     : constant Rect := (RR.x + 4, RR.y + (if RR.h > 18 then (RR.h - 18) / 2 else 0), 18, 18);
                  Hot    : constant Boolean :=
                    App.Hover_Valid and then Contains (RR, App.Hover_X, App.Hover_Y);
                  Act    : constant Boolean := Hot and then UI.pointer.down;
                  TY     : constant Natural :=
                    RR.y + (if RR.h > UI_Text_Height then (RR.h - UI_Text_Height) / 2 else 0);
                  Host_S : constant String := Row.Host_Lbl (1 .. Row.Host_Len);
                  Dir_S  : constant String := "-> " & Row.Dir_Path (1 .. Row.Dir_Len);
                  Host_W : constant Natural := Natural'Min (Natural'Max (150, UI_Text_Width (Host_S) + 12), RR.w / 2);
                  Dir_X  : constant Natural := CB.x + 26 + Host_W;
                  Dir_W  : constant Natural := (if RR.x + RR.w > Dir_X + 6 then RR.x + RR.w - Dir_X - 6 else 0);
               begin
                  Row.Row_Rect := RR;
                  if Row.Selected then
                     Sel_Count := Sel_Count + 1;
                  end if;
                  if Hot then
                     Fill_Rect (C, RR, Colors.panel);
                  end if;
                  Draw_Checkbox (C, CB, Colors, checked => Row.Selected, hot => Hot, active => Act);
                  Draw_Emphasis_Text_Transparent
                    (With_Clip (C, RR), CB.x + 24, TY,
                     Fit_UI_Text (Host_S, (if Host_W > 8 then Host_W - 8 else 0)),
                     (if Row.Selected then Colors.text else Colors.muted));
                  if Dir_W > 12 then
                     Draw_UI_Text_Transparent
                       (With_Clip (C, RR), Dir_X, TY,
                        Fit_UI_Text_Tail (Dir_S, Dir_W),
                        (if Row.Selected then Colors.good else Colors.muted));
                  end if;
                  RY := RY + Row_H;
               end;
            end loop;
         end if;
      end;
      Y := Y + List_H + 12;

      if App.Upload_Modal.Target_Count > 0 then
         Draw_UI_Text_Transparent
           (With_Clip (C, Box), Inner_X, Y + (Btn_H - UI_Text_Height) / 2,
            Trim_Nat (Sel_Count) & " of " & Trim_Nat (App.Upload_Modal.Target_Count)
            & (if App.Upload_Modal.Target_Count = 1 then " machine selected" else " machines selected"),
            Colors.muted);
      end if;

      App.Upload_Modal.OK_Rect := (Inner_X + Inner_W - W_OK, Y, W_OK, Btn_H);
      App.Upload_Modal.Cancel_Rect := (App.Upload_Modal.OK_Rect.x - W_Cancel - 8, Y, W_Cancel, Btn_H);
      Widgets.Button
        (C, UI, Controls, ID_UP_CANCEL, App.Upload_Modal.Cancel_Rect, Damage, Colors,
         "Cancel", Res, retainedInput => True, hint => Esc_Chord);
      Widgets.Button
        (C, UI, Controls, ID_UP_OK, App.Upload_Modal.OK_Rect, Damage, Colors,
         "Upload", Res, retainedInput => True, hint => Enter_Chord, shade => Keycaps.Accent);
   end Draw_Broadcast_Upload_Modal;

   procedure Draw_Big_Green_Plus_Card
     (App          : in out App_State;
      C            : in     Canvas;
      Controls     : in out CuBit.UI.Controls.Control_Map;
      Box          : in Rect;
      Full_Box     : in Rect;
      Colors       : in Theme;
      Modal_Active : in Boolean;
      Menu_Open    : in Boolean;
      Show_Caption : in Boolean)
   is
      Hot : constant Boolean :=
        not Modal_Active and then not Menu_Open
        and then App.Hover_Valid and then Contains (Box, App.Hover_X, App.Hover_Y);
      Prs : constant Boolean :=
        not Modal_Active and then not Menu_Open
        and then CuBit.UI.Controls.Is_Active (Controls, ID_ADD_CARD);
      Plus_Fill : constant Color := (if Hot then 16#3DC464# else 16#2FA452#);
      Plus_Hi   : constant Color := 16#8BEBA5#;
      Plus_Dark : constant Color := 16#1A5F2F#;
      Face_Col  : constant Color := (if Hot then Colors.edge else Colors.panel);
      Arm       : constant Natural := (if Show_Caption and then Box.w >= 140 and then Box.h >= 110 then 36 else 22);
      Thick     : constant Natural := (if Arm >= 32 then 10 else 6);
      Off       : constant Natural := (if Prs then 1 else 0);
      CX        : constant Natural := Box.x + Box.w / 2 + Off;
      CY        : constant Natural :=
        Box.y + (if Show_Caption and then Box.h >= 110 then (Box.h - 38) / 2 else Box.h / 2) + Off;
   begin
      if Box.w < 18 or else Box.h < 18 then
         return;
      end if;

      CuBit.UI.Controls.Add_Button (Controls, ID_ADD_CARD, Box, Full_Box);
      Tips.Set (App.Tips, ID_ADD_CARD, "Add New Host Card", Chord_Connect);

      --  3D card shadow + raised/pressed beveled container
      Fill_Rect (C, (Box.x + 2, Box.y + 2, Box.w, Box.h), Colors.darkShadow);
      Fill_Rect (C, Box, Face_Col);
      if Prs then
         Stroke_Rect (C, Box, Colors.darkShadow, Colors.highlight);
         Stroke_Rect (C, (Box.x + 1, Box.y + 1, Box.w - 2, Box.h - 2), Colors.shadow, Colors.edge);
      else
         Stroke_Rect (C, Box, Colors.highlight, Colors.darkShadow);
         Stroke_Rect (C, (Box.x + 1, Box.y + 1, Box.w - 2, Box.h - 2), Colors.edge, Colors.shadow);
      end if;

      --  Sculpted 3D emerald-green '+' emblem
      if Box.w >= Arm + 8 and then Box.h >= Arm + 8 then
         declare
            HR : constant Rect := (CX - Arm / 2, CY - Thick / 2, Arm, Thick);
            VR : constant Rect := (CX - Thick / 2, CY - Arm / 2, Thick, Arm);
         begin
            Fill_Rect (C, (HR.x + 1, HR.y + 1, HR.w, HR.h), Colors.shadow);
            Fill_Rect (C, (VR.x + 1, VR.y + 1, VR.w, VR.h), Colors.shadow);
            Fill_Rect (C, HR, Plus_Fill);
            Fill_Rect (C, VR, Plus_Fill);
            --  3D beveled edges around the cross silhouette
            Fill_Rect (C, (HR.x, HR.y, HR.w, 1), Plus_Hi);
            Fill_Rect (C, (HR.x, HR.y, 1, HR.h), Plus_Hi);
            Fill_Rect (C, (VR.x, VR.y, VR.w, 1), Plus_Hi);
            Fill_Rect (C, (VR.x, VR.y, 1, VR.h), Plus_Hi);
            Fill_Rect (C, (HR.x, HR.y + HR.h - 1, HR.w, 1), Plus_Dark);
            Fill_Rect (C, (HR.x + HR.w - 1, HR.y, 1, HR.h), Plus_Dark);
            Fill_Rect (C, (VR.x, VR.y + VR.h - 1, VR.w, 1), Plus_Dark);
            Fill_Rect (C, (VR.x + VR.w - 1, VR.y, 1, VR.h), Plus_Dark);
            --  Refill center intersection cleanly so inner lines never cross
            Fill_Rect (C, (VR.x + 1, HR.y + 1, Thick - 2, Thick - 2), Plus_Fill);
         end;
      end if;

      if Show_Caption and then Box.w >= 150 and then Box.h >= 110 then
         declare
            Cap   : constant String := "New Host Card";
            Cap_W : constant Natural := Emphasis_Text_Width (Cap);
            Cap_Y : constant Natural := CY + Arm / 2 + 12;
            KW    : constant Natural := Keycaps.Plain_Label_Width ("", Chord_Connect);
         begin
            if Cap_Y + UI_Text_Height < Box.y + Box.h - 6 then
               Draw_Emphasis_Text_Transparent
                 (With_Clip (C, Box),
                  Box.x + (if Box.w > Cap_W then (Box.w - Cap_W) / 2 else 4),
                  Cap_Y, Cap, Colors.text);
               if Cap_Y + UI_Text_Height + 6 + Keycaps.Height < Box.y + Box.h - 4
                 and then Box.w > KW + 16
               then
                  Keycaps.Draw_Plain_Label
                    (C, Box.x + (Box.w - KW) / 2, Cap_Y + UI_Text_Height + 6,
                     "", Chord_Connect, Colors, Keycaps.Accent);
               end if;
            end if;
         end;
      end if;
   end Draw_Big_Green_Plus_Card;

   procedure Find_File_Drop_Target
     (App          : in  App_State;
      X, Y         : in  Natural;
      Dst_Tab      : out Host_Tab_Access;
      Dst_Dir      : out String;
      Dst_Dir_Len  : out Natural;
      Dst_Rect     : out Rect;
      Is_Term_Drop : out Boolean)
   is
      procedure Set_Dir (S : String) is
         N : constant Natural := Natural'Min (S'Length, Dst_Dir'Length);
      begin
         Dst_Dir := [others => ' '];
         if N > 0 then
            Dst_Dir (Dst_Dir'First .. Dst_Dir'First + N - 1) := S (S'First .. S'First + N - 1);
         end if;
         Dst_Dir_Len := N;
      end Set_Dir;
   begin
      Dst_Tab := null;
      Dst_Dir := [others => ' '];
      Dst_Dir_Len := 0;
      Dst_Rect := (others => 0);
      Is_Term_Drop := False;

      for Slot in 1 .. App.Tab_Count loop
         if Is_Card_Visible (App, Slot) then
            declare
               Host_G : constant Host_Tab_Access := App.Tabs (Slot);
            begin
               if Host_G /= null and then Host_G.SFTP.Ready then
                  if Contains (Host_G.Files_Rect, X, Y) then
                     declare
                        Row  : constant Natural :=
                          CuSSH_SFTP_Pane.Row_At (Host_G.Files_Pane, Host_G.SFTP.Entry_Count, X, Y);
                        Base : constant String := CuSSH_SFTP_Client.Dir_Path (Host_G.SFTP);
                     begin
                        if Row >= 2 and then Host_G.SFTP.Entries /= null
                          and then Row - 1 <= Host_G.SFTP.Entry_Count
                          and then Host_G.SFTP.Entries (Row - 1).Is_Dir
                        then
                           declare
                              E    : CuSSH_SFTP_Client.Dir_Entry renames Host_G.SFTP.Entries (Row - 1);
                              Full : String (1 .. SSH_SFTP.Max_Path_Bytes);
                              FLen : Natural := 0;
                           begin
                              CuSSH_SFTP_Client.Resolve_Path (Base, E.Name (1 .. E.Name_Len), Full, FLen);
                              Set_Dir (Full (1 .. FLen));
                           end;
                        else
                           Set_Dir (Base);
                        end if;
                     end;
                     Dst_Tab := Host_G;
                     Dst_Rect := Host_G.Files_Rect;
                     Is_Term_Drop := False;
                     return;
                  end if;

                  if Host_G.View_Mode /= Card_Files then
                     for I in 1 .. Host_G.Pane_Count loop
                        if Host_G.Panes (I) /= null
                          and then Contains (Host_G.Pane_Full_Rects (I), X, Y)
                        then
                           if Host_G.Panes (I).Last_CW_Len > 0 then
                              Set_Dir (Host_G.Panes (I).Last_CWD (1 .. Host_G.Panes (I).Last_CW_Len));
                           else
                              Set_Dir (Effective_Remote_Dir (Host_G));
                           end if;
                           Dst_Tab := Host_G;
                           Dst_Rect := Host_G.Pane_Full_Rects (I);
                           Is_Term_Drop := True;
                           return;
                        end if;
                     end loop;
                  end if;
               end if;
            end;
         end if;
      end loop;
   end Find_File_Drop_Target;

   procedure Render
     (App      : in out App_State;
      C        : in     Canvas;
      UI       : in out CuBit.UI.State.UI_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      Damage   : in     Rect)
   is
      Colors       : constant Theme := Current_Theme;
      T            : constant Host_Tab_Access := Active_Tab_Ptr (App);
      Modal_Active : constant Boolean :=
        App.Modal.Open or else App.Auth_Modal.Open
        or else App.About_Open or else App.Upload_Modal.Open;
      Menu_Open    : constant Boolean := Menus.Is_Open (App.Menu_State);
      Full_Box     : constant Rect := (0, 0, App.Width, App.Height);
      Bg_UI        : CuBit.UI.State.UI_State;
      Y            : Natural := 0;
      Body_H       : Natural;
      pragma Unreferenced (Damage);

      procedure Draw_Toolbar_Icon
        (BX      : in out Natural;
         BY      : in     Natural;
         Size    : in     Natural;
         ID      : in     CuBit.UI.Controls.Control_ID;
         Icon    : in     Icons.Icon;
         Tip_Txt : in     String;
         Hint    : in     Keys.Chord := Keys.No_Chord;
         Enabled : in     Boolean := True;
         Checked : in     Boolean := False)
      is
         R   : constant Rect := (BX, BY, Size, Size);
         Hot : constant Boolean :=
           Enabled and then not Modal_Active and then not Menu_Open
           and then App.Hover_Valid and then Contains (R, App.Hover_X, App.Hover_Y);
         Prs : constant Boolean :=
           Enabled and then not Modal_Active and then not Menu_Open
           and then CuBit.UI.Controls.Is_Active (Controls, ID);
      begin
         if Enabled then
            CuBit.UI.Controls.Add_Button (Controls, ID, R, Full_Box);
         else
            CuBit.UI.Controls.Add (Controls, ID, R, Full_Box);
         end if;
         Tips.Set (App.Tips, ID, Tip_Txt, Hint);
         Icons.Draw_Tool_Button (C, R, Colors, Icon, Enabled => Enabled, Hot => Hot, Pressed => Prs, Checked => Checked);
         BX := BX + Size + 2;
      end Draw_Toolbar_Icon;

      procedure Draw_Toolbar_Sep (BX : in out Natural; BY, Size : Natural) is
      begin
         BX := BX + 3;
         Fill_Rect (C, (BX, BY + 3, 1, (if Size > 6 then Size - 6 else Size)), Colors.shadow);
         Fill_Rect (C, (BX + 1, BY + 3, 1, (if Size > 6 then Size - 6 else Size)), Colors.highlight);
         BX := BX + 6;
      end Draw_Toolbar_Sep;

      function Card_Split_Base (Vis_Idx : Positive) return CuBit.UI.Controls.Control_ID is
        (case Vis_Idx is
            when 1      => ID_SPLIT_BASE,
            when 2      => ID_SPLIT_BASE_2,
            when 3      => ID_SPLIT_BASE_3,
            when others => ID_SPLIT_BASE_4);

      function Card_Pane_Split_ID (Vis_Idx : Positive) return CuBit.UI.Controls.Control_ID is
        (case Vis_Idx is
            when 1      => ID_PANE_SPLIT,
            when 2      => ID_PANE_SPLIT_2,
            when 3      => ID_PANE_SPLIT_3,
            when others => ID_PANE_SPLIT_4);

      function Card_SFTP_Hdr_ID (Vis_Idx : Positive) return CuBit.UI.Controls.Control_ID is
        (case Vis_Idx is
            when 1      => ID_SFTP_HDR,
            when 2      => ID_SFTP_HDR_2,
            when 3      => ID_SFTP_HDR_3,
            when others => ID_SFTP_HDR_4);

      procedure Render_Card
        (Slot    : Tab_Slot;
         Vis_Idx : Positive;
         Card_R  : Rect)
      is
         Host_G    : constant Host_Tab_Access := App.Tabs (Slot);
         Is_Active : constant Boolean := (Slot = App.Active_Tab);
         Spl_Base  : constant CuBit.UI.Controls.Control_ID := Card_Split_Base (Vis_Idx);
         Pane_Spl  : constant CuBit.UI.Controls.Control_ID := Card_Pane_Split_ID (Vis_Idx);
         SFTP_Hdr  : constant CuBit.UI.Controls.Control_ID := Card_SFTP_Hdr_ID (Vis_Idx);
      begin
         if Host_G = null or else Card_R.w < 24 or else Card_R.h < 40 then
            return;
         end if;

         Host_G.Card_Rect := Card_R;
         Host_G.Card_Mode_Rects := [others => (others => 0)];
         Host_G.Files_Rect := (others => 0);

         --  1. Distinct 3D Raised Host Card Container + Drop Shadow + Active Focus Ring
         Fill_Rect (C, (Card_R.x + 2, Card_R.y + 2, Card_R.w, Card_R.h), Colors.darkShadow);
         Fill_Rect (C, Card_R, Colors.panel);
         if Is_Active then
            Stroke_Rect (C, Card_R, Colors.accent, Colors.accent);
            Stroke_Rect (C, (Card_R.x + 1, Card_R.y + 1, Card_R.w - 2, Card_R.h - 2), Colors.highlight, Colors.darkShadow);
         else
            Stroke_Rect (C, Card_R, Colors.highlight, Colors.darkShadow);
            Stroke_Rect (C, (Card_R.x + 1, Card_R.y + 1, Card_R.w - 2, Card_R.h - 2), Colors.edge, Colors.shadow);
         end if;

         --  2. Unified 28px Bluecurve Gradient Card Header (LED + Host Title + [Term|Split|Files] + [x])
         declare
            Hdr_H     : constant Natural := Natural'Min (Card_Header_Height, Card_R.h - 4);
            Hdr       : constant Rect := (Card_R.x + 2, Card_R.y + 2, Card_R.w - 4, Hdr_H);
            Top_Col   : constant Color := (if Is_Active then Colors.activeTitleTop else Colors.inactiveTitleTop);
            Bot_Col   : constant Color := (if Is_Active then Colors.activeTitleBottom else Colors.inactiveTitleBottom);
            Ink_Col   : constant Color := (if Is_Active then Colors.selectionText else Colors.text);
            Dot_Col   : constant Color :=
              (case Host_G.Net is
                  when Net_Connected       => Colors.good,
                  when Net_SSH_Handshaking => Colors.accent,
                  when Net_Error           => Colors.danger,
                  when Net_Connecting_TCP | Net_Disconnected => Colors.shadow);
            Right_X   : Natural := Hdr.x + Hdr.w - 4;
            Split_Lbl : constant String := (if Hdr.w >= 430 then "Term | Files" else "Split");
            W_Term    : constant Natural := UI_Text_Width ("Term") + 12;
            W_Split   : constant Natural := UI_Text_Width (Split_Lbl) + 12;
            W_Files   : constant Natural := UI_Text_Width ("Files") + 12;
            Seg_Tot   : constant Natural := W_Term + W_Split + W_Files + 2;
            Seg_H     : constant Natural := (if Hdr.h > 6 then Natural'Min (22, Hdr.h - 6) else Hdr.h);
            Seg_Y     : constant Natural := Hdr.y + (Hdr.h - Seg_H) / 2;
            TY        : constant Natural :=
              Hdr.y + (if Hdr.h > UI_Text_Height then (Hdr.h - UI_Text_Height) / 2 else 0);
            AP        : constant Pane_Access := Active_Pane_Ptr (Host_G);
            CWD_Part  : constant String :=
              (if AP /= null and then AP.Last_CW_Len > 0
               then " · " & AP.Last_CWD (1 .. AP.Last_CW_Len)
               else "");
            Title_Str : constant String := Host_G.Title (1 .. Host_G.Title_Len) & CWD_Part;
         begin
            Host_G.Card_Hdr_Rect := Hdr;
            Fill_Vertical_Gradient (C, Hdr, Top_Col, Bot_Col);
            if Hdr.h > 1 then
               Fill_Rect (C, (Hdr.x, Hdr.y + Hdr.h - 1, Hdr.w, 1), Colors.darkShadow);
            end if;

            --  Close Card button [x]
            if Hdr.w >= 28 and then Hdr.h >= 20 then
               Host_G.Card_Close_Rect := (Right_X - 20, Hdr.y + (Hdr.h - 20) / 2, 20, 20);
               Icons.Draw_Tool_Button
                 (C, Host_G.Card_Close_Rect, Colors, Icons.Close, Enabled => True,
                  Hot => not Modal_Active and then not Menu_Open
                         and then App.Hover_Valid and then Contains (Host_G.Card_Close_Rect, App.Hover_X, App.Hover_Y),
                  Pressed => False);
               Right_X := (if Host_G.Card_Close_Rect.x > 6 then Host_G.Card_Close_Rect.x - 6 else Hdr.x);
            else
               Host_G.Card_Close_Rect := (others => 0);
            end if;

            --  Per-Card [ Term | Term + Files | Files ] 3D Segmented Control
            if Right_X > Hdr.x + Seg_Tot + 72 then
               declare
                  SX : constant Natural := Right_X - Seg_Tot;
               begin
                  Host_G.Card_Mode_Rects (Card_Term)  := (SX, Seg_Y, W_Term, Seg_H);
                  Host_G.Card_Mode_Rects (Card_Split) := (SX + W_Term, Seg_Y, W_Split, Seg_H);
                  Host_G.Card_Mode_Rects (Card_Files) := (SX + W_Term + W_Split, Seg_Y, W_Files, Seg_H);
                  for M_Mode in Card_View_Mode loop
                     declare
                        MR    : constant Rect := Host_G.Card_Mode_Rects (M_Mode);
                        M_Hot : constant Boolean :=
                          not Modal_Active and then not Menu_Open
                          and then App.Hover_Valid and then Contains (MR, App.Hover_X, App.Hover_Y);
                        Lbl   : constant String :=
                          (case M_Mode is
                              when Card_Term  => "Term",
                              when Card_Split => Split_Lbl,
                              when Card_Files => "Files");
                     begin
                        Draw_Segment
                          (C, MR, Colors, Lbl,
                           selected => M_Mode = Host_G.View_Mode,
                           hot => M_Hot,
                           active => False,
                           isFirst => M_Mode = Card_Term,
                           isLast => M_Mode = Card_Files);
                     end;
                  end loop;
                  Right_X := (if SX > 8 then SX - 8 else Hdr.x);
               end;
            end if;

            --  Left status LED + Network icon + Host title
            declare
               CX : Natural := Hdr.x + 8;
               DY : constant Natural := Hdr.y + (if Hdr.h > 7 then (Hdr.h - 7) / 2 else 0);
            begin
               Fill_Rect (C, (CX, DY, 7, 7), Dot_Col);
               Stroke_Rect (C, (CX, DY, 7, 7), Colors.darkShadow, Colors.highlight);
               CX := CX + 13;
               if Right_X > CX + Icons.ICON_SIZE + 8 then
                  Icons.Draw
                    (C, CX, Hdr.y + (if Hdr.h > Icons.ICON_SIZE then (Hdr.h - Icons.ICON_SIZE) / 2 else 0),
                     Icons.Network, Enabled => True);
                  CX := CX + Icons.ICON_SIZE + 6;
               end if;
               if Right_X > CX + 8 then
                  if Is_Active then
                     Draw_Emphasis_Text_Transparent
                       (With_Clip (C, Hdr), CX, TY, Fit_UI_Text (Title_Str, Right_X - CX), Ink_Col);
                  else
                     Draw_UI_Text_Transparent
                       (With_Clip (C, Hdr), CX, TY, Fit_UI_Text (Title_Str, Right_X - CX), Ink_Col);
                  end if;
               end if;
            end;

            --  3. Card Body (Terminals and/or SFTP Files — zero duplicate headers!)
            declare
               Body_Y     : constant Natural := Hdr.y + Hdr.h + 2;
               Body_H_C   : constant Natural :=
                 (if Card_R.y + Card_R.h > Body_Y + 3 then Card_R.y + Card_R.h - Body_Y - 3 else 0);
               Inner_Card : constant Rect :=
                 (Card_R.x + 3, Body_Y, (if Card_R.w > 6 then Card_R.w - 6 else 0), Body_H_C);
               Show_Terms : constant Boolean := Host_G.View_Mode /= Card_Files;
               Show_Files : constant Boolean := Host_G.View_Mode /= Card_Term;
               Outer_Parts : constant Splits.Part_Count :=
                 (if Show_Terms and then Show_Files then 2 else 1);
               Term_Part   : constant Positive := Term_Part_Index (Host_G);
               Files_Part  : constant Positive := Files_Part_Index (Host_G);
            begin
               Host_G.Card_Body_Rect := Inner_Card;
               if Inner_Card.w < 12 or else Inner_Card.h < 12 then
                  return;
               end if;

               if Outer_Parts = 2 then
                  Splits.Track
                    (Controls, Inner_Card, 2,
                     Host_G.Split_W, 120, Spl_Base,
                     Host_G.Split_Pane_Rects, Host_G.Split_Div_Rects);
                  Host_G.Term_Area_Rect := Host_G.Split_Pane_Rects (Term_Part);
                  Host_G.Files_Rect := Host_G.Split_Pane_Rects (Files_Part);
               elsif Show_Files then
                  Host_G.Files_Rect := Inner_Card;
                  for I in 1 .. 2 loop
                     Host_G.Pane_Full_Rects (I) := (others => 0);
                     Host_G.Pane_Hdr_Rects (I) := (others => 0);
                     Host_G.Pane_Body_Rects (I) := (others => 0);
                     Host_G.Pane_Foot_Rects (I) := (others => 0);
                     Host_G.Pane_Close_Rects (I) := (others => 0);
                  end loop;
               else
                  Host_G.Term_Area_Rect := Inner_Card;
               end if;

               if Show_Terms and then Host_G.Pane_Count >= 1 then
                  for I in 1 .. 2 loop
                     Host_G.Pane_Full_Rects (I) := (others => 0);
                     Host_G.Pane_Hdr_Rects (I) := (others => 0);
                     Host_G.Pane_Body_Rects (I) := (others => 0);
                     Host_G.Pane_Foot_Rects (I) := (others => 0);
                     Host_G.Pane_Close_Rects (I) := (others => 0);
                  end loop;

                  if Host_G.Pane_Count = 1 then
                     Host_G.Pane_Full_Rects (1) := Host_G.Term_Area_Rect;
                  else
                     if Host_G.Pane_Split_Pos = 0 then
                        Host_G.Pane_Split_Pos :=
                          (if Host_G.Split_Stacked
                           then Host_G.Term_Area_Rect.h / 2
                           else Host_G.Term_Area_Rect.w / 2);
                     end if;
                     if Modal_Active or else Menu_Open then
                        Widgets.Split_Pane
                          (C, Bg_UI, Controls, Pane_Spl, Host_G.Term_Area_Rect, Full_Box, Colors,
                           vertical      => not Host_G.Split_Stacked,
                           position      => Host_G.Pane_Split_Pos,
                           first         => Host_G.Pane_Full_Rects (1),
                           second        => Host_G.Pane_Full_Rects (2),
                           splitterSize  => 6,
                           minFirst      => 80,
                           minSecond     => 80,
                           retainedInput => not Host_G.Split_Stacked);
                     else
                        Widgets.Split_Pane
                          (C, UI, Controls, Pane_Spl, Host_G.Term_Area_Rect, Full_Box, Colors,
                           vertical      => not Host_G.Split_Stacked,
                           position      => Host_G.Pane_Split_Pos,
                           first         => Host_G.Pane_Full_Rects (1),
                           second        => Host_G.Pane_Full_Rects (2),
                           splitterSize  => 6,
                           minFirst      => 80,
                           minSecond     => 80,
                           retainedInput => not Host_G.Split_Stacked);
                     end if;
                  end if;

                  for I in 1 .. Host_G.Pane_Count loop
                     declare
                        Full_P   : constant Rect := Host_G.Pane_Full_Rects (I);
                        --  Single terminal pane uses the Card Header directly (no redundant double header!)
                        Sub_H    : constant Natural :=
                          (if Host_G.Pane_Count > 1 then Natural'Min (Pane_Header_Height, Full_P.h) else 0);
                        Foot_H   : constant Natural :=
                          (if Full_P.h > Sub_H + Pane_Footer_Height + 24 then Pane_Footer_Height else 0);
                        Body_H_I : constant Natural :=
                          (if Full_P.h > Sub_H + Foot_H then Full_P.h - Sub_H - Foot_H else 0);
                     begin
                        Host_G.Pane_Hdr_Rects (I) := (Full_P.x, Full_P.y, Full_P.w, Sub_H);
                        Host_G.Pane_Body_Rects (I) := (Full_P.x, Full_P.y + Sub_H, Full_P.w, Body_H_I);
                        Host_G.Pane_Foot_Rects (I) := (Full_P.x, Full_P.y + Sub_H + Body_H_I, Full_P.w, Foot_H);
                     end;
                  end loop;

                  Sync_Pane_Sizes (Host_G);

                  for I in 1 .. Host_G.Pane_Count loop
                     if Host_G.Panes (I) /= null then
                        if Host_G.Pane_Hdr_Rects (I).h > 0 then
                           Draw_Pane_Header
                             (C            => C,
                              Box          => Host_G.Pane_Hdr_Rects (I),
                              Colors       => Colors,
                              Pane_Idx     => I,
                              Pane_Count   => Host_G.Pane_Count,
                              Host_Title   => Host_G.Title (1 .. Host_G.Title_Len),
                              P            => Host_G.Panes (I),
                              Is_Active    => (Is_Active and then I = Host_G.Active_Pane),
                              Is_Following =>
                                (Show_Files and then Host_G.Files_Pane.Follow_CWD and then I = Host_G.Active_Pane),
                              Close_Rect   => Host_G.Pane_Close_Rects (I),
                              Hover_X      => App.Hover_X,
                              Hover_Y      => App.Hover_Y,
                              Hover_Valid  => (not Modal_Active and then not Menu_Open and then App.Hover_Valid));
                        end if;
                        if Host_G.Pane_Body_Rects (I).h > 0 then
                           Term.Draw
                             (C, Host_G.Pane_Body_Rects (I), Colors, Host_G.Panes (I).Screen,
                              Focused   =>
                                (not Modal_Active and then not Menu_Open
                                 and then Is_Active and then I = Host_G.Active_Pane),
                              Selection => Host_G.Panes (I).Selection);
                        end if;
                        if Host_G.Pane_Foot_Rects (I).h > 0 then
                           Draw_Pane_Footer
                             (C      => C,
                              Box    => Host_G.Pane_Foot_Rects (I),
                              Colors => Colors,
                              T      => Host_G,
                              P      => Host_G.Panes (I));
                        end if;
                     end if;
                  end loop;
               end if;

               if Show_Files and then Host_G.Files_Rect.w > 8 then
                  declare
                     Follow_Lbl : constant String :=
                       (if not Host_G.Files_Pane.Follow_CWD then "Follow CWD"
                        elsif Host_G.Pane_Count > 1
                        then (if Host_G.Active_Pane = 1 then "Follow: Pane 1" else "Follow: Pane 2")
                        else "Follow CWD");
                  begin
                     CuSSH_SFTP_Pane.Draw
                       (Host_G.Files_Pane, C, Bg_UI, Controls,
                        Box           => Host_G.Files_Rect,
                        Damage        => Full_Box,
                        Colors        => Colors,
                        Header_Base   => SFTP_Hdr,
                        Current_Dir   => CuSSH_SFTP_Client.Dir_Path (Host_G.SFTP),
                        Entries       => Host_G.SFTP.Entries,
                        Entry_Count   => Host_G.SFTP.Entry_Count,
                        Ready         => Host_G.SFTP.Ready,
                        Hover_X       => App.Hover_X,
                        Hover_Y       => App.Hover_Y,
                        Hover_Valid   => (not Modal_Active and then not Menu_Open and then App.Hover_Valid),
                        Session_Title => Host_G.Title (1 .. Host_G.Title_Len),
                        Follow_Label  => Follow_Lbl,
                        Show_Titlebar => False);
                  end;
               end if;

               if Outer_Parts > 1 then
                  Splits.Draw_Dividers
                    (C, Controls, Outer_Parts, Host_G.Split_Div_Rects, Colors,
                     Spl_Base, App.Hover_X, App.Hover_Y,
                     (not Modal_Active and then not Menu_Open and then App.Hover_Valid));
               end if;
            end;
         end;
      end Render_Card;
   begin
      CuBit.UI.State.Begin_Frame (UI);
      CuBit.UI.Controls.Clear (Controls);
      Tips.Clear (App.Tips);
      Sync_Menu_Model (App);
      Bg_UI := UI;
      if Modal_Active or else Menu_Open then
         Bg_UI.pointer.enabled := False;
      end if;

      Fill_Rect (C, Full_Box, Colors.panel);

      --  Reset per-card geometry before laying out visible cards
      App.Add_Card_Rect := (others => 0);
      for Slot in 1 .. App.Tab_Count loop
         if App.Tabs (Slot) /= null then
            App.Tabs (Slot).Card_Rect := (others => 0);
            App.Tabs (Slot).Card_Hdr_Rect := (others => 0);
            App.Tabs (Slot).Card_Close_Rect := (others => 0);
            App.Tabs (Slot).Card_Mode_Rects := [others => (others => 0)];
            App.Tabs (Slot).Card_Body_Rect := (others => 0);
            App.Tabs (Slot).Files_Rect := (others => 0);
         end if;
      end loop;

      --  1. Reserve Menu Bar area (drawn after workspace so dropdowns layer on top)
      App.Menu_Rect := (0, Y, App.Width, M.Menu_Bar_Height);
      Y := Y + M.Menu_Bar_Height;

      --  2. Compact 3D Beveled Power-Tool Icon Toolbar with Hover Tooltips
      App.Bar_Rect := (0, Y, App.Width, Toolbar_Height);
      Widgets.Toolbar (C, App.Bar_Rect, Colors);
      declare
         BX       : Natural := 6;
         BY       : constant Natural := Y + 3;
         BSz      : constant Natural := M.Control_Height;
         Has_Tab  : constant Boolean := T /= null;
         Can_Spl  : constant Boolean := Has_Tab and then T.Pane_Count < 2;
         Has_Spl  : constant Boolean := Has_Tab and then T.Pane_Count >= 2;
         SFTP_Ok  : constant Boolean := Has_Tab and then T.SFTP.Ready;
         Fil_Open : constant Boolean := Has_Tab and then T.View_Mode /= Card_Term;
      begin
         Draw_Toolbar_Icon (BX, BY, BSz, ID_TOOL_CONNECT, Icons.Network, "New Host Card", Chord_Connect);
         Draw_Toolbar_Icon (BX, BY, BSz, ID_TOOL_NEW_WIN, Icons.New_Tab, "New CuSSH Window");
         Draw_Toolbar_Icon (BX, BY, BSz, ID_TOOL_POPOUT,  Icons.Move, "Pop Out Active Terminal", Enabled => Has_Tab);
         Draw_Toolbar_Sep  (BX, BY, BSz);
         Draw_Toolbar_Icon
           (BX, BY, BSz, ID_TOOL_WS_V, Icons.Columns, "Side-by-Side / Grid Cards",
            Checked => (App.WS_Layout = WS_Vertical));
         Draw_Toolbar_Icon
           (BX, BY, BSz, ID_TOOL_WS_H, Icons.Add_Pane, "Stack Cards Top / Bottom",
            Checked => (App.WS_Layout = WS_Horizontal));
         Draw_Toolbar_Sep  (BX, BY, BSz);
         Draw_Toolbar_Icon (BX, BY, BSz, ID_TOOL_SPLIT_R, Icons.Add, "Split Active Terminal Right", Chord_Split_R, Enabled => Can_Spl);
         Draw_Toolbar_Icon (BX, BY, BSz, ID_TOOL_SWAP,    Icons.History, "Swap Terminal Panes", Enabled => Has_Spl);
         Draw_Toolbar_Sep  (BX, BY, BSz);
         Draw_Toolbar_Icon (BX, BY, BSz, ID_TOOL_HOSTS,    Icons.Drawer, "Toggle Connections Sidebar", Checked => App.Drawer.Open);
         Draw_Toolbar_Icon (BX, BY, BSz, ID_TOOL_FILES,    Icons.Folder, "Toggle Active Card Files", Chord_Files, Enabled => Has_Tab, Checked => Fil_Open);
         Draw_Toolbar_Icon (BX, BY, BSz, ID_TOOL_BCAST_UP, Icons.Go_Up, "Upload to Multiple Hosts...");
         Draw_Toolbar_Icon (BX, BY, BSz, ID_TOOL_REFRESH,  Icons.Refresh, "Refresh Session Files", Chord_Refresh, Enabled => SFTP_Ok);
         Draw_Toolbar_Sep  (BX, BY, BSz);
         Draw_Toolbar_Icon (BX, BY, BSz, ID_TOOL_ABOUT,    Icons.Properties, "Connection Security & About");
      end;
      Y := Y + Toolbar_Height;

      --  3. Main Body: Collapsible Connections Sidebar + Recessed 3D Host Cards Workbench
      Body_H := (if App.Height > Y + Status_Height then App.Height - Y - Status_Height else 0);
      declare
         Body_Area : constant Rect := (0, Y, App.Width, Body_H);
      begin
         Drawers.Track_Edge (App.Drawer, Controls, Body_Area, ID_DRAWER_EDGE);
         Drawers.Layout (App.Drawer, Body_Area, App.Drawer_Rect, App.Work_Rect, App.Edge_Rect);

         if App.Drawer.Open and then App.Drawer_Rect.w > 0 then
            Drawers.Draw
              (C, Controls, App.Drawer_Rect, App.Edge_Rect, App.Drawer_List,
               App.Drawer_Sel, (if Modal_Active or else Menu_Open then 0 else App.Drawer_Hot),
               Colors, ID_DRAWER_LIST, False);
         end if;

         if App.Work_Rect.w > 16 and then App.Work_Rect.h > 16 then
            --  Recessed workbench mat so every 3D framed Host Card pops cleanly!
            Fill_Rect (C, App.Work_Rect, Colors.shadow);
            Stroke_Rect (C, App.Work_Rect, Colors.darkShadow, Colors.highlight);

            declare
               Pad   : constant Natural := 8;
               Gap   : constant Natural := 8;
               Deck  : constant Rect :=
                 (App.Work_Rect.x + Pad, App.Work_Rect.y + Pad,
                  (if App.Work_Rect.w > Pad * 2 then App.Work_Rect.w - Pad * 2 else 0),
                  (if App.Work_Rect.h > Pad * 2 then App.Work_Rect.h - Pad * 2 else 0));
               Vis_N : constant Natural := Natural'Min (App.Tab_Count, Max_Visible_Cards);
               Rail_W : constant Natural := 44;
               Rail_H : constant Natural := 38;
            begin
               if App.Tab_Count = 0 then
                  --  Empty workbench: prominent centered 3D "New Host Card" tile with big green +
                  declare
                     CW : constant Natural := Natural'Min (400, Deck.w);
                     CH : constant Natural := Natural'Min (220, Deck.h);
                     CR : constant Rect :=
                       (Deck.x + (Deck.w - CW) / 2, Deck.y + (Deck.h - CH) / 2, CW, CH);
                  begin
                     App.Add_Card_Rect := CR;
                     Draw_Big_Green_Plus_Card
                       (App, C, Controls, CR, Full_Box, Colors, Modal_Active, Menu_Open, Show_Caption => True);
                  end;

               elsif App.WS_Layout = WS_Single then
                  --  Focused single card + Big Green '+' rail on right
                  declare
                     Main_R : Rect := Deck;
                  begin
                     if App.Tab_Count < Max_Tabs and then Deck.w > Rail_W + Gap + 180 then
                        Main_R.w := Deck.w - Rail_W - Gap;
                        App.Add_Card_Rect := (Main_R.x + Main_R.w + Gap, Deck.y, Rail_W, Deck.h);
                     end if;
                     if App.Active_Tab in 1 .. App.Tab_Count then
                        Render_Card (App.Active_Tab, 1, Main_R);
                     end if;
                     if App.Add_Card_Rect.w > 0 then
                        Draw_Big_Green_Plus_Card
                          (App, C, Controls, App.Add_Card_Rect, Full_Box, Colors, Modal_Active, Menu_Open,
                           Show_Caption => False);
                     end if;
                  end;

               elsif App.WS_Layout = WS_Horizontal then
                  --  Stacked Top / Bottom Host Cards + Big Green '+' bar along bottom
                  declare
                     Main_R : Rect := Deck;
                  begin
                     if App.Tab_Count < Max_Tabs and then Deck.h > Rail_H + Gap + 140 then
                        Main_R.h := Deck.h - Rail_H - Gap;
                        App.Add_Card_Rect := (Deck.x, Main_R.y + Main_R.h + Gap, Deck.w, Rail_H);
                     end if;

                     if Vis_N = 1 then
                        Render_Card (1, 1, Main_R);
                     elsif Vis_N = 2 then
                        declare
                           R1, R2 : Rect;
                        begin
                           if App.WS_Split_Pos = 0 then
                              App.WS_Split_Pos := (if Main_R.h > 8 then (Main_R.h - 8) / 2 else Main_R.h / 2);
                           end if;
                           if Modal_Active or else Menu_Open then
                              Widgets.Split_Pane
                                (C, Bg_UI, Controls, ID_WS_SPLIT, Main_R, Full_Box, Colors,
                                 vertical      => False,
                                 position      => App.WS_Split_Pos,
                                 first         => R1,
                                 second        => R2,
                                 splitterSize  => Gap,
                                 minFirst      => 110,
                                 minSecond     => 110,
                                 retainedInput => False);
                           else
                              Widgets.Split_Pane
                                (C, UI, Controls, ID_WS_SPLIT, Main_R, Full_Box, Colors,
                                 vertical      => False,
                                 position      => App.WS_Split_Pos,
                                 first         => R1,
                                 second        => R2,
                                 splitterSize  => Gap,
                                 minFirst      => 110,
                                 minSecond     => 110,
                                 retainedInput => False);
                           end if;
                           Render_Card (1, 1, R1);
                           Render_Card (2, 2, R2);
                        end;
                     else
                        --  3 or 4 stacked horizontal cards
                        declare
                           Tot_Gaps : constant Natural := (Vis_N - 1) * Gap;
                           Row_H    : constant Natural :=
                             (if Main_R.h > Tot_Gaps then (Main_R.h - Tot_Gaps) / Vis_N else 0);
                           CY       : Natural := Main_R.y;
                        begin
                           for I in 1 .. Vis_N loop
                              declare
                                 H_I : constant Natural :=
                                   (if I = Vis_N and then Main_R.y + Main_R.h > CY
                                    then Main_R.y + Main_R.h - CY else Row_H);
                              begin
                                 Render_Card (I, I, (Main_R.x, CY, Main_R.w, H_I));
                                 CY := CY + H_I + Gap;
                              end;
                           end loop;
                        end;
                     end if;

                     if App.Add_Card_Rect.w > 0 then
                        Draw_Big_Green_Plus_Card
                          (App, C, Controls, App.Add_Card_Rect, Full_Box, Colors, Modal_Active, Menu_Open,
                           Show_Caption => False);
                     end if;
                  end;

               else
                  --  WS_Vertical (Default): Side-by-Side Columns (1-2 cards + Big Green '+' rail)
                  --  and 2x2 Card Grid (3 cards + full Big Green '+' 4th card tile, or 4 cards!)
                  if Vis_N = 1 then
                     declare
                        Main_R : Rect := Deck;
                     begin
                        if App.Tab_Count < Max_Tabs and then Deck.w > Rail_W + Gap + 180 then
                           Main_R.w := Deck.w - Rail_W - Gap;
                           App.Add_Card_Rect := (Main_R.x + Main_R.w + Gap, Deck.y, Rail_W, Deck.h);
                        end if;
                        Render_Card (1, 1, Main_R);
                        if App.Add_Card_Rect.w > 0 then
                           Draw_Big_Green_Plus_Card
                             (App, C, Controls, App.Add_Card_Rect, Full_Box, Colors, Modal_Active, Menu_Open,
                              Show_Caption => False);
                        end if;
                     end;
                  elsif Vis_N = 2 then
                     declare
                        Main_R : Rect := Deck;
                        R1, R2 : Rect;
                     begin
                        if App.Tab_Count < Max_Tabs and then Deck.w > Rail_W + Gap + 320 then
                           Main_R.w := Deck.w - Rail_W - Gap;
                           App.Add_Card_Rect := (Main_R.x + Main_R.w + Gap, Deck.y, Rail_W, Deck.h);
                        end if;
                        if App.WS_Split_Pos = 0 then
                           App.WS_Split_Pos := (if Main_R.w > Gap then (Main_R.w - Gap) / 2 else Main_R.w / 2);
                        end if;
                        if Modal_Active or else Menu_Open then
                           Widgets.Split_Pane
                             (C, Bg_UI, Controls, ID_WS_SPLIT, Main_R, Full_Box, Colors,
                              vertical      => True,
                              position      => App.WS_Split_Pos,
                              first         => R1,
                              second        => R2,
                              splitterSize  => Gap,
                              minFirst      => 160,
                              minSecond     => 160,
                              retainedInput => True);
                        else
                           Widgets.Split_Pane
                             (C, UI, Controls, ID_WS_SPLIT, Main_R, Full_Box, Colors,
                              vertical      => True,
                              position      => App.WS_Split_Pos,
                              first         => R1,
                              second        => R2,
                              splitterSize  => Gap,
                              minFirst      => 160,
                              minSecond     => 160,
                              retainedInput => True);
                        end if;
                        Render_Card (1, 1, R1);
                        Render_Card (2, 2, R2);
                        if App.Add_Card_Rect.w > 0 then
                           Draw_Big_Green_Plus_Card
                             (App, C, Controls, App.Add_Card_Rect, Full_Box, Colors, Modal_Active, Menu_Open,
                              Show_Caption => False);
                        end if;
                     end;
                  else
                     --  3 or 4 cards: 2x2 Host Card Grid! (4th slot is Big Green '+' tile when 3 cards!)
                     declare
                        Main_R : Rect := Deck;
                        Left_W, Right_W, Top_H, Bot_H : Natural;
                     begin
                        if Vis_N = 4 and then App.Tab_Count < Max_Tabs and then Deck.w > Rail_W + Gap + 360 then
                           Main_R.w := Deck.w - Rail_W - Gap;
                           App.Add_Card_Rect := (Main_R.x + Main_R.w + Gap, Deck.y, Rail_W, Deck.h);
                        end if;
                        Left_W  := (if Main_R.w > Gap then (Main_R.w - Gap) / 2 else Main_R.w);
                        Right_W := (if Main_R.w > Left_W + Gap then Main_R.w - Left_W - Gap else 0);
                        Top_H   := (if Main_R.h > Gap then (Main_R.h - Gap) / 2 else Main_R.h);
                        Bot_H   := (if Main_R.h > Top_H + Gap then Main_R.h - Top_H - Gap else 0);

                        Render_Card (1, 1, (Main_R.x, Main_R.y, Left_W, Top_H));
                        Render_Card (2, 2, (Main_R.x + Left_W + Gap, Main_R.y, Right_W, Top_H));
                        Render_Card (3, 3, (Main_R.x, Main_R.y + Top_H + Gap, Left_W, Bot_H));
                        if Vis_N >= 4 then
                           Render_Card (4, 4, (Main_R.x + Left_W + Gap, Main_R.y + Top_H + Gap, Right_W, Bot_H));
                           if App.Add_Card_Rect.w > 0 then
                              Draw_Big_Green_Plus_Card
                                (App, C, Controls, App.Add_Card_Rect, Full_Box, Colors, Modal_Active, Menu_Open,
                                 Show_Caption => False);
                           end if;
                        else
                           App.Add_Card_Rect := (Main_R.x + Left_W + Gap, Main_R.y + Top_H + Gap, Right_W, Bot_H);
                           Draw_Big_Green_Plus_Card
                             (App, C, Controls, App.Add_Card_Rect, Full_Box, Colors, Modal_Active, Menu_Open,
                              Show_Caption => True);
                        end if;
                     end;
                  end if;
               end if;
            end;
         end if;
      end;

      --  4. Bottom 3D Status Bar with Raised Keycap Hints
      App.Status_Rect := (0, Y + Body_H, App.Width, Status_Height);
      Draw_Status_Bar
        (C, App.Status_Rect, Colors,
         App.Status_Text (1 .. App.Status_Len), "");
      declare
         W2 : constant Natural := Keycaps.Plain_Label_Width ("Files", Chord_Files);
         W1 : constant Natural := Keycaps.Plain_Label_Width ("Add Card", Chord_Connect);
         KY : constant Natural := App.Status_Rect.y + (Status_Height - Keycaps.Height) / 2;
      begin
         if App.Width > W1 + W2 + 260 then
            Keycaps.Draw_Plain_Label
              (C, App.Width - W2 - 10, KY, "Files", Chord_Files, Colors);
            Keycaps.Draw_Plain_Label
              (C, App.Width - W2 - W1 - 24, KY, "Add Card", Chord_Connect, Colors, Keycaps.Accent);
         end if;
      end;

      --  4b. Live drag-and-drop visual drop-zone feedback + floating drag pill
      if App.Drag_Active and then not Modal_Active and then not Menu_Open then
         case App.Drag_Mode is
            when Drag_Pane =>
               if App.Drag_Card_Slot in 1 .. App.Tab_Count and then App.Tabs (App.Drag_Card_Slot) /= null then
                  declare
                     DT     : constant Host_Tab_Access := App.Tabs (App.Drag_Card_Slot);
                     Zone_R : Rect;
                     Zone_K : Pane_Drop_Kind;
                  begin
                     if DT.Pane_Count >= 1 and then App.Drag_Source in 1 .. DT.Pane_Count then
                        Compute_Pane_Drop (App, DT, App.Drag_Source, App.Hover_X, App.Hover_Y, Zone_R, Zone_K);
                        case Zone_K is
                           when Drop_Top        => Draw_Drop_Outline (C, Zone_R, Colors, "Dock Top");
                           when Drop_Bottom     => Draw_Drop_Outline (C, Zone_R, Colors, "Dock Bottom");
                           when Drop_Left       => Draw_Drop_Outline (C, Zone_R, Colors, "Dock Left");
                           when Drop_Right      => Draw_Drop_Outline (C, Zone_R, Colors, "Dock Right");
                           when Drop_Swap       => Draw_Drop_Outline (C, Zone_R, Colors, "Swap Panes");
                           when Drop_Flip_Left  => Draw_Drop_Outline (C, Zone_R, Colors, "Move Terminals Left");
                           when Drop_Flip_Right => Draw_Drop_Outline (C, Zone_R, Colors, "Move Terminals Right");
                           when Drop_None       => null;
                        end case;
                     end if;
                  end;
               end if;
            when Drag_Files_Pane =>
               if App.Drag_Card_Slot in 1 .. App.Tab_Count and then App.Tabs (App.Drag_Card_Slot) /= null then
                  declare
                     SR : constant Rect := App.Tabs (App.Drag_Card_Slot).Card_Body_Rect;
                  begin
                     if SR.w > 20 then
                        declare
                           Half_W    : constant Natural := SR.w / 2;
                           Left_Side : constant Boolean := App.Hover_X < SR.x + Half_W;
                           Zone      : constant Rect :=
                             (if Left_Side
                              then (SR.x, SR.y, Half_W, SR.h)
                              else (SR.x + Half_W, SR.y, SR.w - Half_W, SR.h));
                        begin
                           Draw_Drop_Outline
                             (C, Zone, Colors, (if Left_Side then "Dock Files Left" else "Dock Files Right"));
                        end;
                     end if;
                  end;
               end if;
            when Drag_Card =>
               if App.Drag_Source in 1 .. App.Tab_Count then
                  for Slot in 1 .. App.Tab_Count loop
                     if Slot /= App.Drag_Source and then Is_Card_Visible (App, Slot)
                       and then App.Tabs (Slot) /= null
                       and then Contains (App.Tabs (Slot).Card_Rect, App.Hover_X, App.Hover_Y)
                     then
                        Draw_Drop_Outline (C, App.Tabs (Slot).Card_Rect, Colors, "Swap Host Cards");
                        exit;
                     end if;
                  end loop;
               end if;
            when Drag_SFTP_File =>
               declare
                  Dst_T    : Host_Tab_Access;
                  Dst_Dir  : String (1 .. SSH_SFTP.Max_Path_Bytes);
                  Dst_DL   : Natural;
                  Dst_R    : Rect;
                  Is_Term  : Boolean;
               begin
                  Find_File_Drop_Target (App, App.Hover_X, App.Hover_Y, Dst_T, Dst_Dir, Dst_DL, Dst_R, Is_Term);
                  if Dst_T /= null and then Dst_DL > 0 then
                     declare
                        Verb : constant String := (if Is_Term then "Upload -> " else "Copy -> ");
                     begin
                        Draw_Drop_Outline
                          (C, Dst_R, Colors,
                           Verb & Dst_T.Title (1 .. Dst_T.Title_Len) & ":" & Dst_Dir (1 .. Dst_DL));
                     end;
                  end if;
               end;
            when Drag_None =>
               null;
         end case;

         --  Floating 3D drag pill near pointer for unmistakable drag feedback
         declare
            Pill_Txt : constant String :=
              (case App.Drag_Mode is
                  when Drag_Pane       => (if App.Drag_Source = 1 then "Pane 1" else "Pane 2"),
                  when Drag_Files_Pane => "Session Files",
                  when Drag_Card       =>
                    (if App.Drag_Source in 1 .. App.Tab_Count and then App.Tabs (App.Drag_Source) /= null
                     then App.Tabs (App.Drag_Source).Title (1 .. App.Tabs (App.Drag_Source).Title_Len)
                     else "Host Card"),
                  when Drag_SFTP_File  => App.Drag_File_Name (1 .. App.Drag_File_Name_Len),
                  when Drag_None       => "");
            PW : constant Natural := UI_Text_Width (Pill_Txt) + 14;
            PH : constant Natural := UI_Text_Height + 6;
            PX : constant Natural :=
              (if App.Hover_X + 12 + PW < App.Width then App.Hover_X + 12
               elsif App.Width > PW + 4 then App.Width - PW - 4 else 0);
            PY : constant Natural :=
              (if App.Hover_Y + 14 + PH < App.Height then App.Hover_Y + 14
               elsif App.Height > PH + 4 then App.Height - PH - 4 else 0);
            PR : constant Rect := (PX, PY, PW, PH);
         begin
            if Pill_Txt'Length > 0 then
               Fill_Rect (C, PR, Colors.activeTitleTop);
               Stroke_Rect (C, PR, Colors.highlight, Colors.darkShadow);
               Draw_Emphasis_Text_Transparent
                 (With_Clip (C, PR), PX + 7, PY + 3, Pill_Txt, Colors.selectionText);
            end if;
         end;
      end if;

      --  4c. Menu Bar drawn AFTER workspace content so open dropdowns layer above cards!
      Menus.Draw
        (C, Controls, App.Menu_State, App.Menu_Model, ID_MENU_BASE,
         App.Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (App.Menu_Model),
         Row_Height  => M.Row_Height);

      --  5. Overlays drawn last: Connect / Auth / Broadcast Upload / About modals or Touch banner
      if App.Modal.Open then
         CuBit.UI.Controls.Add_Surface (Controls, ID_MOD_SHIELD, Full_Box);
         Draw_Connect_Modal (App, C, UI, Controls, Full_Box);
      elsif App.Auth_Modal.Open then
         CuBit.UI.Controls.Add_Surface (Controls, ID_AUTH_SHIELD, Full_Box);
         Draw_Auth_Modal (App, C, UI, Controls, Full_Box);
      elsif App.Upload_Modal.Open then
         CuBit.UI.Controls.Add_Surface (Controls, ID_UP_SHIELD, Full_Box);
         Draw_Broadcast_Upload_Modal (App, C, UI, Controls, Full_Box);
      elsif App.About_Open then
         CuBit.UI.Controls.Add_Surface (Controls, ID_ABOUT_SHIELD, Full_Box);
         Draw_About_Modal (App, C, UI, Controls, Full_Box);
      elsif T /= null and then T.SK_Pending_Sign then
         Draw_Touch_Banner (App, T, C);
         --  Mark the touch prompt as rendered so the next Pump tick can block
         --  in Op_FIDO2_Sign_SSH only AFTER this frame has been presented!
         T.SK_Prompt_Painted := True;
      end if;

      if Popups.Is_Open (App.Popup_State) then
         Popups.Draw (C, Controls, App.Popup_State, App.Popup_Model, Colors, ID_POPUP_BASE);
      end if;

      if not Modal_Active and then not Menu_Open and then not App.Drag_Active then
         Tips.Draw (C, App.Tip, App.Tips, Full_Box, Colors);
      end if;

      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   procedure Close_Modal (App : in out App_State) is
   begin
      App.Modal.Dragging := False;
      App.Modal.Open := False;
   end Close_Modal;

   procedure Submit_Modal (App : in out App_State) is
      Port_Str : constant String := Ed.Content (App.Modal.Port_Ed);
      Host_Str : constant String := Ed.Content (App.Modal.Host_Ed);
      User_Str : constant String := Ed.Content (App.Modal.User_Ed);
      Port_Num : Natural := 22;
   begin
      if Port_Str'Length > 0 then
         Port_Num := 0;
         for Ch of Port_Str loop
            if Ch in '0' .. '9' then
               Port_Num := Port_Num * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
               exit when Port_Num > 65_535;
            end if;
         end loop;
         if Port_Num = 0 or else Port_Num > 65_535 then
            Port_Num := 22;
         end if;
      end if;

      App.Modal.Open := False;
      Start_Connection
        (App,
         Host_Str,
         Unsigned_16 (Port_Num),
         User_Str,
         App.Modal.Use_Tmux);
   end Submit_Modal;

   procedure Close_Auth_Modal (App : in out App_State) is
      Slot : constant Natural := App.Auth_Modal.Target_Tab;
   begin
      Ed.Wipe (App.Auth_Modal.Secret_Ed);
      Set_Auth_Note (App, "");
      App.Auth_Modal.Dragging := False;
      App.Auth_Modal.Open := False;
      App.Auth_Modal.Target_Tab := 0;
      if Slot in 1 .. App.Tab_Count and then App.Tabs (Slot) /= null then
         App.Tabs (Slot).Net := Net_Error;
         Write_Local_Banner
           (App.Tabs (Slot).Panes (1),
            ASCII.ESC & "[33mAuthentication cancelled." & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
         Set_Status (App, "Authentication cancelled");
      end if;
   end Close_Auth_Modal;

   procedure Submit_Auth_Modal (App : in out App_State) is
      Slot   : constant Natural := App.Auth_Modal.Target_Tab;
      Secret : constant String := Ed.Content (App.Auth_Modal.Secret_Ed);
   begin
      if Slot not in 1 .. App.Tab_Count or else App.Tabs (Slot) = null then
         Close_Auth_Modal (App);
         return;
      end if;
      declare
         T        : constant Host_Tab_Access := App.Tabs (Slot);
         User_Str : constant String := T.User (1 .. T.User_Len);
      begin
         if App.Auth_Modal.Auth_Mode = Auth_Choice_FIDO2 then
            if Secret'Length < 4 or else Secret'Length > HP.Max_FIDO2_PIN_Len then
               Set_Auth_Note (App, "Enter your 4-63 character FIDO2 security key PIN");
               App.Auth_Modal.Focus := Auth_Field_Secret;
               return;
            end if;
            declare
               Keys      : HP.SSH_Key_Wire_List;
               Key_Count : Natural := 0;
               Retries   : Natural := 0;
               FIDO_St   : Unsigned_64 := HP.FIDO2_No_Key;
               Pick      : Natural := 1;
               Pub_32    : Bytes_32 := [others => 0];
            begin
               HWKey_List_SSH_Keys (App, Secret, Keys, Key_Count, Retries, FIDO_St);
               if FIDO_St /= HP.FIDO2_OK or else Key_Count = 0 then
                  Ed.Wipe (App.Auth_Modal.Secret_Ed);
                  Set_Auth_Note
                    (App,
                     FIDO2_Error_Text
                       ((if FIDO_St = HP.FIDO2_OK then HP.FIDO2_No_Credentials else FIDO_St),
                        Retries));
                  App.Auth_Modal.Focus := Auth_Field_Secret;
                  return;
               end if;
               for I in 1 .. Key_Count loop
                  declare
                     UL : constant Natural :=
                       Natural'Min (Natural (Keys (I).User_Len), HP.Max_FIDO2_User_Len);
                  begin
                     if UL = User_Str'Length
                       and then Keys (I).User_Name (1 .. UL) = User_Str
                     then
                        Pick := I;
                        exit;
                     end if;
                  end;
               end loop;
               for I in 0 .. 31 loop
                  Pub_32 (N32 (I)) := Byte (Keys (Pick).Pub_Key (I));
               end loop;

               declare
                  PN : constant Natural := Natural'Min (Secret'Length, T.SK_PIN'Length);
                  RL : constant Natural :=
                    Natural'Min (Natural (Keys (Pick).RP_Len), HP.Max_FIDO2_RP_Len);
                  RP : constant String :=
                    (if RL > 0 then Keys (Pick).RP_ID (1 .. RL) else "ssh:");
               begin
                  T.Use_FIDO2 := True;
                  T.SK_PIN := [others => ' '];
                  T.SK_PIN (1 .. PN) := Secret (Secret'First .. Secret'First + PN - 1);
                  T.SK_PIN_Len := PN;
                  T.SK_RP_ID := [others => ' '];
                  T.SK_RP_ID (1 .. RP'Length) := RP;
                  T.SK_RP_Len := RP'Length;
                  T.SK_Cred_ID := Keys (Pick).Cred_ID;
                  T.SK_Cred_ID_Len :=
                    Natural'Min (Natural (Keys (Pick).Cred_ID_Len), HP.Max_FIDO2_Cred_ID);

                  SSH_Session.Submit_FIDO2_Ed25519 (T.SSH, Pub_32, RP);
                  declare
                     Ch : constant Bytes_32 := SSH_Session.SK_Challenge_Hash (T.SSH);
                  begin
                     for I in 0 .. 31 loop
                        T.SK_Challenge (I) := Unsigned_8 (Ch (N32 (I)));
                     end loop;
                  end;
                  T.SK_Pending_Sign := True;
                  T.SK_Prompt_Painted := False;
                  Write_Local_Banner
                    (T.Panes (1),
                     ASCII.ESC & "[1;33m>>> TOUCH YOUR HARDWARE SECURITY KEY NOW to sign in ("
                     & RP & ")... <<<" & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
                  Set_Status (App, "TOUCH YOUR SECURITY KEY NOW to sign in to " & T.Host (1 .. T.Host_Len));
               end;
               Ed.Wipe (App.Auth_Modal.Secret_Ed);
               Set_Auth_Note (App, "");
               App.Auth_Modal.Open := False;
               App.Auth_Modal.Target_Tab := 0;
            end;
            return;
         elsif App.Auth_Modal.Auth_Mode = Auth_Choice_Vault_Key then
            if Secret'Length not in 1 .. 64 then
               Set_Auth_Note (App, "Enter your vault SSH key name (e.g. ssh/prod-key)");
               App.Auth_Modal.Focus := Auth_Field_Secret;
               return;
            end if;
            declare
               PK_Raw  : LHC.SSH_Public_Key_Bytes := [others => 0];
               PK      : Bytes_32 := [others => 0];
               TS_B    : Byte_Seq (0 .. 1023) := [others => 0];
               Got_Len : N32 := 0;
               Sig_Raw : LHC.SSH_Signature_Bytes := [others => 0];
               Sig     : Bytes_64 := [others => 0];
               Outcome : LHP.Login_Outcome := LHP.Helper_Unavailable;
            begin
               LHC.SSH_Get_Public_Key
                 (Procmgr_EP  => App.Procmgr_EP,
                  Secret_Name => Secret,
                  Public_Key  => PK_Raw,
                  Outcome     => Outcome);
               if Outcome /= LHP.Authenticated then
                  Set_Auth_Note (App, "Vault key error: " & LHP.Outcome_Name (Outcome));
                  App.Auth_Modal.Focus := Auth_Field_Secret;
                  return;
               end if;
               for I in 0 .. 31 loop
                  PK (N32 (I)) := Byte (PK_Raw (I));
               end loop;
               T.Vault_Secret_Name := [others => ' '];
               T.Vault_Secret_Name (1 .. Secret'Length) := Secret;
               T.Vault_Secret_Len := Secret'Length;
               SSH_Session.Submit_External_Ed25519 (T.SSH, PK);
               SSH_Session.Copy_External_To_Sign (T.SSH, TS_B, Got_Len);
               if Got_Len > 0 and then Natural (Got_Len) <= LHP.SSH_Max_To_Sign_Bytes then
                  declare
                     TS_U8 : LHC.SSH_Byte_Array (0 .. Natural (Got_Len) - 1);
                  begin
                     for I in 0 .. Natural (Got_Len) - 1 loop
                        TS_U8 (I) := Unsigned_8 (TS_B (N32 (I)));
                     end loop;
                     LHC.SSH_Sign_Userauth
                       (Procmgr_EP  => App.Procmgr_EP,
                        Secret_Name => Secret,
                        To_Sign     => TS_U8,
                        Signature   => Sig_Raw,
                        Outcome     => Outcome);
                  end;
               else
                  Outcome := LHP.Protocol_Error;
               end if;
               if Outcome /= LHP.Authenticated then
                  T.SSH.Phase := SSH_Session.Phase_Wait_Auth_Choice;
                  Set_Auth_Note (App, "Vault key sign failed: " & LHP.Outcome_Name (Outcome));
                  App.Auth_Modal.Focus := Auth_Field_Secret;
                  return;
               end if;
               for I in 0 .. 63 loop
                  Sig (N32 (I)) := Byte (Sig_Raw (I));
               end loop;
               SSH_Session.Complete_External_Ed25519_Sign (T.SSH, Sig);
               Write_Local_Banner
                 (T.Panes (1),
                  ASCII.ESC & "[32mVault key signed via ssh-sign.app — completing authentication..."
                  & ASCII.ESC & "[0m" & ASCII.CR & ASCII.LF);
               Ed.Wipe (App.Auth_Modal.Secret_Ed);
               Set_Auth_Note (App, "");
               App.Auth_Modal.Open := False;
               App.Auth_Modal.Target_Tab := 0;
               Set_Status (App, "Authenticating to " & T.Title (1 .. T.Title_Len) & " via Vault key...");
            end;
            return;
         end if;

         --  Password auth submission
         SSH_Session.Submit_Password (T.SSH, Secret);
         Ed.Wipe (App.Auth_Modal.Secret_Ed);
         Set_Auth_Note (App, "");
         App.Auth_Modal.Open := False;
         App.Auth_Modal.Target_Tab := 0;
         Set_Status (App, "Authenticating to " & T.Title (1 .. T.Title_Len) & "...");
      end;
   end Submit_Auth_Modal;

   procedure Append_Modal_Char (App : in out App_State; Ch : Character) is
      Changed : Boolean := False;
   begin
      if App.Upload_Modal.Open then
         if not App.Upload_Modal.From_Remote then
            Ed.Insert (App.Upload_Modal.Local_Ed, [1 => Ch], Changed);
         end if;
         return;
      end if;
      if App.Auth_Modal.Open then
         if App.Auth_Modal.Focus = Auth_Field_Secret then
            Ed.Insert (App.Auth_Modal.Secret_Ed, [1 => Ch], Changed);
         end if;
         return;
      end if;
      case App.Modal.Focus is
         when Field_Host =>
            Ed.Insert (App.Modal.Host_Ed, [1 => Ch], Changed);
         when Field_Port =>
            if Ch in '0' .. '9' and then Ed.Length (App.Modal.Port_Ed) < 5 then
               Ed.Insert (App.Modal.Port_Ed, [1 => Ch], Changed);
            end if;
         when Field_User =>
            Ed.Insert (App.Modal.User_Ed, [1 => Ch], Changed);
         when others =>
            null;
      end case;
   end Append_Modal_Char;

   procedure Edit_Modal_Key
     (App   : in out App_State;
      Field : in out Ed.Edit_State;
      Key   : in     Keys.Key;
      Shift : in     Boolean;
      Ctrl  : in     Boolean)
   is
      Changed : Boolean := False;
   begin
      case Key is
         when Keys.Left =>
            Ed.Move (Field, (if Ctrl then Ed.Move_Word_Left else Ed.Move_Left), Shift);
         when Keys.Right =>
            Ed.Move (Field, (if Ctrl then Ed.Move_Word_Right else Ed.Move_Right), Shift);
         when Keys.Home =>
            Ed.Move (Field, Ed.Move_Start, Shift);
         when Keys.End_Key =>
            Ed.Move (Field, Ed.Move_End, Shift);
         when Keys.Backspace =>
            Ed.Backspace (Field, Changed);
         when Keys.Delete =>
            Ed.Delete_Forward (Field, Changed);
         when Keys.A =>
            if Ctrl then
               Ed.Select_All (Field);
            end if;
         when Keys.C =>
            if Ctrl and then Ed.Kind_Of (Field) = Ed.Ordinary then
               declare
                  Sel : constant String := Ed.Selected_Text (Field);
                  N   : constant Natural := Natural'Min (Sel'Length, App.Copy_Out'Length);
               begin
                  if N > 0 then
                     App.Copy_Out (1 .. N) := Sel (Sel'First .. Sel'First + N - 1);
                     App.Copy_Len := N;
                     App.Copy_Pending := True;
                  end if;
               end;
            end if;
         when Keys.X =>
            if Ctrl and then Ed.Kind_Of (Field) = Ed.Ordinary then
               declare
                  Sel : constant String := Ed.Selected_Text (Field);
                  N   : constant Natural := Natural'Min (Sel'Length, App.Copy_Out'Length);
               begin
                  if N > 0 then
                     App.Copy_Out (1 .. N) := Sel (Sel'First .. Sel'First + N - 1);
                     App.Copy_Len := N;
                     App.Copy_Pending := True;
                     Ed.Backspace (Field, Changed);
                  end if;
               end;
            end if;
         when Keys.V =>
            if Ctrl then
               App.Paste_Req := True;
            end if;
         when others =>
            null;
      end case;
   end Edit_Modal_Key;

   procedure On_Key
     (App        : in out App_State;
      Key        : in     CuBit.Keys.Key;
      Codepoint  : in     Unsigned_32;
      Shift      : in     Boolean;
      Ctrl       : in     Boolean;
      Alt        : in     Boolean;
      Dirty_Flag : out    Boolean)
   is
      Raw_T : constant Host_Tab_Access := Active_Tab_Ptr (App);
      T     : constant Host_Tab_Access := Session_Of (Raw_T);
      P     : constant Pane_Access := Active_Pane_Ptr (T);
   begin
      Dirty_Flag := False;

      declare
         Tip_Dmg : Rect;
      begin
         Tips.Dismiss (App.Tip, Tip_Dmg);
         if not Is_Empty (Tip_Dmg) then
            Dirty_Flag := True;
         end if;
      end;

      declare
         Was_Cues : constant Boolean := Menus.Cues_Shown (App.Menu_State);
      begin
         Menus.Set_Alt_Held (App.Menu_State, Alt);
         if Menus.Cues_Shown (App.Menu_State) /= Was_Cues then
            Dirty_Flag := True;
         end if;
      end;

      --  1. Context popup menu takes keyboard first
      if Popups.Is_Open (App.Popup_State) then
         declare
            Chord   : constant Keys.Chord :=
              (Pressed => Key, Modifiers => [Keys.Shift => Shift, Keys.Ctrl => Ctrl, Keys.Alt => Alt, others => False]);
            Chosen  : Popups.Command := Popups.NO_COMMAND;
            Handled : Boolean := False;
         begin
            Popups.Handle_Chord (App.Popup_State, App.Popup_Model, Chord, Chosen, Handled);
            if Chosen /= Popups.NO_COMMAND then
               Execute_Popup_Command (App, Chosen);
            end if;
            Dirty_Flag := True;
            return;
         end;
      end if;

      --  2. Connect Modal & Post-KEX Auth Modal keyboard navigation
      if App.Modal.Open then
         Dirty_Flag := True;
         if Key = Keys.Escape then
            Close_Modal (App);
            return;
         elsif Key = Keys.Enter or else Key = Keys.Keypad_Enter then
            if App.Modal.Focus = Field_Cancel then
               Close_Modal (App);
            else
               Submit_Modal (App);
            end if;
            return;
         elsif Key = Keys.Tab or else Key = Keys.Down or else Key = Keys.Up then
            if Key = Keys.Up or else (Key = Keys.Tab and then Shift) then
               App.Modal.Focus :=
                 (if App.Modal.Focus = Connect_Field'First
                  then Connect_Field'Last else Connect_Field'Pred (App.Modal.Focus));
            else
               App.Modal.Focus :=
                 (if App.Modal.Focus = Connect_Field'Last
                  then Connect_Field'First else Connect_Field'Succ (App.Modal.Focus));
            end if;
            return;
         elsif Key = Keys.Space and then App.Modal.Focus = Field_Tmux then
            App.Modal.Use_Tmux := not App.Modal.Use_Tmux;
            return;
         elsif Key = Keys.Space and then App.Modal.Focus = Field_Submit then
            Submit_Modal (App);
            return;
         elsif Key = Keys.Space and then App.Modal.Focus = Field_Cancel then
            Close_Modal (App);
            return;
         elsif Key in Keys.Left | Keys.Right and then App.Modal.Focus in Field_Submit | Field_Cancel then
            App.Modal.Focus := (if App.Modal.Focus = Field_Submit then Field_Cancel else Field_Submit);
            return;
         else
            case App.Modal.Focus is
               when Field_Host => Edit_Modal_Key (App, App.Modal.Host_Ed, Key, Shift, Ctrl);
               when Field_Port => Edit_Modal_Key (App, App.Modal.Port_Ed, Key, Shift, Ctrl);
               when Field_User => Edit_Modal_Key (App, App.Modal.User_Ed, Key, Shift, Ctrl);
               when others     => null;
            end case;
            return;
         end if;
      end if;

      if App.Auth_Modal.Open then
         declare
            Mode_Count : constant Natural :=
              (if App.Auth_Modal.Allow_FIDO2 then 1 else 0)
              + (if App.Auth_Modal.Allow_Vault_Key then 1 else 0)
              + (if App.Auth_Modal.Allow_Password then 1 else 0);
            Both : constant Boolean := Mode_Count > 1;
         begin
            Dirty_Flag := True;
            if Key = Keys.Escape then
               Close_Auth_Modal (App);
               return;
            elsif Key = Keys.Enter or else Key = Keys.Keypad_Enter then
               if App.Auth_Modal.Focus = Auth_Field_Cancel then
                  Close_Auth_Modal (App);
               else
                  Submit_Auth_Modal (App);
               end if;
               return;
            elsif Key = Keys.Tab or else Key = Keys.Down or else Key = Keys.Up then
               if Key = Keys.Up or else (Key = Keys.Tab and then Shift) then
                  App.Auth_Modal.Focus :=
                    (if App.Auth_Modal.Focus = Auth_Modal_Field'First
                     then Auth_Modal_Field'Last
                     else Auth_Modal_Field'Pred (App.Auth_Modal.Focus));
                  if not Both and then App.Auth_Modal.Focus = Auth_Field_Mode then
                     App.Auth_Modal.Focus := Auth_Field_Cancel;
                  end if;
               else
                  App.Auth_Modal.Focus :=
                    (if App.Auth_Modal.Focus = Auth_Modal_Field'Last
                     then Auth_Modal_Field'First
                     else Auth_Modal_Field'Succ (App.Auth_Modal.Focus));
                  if not Both and then App.Auth_Modal.Focus = Auth_Field_Mode then
                     App.Auth_Modal.Focus := Auth_Field_Secret;
                  end if;
               end if;
               return;
            elsif Both and then App.Auth_Modal.Focus = Auth_Field_Mode
              and then (Key = Keys.Space or else Key in Keys.Left | Keys.Right)
            then
               declare
                  Prev_Mode : constant Auth_Method_Choice := App.Auth_Modal.Auth_Mode;
               begin
                  for Step in 1 .. 3 loop
                     pragma Unreferenced (Step);
                     App.Auth_Modal.Auth_Mode :=
                       (if Key = Keys.Left then
                          (if App.Auth_Modal.Auth_Mode = Auth_Method_Choice'First
                           then Auth_Method_Choice'Last
                           else Auth_Method_Choice'Pred (App.Auth_Modal.Auth_Mode))
                        else
                          (if App.Auth_Modal.Auth_Mode = Auth_Method_Choice'Last
                           then Auth_Method_Choice'First
                           else Auth_Method_Choice'Succ (App.Auth_Modal.Auth_Mode)));
                     exit when
                       (App.Auth_Modal.Auth_Mode = Auth_Choice_FIDO2 and then App.Auth_Modal.Allow_FIDO2)
                       or else (App.Auth_Modal.Auth_Mode = Auth_Choice_Vault_Key and then App.Auth_Modal.Allow_Vault_Key)
                       or else (App.Auth_Modal.Auth_Mode = Auth_Choice_Password and then App.Auth_Modal.Allow_Password);
                  end loop;
                  --  Never unmask a previously typed Password or FIDO2 PIN when
                  --  switching into unmasked Vault Key Name mode (or vice versa).
                  if App.Auth_Modal.Auth_Mode /= Prev_Mode then
                     Ed.Wipe (App.Auth_Modal.Secret_Ed);
                  end if;
               end;
               Set_Auth_Note (App, "");
               return;
            elsif Key = Keys.Space and then App.Auth_Modal.Focus = Auth_Field_OK then
               Submit_Auth_Modal (App);
               return;
            elsif Key = Keys.Space and then App.Auth_Modal.Focus = Auth_Field_Cancel then
               Close_Auth_Modal (App);
               return;
            elsif Key in Keys.Left | Keys.Right
              and then App.Auth_Modal.Focus in Auth_Field_OK | Auth_Field_Cancel
            then
               App.Auth_Modal.Focus :=
                 (if App.Auth_Modal.Focus = Auth_Field_OK
                  then Auth_Field_Cancel else Auth_Field_OK);
               return;
            elsif App.Auth_Modal.Focus = Auth_Field_Secret then
               Edit_Modal_Key (App, App.Auth_Modal.Secret_Ed, Key, Shift, Ctrl);
               return;
            else
               return;
            end if;
         end;
      end if;

      --  2b. Broadcast Upload & About / Security modal keyboard handling
      if App.Upload_Modal.Open then
         Dirty_Flag := True;
         if Key = Keys.Escape then
            App.Upload_Modal.Open := False;
            return;
         elsif Key = Keys.Enter or else Key = Keys.Keypad_Enter then
            Submit_Broadcast_Upload_Modal (App);
            return;
         elsif not App.Upload_Modal.From_Remote then
            Edit_Modal_Key (App, App.Upload_Modal.Local_Ed, Key, Shift, Ctrl);
            return;
         end if;
         return;
      end if;

      if App.About_Open then
         if Key in Keys.Escape | Keys.Enter | Keys.Keypad_Enter then
            App.About_Open := False;
            Dirty_Flag := True;
         end if;
         return;
      end if;

      --  2c. Native Menu Bar keyboard dispatch (F10, Alt+mnemonic, open menu navigation)
      if Menus.Is_Open (App.Menu_State)
        or else Key = Keys.F10
        or else (Alt and then not Ctrl and then Key in Keys.A .. Keys.Z)
      then
         declare
            Chord   : constant Keys.Chord :=
              (Pressed => Key, Modifiers => [Keys.Shift => Shift, Keys.Ctrl => Ctrl, Keys.Alt => Alt, others => False]);
            Cmd     : Natural := 0;
            Handled : Boolean := False;
         begin
            Sync_Menu_Model (App);
            Menus.Handle_Chord (App.Menu_State, App.Menu_Model, Chord, Cmd, Handled);
            if Cmd /= 0 then
               Execute_Menu_Command (App, Cmd);
            end if;
            if Handled then
               Dirty_Flag := True;
               return;
            end if;
         end;
      end if;

      --  3. Global CuSSH power-tool shortcuts
      if Ctrl and then Shift and then Key = Keys.N then
         Open_Connect_Modal (App, Field_Host);
         Dirty_Flag := True;
         return;
      elsif Ctrl and then not Shift and then not Alt and then Key = Keys.W then
         if App.Active_Tab in 1 .. App.Tab_Count then
            Close_Tab (App, App.Active_Tab);
            Dirty_Flag := True;
            return;
         end if;
      elsif Ctrl and then not Shift and then not Alt and then Key = Keys.Q then
         App.Quit_Flag := True;
         return;
      elsif not Ctrl and then not Alt and then not Shift and then Key = Keys.F5 then
         if T /= null and then T.SFTP.Ready and then not CuSSH_SFTP_Client.Is_Busy (T.SFTP) then
            Execute_Menu_Command (App, MCMD_REFRESH_FILES);
            Dirty_Flag := True;
            return;
         end if;
      elsif Ctrl and then Shift and then Key = Keys.T then
         if T /= null then
            Open_Split_Pane (App, T, Stacked => False);
            Dirty_Flag := True;
         end if;
         return;
      elsif Ctrl and then Shift and then Key = Keys.D then
         if T /= null then
            Open_Split_Pane (App, T, Stacked => True);
            Dirty_Flag := True;
         end if;
         return;
      elsif Ctrl and then not Shift and then Key = Keys.B then
         if T /= null then
            Set_Card_View_Mode
              (App, T, (if T.View_Mode = Card_Term then Card_Split else Card_Term));
            Dirty_Flag := True;
         end if;
         return;
      elsif Ctrl and then Shift and then Key = Keys.C then
         Execute_Popup_Command (App, CMD_COPY);
         Dirty_Flag := True;
         return;
      elsif Ctrl and then Shift and then Key = Keys.V then
         App.Paste_Req := True;
         return;
      elsif Shift and then Key = Keys.Page_Up then
         if P /= null then
            VT_Screen.Scroll_View (P.Screen, 10);
            Dirty_Flag := True;
         end if;
         return;
      elsif Shift and then Key = Keys.Page_Down then
         if P /= null then
            VT_Screen.Scroll_View (P.Screen, -10);
            Dirty_Flag := True;
         end if;
         return;
      end if;

      --  4. Forward key to active SSH terminal pane via VT100/xterm encoder
      if T /= null and then P /= null and then T.View_Mode /= Card_Files then
         declare
            Out_VT  : VT_Scanner.Byte_Array (0 .. 31);
            Out_Len : Natural := 0;
         begin
            Term.Encode_Key (Key, Codepoint, Shift, Ctrl, Alt, P.Screen.App_Cursor_Keys, Out_VT, Out_Len);
            if Out_Len > 0 then
               P.Screen.View_Offset := 0;
               declare
                  B : Byte_Seq (0 .. N32 (Out_Len) - 1);
               begin
                  for I in 0 .. Out_Len - 1 loop
                     B (N32 (I)) := Byte (Out_VT (I));
                  end loop;
                  Send_To_Active_Pane (T, B);
                  if Key in Keys.Enter | Keys.Keypad_Enter
                    and then (T.Files_Pane.Open or else T.Use_Tmux_CC)
                  then
                     T.Enter_Refresh_Due_Ms := App.Now_Ms + 350;
                  end if;
                  Dirty_Flag := True;
               end;
            end if;
         end;
      end if;
   end On_Key;

   procedure On_Key_Up
     (App        : in out App_State;
      Key        : in     CuBit.Keys.Key;
      Alt        : in     Boolean;
      Dirty_Flag : out    Boolean)
   is
      Was_Cues : constant Boolean := Menus.Cues_Shown (App.Menu_State);
      pragma Unreferenced (Key);
   begin
      Dirty_Flag := False;
      Menus.Set_Alt_Held (App.Menu_State, Alt);
      if Menus.Cues_Shown (App.Menu_State) /= Was_Cues then
         Dirty_Flag := True;
      end if;
   end On_Key_Up;

   procedure On_Text
     (App        : in out App_State;
      Codepoint  : in     Unsigned_32;
      Dirty_Flag : out    Boolean)
   is
      Raw_T : constant Host_Tab_Access := Active_Tab_Ptr (App);
      T     : constant Host_Tab_Access := Session_Of (Raw_T);
      P     : constant Pane_Access := Active_Pane_Ptr (T);
   begin
      Dirty_Flag := False;
      if Codepoint < 32 or else Codepoint = 127 then
         return;
      end if;
      if App.About_Open or else Menus.Is_Open (App.Menu_State) then
         return;
      end if;
      if App.Modal.Open or else App.Auth_Modal.Open or else App.Upload_Modal.Open then
         if Codepoint < 127 then
            Append_Modal_Char (App, Character'Val (Natural (Codepoint)));
            Dirty_Flag := True;
         end if;
         return;
      end if;
      if T /= null and then P /= null and then T.Net = Net_Connected
        and then T.View_Mode /= Card_Files
      then
         P.Screen.View_Offset := 0;
         if Codepoint < 16#80# then
            Send_To_Active_Pane (T, [0 => Byte (Codepoint)]);
         elsif Codepoint < 16#800# then
            Send_To_Active_Pane
              (T, [0 => Byte (16#C0# or Shift_Right (Codepoint, 6)),
                   1 => Byte (16#80# or (Codepoint and 16#3F#))]);
         elsif Codepoint < 16#1_0000# then
            Send_To_Active_Pane
              (T, [0 => Byte (16#E0# or Shift_Right (Codepoint, 12)),
                   1 => Byte (16#80# or (Shift_Right (Codepoint, 6) and 16#3F#)),
                   2 => Byte (16#80# or (Codepoint and 16#3F#))]);
         end if;
         Dirty_Flag := True;
      end if;
   end On_Text;

   procedure On_Pointer
     (App        : in out App_State;
      Controls   : in out CuBit.UI.Controls.Control_Map;
      Action     : in     CuBit.UI.Controls.Pointer_Action;
      X, Y       : in     Natural;
      Secondary  : in     Boolean;
      Dirty_Flag : out    Boolean)
   is
      OK : Boolean;
   begin
      Dirty_Flag := False;
      App.Hover_X := X;
      App.Hover_Y := Y;
      App.Hover_Valid := True;

      --  0. Update hover tooltips (motion shows/moves; clicks dismiss)
      declare
         Tip_Dmg : Rect;
      begin
         if Action = CuBit.UI.Controls.Pointer_Move
           and then not App.Modal.Open and then not App.Auth_Modal.Open
           and then not App.Upload_Modal.Open and then not App.About_Open
           and then not Menus.Is_Open (App.Menu_State)
           and then not App.Drag_Active
         then
            Tips.Pointer_At (App.Tip, App.Tips, Controls, X, Y, App.Now_Ms, Tip_Dmg);
         elsif Action = CuBit.UI.Controls.Pointer_Press then
            Tips.Dismiss (App.Tip, Tip_Dmg);
         end if;
         if not Is_Empty (Tip_Dmg) then
            Dirty_Flag := True;
         end if;
      end;

      --  1. Open popup menu gets first shot at pointer
      if Popups.Is_Open (App.Popup_State) then
         declare
            Chosen  : Popups.Command := Popups.NO_COMMAND;
            Handled : Boolean := False;
         begin
            Popups.Handle_Pointer (App.Popup_State, App.Popup_Model, Action, X, Y, Chosen, Handled);
            if Chosen /= Popups.NO_COMMAND then
               Execute_Popup_Command (App, Chosen);
            end if;
            Dirty_Flag := True;
            if Handled then
               return;
            end if;
         end;
      end if;

      --  2. Connect Modal & Post-KEX Auth Modal pointer interaction
      if App.Modal.Open then
         if CuBit.UI.Controls.Take_Activated (Controls, ID_MOD_OK) then
            Submit_Modal (App);
            Dirty_Flag := True;
            return;
         elsif CuBit.UI.Controls.Take_Activated (Controls, ID_MOD_CANCEL) then
            Close_Modal (App);
            Dirty_Flag := True;
            return;
         end if;
         if Action = CuBit.UI.Controls.Pointer_Press then
            App.Modal.Dragging := False;
            if Contains (App.Modal.Close_Rect, X, Y) then
               Close_Modal (App);
               Dirty_Flag := True;
            elsif Contains (App.Modal.Host_Rect, X, Y) then
               App.Modal.Focus := Field_Host;
               App.Modal.Dragging := True;
               Place_Caret_At_X (App.Modal.Host_Ed, App.Modal.Host_Rect, X);
               Dirty_Flag := True;
            elsif Contains (App.Modal.Port_Rect, X, Y) then
               App.Modal.Focus := Field_Port;
               App.Modal.Dragging := True;
               Place_Caret_At_X (App.Modal.Port_Ed, App.Modal.Port_Rect, X);
               Dirty_Flag := True;
            elsif Contains (App.Modal.User_Rect, X, Y) then
               App.Modal.Focus := Field_User;
               App.Modal.Dragging := True;
               Place_Caret_At_X (App.Modal.User_Ed, App.Modal.User_Rect, X);
               Dirty_Flag := True;
            elsif Contains (App.Modal.Tmux_Rect, X, Y) then
               App.Modal.Focus := Field_Tmux;
               App.Modal.Use_Tmux := not App.Modal.Use_Tmux;
               Dirty_Flag := True;
            elsif Contains (App.Modal.OK_Rect, X, Y) then
               App.Modal.Focus := Field_Submit;
               Dirty_Flag := True;
            elsif Contains (App.Modal.Cancel_Rect, X, Y) then
               App.Modal.Focus := Field_Cancel;
               Dirty_Flag := True;
            end if;
         elsif Action = CuBit.UI.Controls.Pointer_Move then
            if App.Modal.Dragging then
               case App.Modal.Focus is
                  when Field_Host =>
                     Place_Caret_At_X (App.Modal.Host_Ed, App.Modal.Host_Rect, X, Extend => True);
                  when Field_Port =>
                     Place_Caret_At_X (App.Modal.Port_Ed, App.Modal.Port_Rect, X, Extend => True);
                  when Field_User =>
                     Place_Caret_At_X (App.Modal.User_Ed, App.Modal.User_Rect, X, Extend => True);
                  when others =>
                     null;
               end case;
               Dirty_Flag := True;
            elsif Contains (App.Modal.Box_Rect, X, Y) then
               Dirty_Flag := True;
            end if;
         elsif Action = CuBit.UI.Controls.Pointer_Release then
            App.Modal.Dragging := False;
         end if;
         return;
      end if;

      if App.Auth_Modal.Open then
         if CuBit.UI.Controls.Take_Activated (Controls, ID_AUTH_OK) then
            Submit_Auth_Modal (App);
            Dirty_Flag := True;
            return;
         elsif CuBit.UI.Controls.Take_Activated (Controls, ID_AUTH_CANCEL) then
            Close_Auth_Modal (App);
            Dirty_Flag := True;
            return;
         end if;
         if Action = CuBit.UI.Controls.Pointer_Press then
            App.Auth_Modal.Dragging := False;
            if Contains (App.Auth_Modal.Close_Rect, X, Y) then
               Close_Auth_Modal (App);
               Dirty_Flag := True;
            elsif App.Auth_Modal.Allow_FIDO2
              and then Contains (App.Auth_Modal.Auth_FIDO2_Rect, X, Y)
            then
               App.Auth_Modal.Focus := Auth_Field_Mode;
               if App.Auth_Modal.Auth_Mode /= Auth_Choice_FIDO2 then
                  Ed.Wipe (App.Auth_Modal.Secret_Ed);
                  App.Auth_Modal.Auth_Mode := Auth_Choice_FIDO2;
               end if;
               Set_Auth_Note (App, "");
               Dirty_Flag := True;
            elsif App.Auth_Modal.Allow_Vault_Key
              and then Contains (App.Auth_Modal.Auth_Vault_Rect, X, Y)
            then
               App.Auth_Modal.Focus := Auth_Field_Mode;
               if App.Auth_Modal.Auth_Mode /= Auth_Choice_Vault_Key then
                  Ed.Wipe (App.Auth_Modal.Secret_Ed);
                  App.Auth_Modal.Auth_Mode := Auth_Choice_Vault_Key;
               end if;
               Set_Auth_Note (App, "");
               Dirty_Flag := True;
            elsif App.Auth_Modal.Allow_Password
              and then Contains (App.Auth_Modal.Auth_Pass_Rect, X, Y)
            then
               App.Auth_Modal.Focus := Auth_Field_Mode;
               if App.Auth_Modal.Auth_Mode /= Auth_Choice_Password then
                  Ed.Wipe (App.Auth_Modal.Secret_Ed);
                  App.Auth_Modal.Auth_Mode := Auth_Choice_Password;
               end if;
               Set_Auth_Note (App, "");
               Dirty_Flag := True;
            elsif Contains (App.Auth_Modal.Secret_Rect, X, Y) then
               App.Auth_Modal.Focus := Auth_Field_Secret;
               App.Auth_Modal.Dragging := True;
               Place_Caret_At_X
                 (App.Auth_Modal.Secret_Ed, App.Auth_Modal.Secret_Rect, X,
                  Masked => (App.Auth_Modal.Auth_Mode /= Auth_Choice_Vault_Key));
               Dirty_Flag := True;
            elsif Contains (App.Auth_Modal.OK_Rect, X, Y) then
               App.Auth_Modal.Focus := Auth_Field_OK;
               Dirty_Flag := True;
            elsif Contains (App.Auth_Modal.Cancel_Rect, X, Y) then
               App.Auth_Modal.Focus := Auth_Field_Cancel;
               Dirty_Flag := True;
            end if;
         elsif Action = CuBit.UI.Controls.Pointer_Move then
            if App.Auth_Modal.Dragging and then App.Auth_Modal.Focus = Auth_Field_Secret then
               Place_Caret_At_X
                 (App.Auth_Modal.Secret_Ed, App.Auth_Modal.Secret_Rect, X,
                  Masked => (App.Auth_Modal.Auth_Mode /= Auth_Choice_Vault_Key), Extend => True);
               Dirty_Flag := True;
            elsif Contains (App.Auth_Modal.Box_Rect, X, Y) then
               Dirty_Flag := True;
            end if;
         elsif Action = CuBit.UI.Controls.Pointer_Release then
            App.Auth_Modal.Dragging := False;
         end if;
         return;
      end if;

      if App.Upload_Modal.Open then
         if CuBit.UI.Controls.Take_Activated (Controls, ID_UP_OK) then
            Submit_Broadcast_Upload_Modal (App);
            Dirty_Flag := True;
            return;
         elsif CuBit.UI.Controls.Take_Activated (Controls, ID_UP_CANCEL) then
            App.Upload_Modal.Open := False;
            Dirty_Flag := True;
            return;
         end if;
         if Action = CuBit.UI.Controls.Pointer_Press then
            if Contains (App.Upload_Modal.Close_Rect, X, Y)
              or else not Contains (App.Upload_Modal.Box_Rect, X, Y)
            then
               App.Upload_Modal.Open := False;
               Dirty_Flag := True;
            elsif not App.Upload_Modal.From_Remote
              and then Contains (App.Upload_Modal.Local_Rect, X, Y)
            then
               Place_Caret_At_X (App.Upload_Modal.Local_Ed, App.Upload_Modal.Local_Rect, X);
               Dirty_Flag := True;
            else
               for I in 1 .. App.Upload_Modal.Target_Count loop
                  if Contains (App.Upload_Modal.Targets (I).Row_Rect, X, Y) then
                     App.Upload_Modal.Targets (I).Selected :=
                       not App.Upload_Modal.Targets (I).Selected;
                     Dirty_Flag := True;
                     exit;
                  end if;
               end loop;
            end if;
         elsif Action = CuBit.UI.Controls.Pointer_Move
           and then Contains (App.Upload_Modal.Box_Rect, X, Y)
         then
            Dirty_Flag := True;
         end if;
         return;
      end if;

      if App.About_Open then
         if CuBit.UI.Controls.Take_Activated (Controls, ID_ABOUT_OK) then
            App.About_Open := False;
            Dirty_Flag := True;
            return;
         end if;
         if Action = CuBit.UI.Controls.Pointer_Press
           and then (Contains (App.About_Close_Rect, X, Y)
                     or else not Contains (App.About_Box_Rect, X, Y))
         then
            App.About_Open := False;
            Dirty_Flag := True;
         elsif Action = CuBit.UI.Controls.Pointer_Move and then Contains (App.About_Box_Rect, X, Y) then
            Dirty_Flag := True;
         end if;
         return;
      end if;

      --  2a. Native Menu Bar pointer dispatch (handles menu bar + dropdown popups + outside dismiss)
      if Menus.Is_Open (App.Menu_State) or else Contains (App.Menu_Rect, X, Y) then
         declare
            Hit_ID  : constant CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.Hit (Controls, X, Y);
            Cmd     : Natural := 0;
            Handled : Boolean := False;
         begin
            Sync_Menu_Model (App);
            Menus.Handle_Pointer
              (App.Menu_State, App.Menu_Model, Controls, ID_MENU_BASE, Hit_ID, Action, Cmd, Handled);
            if Cmd /= 0 then
               Execute_Menu_Command (App, Cmd);
            end if;
            if Handled or else Contains (App.Menu_Rect, X, Y) then
               Dirty_Flag := True;
               return;
            end if;
         end;
      end if;

      if CuBit.UI.Controls.Is_Active (Controls, ID_WS_SPLIT)
        or else CuBit.UI.Controls.Is_Active (Controls, ID_PANE_SPLIT)
        or else CuBit.UI.Controls.Is_Active (Controls, ID_PANE_SPLIT_2)
        or else CuBit.UI.Controls.Is_Active (Controls, ID_PANE_SPLIT_3)
        or else CuBit.UI.Controls.Is_Active (Controls, ID_PANE_SPLIT_4)
      then
         Dirty_Flag := True;
         return;
      end if;

      --  2b. Active drag-and-drop (host cards, terminal panes, SFTP Files dock, cross-host file copy)
      if App.Drag_Mode /= Drag_None then
         if Action = CuBit.UI.Controls.Pointer_Move then
            declare
               DX : constant Natural :=
                 (if X >= App.Drag_Start_X then X - App.Drag_Start_X else App.Drag_Start_X - X);
               DY : constant Natural :=
                 (if Y >= App.Drag_Start_Y then Y - App.Drag_Start_Y else App.Drag_Start_Y - Y);
            begin
               if not App.Drag_Active and then (DX > 6 or else DY > 6) then
                  App.Drag_Active := True;
               end if;
               if App.Drag_Active then
                  Dirty_Flag := True;
                  return;
               end if;
            end;
         elsif Action = CuBit.UI.Controls.Pointer_Release then
            if App.Drag_Active then
               case App.Drag_Mode is
                  when Drag_Pane =>
                     if App.Drag_Card_Slot in 1 .. App.Tab_Count
                       and then App.Tabs (App.Drag_Card_Slot) /= null
                     then
                        declare
                           DT : constant Host_Tab_Access := App.Tabs (App.Drag_Card_Slot);
                        begin
                           if DT.Pane_Count >= 1 and then App.Drag_Source in 1 .. DT.Pane_Count then
                              declare
                                 Zone_R : Rect;
                                 Zone_K : Pane_Drop_Kind;
                              begin
                                 Compute_Pane_Drop (App, DT, App.Drag_Source, X, Y, Zone_R, Zone_K);
                                 Apply_Pane_Drop (App, DT, App.Drag_Source, Zone_K);
                              end;
                           end if;
                        end;
                     end if;
                  when Drag_Files_Pane =>
                     if App.Drag_Card_Slot in 1 .. App.Tab_Count
                       and then App.Tabs (App.Drag_Card_Slot) /= null
                     then
                        declare
                           DT : constant Host_Tab_Access := App.Tabs (App.Drag_Card_Slot);
                           SR : constant Rect := DT.Card_Body_Rect;
                        begin
                           if SR.w > 20 then
                              Set_Files_Side (App, DT, On_Left => (X < SR.x + SR.w / 2));
                           end if;
                        end;
                     end if;
                  when Drag_Card =>
                     if App.Drag_Source in 1 .. App.Tab_Count then
                        for Slot in 1 .. App.Tab_Count loop
                           if Slot /= App.Drag_Source and then Is_Card_Visible (App, Slot)
                             and then App.Tabs (Slot) /= null
                             and then Contains (App.Tabs (Slot).Card_Rect, X, Y)
                           then
                              Swap_Cards (App, App.Drag_Source, Slot);
                              Set_Status (App, "Swapped Host Cards");
                              exit;
                           end if;
                        end loop;
                     end if;
                  when Drag_SFTP_File =>
                     declare
                        Dst_T   : Host_Tab_Access;
                        Dst_Dir : String (1 .. SSH_SFTP.Max_Path_Bytes);
                        Dst_DL  : Natural;
                        Dst_R   : Rect;
                        Is_Term : Boolean;
                     begin
                        Find_File_Drop_Target (App, X, Y, Dst_T, Dst_Dir, Dst_DL, Dst_R, Is_Term);
                        if Dst_T /= null and then Dst_DL > 0
                          and then App.Drag_Src_Tab /= null
                          and then App.Drag_File_Path_Len > 0
                          and then App.Drag_File_Name_Len > 0
                        then
                           Start_Single_Relay
                             (App,
                              Src_Tab   => App.Drag_Src_Tab,
                              Src_Path  => App.Drag_File_Path (1 .. App.Drag_File_Path_Len),
                              File_Name => App.Drag_File_Name (1 .. App.Drag_File_Name_Len),
                              Dst_Tab   => Dst_T,
                              Dst_Dir   => Dst_Dir (1 .. Dst_DL));
                        end if;
                     end;
                  when Drag_None =>
                     null;
               end case;
               App.Drag_Mode := Drag_None;
               App.Drag_Active := False;
               App.Drag_Src_Tab := null;
               Dirty_Flag := True;
               return;
            else
               --  Short click (without drag) on an SFTP file row opens it in CuBit Text!
               if App.Drag_Mode = Drag_SFTP_File
                 and then App.Drag_Src_Tab /= null
                 and then App.Drag_Src_Tab.SFTP.Ready
                 and then App.Drag_File_Path_Len > 0
               then
                  CuSSH_SFTP_Client.Request_Download
                    (App.Drag_Src_Tab.SFTP, App.Drag_Src_Tab.SSH,
                     App.Drag_File_Path (1 .. App.Drag_File_Path_Len), True, OK);
                  Set_Status
                    (App,
                     "Opening " & App.Drag_File_Name (1 .. App.Drag_File_Name_Len)
                     & " in CuBit Text...");
                  Dirty_Flag := True;
               end if;
               App.Drag_Mode := Drag_None;
               App.Drag_Active := False;
               App.Drag_Src_Tab := null;
            end if;
         end if;
      end if;

      --  2c. Retained Big Green '+' Add-Card Button & Icon Toolbar activations
      if CuBit.UI.Controls.Take_Activated (Controls, ID_ADD_CARD) then
         Open_Connect_Modal (App, Field_Host);
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_CONNECT) then
         Execute_Menu_Command (App, MCMD_NEW_CONN);
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_NEW_WIN) then
         Execute_Menu_Command (App, MCMD_NEW_WIN);
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_POPOUT) then
         Execute_Menu_Command (App, MCMD_POPOUT);
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_WS_V) then
         Set_Workspace_Layout
           (App, (if App.WS_Layout = WS_Vertical then WS_Single else WS_Vertical));
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_WS_H) then
         Set_Workspace_Layout
           (App, (if App.WS_Layout = WS_Horizontal then WS_Vertical else WS_Horizontal));
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_SPLIT_R) then
         Execute_Menu_Command (App, MCMD_SPLIT_R);
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_SPLIT_D) then
         Execute_Menu_Command (App, MCMD_SPLIT_D);
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_SWAP) then
         Execute_Menu_Command (App, MCMD_SWAP_PANES);
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_HOSTS) then
         Execute_Menu_Command (App, MCMD_TOGGLE_HOSTS);
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_FILES) then
         Execute_Menu_Command (App, MCMD_TOGGLE_FILES);
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_BCAST_UP) then
         Execute_Menu_Command (App, MCMD_BROADCAST_UP);
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_REFRESH) then
         Execute_Menu_Command (App, MCMD_REFRESH_FILES);
         Dirty_Flag := True;
         return;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_TOOL_ABOUT) then
         Execute_Menu_Command (App, MCMD_ABOUT);
         Dirty_Flag := True;
         return;
      end if;

      --  3. Hover repaint on Big Green '+' Add-Card area
      if Contains (App.Add_Card_Rect, X, Y) then
         if Action = CuBit.UI.Controls.Pointer_Move then
            Dirty_Flag := True;
         end if;
         return;
      end if;

      --  4. Toolbar area (hover repaint + retained Controls above)
      if Contains (App.Bar_Rect, X, Y) then
         if Action = CuBit.UI.Controls.Pointer_Move then
            Dirty_Flag := True;
         end if;
         return;
      end if;

      --  5. Left Connections & Active Host Cards Drawer clicks / hover
      if App.Drawer.Open and then Contains (App.Drawer_Rect, X, Y) then
         declare
            Row : constant Drawers.Row_Count := Drawers.Row_At (App.Drawer_List, App.Drawer_Rect, X, Y);
         begin
            if Row /= App.Drawer_Hot then
               App.Drawer_Hot := Row;
               Dirty_Flag := True;
            end if;
            if Action = CuBit.UI.Controls.Pointer_Press and then Row > 0
              and then not App.Drawer_List.Rows (Row).Section
            then
               App.Drawer_Sel := Row;
               Dirty_Flag := True;
               declare
                  V : constant Natural := App.Drawer_List.Rows (Row).Value;
               begin
                  if V = VAL_QUICK_NEW then
                     Open_Connect_Modal (App, Field_Host);
                  elsif V = VAL_QUICK_QEMU then
                     declare
                        Acc : Boolean;
                     begin
                        Ed.Initialize (App.Modal.Host_Ed, "10.0.2.2", Acc, Ed.Ordinary);
                     end;
                     Open_Connect_Modal (App, Field_User);
                  elsif V >= VAL_RECENT_BASE and then V < VAL_ACTIVE_BASE then
                     declare
                        Idx  : constant Natural := V - VAL_RECENT_BASE + 1;
                        H_S  : String (1 .. 128);
                        H_L  : Natural := 0;
                        U_S  : String (1 .. 64);
                        U_L  : Natural := 0;
                        P_N  : Unsigned_16 := 22;
                        OK_P : Boolean := False;
                     begin
                        if Idx in 1 .. App.Recent_Count then
                           Parse_Target_Spec
                             (App.Recent_Hosts (Idx).Spec (1 .. App.Recent_Hosts (Idx).Len),
                              H_S, H_L, P_N, U_S, U_L, OK_P);
                           if OK_P then
                              Start_Connection
                                (App, H_S (1 .. H_L), P_N, U_S (1 .. U_L), App.Modal.Use_Tmux);
                           end if;
                        end if;
                     end;
                  elsif V >= VAL_ACTIVE_BASE then
                     declare
                        Idx : constant Natural := V - VAL_ACTIVE_BASE + 1;
                     begin
                        if Idx in 1 .. App.Tab_Count then
                           Select_Tab (App, Idx);
                           Rebuild_Drawer_List (App);
                        end if;
                     end;
                  end if;
               end;
            end if;
         end;
         return;
      end if;

      --  5b. Clear terminal text-selection drags on pointer release across all cards
      if Action = CuBit.UI.Controls.Pointer_Release then
         for Slot in 1 .. App.Tab_Count loop
            if Is_Card_Visible (App, Slot) and then App.Tabs (Slot) /= null then
               declare
                  Host_G : constant Host_Tab_Access := App.Tabs (Slot);
               begin
                  for I in 1 .. Host_G.Pane_Count loop
                     if Host_G.Panes (I) /= null and then Host_G.Panes (I).Dragging then
                        Host_G.Panes (I).Dragging := False;
                        if Host_G.Panes (I).Selection.Start_Row = Host_G.Panes (I).Selection.End_Row
                          and then Host_G.Panes (I).Selection.Start_Col = Host_G.Panes (I).Selection.End_Col
                        then
                           Host_G.Panes (I).Selection.Active := False;
                        end if;
                        Dirty_Flag := True;
                     end if;
                  end loop;
               end;
            end if;
         end loop;
      end if;

      --  6. Per-Card hit-testing (Card Header, [Term|Split|Files], [x], SFTP Files, Terminal Panes)
      for Slot in 1 .. App.Tab_Count loop
         if Is_Card_Visible (App, Slot) and then App.Tabs (Slot) /= null
           and then Contains (App.Tabs (Slot).Card_Rect, X, Y)
         then
            declare
               Host_G : constant Host_Tab_Access := App.Tabs (Slot);
            begin
               --  6a. Card Header: [x] close, [Term | Term/Files | Files], focus, & card drag-to-swap
               if Contains (Host_G.Card_Hdr_Rect, X, Y) then
                  if Action = CuBit.UI.Controls.Pointer_Move then
                     Dirty_Flag := True;
                     return;
                  elsif Action = CuBit.UI.Controls.Pointer_Press then
                     if not Secondary and then Contains (Host_G.Card_Close_Rect, X, Y) then
                        Close_Tab (App, Slot);
                        Dirty_Flag := True;
                        return;
                     end if;
                     for M_Mode in Card_View_Mode loop
                        if not Secondary and then Contains (Host_G.Card_Mode_Rects (M_Mode), X, Y) then
                           App.Active_Tab := Slot;
                           Set_Card_View_Mode (App, Host_G, M_Mode);
                           Rebuild_Drawer_List (App);
                           Dirty_Flag := True;
                           return;
                        end if;
                     end loop;

                     App.Active_Tab := Slot;
                     Rebuild_Drawer_List (App);
                     if Secondary then
                        Open_Token_Popup (App, X, Y, "", False, False, False, 0);
                     elsif App.Tab_Count > 1 and then App.WS_Layout /= WS_Single then
                        App.Drag_Mode := Drag_Card;
                        App.Drag_Card_Slot := Slot;
                        App.Drag_Source := Slot;
                        App.Drag_Start_X := X;
                        App.Drag_Start_Y := Y;
                        App.Drag_Active := False;
                     end if;
                     Dirty_Flag := True;
                     return;
                  end if;
               end if;

               --  6b. Card SFTP Files Pane
               if Contains (Host_G.Files_Rect, X, Y) then
                  if Action = CuBit.UI.Controls.Pointer_Move
                    and then Contains (Host_G.Files_Pane.Title_Rect, X, Y)
                  then
                     Dirty_Flag := True;
                  end if;
                  if Action = CuBit.UI.Controls.Pointer_Press then
                     App.Active_Tab := Slot;
                     Rebuild_Drawer_List (App);
                  end if;
                  if Action = CuBit.UI.Controls.Pointer_Press and then not Secondary then
                     if Contains (Host_G.Files_Pane.Follow_Rect, X, Y) then
                        Host_G.Files_Pane.Follow_CWD := not Host_G.Files_Pane.Follow_CWD;
                        if Host_G.Files_Pane.Follow_CWD then
                           Sync_SFTP_To_Active_Pane (Host_G);
                           Set_Status (App, "Session Files now following active terminal CWD");
                        else
                           Set_Status (App, "Session Files CWD following paused (manual browse)");
                        end if;
                        Dirty_Flag := True;
                        return;
                     end if;
                  end if;

                  declare
                     Row : constant Natural :=
                       (if Host_G.SFTP.Ready
                        then CuSSH_SFTP_Pane.Row_At (Host_G.Files_Pane, Host_G.SFTP.Entry_Count, X, Y)
                        else 0);
                  begin
                     if Row /= Host_G.Files_Pane.Hovered then
                        Host_G.Files_Pane.Hovered := Row;
                        Dirty_Flag := True;
                     end if;
                     if Action = CuBit.UI.Controls.Pointer_Press then
                        if Contains (Host_G.Files_Pane.Up_Rect, X, Y) then
                           if Host_G.SFTP.Ready then
                              Host_G.Files_Pane.Follow_CWD := False;
                              declare
                                 Up : String (1 .. SSH_SFTP.Max_Path_Bytes);
                                 UL : Natural;
                              begin
                                 CuSSH_SFTP_Client.Resolve_Path
                                   (CuSSH_SFTP_Client.Dir_Path (Host_G.SFTP), "..", Up, UL);
                                 CuSSH_SFTP_Client.Request_List_Dir (Host_G.SFTP, Host_G.SSH, Up (1 .. UL), OK);
                                 Dirty_Flag := True;
                              end;
                           end if;
                           return;
                        elsif Contains (Host_G.Files_Pane.Ref_Rect, X, Y) then
                           if Host_G.SFTP.Ready then
                              CuSSH_SFTP_Client.Request_List_Dir
                                (Host_G.SFTP, Host_G.SSH, CuSSH_SFTP_Client.Dir_Path (Host_G.SFTP), OK);
                              Dirty_Flag := True;
                           end if;
                           return;
                        elsif not Secondary and then Host_G.View_Mode = Card_Split
                          and then Contains (Host_G.Files_Pane.Title_Rect, X, Y)
                        then
                           App.Drag_Mode := Drag_Files_Pane;
                           App.Drag_Card_Slot := Slot;
                           App.Drag_Source := 0;
                           App.Drag_Start_X := X;
                           App.Drag_Start_Y := Y;
                           App.Drag_Active := False;
                           return;
                        end if;

                        if Host_G.SFTP.Ready then
                           declare
                              Sort_Chg : Boolean := False;
                           begin
                              CuSSH_SFTP_Pane.Click_Header (Host_G.Files_Pane, X, Y, Sort_Chg);
                              if Sort_Chg then
                                 CuSSH_SFTP_Pane.Apply_Sort (Host_G.Files_Pane, Host_G.SFTP);
                                 Dirty_Flag := True;
                                 return;
                              end if;
                           end;
                           if Row = 1 then
                              Host_G.Files_Pane.Selected := 1;
                              Host_G.Files_Pane.Follow_CWD := False;
                              declare
                                 Up : String (1 .. SSH_SFTP.Max_Path_Bytes);
                                 UL : Natural;
                              begin
                                 CuSSH_SFTP_Client.Resolve_Path
                                   (CuSSH_SFTP_Client.Dir_Path (Host_G.SFTP), "..", Up, UL);
                                 CuSSH_SFTP_Client.Request_List_Dir (Host_G.SFTP, Host_G.SSH, Up (1 .. UL), OK);
                                 Dirty_Flag := True;
                              end;
                           elsif Row >= 2 and then Host_G.SFTP.Entries /= null
                             and then Row - 1 <= Host_G.SFTP.Entry_Count
                           then
                              Host_G.Files_Pane.Selected := Row;
                              Dirty_Flag := True;
                              declare
                                 E    : CuSSH_SFTP_Client.Dir_Entry renames Host_G.SFTP.Entries (Row - 1);
                                 Full : String (1 .. SSH_SFTP.Max_Path_Bytes);
                                 FLen : Natural;
                              begin
                                 CuSSH_SFTP_Client.Resolve_Path
                                   (CuSSH_SFTP_Client.Dir_Path (Host_G.SFTP),
                                    E.Name (1 .. E.Name_Len), Full, FLen);
                                 if Secondary then
                                    Open_Token_Popup
                                      (App, X, Y, Full (1 .. FLen), True, E.Is_Dir, not E.Is_Dir, 0);
                                 elsif E.Is_Dir then
                                    Host_G.Files_Pane.Follow_CWD := False;
                                    CuSSH_SFTP_Client.Request_List_Dir
                                      (Host_G.SFTP, Host_G.SSH, Full (1 .. FLen), OK);
                                 else
                                    App.Drag_Mode := Drag_SFTP_File;
                                    App.Drag_Card_Slot := Slot;
                                    App.Drag_Src_Tab := Host_G;
                                    App.Drag_Start_X := X;
                                    App.Drag_Start_Y := Y;
                                    App.Drag_Active := False;
                                    App.Drag_File_Path := [others => ' '];
                                    App.Drag_File_Path_Len :=
                                      Natural'Min (FLen, App.Drag_File_Path'Length);
                                    App.Drag_File_Path (1 .. App.Drag_File_Path_Len) :=
                                      Full (1 .. App.Drag_File_Path_Len);
                                    App.Drag_File_Name := [others => ' '];
                                    App.Drag_File_Name_Len :=
                                      Natural'Min (E.Name_Len, App.Drag_File_Name'Length);
                                    App.Drag_File_Name (1 .. App.Drag_File_Name_Len) :=
                                      E.Name (1 .. App.Drag_File_Name_Len);
                                 end if;
                              end;
                           end if;
                        end if;
                     end if;
                  end;
                  return;
               end if;

               --  6c. Card Terminal Panes
               if Host_G.View_Mode /= Card_Files then
                  for I in 1 .. Host_G.Pane_Count loop
                     if Host_G.Panes (I) /= null and then Contains (Host_G.Pane_Hdr_Rects (I), X, Y) then
                        if Action = CuBit.UI.Controls.Pointer_Move then
                           Dirty_Flag := True;
                        elsif Action = CuBit.UI.Controls.Pointer_Press then
                           App.Active_Tab := Slot;
                           Rebuild_Drawer_List (App);
                           if not Secondary and then Host_G.Pane_Count > 1
                             and then Contains (Host_G.Pane_Close_Rects (I), X, Y)
                           then
                              Close_Split_Pane (App, Host_G, I);
                              Dirty_Flag := True;
                              return;
                           end if;
                           declare
                              Prev : constant Positive := Host_G.Active_Pane;
                           begin
                              Host_G.Active_Pane := I;
                              if Prev /= I then
                                 Sync_SFTP_To_Active_Pane (Host_G);
                              end if;
                           end;
                           if Secondary then
                              Open_Token_Popup (App, X, Y, "", False, False, False, 0);
                           else
                              App.Drag_Mode := Drag_Pane;
                              App.Drag_Card_Slot := Slot;
                              App.Drag_Source := I;
                              App.Drag_Start_X := X;
                              App.Drag_Start_Y := Y;
                              App.Drag_Active := False;
                           end if;
                           Dirty_Flag := True;
                        end if;
                        return;
                     end if;

                     if Host_G.Panes (I) /= null and then Contains (Host_G.Pane_Foot_Rects (I), X, Y) then
                        if Action = CuBit.UI.Controls.Pointer_Press then
                           App.Active_Tab := Slot;
                           Rebuild_Drawer_List (App);
                           declare
                              Prev : constant Positive := Host_G.Active_Pane;
                           begin
                              Host_G.Active_Pane := I;
                              if Prev /= I then
                                 Sync_SFTP_To_Active_Pane (Host_G);
                              end if;
                              Dirty_Flag := True;
                           end;
                        end if;
                        return;
                     end if;

                     if Host_G.Panes (I) /= null and then Contains (Host_G.Pane_Body_Rects (I), X, Y) then
                        declare
                           P     : constant Pane_Access := Host_G.Panes (I);
                           Row   : Natural;
                           Col   : Natural;
                           Valid : Boolean;
                        begin
                           Term.Cell_At_Pixel (Host_G.Pane_Body_Rects (I), P.Screen, X, Y, Row, Col, Valid);
                           if Action = CuBit.UI.Controls.Pointer_Press then
                              App.Active_Tab := Slot;
                              Rebuild_Drawer_List (App);
                              declare
                                 Prev : constant Positive := Host_G.Active_Pane;
                              begin
                                 Host_G.Active_Pane := I;
                                 if Prev /= I then
                                    Sync_SFTP_To_Active_Pane (Host_G);
                                 end if;
                              end;
                              Dirty_Flag := True;
                              if Secondary then
                                 declare
                                    Tok  : VT_Screen.Extracted_Token;
                                    Full : String (1 .. SSH_SFTP.Max_Path_Bytes);
                                    FLen : Natural := 0;
                                 begin
                                    if Valid then
                                       VT_Screen.Extract_Token_At (P.Screen, Row, Col, Tok);
                                    end if;
                                    if Tok.Len > 0 and then Host_G.SFTP.Ready
                                      and then not CuSSH_SFTP_Client.Is_Busy (Host_G.SFTP)
                                    then
                                       declare
                                          Base : constant String :=
                                            (if P.Screen.CWD_Len > 0
                                             then VT_Screen.Current_CWD (P.Screen)
                                             else CuSSH_SFTP_Client.Dir_Path (Host_G.SFTP));
                                       begin
                                          CuSSH_SFTP_Client.Resolve_Path (Base, Tok.Text (1 .. Tok.Len), Full, FLen);
                                          CuSSH_SFTP_Client.Request_Stat_Token
                                            (Host_G.SFTP, Host_G.SSH, Full (1 .. FLen), X, Y, Tok.Line_No, OK);
                                          if OK then
                                             return;
                                          end if;
                                       end;
                                    end if;
                                    Open_Token_Popup (App, X, Y, "", False, False, False, 0);
                                 end;
                              elsif Valid then
                                 P.Dragging := True;
                                 P.Selection := (Active => True, Start_Row => Row, Start_Col => Col,
                                                 End_Row => Row, End_Col => Col);
                              end if;
                           elsif Action = CuBit.UI.Controls.Pointer_Move and then P.Dragging and then Valid then
                              P.Selection.End_Row := Row;
                              P.Selection.End_Col := Col;
                              Dirty_Flag := True;
                           end if;
                        end;
                        return;
                     end if;
                  end loop;
               end if;

               if Action = CuBit.UI.Controls.Pointer_Press then
                  App.Active_Tab := Slot;
                  Rebuild_Drawer_List (App);
                  Dirty_Flag := True;
               end if;
               return;
            end;
         end if;
      end loop;
   end On_Pointer;

   procedure On_Wheel
     (App        : in out App_State;
      Steps      : in     Integer;
      X, Y       : in     Natural;
      Dirty_Flag : out    Boolean)
   is
   begin
      Dirty_Flag := False;
      for Slot in 1 .. App.Tab_Count loop
         if Is_Card_Visible (App, Slot) and then App.Tabs (Slot) /= null then
            declare
               Host_G : constant Host_Tab_Access := App.Tabs (Slot);
            begin
               if Contains (Host_G.Files_Rect, X, Y) then
                  if Steps < 0 then
                     Host_G.Files_Pane.Scroll_Row :=
                       Host_G.Files_Pane.Scroll_Row + Natural (-Steps) * 3;
                  elsif Steps > 0 then
                     declare
                        Dec : constant Natural := Natural (Steps) * 3;
                     begin
                        Host_G.Files_Pane.Scroll_Row :=
                          (if Host_G.Files_Pane.Scroll_Row > Dec
                           then Host_G.Files_Pane.Scroll_Row - Dec else 0);
                     end;
                  end if;
                  Dirty_Flag := True;
                  return;
               end if;
               if Host_G.View_Mode /= Card_Files then
                  for I in 1 .. Host_G.Pane_Count loop
                     if Host_G.Panes (I) /= null
                       and then Contains (Host_G.Pane_Body_Rects (I), X, Y)
                     then
                        VT_Screen.Scroll_View (Host_G.Panes (I).Screen, Steps * 3);
                        Dirty_Flag := True;
                        return;
                     end if;
                  end loop;
               end if;
            end;
         end if;
      end loop;
   end On_Wheel;

   procedure Deliver_Paste
     (App        : in out App_State;
      Text       : in     String;
      Dirty_Flag : out    Boolean)
   is
      T : constant Host_Tab_Access := Active_Tab_Ptr (App);
   begin
      Dirty_Flag := False;
      if Text'Length = 0 then
         return;
      end if;
      if App.About_Open or else Menus.Is_Open (App.Menu_State) then
         return;
      end if;
      if App.Modal.Open or else App.Auth_Modal.Open or else App.Upload_Modal.Open then
         for C of Text loop
            if Character'Pos (C) in 32 .. 126 then
               Append_Modal_Char (App, C);
            end if;
         end loop;
         Dirty_Flag := True;
      elsif T /= null and then T.Net = Net_Connected and then T.View_Mode /= Card_Files then
         declare
            B : Byte_Seq (0 .. N32 (Text'Length) - 1);
         begin
            for I in Text'Range loop
               B (N32 (I - Text'First)) := Byte (Character'Pos (Text (I)));
            end loop;
            Send_To_Active_Pane (T, B);
            Dirty_Flag := True;
         end;
      end if;
   end Deliver_Paste;

   function Any_Active_Session (App : App_State) return Boolean is
   begin
      for I in 1 .. App.Tab_Count loop
         if App.Tabs (I) /= null
           and then App.Tabs (I).Net in Net_Connecting_TCP .. Net_Connected
         then
            return True;
         end if;
      end loop;
      return False;
   end Any_Active_Session;

   function Next_Tooltip_Deadline (App : App_State) return Unsigned_64 is
   begin
      return Tips.Next_Deadline (App.Tip);
   end Next_Tooltip_Deadline;

end CuSSH_View;
