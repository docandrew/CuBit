------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Secrets (secrets.app, CTX-002.3 Slice 3): companion UI for secrets.svc
--  (matching power.svc / power.app). Calm, user-story-first Safe Deposit Box
--  with progressive disclosure: everyday actions on the main screen, full FIPS
--  140-3 CBVT v2 / KEK-slot / service telemetry behind "View Details [D]".
--
--  @description
--  Zero hardcoded zone names: reads Trust Zones and trust.policy dynamically
--  from config.svc. Strictly write-only: secret values are masked during input,
--  sent over writable IPC loans that secrets.svc wipes immediately, and zeroized
--  in client memory on submit or cancel.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with Auth_QR;
with Auth_TOTP;
with CCL.Setting_Codecs.Trust_Policy;
with CCL.Setting_Codecs.Trust_Zone;
with CuBit.Canonical_Readers;
with CuBit.Clocks;
with CuBit.Console_Route;
with CuBit.Directory_Pages;
with CuBit.Filesystems;
with CuBit.Filesystem.Client;
with CuBit.File_Selection;
with CuBit.Foundation.Contracts.Filesystem;
with CuBit.Foundation.Contracts.Secrets;
with CuBit.Foundation;
with CuBit.HWKey.Client;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Services;
with CuBit.Handles.Startup;
with CuBit.Hardware_Random;
with CuBit.Interface_Client;
with CuBit.Keys;
with CuBit.Log;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Secure_Zero;
with CuBit.Secrets_Protocol;
with CuBit.Secrets.Client;
with CuBit.Secrets_Enroll_Protocol;
with CuBit.Login_Helper_Protocol;
with CuBit.TLS_Protocol;
with CuBit.Settings;
with CuBit.CVIF.Codec;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Boxes;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Clipboard;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Editor;
with CuBit.UI.Editor_Clipboard;
with CuBit.UI.File_Dialogs;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Icons;
with CuBit.UI.Input;
with CuBit.UI.Keycaps;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Stock_Icons;
with CuBit.UI.Tab_Strips;
with CuBit.UI.Tables;
with CuBit.UI.Tooltips;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with HWKey_Protocol;
with Secrets_Model;
with Startup;

procedure Main is
   package H     renames CuBit.Handles;
   package HIPC  renames CuBit.Handles.IPC;
   package MO    renames CuBit.Handles.Memory_Objects;
   package HS    renames CuBit.Handles.Startup;
   package FS    renames CuBit.Filesystems;
   package FSC   renames CuBit.Filesystem.Client;
   package CF    renames CuBit.Foundation.Contracts.Filesystem;
   package HWC   renames CuBit.HWKey.Client;
   package SP    renames CuBit.Secrets_Protocol;
   package SC    renames CuBit.Secrets.Client;
   package FCS   renames CuBit.Foundation.Contracts.Secrets;
   package F     renames CuBit.Foundation;
   package SEP_E renames CuBit.Secrets_Enroll_Protocol;
   package HWP   renames HWKey_Protocol;
   package Keys  renames CuBit.Keys;
   package KC    renames CuBit.UI.Keycaps;
   package CB    renames CuBit.UI.Clipboard;
   package FD    renames CuBit.UI.File_Dialogs;
   package Tabs  renames CuBit.UI.Tab_Strips;
   package Tables renames CuBit.UI.Tables;
   package Tips  renames CuBit.UI.Tooltips;
   package CH    renames CuBit.UI.Context_Help;
   package MD    renames CuBit.UI.Message_Dialogs;
   package Codec renames CuBit.CVIF.Codec;
   package Menus renames CuBit.UI.Menus;
   package Metrics renames CuBit.UI_Metrics;
   package B     renames CuBit.UI.Boxes;
   package BR    renames CuBit.UI.Boxes.Render;
   package Art   renames CuBit.UI.Icon_Catalogs;
   package Stock renames CuBit.UI.Stock_Icons;
   package IB    renames CuBit.UI.Icon_Badges;
   package Icons renames CuBit.UI.Icons;
   package CR    renames CuBit.Canonical_Readers;
   package TZ    renames CCL.Setting_Codecs.Trust_Zone;
   package TP    renames CCL.Setting_Codecs.Trust_Policy;
   package M     renames Secrets_Model;

   use type CuBit.Settings.Outcome, Keys.Key, Keys.Chord,
            TP.Policy_Auth_Value, TZ.Zone_Network_Value, TZ.Zone_Auth_Value,
            M.Tier_Id, M.Main_Tab, CB.Outcome, FD.Dialog_Action, FD.Event_Kind, FS.Open_Options;

   package Name_Edits   renames CuBit.UI.Editor;
   package Secret_Edits renames CuBit.UI.Editor;
   package Ed_Clip      renames CuBit.UI.Editor_Clipboard;
   Max_Name_Input_Len   : constant := 64;
   Max_Secret_Input_Len : constant := 128;

   INITIAL_WIDTH    : constant Positive := 980;
   INITIAL_HEIGHT   : constant Positive := 650;
   MIN_WIDTH        : constant Positive := 820;
   MIN_HEIGHT       : constant Positive := 540;
   POLL_INTERVAL_MS : constant Unsigned_64 := 1_000;

   --  Control IDs.
   CTL_TIER_VAULT    : constant CuBit.UI.Controls.Control_ID := 1;
   CTL_TIER_DOMAIN   : constant CuBit.UI.Controls.Control_ID := 2;
   CTL_TIER_SYSTEM   : constant CuBit.UI.Controls.Control_ID := 3;
   CTL_HERO_ACTION   : constant CuBit.UI.Controls.Control_ID := 4;
   CTL_CARD_HWKEY    : constant CuBit.UI.Controls.Control_ID := 5;
   CTL_CARD_TOTP     : constant CuBit.UI.Controls.Control_ID := 6;
   CTL_CARD_RECOVERY : constant CuBit.UI.Controls.Control_ID := 7;
   CTL_VIEW_DETAILS  : constant CuBit.UI.Controls.Control_ID := 8;
   CTL_STORE_SECRET   : constant CuBit.UI.Controls.Control_ID := 9;
   CTL_REFRESH        : constant CuBit.UI.Controls.Control_ID := 10;
   CTL_SCROLL_RULES   : constant CuBit.UI.Controls.Control_ID := 12;
   CTL_SCROLL_ENTRIES : constant CuBit.UI.Controls.Control_ID := 13;
   CTL_BACKUP_EXPORT  : constant CuBit.UI.Controls.Control_ID := 14;
   CTL_BACKUP_IMPORT  : constant CuBit.UI.Controls.Control_ID := 15;
   CTL_ENROLL_TIER_DM : constant CuBit.UI.Controls.Control_ID := 16;
   CTL_ENROLL_TIER_VL : constant CuBit.UI.Controls.Control_ID := 17;
   CTL_REVEAL_COPY    : constant CuBit.UI.Controls.Control_ID := 18;
   CTL_CARD_TPM_SEAL  : constant CuBit.UI.Controls.Control_ID := 19;

   --  Modal controls.
   CTL_MODAL_FIELD1      : constant CuBit.UI.Controls.Control_ID := 20;
   CTL_MODAL_FIELD2      : constant CuBit.UI.Controls.Control_ID := 21;
   CTL_MODAL_FACTOR_PASS : constant CuBit.UI.Controls.Control_ID := 22;
   CTL_MODAL_FACTOR_REC  : constant CuBit.UI.Controls.Control_ID := 23;
   CTL_MODAL_SUBMIT      : constant CuBit.UI.Controls.Control_ID := 24;
   CTL_MODAL_CANCEL      : constant CuBit.UI.Controls.Control_ID := 25;
   CTL_QR_TOGGLE_SEED    : constant CuBit.UI.Controls.Control_ID := 26;
   MODAL_QR_BOX_ID       : constant B.Widget_Id := 27;
   MODAL_TOTP_BAR_ID     : constant B.Widget_Id := 28;
   CTL_MODAL_FACTOR_HW   : constant CuBit.UI.Controls.Control_ID := 29;
   CTL_MODAL_FACTOR_TPM  : constant CuBit.UI.Controls.Control_ID := 30;
   CTL_WIZ_METH_PASS     : constant CuBit.UI.Controls.Control_ID := 31;
   CTL_WIZ_METH_HW       : constant CuBit.UI.Controls.Control_ID := 32;
   CTL_WIZ_BACK          : constant CuBit.UI.Controls.Control_ID := 33;
   CTL_WIZ_SKIP          : constant CuBit.UI.Controls.Control_ID := 34;
   MODAL_WIZ_ICON_ID     : constant B.Widget_Id := 35;
   MODAL_WIZ_PASS_ICO_ID : constant B.Widget_Id := 36;
   MODAL_WIZ_HW_ICO_ID   : constant B.Widget_Id := 37;
   MODAL_INFO_ID         : constant B.Widget_Id := 38;
   MODAL_INFO3_ID        : constant B.Widget_Id := 40;
   Modal_Tree            : B.Tree (Capacity => 96, Text_Capacity => 2_560);
   MENU_ID_BASE          : constant Menus.ID_Base := 500; -- reserves 500..572

   --  Menu command IDs (0 = no action).
   CMD_UNLOCK_LOCK    : constant Natural := 1;
   CMD_SAVE_SECRET    : constant Natural := 2;
   CMD_SECURITY_KEY   : constant Natural := 3;
   CMD_AUTHENTICATOR  : constant Natural := 4;
   CMD_BACKUP_KEY     : constant Natural := 5;
   CMD_REFRESH        : constant Natural := 6;
   CMD_CLOSE_APP      : constant Natural := 7;
   CMD_TIER_VAULT     : constant Natural := 10;
   CMD_TIER_DOMAIN    : constant Natural := 11;
   CMD_TIER_SYSTEM    : constant Natural := 12;
   CMD_VIEW_DETAILS   : constant Natural := 13;

   M_VAULT_LBL        : aliased constant String := "Vault";
   M_VIEW_LBL         : aliased constant String := "View";
   MI_CREATE_LBL      : aliased constant String := "Create Vault...";
   MI_UNLOCK_LBL      : aliased constant String := "Unlock Vault...";
   MI_LOCK_LBL        : aliased constant String := "Lock Vault";
   MI_SAVE_LBL        : aliased constant String := "Add Secret...";
   MI_HWKEY_LBL       : aliased constant String := "Add Security Key...";
   MI_TOTP_LBL        : aliased constant String := "Pair Authenticator...";
   MI_BACKUP_LBL      : aliased constant String := "Create Recovery Key...";
   MI_REFRESH_LBL     : aliased constant String := "Refresh";
   MI_CLOSE_LBL       : aliased constant String := "Close";
   MI_PERSONAL_LBL    : aliased constant String := "Personal Vault";
   MI_ROOM_LBL        : aliased constant String := "Zone Vault";
   MI_SYSTEM_LBL      : aliased constant String := "System Vault";
   MI_DETAILS_LBL     : aliased constant String := "Technical Details...";

   --  Per-secret row action controls (up to 64 rows each).
   CTL_REVOKE_FIRST  : constant CuBit.UI.Controls.Control_ID := 100; -- 100..163
   CTL_FORGET_FIRST  : constant CuBit.UI.Controls.Control_ID := 200; -- 200..263
   CTL_REVEAL_FIRST  : constant CuBit.UI.Controls.Control_ID := 300; -- 300..363
   CTL_COPY_FIRST    : constant CuBit.UI.Controls.Control_ID := 400; -- 400..463
   CTL_TABLE_BASE    : constant Tables.Column_ID_Base := 600;        -- 600..615
   CTL_ZONES_BASE    : constant Tables.Column_ID_Base := 620;        -- 620..635

   --  Distinct control IDs for CuBit.UI.Context_Help.Button bubbles.
   CTL_HELP_WIZ_VAULT : constant CuBit.UI.Controls.Control_ID := 700;
   CTL_HELP_WIZ_PASS  : constant CuBit.UI.Controls.Control_ID := 701;
   CTL_HELP_WIZ_HW    : constant CuBit.UI.Controls.Control_ID := 702;
   CTL_HELP_HWKEY     : constant CuBit.UI.Controls.Control_ID := 703;
   CTL_HELP_AUTH      : constant CuBit.UI.Controls.Control_ID := 704;
   CTL_HELP_REC       : constant CuBit.UI.Controls.Control_ID := 705;
   CTL_HELP_TPM       : constant CuBit.UI.Controls.Control_ID := 706;
   CTL_HELP_BKP       : constant CuBit.UI.Controls.Control_ID := 707;
   CTL_HELP_PIN       : constant CuBit.UI.Controls.Control_ID := 708;

   type Modal_Mode is
     (No_Modal, Create_Wizard_Modal, Unlock_Modal, Store_Modal, Recovery_Modal, QR_Modal,
      Details_Modal, Forget_Confirm_Modal, Step_Up_Modal, Reveal_Modal, Backup_Pass_Modal,
      Enroll_Modal, HW_PIN_Modal);

   type Wizard_Step is
     (Wiz_Choose_Method, Wiz_Credentials, Wiz_Recovery_Offer, Wiz_Recovery_Show);

   type Wizard_Method is (Wiz_Passphrase, Wiz_HW_Key);

   Wiz_Step   : Wizard_Step   := Wiz_Choose_Method;
   Wiz_Method : Wizard_Method := Wiz_Passphrase;

   type Step_Up_Action is (SU_None, SU_Reveal, SU_Copy, SU_Export_Backup, SU_Import_Backup);

   Pending_Forget_Name : String (1 .. M.Max_Name_Len) := [others => ' '];
   Pending_Forget_Len  : Natural range 0 .. M.Max_Name_Len := 0;

   --  SEC-029.3: 3-Tab state, Step-Up gate, 15 s Reveal buffer, Scoped Backup
   --  File_Dialogs state, and COMP-001 com.cubit-os.secrets.enroll@1 sheet state.
   Active_Tab          : M.Main_Tab := M.Tab_Secrets;
   Tab_Strip_Rect      : CuBit.UI.Rect := (0, 0, 0, 0);
   Tab_Hover           : Natural range 0 .. 3 := 0;

   Pending_SU_Action   : Step_Up_Action := SU_None;
   Pending_SU_Name     : String (1 .. M.Max_Name_Len) := [others => ' '];
   Pending_SU_Len      : Natural range 0 .. M.Max_Name_Len := 0;
   Step_Up_Until_Ms    : Unsigned_64 := 0;

   Revealed_Name       : String (1 .. M.Max_Name_Len) := [others => ' '];
   Revealed_Name_Len   : Natural range 0 .. M.Max_Name_Len := 0;
   Revealed_Value      : String (1 .. 256) := [others => ' '];
   Revealed_Val_Len    : Natural range 0 .. 256 := 0;
   Reveal_Hide_At_Ms   : Unsigned_64 := 0;

   --  Scoped CBVT v2 Backup / Restore dialog state (@home/Recovery/ & @usb:0/).
   Backup_Dialog       : FD.Dialog_State;
   Backup_Is_Export    : Boolean := True;
   Backup_Dir_Place    : Natural range 1 .. 2 := 1;
   Backup_Path_Buf     : String (1 .. 192) := [others => ' '];
   Backup_Path_Len     : Natural range 0 .. 192 := 0;
   Backup_Loan         : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Backup_Loan_Ready   : Boolean := False;

   --  Trusted Enrollment Sheet (com.cubit-os.secrets.enroll@1) state.
   Enroll_Active       : Boolean := False;
   Enroll_Reply        : H.Reply := H.No_Reply;
   Enroll_Holder       : String (1 .. 64) := [others => ' '];
   Enroll_Holder_Len   : Natural range 0 .. 64 := 0;
   Enroll_Secret_Name  : String (1 .. 64) := [others => ' '];
   Enroll_Name_Len     : Natural range 0 .. 64 := 0;
   Enroll_Purpose      : String (1 .. 64) := [others => ' '];
   Enroll_Purpose_Len  : Natural range 0 .. 64 := 0;
   subtype Enroll_Target_Line is String (1 .. 96);
   type Enroll_Target_Lines is array (1 .. 4) of Enroll_Target_Line;
   type Enroll_Target_Lens  is array (1 .. 4) of Natural range 0 .. 96;

   Enroll_Target_Count : Natural range 0 .. 4 := 0;
   Enroll_Targets_Raw  : array (0 .. 4 * 72 - 1) of Unsigned_8 := [others => 0];
   Enroll_Target_Row   : Enroll_Target_Lines := [others => [others => ' ']];
   Enroll_Target_RLen  : Enroll_Target_Lens  := [others => 0];
   Enroll_Tier         : M.Tier_Id := M.Tier_Domain;

   type Unlock_Factor_Mode is (Factor_Passphrase, Factor_Recovery_HKDF, Factor_HW_Key, Factor_TPM);
   Pending_HW_Factor : Unsigned_64 := SP.HW_Factor_PIV_ECDH;

   Win      : CuBit.UI.App.Window;
   UI       : CuBit.UI.State.UI_State;
   Controls    : CuBit.UI.Controls.Control_Map;
   Menu_St     : Menus.Menu_State;
   Tip_Tbl     : aliased Tips.Tip_Table;
   Tip_St      : Tips.Tooltip;
   Help_Art    : CH.Cache;
   Help_Dialog : MD.Dialog;

   Secrets_Cols : Tables.Column_Layout :=
     (Count        => 5,
      Width        => [1 => 165, 2 => 142, 3 => 82, 4 => 110, 5 => 160, others => 96],
      Minimum      => [1 => 90,  2 => 84,  3 => 74, 4 => 72,  5 => 156, others => 32],
      Flexible     => 4,
      Sortable     => False,
      Sort_Column  => 0,
      Order        => Tables.Ascending,
      Cell_Padding => 8);

   function Secrets_Col_Title (Col : Tables.Column_Index) return String is
     (case Col is
         when 1      => "Item",
         when 2      => "App",
         when 3      => "Enabled",
         when 4      => "Servers",
         when 5      => "Actions",
         when others => "");

   procedure Draw_Secrets_Header is new Tables.Columns_Header (Title => Secrets_Col_Title);

   Zones_Cols : Tables.Column_Layout :=
     (Count        => 2,
      Width        => [1 => 170, 2 => 260, others => 96],
      Minimum      => [1 => 90,  2 => 140, others => 32],
      Flexible     => 2,
      Sortable     => False,
      Sort_Column  => 0,
      Order        => Tables.Ascending,
      Cell_Padding => 8);

   function Zones_Col_Title (Col : Tables.Column_Index) return String is
     (case Col is
         when 1      => "Zone",
         when 2      => "Unlock Requirement",
         when others => "");

   procedure Draw_Zones_Header is new Tables.Columns_Header (Title => Zones_Col_Title);

   Rules_Top      : Natural := 0;
   Entries_Top    : Natural := 0;

   --  Capabilities obtained from Startup.
   Has_Secrets      : Boolean := False;
   Has_HWKey        : Boolean := False;
   Has_Clock        : Boolean := False;
   Has_FS           : Boolean := False;
   Has_Procmgr      : Boolean := False;
   Secrets_Endpoint : H.Endpoint := H.No_Endpoint;
   HWKey_Endpoint   : H.Endpoint := H.No_Endpoint;
   Clock_Endpoint   : H.Endpoint := H.No_Endpoint;
   FS_Endpoint      : H.Endpoint := H.No_Endpoint;
   Procmgr_Endpoint : H.Endpoint := H.No_Endpoint;

   --  Reusable 4 KiB memory loan buffer for IPC.
   Loan_Buf   : CuBit.Memory_Loans.Buffer;
   Loan_Ready : Boolean := False;

   --  Live 3-tier Vault state & write-only secret metadata.
   --  SEC-029.1/3: routine app credentials default to Tier_Domain; Tier_Vault
   --  Safe Deposit Box is one click away in the sidebar.
   Active_Tier : M.Tier_Id := M.Tier_Domain;
   Tiers       : M.Tier_Summary_Array := [others => <>];
   Entries     : M.Secret_Entry_Array := [others => <>];
   Entry_Count : M.Entry_Count := 0;

   --  Live hardware key telemetry from hwkey.svc Op_Status.
   HW_Online     : Boolean := False;
   HW_CCID       : Boolean := False;
   HW_PIV_Ready  : Boolean := False;
   HW_FIDO2      : Boolean := False;
   HW_TOTP_Ready : Boolean := False;

   --  Live Authenticator (TOTP-SHA256 + ISO 18004 Version 6-L QR) state.
   TOTP_Active     : Boolean := False;
   TOTP_Secret     : Auth_TOTP.Byte_Array (1 .. 20) := [others => 0];
   TOTP_Code_Now   : Unsigned_32 := 0;
   TOTP_Secs_Left  : Natural range 0 .. 30 := 30;
   TOTP_QR_Matrix  : Auth_QR.Module_Matrix := Auth_QR.Empty_Matrix;
   TOTP_QR_OK      : Boolean := False;
   TOTP_Base32_Buf : Auth_TOTP.Base32_String := [others => ' '];
   TOTP_Base32_Len : Auth_TOTP.Base32_Length := 0;
   QR_Show_Manual  : Boolean := False;

   --  Config-driven Room Lock Rules (zero hardcoded zones).
   Rooms       : M.Room_Rule_Array := [others => <>];
   Room_Count  : M.Room_Count := 0;
   Policy_Text : String (1 .. 36) := [others => ' '];
   Policy_Len  : Natural range 0 .. 36 := 0;

   --  Modal & input state (zeroized immediately after IPC).
   Active_Modal           : Modal_Mode := No_Modal;
   Unlock_Mode            : Unlock_Factor_Mode := Factor_Passphrase;
   Focus_Field            : Positive range 1 .. 2 := 1;
   Swallow_Next_Text      : Boolean := False;
   Name_Input             : Name_Edits.Edit_State;
   Secret_Input           : Secret_Edits.Edit_State;
   Confirm_Input          : Secret_Edits.Edit_State;
   Modal_Error_Buf        : String (1 .. 140) := [others => ' '];
   Modal_Error_Len        : Natural range 0 .. 140 := 0;
   Recovery_Key           : M.Recovery_Bytes := [others => 0];
   Recovery_Line1         : M.Recovery_Line := [others => ' '];
   Recovery_Line2         : M.Recovery_Line := [others => ' '];
   Recovery_Slot_Enrolled : Boolean := False;

   --  Shared CVIF stock icon catalog (rasterized once and cached across frames)
   --  plus persistent Icon_Objects for Icons.Icon_Button action controls.
   Icon_Cat        : aliased Art.Context (16);
   Ico_Btn_Trash   : Icons.Icon_Object (Max_Edge => 20);
   Ico_Btn_Copy    : Icons.Icon_Object (Max_Edge => 20);
   Ico_Btn_Eye     : Icons.Icon_Object (Max_Edge => 20);
   Ico_Btn_Eye_Off : Icons.Icon_Object (Max_Edge => 20);
   Ico_Btn_Save    : Icons.Icon_Object (Max_Edge => 20);
   Ico_Btn_Backup  : Icons.Icon_Object (Max_Edge => 20);
   Ico_Btn_Lock    : Icons.Icon_Object (Max_Edge => 20);
   Ico_Btn_Unlock  : Icons.Icon_Object (Max_Edge => 20);
   Ico_Btn_Create  : Icons.Icon_Object (Max_Edge => 20);
   Ico_Btn_QR      : Icons.Icon_Object (Max_Edge => 20);
   Trash_Icon_OK   : Boolean := False;
   Copy_Icon_OK    : Boolean := False;
   Eye_Icon_OK     : Boolean := False;
   Eye_Off_Icon_OK : Boolean := False;
   Save_Icon_OK    : Boolean := False;
   Backup_Icon_OK  : Boolean := False;
   Lock_Icon_OK    : Boolean := False;
   Unlock_Icon_OK  : Boolean := False;
   Create_Icon_OK  : Boolean := False;
   QR_Icon_OK      : Boolean := False;

   --  Status bar feedback & polling.
   Status_Buf   : String (1 .. 140) := [others => ' '];
   Status_Len   : Natural range 0 .. 140 := 0;
   Next_Poll_Ms : Unsigned_64 := 0;

   function "+" (K : Keys.Key) return Keys.Chord is
     ((Pressed => K, Modifiers => Keys.NO_MODIFIERS));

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

   procedure Clear_Modal_Error is
   begin
      Modal_Error_Buf := [others => ' '];
      Modal_Error_Len := 0;
   end Clear_Modal_Error;

   procedure Set_Modal_Error (Text : String) is
   begin
      Copy_Text (Modal_Error_Buf, Modal_Error_Len, Text);
      Set_Status (Text);
   end Set_Modal_Error;

   function Is_Fresh_Setup (Info : M.Tier_Summary) return Boolean is
     (Info.Queried
      and then not Info.Denied
      and then Info.Locked
      and then not Info.Persistence_Enabled
      and then Info.Slot_Mask = 0
      and then Info.Generation = 0
      and then not Info.Vault_Missing_Tamper);

   function Status_Text return String is
     (if Status_Len > 0 then Status_Buf (1 .. Status_Len) else "Ready");

   procedure Set_Policy_Badge (Text : String) is
   begin
      Copy_Text (Policy_Text, Policy_Len, Text);
   end Set_Policy_Badge;

   function Tier_Wire (T : M.Tier_Id) return Unsigned_64 is
     (case T is
         when M.Tier_System => SP.Tier_System,
         when M.Tier_Domain => SP.Tier_Domain,
         when M.Tier_Vault  => SP.Tier_Vault);

   function Tier_Title (T : M.Tier_Id) return String is
     (case T is
         when M.Tier_Vault  => "Personal Vault",
         when M.Tier_Domain => "Zone Vault",
         when M.Tier_System => "System Vault");

   function Has_Passphrase_Factor (Info : M.Tier_Summary) return Boolean is
     (Info.Slot_Mask = 0 or else M.Has_Slot (Info.Slot_Mask, M.Slot_Bit_Passphrase));

   function Has_HW_Factor (Info : M.Tier_Summary) return Boolean is
     (Info.FIDO2_Enrolled or else Info.PIV_ECDH_Enrolled
      or else M.Has_Slot (Info.Slot_Mask, M.Slot_Bit_Hardware_Key));

   function Has_Recovery_Factor (Info : M.Tier_Summary) return Boolean is
     (M.Has_Slot (Info.Slot_Mask, M.Slot_Bit_Recovery_Key));

   function Enrolled_Factor_Count (Info : M.Tier_Summary; Include_TPM : Boolean := True) return Natural is
      N : Natural := 0;
   begin
      if Has_Passphrase_Factor (Info) then N := N + 1; end if;
      if Has_HW_Factor (Info)         then N := N + 1; end if;
      if Has_Recovery_Factor (Info)   then N := N + 1; end if;
      if Include_TPM and then Info.TPM_Sealed then N := N + 1; end if;
      return N;
   end Enrolled_Factor_Count;

   function Default_Unlock_Mode (Info : M.Tier_Summary; Allow_TPM : Boolean := True) return Unlock_Factor_Mode is
      HW_Connected : constant Boolean := HW_Online and then (HW_CCID or else HW_FIDO2);
   begin
      if Has_HW_Factor (Info) and then (not Has_Passphrase_Factor (Info) or else HW_Connected) then
         return Factor_HW_Key;
      elsif Has_Passphrase_Factor (Info) then
         return Factor_Passphrase;
      elsif Has_HW_Factor (Info) then
         return Factor_HW_Key;
      elsif Has_Recovery_Factor (Info) then
         return Factor_Recovery_HKDF;
      elsif Allow_TPM and then Info.TPM_Sealed then
         return Factor_TPM;
      else
         return Factor_Passphrase;
      end if;
   end Default_Unlock_Mode;

   function Tier_Tech_Name (T : M.Tier_Id) return String is
     (case T is
         when M.Tier_Vault  => "Tier_Vault",
         when M.Tier_Domain => "Tier_Domain",
         when M.Tier_System => "Tier_System");

   procedure Wipe_Secret_Input is
      Dummy : Boolean;
   begin
      Secret_Edits.Wipe (Secret_Input);
      Secret_Edits.Initialize (Secret_Input, "", Dummy, Kind => Secret_Edits.Sensitive);
      Secret_Edits.Wipe (Confirm_Input);
      Secret_Edits.Initialize (Confirm_Input, "", Dummy, Kind => Secret_Edits.Sensitive);
   end Wipe_Secret_Input;

   procedure Wipe_Loan_Page is
   begin
      if Loan_Ready then
         CuBit.Secure_Zero.Wipe_Span (Loan_Buf.Base, 4_096);
      end if;
   end Wipe_Loan_Page;

   procedure Wipe_Backup_Loan is
   begin
      if Backup_Loan_Ready then
         CuBit.Secure_Zero.Wipe_Span (Backup_Loan.Base, SP.Backup_Loan_Bytes);
      end if;
   end Wipe_Backup_Loan;

   procedure Wipe_Revealed_Secret is
   begin
      CuBit.Secure_Zero.Wipe_String (Revealed_Value);
      Revealed_Val_Len  := 0;
      Revealed_Name     := [others => ' '];
      Revealed_Name_Len := 0;
      Reveal_Hide_At_Ms := 0;
   end Wipe_Revealed_Secret;

   procedure Wipe_Recovery_Buffer is
   begin
      CuBit.Secure_Zero.Wipe_Span (Recovery_Key'Address, Recovery_Key'Length);
      CuBit.Secure_Zero.Wipe_String (Recovery_Line1);
      CuBit.Secure_Zero.Wipe_String (Recovery_Line2);
      Recovery_Slot_Enrolled := False;
   end Wipe_Recovery_Buffer;

   function Refusal_Message (Code : Unsigned_64) return String is
   begin
      for R in SP.Refusal loop
         if Unsigned_64 (SP.Refusal'Enum_Rep (R)) = Code then
            case R is
               when SP.Auth_Failed         => return "incorrect passphrase or PIN";
               when SP.Vault_Locked        => return "vault is locked";
               when SP.Rate_Limited        => return "too many attempts - please wait a moment";
               when SP.Not_Granted         => return "not permitted in this zone";
               when SP.Tier_Denied         => return "this vault is not available in this zone";
               when SP.Anti_Lockout_Denied => return "cannot remove your only unlock method";
               when SP.Bad_Name            => return "use lowercase letters, numbers, '-' or '/'";
               when SP.Bad_Value           => return "enter a value between 1 and 256 characters";
               when SP.Full                => return "vault is full";
               when SP.Slot_Full           => return "maximum unlock methods already added";
               when SP.Storage_Failed      => return "could not save to disk";
               when others                 => return SP.Name (R);
            end case;
         end if;
      end loop;
      return "error #" & M.Format_Natural (Natural (Code mod 10_000));
   end Refusal_Message;

   ---------------------------------------------------------------------------
   --  1. Config-Driven Room Locks (`trust.zone.*` & `trust.policy`)
   ---------------------------------------------------------------------------
   procedure Load_Room_Lock_Rules is
      function Auth_Code_Of (A : TZ.Zone_Auth_Value) return Unsigned_8 is
        (case A is
            when TZ.None          => 0,
            when TZ.Password      => 1,
            when TZ.Hardware_Key  => 2,
            when TZ.Federated_MFA => 3);

      function Net_Code_Of (N : TZ.Zone_Network_Value) return Unsigned_8 is
        (case N is
            when TZ.None       => 0,
            when TZ.Public_Web => 1,
            when TZ.Standard   => 2);

      procedure Visit_Zone (Member : String) is
         R : constant Startup.Settings.Trust_Zone.Reading := Startup.Settings.Trust_Zone.Read (Member);
      begin
         if Room_Count = M.Max_Rooms or else R.Kind /= CuBit.Settings.Present or else R.Item.template then return; end if;
         declare
            Cfg : TZ.Trust_Zone_Value renames R.Item;
            Lbl : constant String := CR.Image (Cfg.label);
         begin
            if Lbl'Length = 0 then return; end if;
            Room_Count := Room_Count + 1;
            Rooms (Room_Count) :=
              (Accent_RGB   => Shift_Left (Unsigned_32 (Cfg.color.red), 16)
                               or Shift_Left (Unsigned_32 (Cfg.color.green), 8) or Unsigned_32 (Cfg.color.blue),
               Auth_Code    => Auth_Code_Of (Cfg.unlock.auth),
               Network_Code => Net_Code_Of (Cfg.network.profile),
               Shielded     => Cfg.shielded, Ephemeral => Cfg.storage.ephemeral,
               Presence     => Cfg.unlock.presence, Confirm => Cfg.unlock.confirm, others => <>);
            Copy_Text (Rooms (Room_Count).Label, Rooms (Room_Count).Label_Len, Lbl);
         end;
      end Visit_Zone;

      procedure Scan_Zones is new Startup.Settings.Trust_Zone.For_Each (Visit_Zone);
      Pol_R        : constant Startup.Settings.Trust_Policy.Reading :=
        Startup.Settings.Trust_Policy.Read;
      Scan_Outcome : CuBit.Settings.Outcome;
   begin
      Room_Count := 0;
      Set_Policy_Badge ("Admin: Default");
      if Pol_R.Kind = CuBit.Settings.Present then
         case Pol_R.Item.admin_min_auth is
            when TP.Password      => Set_Policy_Badge ("Admin: Passphrase");
            when TP.Hardware_Key  => Set_Policy_Badge ("Admin: Security Key");
            when TP.Federated_MFA => Set_Policy_Badge ("Admin: Company SSO");
         end case;
      end if;
      Scan_Zones (Scan_Outcome);
      pragma Unreferenced (Scan_Outcome);
   end Load_Room_Lock_Rules;

   ---------------------------------------------------------------------------
   --  2. Live Queries (secrets.svc, hwkey.svc, clock.svc / TOTP)
   ---------------------------------------------------------------------------
   procedure Call_Secrets
     (Op         : Unsigned_32;
      W0, W1, W2, W3 : Unsigned_64 := 0;
      Use_Loan   : Boolean := False;
      Timeout_Ms : Unsigned_64 := 2_000;
      Msg        : out Message;
      Tag        : out MessageTag)
   is
      Found_Op : Boolean := False;
      Op_K     : FCS.Op_Kind := FCS.Op_Kind'First;
      Reply_W  : MessageWords := [others => 0];
      Res      : SC.Call_Outcome;
   begin
      Msg := NULL_MESSAGE;
      Msg.tag := (label => Op, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => W0, 1 => W1, 2 => W2, 3 => W3];
      Tag := NULL_TAG;
      FCS.Lookup_Op (F.Operation_Label (Op), Found_Op, Op_K);
      if not Found_Op then
         return;
      end if;
      if Use_Loan then
         SC.Call_Contract
           (Target      => Secrets_Endpoint,
            Op          => Op_K,
            Words       => Msg.words,
            Word_Count  => 4,
            Loan        => Loan_Buf,
            Reply_Words => Reply_W,
            Outcome     => Res,
            Deadline_Ms => F.Milliseconds (Timeout_Ms),
            Wipe_After  => False);
      else
         SC.Call_Contract_No_Loan
           (Target      => Secrets_Endpoint,
            Op          => Op_K,
            Words       => Msg.words,
            Word_Count  => 4,
            Reply_Words => Reply_W,
            Outcome     => Res,
            Deadline_Ms => F.Milliseconds (Timeout_Ms));
      end if;
      Msg.words := Reply_W;
      case Res.Kind is
         when SC.Done =>
            Tag := (label => SP.Reply_OK, length => 4, protocol => 0, ipc => <>, reserved => 0);
         when SC.Protocol_Refused =>
            Tag := (label => SP.Reply_Error, length => 1, protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := Unsigned_64 (SP.Refusal'Enum_Rep (Res.Refusal));
         when SC.Service_Unavailable | SC.Timed_Out | SC.Loan_Failed =>
            Tag := NULL_TAG;
      end case;
   end Call_Secrets;

   procedure Query_Tier_Info (T : M.Tier_Id) is
      Msg : Message;
      Tag : MessageTag;
      S   : M.Tier_Summary := (others => <>);
   begin
      if not Has_Secrets then
         Tiers (T) := S;
         return;
      end if;
      Call_Secrets (SP.Vault_Info_Operation, Tier_Wire (T), Timeout_Ms => 1_000, Msg => Msg, Tag => Tag);
      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         S.Queried             := True;
         S.Persistence_Enabled := (Msg.words (0) and SP.Info_Flag_Persistence) /= 0;
         S.Locked              := (Msg.words (0) and SP.Info_Flag_Locked) /= 0;
         S.Hardware_Only       := (Msg.words (0) and SP.Info_Flag_Hardware_Only) /= 0;
         S.TPM_Anti_Rollback    := (Msg.words (0) and SP.Info_Flag_TPM_Anti_Rollback) /= 0;
         S.TPM_Sealed           := (Msg.words (0) and SP.Info_Flag_TPM_Sealed) /= 0;
         S.PCR_Policy_Bound     := (Msg.words (0) and SP.Info_Flag_PCR_Policy_Bound) /= 0;
         S.Vault_Missing_Tamper := (Msg.words (0) and SP.Info_Flag_Vault_Missing_Tamper) /= 0;
         S.IOMMU_Active         := (Msg.words (0) and SP.Info_Flag_IOMMU_Active) /= 0;
         S.FIDO2_Enrolled       := (Msg.words (0) and SP.Info_Flag_FIDO2_Enrolled) /= 0;
         S.PIV_ECDH_Enrolled    := (Msg.words (0) and SP.Info_Flag_PIV_ECDH_Enrolled) /= 0;
         S.Slot_Mask           := Unsigned_32 (Msg.words (1) and 16#FFFFFFFF#);
         S.Generation          := Msg.words (2);
         S.Total_Failures      := Msg.words (3);
      elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
        and then Msg.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Tier_Denied))
      then
         S.Queried := True;
         S.Denied  := True;
         S.Locked  := True;
      end if;
      Tiers (T) := S;
   end Query_Tier_Info;

   procedure Refresh_Metadata_List is
      Msg : Message;
      Tag : MessageTag;
   begin
      Entries := [others => <>];
      Entry_Count := 0;
      if not Has_Secrets or else not Loan_Ready
        or else Tiers (Active_Tier).Denied or else Tiers (Active_Tier).Locked
      then
         return;
      end if;
      Wipe_Loan_Page;
      Call_Secrets (SP.List_Metadata_Operation, Tier_Wire (Active_Tier),
                    Use_Loan => True, Timeout_Ms => 1_500, Msg => Msg, Tag => Tag);
      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         declare
            Page : M.Byte_Page with Import, Address => Loan_Buf.Base;
            OK   : Boolean;
         begin
            M.Decode_Metadata_Page
              (Page, Natural'Min (Natural (Msg.words (1)), 4_096), Entries, Entry_Count, OK);
            if not OK then
               Entry_Count := 0;
            end if;
         end;
      end if;
      Wipe_Loan_Page;
   end Refresh_Metadata_List;

   procedure Refresh_HWKey is
      Flags, Gen, Auth_Info, Removals : Unsigned_64 := 0;
      Outcome : HWC.Call_Outcome;
   begin
      if not Has_HWKey then
         HW_Online := False;
         return;
      end if;
      HWC.Get_Status
        (Target      => HWKey_Endpoint,
         Flags       => Flags,
         Generation  => Gen,
         Auth_Info   => Auth_Info,
         Removals    => Removals,
         Outcome     => Outcome,
         Deadline_Ms => 200);
      pragma Unreferenced (Gen, Auth_Info, Removals);
      if HWC.Succeeded (Outcome) then
         HW_Online     := True;
         HW_CCID       := (Flags and HWP.Flag_CCID_Present) /= 0;
         HW_PIV_Ready  := (Flags and HWP.Flag_PIV_Ready) /= 0;
         HW_FIDO2      := (Flags and HWP.Flag_FIDO2_Present) /= 0;
         HW_TOTP_Ready := (Flags and HWP.Flag_TOTP_Ready) /= 0;
      else
         HW_Online := False;
      end if;
   end Refresh_HWKey;

   function Current_Unix_Seconds return Unsigned_64 is
      Snap : CuBit.Clocks.Snapshot;
      OK   : Boolean := False;
   begin
      if Has_Clock then
         CuBit.Clocks.Read (Clock_Endpoint, 100, Snap, OK);
         if OK and then CuBit.Clocks.Is_Valid_Wall_Time (Snap.Quality) then
            return Snap.UTC_Seconds;
         end if;
      end if;
      return 1_765_000_000 + (CuBit.Monotonic.Milliseconds / 1_000);
   end Current_Unix_Seconds;

   procedure Refresh_TOTP_Code is
      Now_Sec : Unsigned_64;
      Step    : Auth_TOTP.TOTP_Step;
      Code    : Auth_TOTP.TOTP_Code;
   begin
      if not TOTP_Active then
         return;
      end if;
      Now_Sec := Current_Unix_Seconds;
      Step := Auth_TOTP.Step_Of (Auth_TOTP.Unix_Timestamp (Now_Sec));
      Code := Auth_TOTP.Compute_Code
        (Secret     => TOTP_Secret,
         Counter    => Step,
         Algorithm  => Auth_TOTP.TOTP_SHA256,
         Digits_Out => Auth_TOTP.Six_Digits);
      TOTP_Code_Now := Unsigned_32 (Code);
      TOTP_Secs_Left := 30 - Natural (Now_Sec mod 30);
   end Refresh_TOTP_Code;

   procedure Refresh_All is
   begin
      Query_Tier_Info (M.Tier_Vault);
      Query_Tier_Info (M.Tier_Domain);
      Query_Tier_Info (M.Tier_System);
      Refresh_Metadata_List;
      Refresh_HWKey;
      Refresh_TOTP_Code;
   end Refresh_All;

   ---------------------------------------------------------------------------
   --  3. Live Actions (Zeroized Immediately)
   ---------------------------------------------------------------------------
   procedure Wipe_TOTP_State is
   begin
      TOTP_Active := False;
      TOTP_Secret := [others => 0];
      TOTP_Code_Now := 0;
      TOTP_Secs_Left := 30;
      TOTP_QR_Matrix := Auth_QR.Empty_Matrix;
      TOTP_QR_OK := False;
      TOTP_Base32_Buf := [others => ' '];
      TOTP_Base32_Len := 0;
      QR_Show_Manual := False;
   end Wipe_TOTP_State;

   procedure Execute_Unlock_Vault is
      Fresh    : constant Boolean := Is_Fresh_Setup (Tiers (Active_Tier));
      Mat      : constant String := Secret_Edits.Content (Secret_Input);
      Mat_Len  : constant Natural := Mat'Length;
      Send_Len : Natural := Mat_Len;
      Rec_Key  : M.Recovery_Bytes := [others => 0];
      Rec_OK   : Boolean := False;
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
      KDF_W    : Unsigned_64;
      Slot_W   : Unsigned_64;
      Dline    : Unsigned_64;
   begin
      Clear_Modal_Error;
      if not Has_Secrets or else not Loan_Ready then
         Set_Modal_Error ("Vault is unavailable in this zone.");
         return;
      end if;
      if not Fresh and then Unlock_Mode = Factor_TPM then
         Call_Secrets
           (SP.Unlock_HW_Factor_Operation, Tier_Wire (Active_Tier), SP.HW_Factor_TPM2_Seal, 0, 0,
            Use_Loan => False, Timeout_Ms => 6_000, Msg => Msg, Tag => Tag);
         Wipe_Secret_Input;
         if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
            Active_Modal := No_Modal;
            Refresh_All;
            Set_Status (Tier_Title (Active_Tier) & " unlocked.");
         elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error then
            Refresh_All;
            Set_Modal_Error ("Could not unlock with this device: " & Refusal_Message (Msg.words (0)));
         else
            Set_Modal_Error ("Device unlock timed out.");
         end if;
         return;
      elsif not Fresh and then Unlock_Mode = Factor_HW_Key then
         if Mat_Len = 0 or else Mat_Len > 63 then
            Set_Modal_Error ("Enter your security key PIN first.");
            return;
         end if;
         Wipe_Loan_Page;
         declare
            Page : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
         begin
            Page (1 .. Mat_Len) := Mat;
         end;
         declare
            Factor_Code : constant Unsigned_64 :=
              (if Tiers (Active_Tier).FIDO2_Enrolled then SP.HW_Factor_FIDO2_HMAC
               else SP.HW_Factor_PIV_ECDH);
         begin
            Call_Secrets
              (SP.Unlock_HW_Factor_Operation, Tier_Wire (Active_Tier), Factor_Code,
               Unsigned_64 (Mat_Len), 0, Use_Loan => True, Timeout_Ms => 30_000,
               Msg => Msg, Tag => Tag);
         end;
         Wipe_Loan_Page;
         Wipe_Secret_Input;
         if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
            Active_Modal := No_Modal;
            Refresh_All;
            Set_Status (Tier_Title (Active_Tier) & " unlocked.");
         elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error then
            Refresh_All;
            Set_Modal_Error ("Could not unlock: " & Refusal_Message (Msg.words (0)));
         else
            Set_Modal_Error ("Security key timed out.");
         end if;
         return;
      end if;

      if Fresh then
         if Mat_Len < 8 then
            Set_Modal_Error ("Passphrase must be at least 8 characters.");
            Focus_Field := 1;
            return;
         end if;
         if Mat /= Secret_Edits.Content (Confirm_Input) then
            Set_Modal_Error ("Passphrases do not match.");
            Focus_Field := 2;
            Secret_Edits.Select_All (Confirm_Input);
            return;
         end if;
      elsif Mat_Len = 0 then
         Set_Modal_Error ((if Unlock_Mode = Factor_Recovery_HKDF
                           then "Enter your recovery key first."
                           else "Enter your passphrase first."));
         return;
      end if;

      Wipe_Loan_Page;
      if Fresh or else Unlock_Mode = Factor_Passphrase then
         declare
            Page : M.Byte_Page with Import, Address => Loan_Buf.Base;
         begin
            for I in 1 .. Mat_Len loop
               Page (I - 1) := Unsigned_8 (Character'Pos (Mat (Mat'First + I - 1)));
            end loop;
         end;
         Send_Len := Mat_Len;
         KDF_W  := SP.KDF_Mode_PBKDF2_SHA384;
         Slot_W := SP.Slot_Kind_Passphrase;
         Dline  := 20_000;
      else
         M.Parse_Recovery_Key (Mat, Rec_Key, Rec_OK);
         if not Rec_OK then
            Rec_Key := [others => 0];
            Set_Modal_Error ("Check your recovery key (64 hex characters, dashes optional).");
            return;
         end if;
         declare
            Page : M.Byte_Page with Import, Address => Loan_Buf.Base;
         begin
            for I in 0 .. 31 loop
               Page (I) := Rec_Key (I);
            end loop;
         end;
         Rec_Key := [others => 0];
         Send_Len := 32;
         KDF_W  := SP.KDF_Mode_HKDF_SHA384;
         Slot_W := SP.Slot_Kind_Recovery_Key;
         Dline  := 3_000;
      end if;

      Call_Secrets (SP.Unlock_Vault_Operation, Tier_Wire (Active_Tier), Slot_W, Unsigned_64 (Send_Len), KDF_W,
                    Use_Loan => True, Timeout_Ms => Dline, Msg => Msg, Tag => Tag);
      Wipe_Loan_Page;

      --  SEC-029.8: When unlocking or creating Personal Vault (Tier_Vault) on a
      --  system whose System Vault (Tier_System, carrying Wi-Fi secrets) is
      --  locked or not yet persisted on disk, seamlessly co-unlock / co-init
      --  Tier_System in one step before wiping input material.
      if Active_Tier = M.Tier_Vault
        and then Tag /= NULL_TAG and then Tag.label = SP.Reply_OK
        and then not Tiers (M.Tier_System).Denied
        and then ((Tiers (M.Tier_System).Locked and then not Fresh)
                  or else (not Tiers (M.Tier_System).Persistence_Enabled
                           and then Unlock_Mode = Factor_Passphrase))
      then
         declare
            Co_Msg : Message := NULL_MESSAGE;
            Co_Tag : MessageTag := NULL_TAG;
            Co_Rec : M.Recovery_Bytes := [others => 0];
            Co_OK  : Boolean := False;
            Ready  : Boolean := False;
         begin
            if Unlock_Mode = Factor_Passphrase then
               declare
                  Page : M.Byte_Page with Import, Address => Loan_Buf.Base;
               begin
                  for I in 1 .. Mat_Len loop
                     Page (I - 1) := Unsigned_8 (Character'Pos (Mat (Mat'First + I - 1)));
                  end loop;
               end;
               Ready := True;
            else
               M.Parse_Recovery_Key (Mat, Co_Rec, Co_OK);
               if Co_OK then
                  declare
                     Page : M.Byte_Page with Import, Address => Loan_Buf.Base;
                  begin
                     for I in 0 .. 31 loop
                        Page (I) := Co_Rec (I);
                     end loop;
                  end;
                  Ready := True;
               end if;
               Co_Rec := [others => 0];
            end if;
            if Ready then
               Call_Secrets
                 (SP.Unlock_Vault_Operation, SP.Tier_System, Slot_W,
                  Unsigned_64 (Send_Len), KDF_W,
                  Use_Loan => True, Timeout_Ms => Dline, Msg => Co_Msg, Tag => Co_Tag);
               Wipe_Loan_Page;
            end if;
         end;
      end if;

      Wipe_Secret_Input;

      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Clear_Modal_Error;
         Active_Modal := No_Modal;
         Refresh_All;
         CuBit.Log.Info
           ("secrets.app: " & (if Fresh then "created" else "unlocked") &
            " " & Tier_Tech_Name (Active_Tier));
         Set_Status
           (Tier_Title (Active_Tier) &
            (if Fresh then " created and unlocked." else " unlocked."));
      elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error then
         Refresh_All;
         Focus_Field := 1;
         CuBit.Log.Info
           ("secrets.app: " & (if Fresh then "create" else "unlock") &
            " refused (" & Refusal_Message (Msg.words (0)) & ")");
         Set_Modal_Error
           ((if Fresh then "Could not create vault: " else "Could not unlock: ") &
            Refusal_Message (Msg.words (0)));
      else
         Focus_Field := 1;
         Set_Modal_Error ((if Fresh then "Vault setup timed out." else "Unlock timed out."));
      end if;
   end Execute_Unlock_Vault;

   procedure Execute_Lock_Vault is
      Msg : Message;
      Tag : MessageTag;
   begin
      if not Has_Secrets then
         return;
      end if;
      Call_Secrets (SP.Lock_Vault_Operation, Tier_Wire (Active_Tier), Msg => Msg, Tag => Tag);
      Wipe_Recovery_Buffer;
      Wipe_TOTP_State;
      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Refresh_All;
         Set_Status (Tier_Title (Active_Tier) & " locked.");
      else
         Set_Status ("Could not lock vault.");
      end if;
   end Execute_Lock_Vault;

   procedure Execute_Store_Secret (Name_Str, Val_Str : String; Silent : Boolean := False) is
      NL  : constant Natural := Name_Str'Length;
      VL  : constant Natural := Val_Str'Length;
      Msg : Message;
      Tag : MessageTag;
   begin
      if not Has_Secrets or else not Loan_Ready then
         Set_Status ("Vault is unavailable.");
         return;
      end if;
      if not SP.Valid_Name (Name_Str) then
         Set_Status ("Use lowercase letters, numbers, '-' or '/' for the name.");
         return;
      end if;
      if not SP.Valid_Value (Val_Str) then
         Set_Status ("Secret value must be 1 to 256 characters.");
         return;
      end if;

      Wipe_Loan_Page;
      declare
         Page : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
      begin
         Page (1 .. NL) := Name_Str;
         Page (NL + 1 .. NL + VL) := Val_Str;
      end;

      Call_Secrets (SP.Store_Operation, Tier_Wire (Active_Tier), 0, Unsigned_64 (NL), Unsigned_64 (VL),
                    Use_Loan => True, Timeout_Ms => 3_000, Msg => Msg, Tag => Tag);
      Wipe_Loan_Page;

      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Refresh_All;
         if not Silent then Set_Status ("Saved '" & Name_Str & "'."); end if;
      elsif not Silent then
         Set_Status (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
                     then "Could not save: " & Refusal_Message (Msg.words (0))
                     else "Save timed out.");
      end if;
   end Execute_Store_Secret;

   procedure Execute_Row_Op
     (Op       : Unsigned_32;
      Name_Str : String;
      Verb     : String;
      Flag_W3  : Unsigned_64 := 0)
   is
      NL  : constant Natural := Name_Str'Length;
      Msg : Message;
      Tag : MessageTag;
   begin
      if not Has_Secrets or else not Loan_Ready or else NL not in 1 .. 64 then
         return;
      end if;
      Wipe_Loan_Page;
      declare
         Page : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
      begin
         Page (1 .. NL) := Name_Str;
      end;
      Call_Secrets (Op, Tier_Wire (Active_Tier), 0, Unsigned_64 (NL), Flag_W3,
                    Use_Loan => True, Msg => Msg, Tag => Tag);
      Wipe_Loan_Page;
      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Refresh_All;
         Set_Status (Verb & " '" & Name_Str & "'.");
      elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error then
         Set_Status ("Action refused: " & Refusal_Message (Msg.words (0)));
      end if;
   end Execute_Row_Op;

   ---------------------------------------------------------------------------
   --  SEC-029.3: Step-Up Authentication, Reveal (15s), Sensitive Copy (45s),
   --  Scoped Encrypted CBVT v2 Backup/Restore, and COMP-001 Enrollment Sheet
   ---------------------------------------------------------------------------
   function Backup_Place_Path (Place : Natural) return String is
     (if Place = 2 then "@usb:0/" else "@home/Recovery/");

   procedure Ensure_Backup_Loan (Ready : out Boolean) is
   begin
      if Backup_Loan_Ready then
         Ready := True;
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (SP.Backup_Loan_Pages, Backup_Loan, Backup_Loan_Ready);
      Ready := Backup_Loan_Ready;
   end Ensure_Backup_Loan;

   procedure Refresh_Backup_Dir (Place : Natural) is
      use type FSC.Outcome_Kind;
      Loc       : constant String := Backup_Place_Path (Place);
      Files     : CuBit.File_Selection.File_List;
      Dirs      : CuBit.File_Selection.File_List;
      New_Inode : Unsigned_64 := 0;
      Dir_Rep   : FS.Open_Directory_Reply;
      Out_K     : FSC.Outcome_Kind;
      Ign_Out   : FSC.Outcome_Kind;
   begin
      Backup_Dir_Place := (if Place = 2 then 2 else 1);
      if Has_FS and then Loan_Ready then
         --  Ensure @home/Recovery directory exists on first backup open.
         if Backup_Dir_Place = 1 then
            Wipe_Loan_Page;
            FSC.Mkdir
              (FS_Endpoint, "@home/Recovery", Loan_Buf, New_Inode, Out_K,
               Deadline_Ms => 1_500);
         end if;
         --  List files in the chosen scoped folder via Directory.Page.V2.
         Wipe_Loan_Page;
         FSC.Open_Directory
           (FS_Endpoint, Loc, Loan_Buf, Dir_Rep, Out_K, Deadline_Ms => 1_500);
         if Out_K = FSC.Done then
            declare
               package DP renames CuBit.Directory_Pages;
               Dir_H    : constant FS.Directory_Handle := Dir_Rep.Handle;
               Page_Buf : DP.Page;
               Valid    : Boolean := False;
               Count    : DP.Entry_Count := 0;
               Used     : DP.Used_Bytes := DP.Header_Bytes;
               Ended    : Boolean := False;
               Resume   : Unsigned_64 := 0;
               Stamp    : Unsigned_64 := 0;
               Off      : Natural := DP.Header_Bytes;
               Obj      : Unsigned_64;
               Kind     : Unsigned_8;
               Name_Off : Natural;
               N_Len    : DP.Name_Length;
               Next_Off : Natural;
               Row_OK   : Boolean;
               Added    : Boolean;
            begin
               Wipe_Loan_Page;
               FSC.Read_Directory_Page
                 (FS_Endpoint, Dir_H, Loan_Buf, Out_K, Deadline_Ms => 1_500);
               if Out_K = FSC.Done then
                  declare
                     Shared : constant DP.Page with Import, Address => Loan_Buf.Base;
                  begin
                     Page_Buf := Shared;
                  end;
                  DP.Check (Page_Buf, Valid, Count, Used, Ended, Resume, Stamp);
                  if Valid then
                     for K in 1 .. Count loop
                        pragma Unreferenced (K);
                        DP.Get_Entry_Meta (Page_Buf, Off, Used, Obj, Kind, Name_Off, N_Len, Next_Off, Row_OK);
                        exit when not Row_OK;
                        if Kind = DP.Kind_File and then N_Len in 1 .. 64 then
                           declare
                              Name_S : String (1 .. N_Len);
                           begin
                              for J in 1 .. N_Len loop
                                 Name_S (J) := Character'Val (Page_Buf (Name_Off + J - 1));
                              end loop;
                              CuBit.File_Selection.Append (Files, Name_S, Added);
                           end;
                        end if;
                        Off := Next_Off;
                     end loop;
                  end if;
               end if;
               FSC.Close_Directory (FS_Endpoint, Dir_H, Ign_Out, Deadline_Ms => 1_000);
            end;
         end if;
         Wipe_Loan_Page;
      end if;
      FD.Set_Directory
        (Backup_Dialog, Loc, Dirs, Files, Can_Go_Up => False, Active_Place => Backup_Dir_Place);
   end Refresh_Backup_Dir;

   procedure Open_Backup_File_Dialog (Is_Export : Boolean) is
      Places : FD.Place_List;
      Empty  : CuBit.File_Selection.File_List;
   begin
      if not Has_FS then
         Set_Status ("Filesystem access unavailable for vault backups.");
         return;
      end if;
      Backup_Is_Export := Is_Export;
      FD.Append_Place (Places, "Recovery (@home)");
      FD.Append_Place (Places, "USB Drive (@usb:0)");
      FD.Show
        (State          => Backup_Dialog,
         Mode           => (if Is_Export then FD.Save_File else FD.Open_File),
         Files          => Empty,
         Location       => Backup_Place_Path (1),
         Suggested_Name => (if Is_Export then "cubit-vault-backup.cbvt" else ""),
         Title          => (if Is_Export then "Export Vault Backup"
                            else "Restore Vault Backup"),
         Kind           => "Vault Backup",
         Empty          => "No backup files in this folder");
      FD.Set_Places (Backup_Dialog, Places, Active_Place => 1);
      Refresh_Backup_Dir (1);
   end Open_Backup_File_Dialog;

   procedure Execute_Reveal_Now (Name_Str : String; Copy_To_Clipboard : Boolean) is
      Msg : Message;
      Tag : MessageTag;
   begin
      if not Has_Secrets or else not Loan_Ready then
         Set_Status ("Vault unavailable.");
         return;
      end if;
      Wipe_Loan_Page;
      declare
         Page : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
      begin
         Page (1 .. Name_Str'Length) := Name_Str;
      end;
      Call_Secrets
        (SP.Reveal_Once_Operation, Tier_Wire (Active_Tier), 0, Unsigned_64 (Name_Str'Length), 0,
         Use_Loan => True, Timeout_Ms => 2_500, Msg => Msg, Tag => Tag);
      if Tag = NULL_TAG or else Tag.label /= SP.Reply_OK then
         Wipe_Loan_Page;
         if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
           and then Msg.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted))
         then
            Step_Up_Until_Ms := 0;
            Set_Status ("Confirmation expired. Please verify again.");
         else
            Set_Status ("Could not reveal: " &
                        (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
                         then Refusal_Message (Msg.words (0)) else "timed out"));
         end if;
         return;
      end if;
      declare
         Len : constant Natural := Natural (Unsigned_64'Min (Msg.words (0), 256));
         Val : String (1 .. Len);
      begin
         declare
            Page : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
         begin
            Val := Page (1 .. Len);
         end;
         Wipe_Loan_Page;
         if Copy_To_Clipboard then
            declare
               Res : CB.Outcome;
            begin
               CB.Copy_Text (CuBit.UI.App.Surface_ID (Win), Val, CB.Sensitive, Res);
               CuBit.Secure_Zero.Wipe_String (Val);
               if Res = CB.Done then
                  Set_Status ("Copied '" & Name_Str & "' to clipboard (clears in 45s).");
               else
                  Set_Status ("Could not copy to clipboard (" & CB.Image (Res) & ").");
               end if;
            end;
         else
            Wipe_Revealed_Secret;
            Copy_Text (Revealed_Name, Revealed_Name_Len, Name_Str);
            Revealed_Value (1 .. Len) := Val;
            Revealed_Val_Len := Len;
            CuBit.Secure_Zero.Wipe_String (Val);
            Reveal_Hide_At_Ms := CuBit.Monotonic.Milliseconds + 15_000;
            Active_Modal := Reveal_Modal;
            Set_Status ("Showing '" & Name_Str & "' for 15s.");
         end if;
      end;
   end Execute_Reveal_Now;

   procedure Execute_Backup_Export (Pass : String) is
      Ready : Boolean := False;
      Msg   : Message := NULL_MESSAGE;
      Path  : constant String := Backup_Path_Buf (1 .. Backup_Path_Len);
   begin
      if not Has_Secrets or else not Has_FS or else Path'Length = 0 or else Pass'Length < 8 then
         Set_Status ("Backup passphrase must be at least 8 characters.");
         return;
      end if;
      Ensure_Backup_Loan (Ready);
      if not Ready then
         Set_Status ("Could not allocate backup buffer.");
         return;
      end if;
      Wipe_Backup_Loan;
      declare
         Buf : String (1 .. SP.Backup_Loan_Bytes) with Import, Address => Backup_Loan.Base;
      begin
         Buf (1 .. Pass'Length) := Pass;
      end;
      declare
         Res : SC.Call_Outcome;
      begin
         SC.Call_Contract
           (Target      => Secrets_Endpoint,
            Op          => FCS.Op_Export_Backup,
            Words       => [Tier_Wire (Active_Tier), Unsigned_64 (Pass'Length), SP.KDF_Mode_PBKDF2_SHA384, 0],
            Word_Count  => 4,
            Loan        => Backup_Loan,
            Reply_Words => Msg.words,
            Outcome     => Res,
            Deadline_Ms => 12_000,
            Wipe_After  => False);
         if not SC.Succeeded (Res) then
            Wipe_Backup_Loan;
            Set_Status ("Backup export refused: " & SC.Describe (Res));
            return;
         end if;
      end;
      declare
         use type FSC.Outcome_Kind;
         Blob_Len : constant Natural :=
           Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (SP.Backup_Loan_Bytes)));
         Cnt      : constant Natural := Natural (Unsigned_64'Min (Msg.words (1), 128));
         Open_Rep : FS.Open_Reply;
         F_Msg    : Message;
         Rep_Msg  : Message;
         Out_K    : FSC.Outcome_Kind;
         Ign_Out  : FSC.Outcome_Kind;
         File_FD  : FS.File_Handle;
      begin
         Wipe_Loan_Page;
         FSC.Open_File
           (FS_Endpoint, Path,
            FS.OPEN_WRITE_ONLY or FS.OPEN_CREATE or FS.OPEN_TRUNCATE,
            Loan_Buf, Open_Rep, Out_K, Deadline_Ms => 2_000);
         Wipe_Loan_Page;
         if Out_K /= FSC.Done then
            Wipe_Backup_Loan;
            Set_Status ("Could not create backup file: " & Path & " (" & FSC.Describe (Out_K) & ")");
            return;
         end if;
         File_FD := Open_Rep.Handle;
         F_Msg := FS.Write_Request (File_FD, Unsigned_64 (Blob_Len));
         FSC.Call_Contract
           (FS_Endpoint, CF.Op_Write, F_Msg.words, F_Msg.tag.length,
            Backup_Loan, Rep_Msg, Out_K, Deadline_Ms => 3_000);
         pragma Unreferenced (Rep_Msg);
         Wipe_Backup_Loan;
         FSC.Close_File (FS_Endpoint, File_FD, Ign_Out, Deadline_Ms => 1_000);
         if Out_K = FSC.Done then
            Set_Status ("Exported " & M.Format_Natural (Cnt) & " secret(s) encrypted to " & Path);
         else
            Set_Status ("Failed writing encrypted backup file: " & FSC.Describe (Out_K));
         end if;
      end;
   end Execute_Backup_Export;

   procedure Execute_Backup_Import (Pass : String) is
      use type FSC.Outcome_Kind;
      Ready    : Boolean := False;
      Path     : constant String := Backup_Path_Buf (1 .. Backup_Path_Len);
      Open_Rep : FS.Open_Reply;
      F_Msg    : Message;
      Rep_Msg  : Message;
      Out_K    : FSC.Outcome_Kind;
      Ign_Out  : FSC.Outcome_Kind;
      File_FD  : FS.File_Handle;
      Blob_Len : Natural := 0;
      Msg      : Message := NULL_MESSAGE;
   begin
      if not Has_Secrets or else not Has_FS or else Path'Length = 0 or else Pass'Length < 8 then
         Set_Status ("Enter the backup passphrase (min 8 chars).");
         return;
      end if;
      Ensure_Backup_Loan (Ready);
      if not Ready then
         Set_Status ("Could not allocate backup buffer.");
         return;
      end if;
      Wipe_Loan_Page;
      FSC.Open_File
        (FS_Endpoint, Path, FS.OPEN_READ_ONLY, Loan_Buf, Open_Rep, Out_K,
         Deadline_Ms => 2_000);
      Wipe_Loan_Page;
      if Out_K /= FSC.Done then
         Set_Status ("Could not open backup file: " & Path & " (" & FSC.Describe (Out_K) & ")");
         return;
      end if;
      File_FD := Open_Rep.Handle;
      Wipe_Backup_Loan;
      declare
         Max_Blob : constant Natural := SP.Backup_Loan_Bytes - Pass'Length;
         Chunk    : Natural;
      begin
         loop
            declare
               Want : constant Natural := Natural'Min (4_096, Max_Blob - Blob_Len);
            begin
               exit when Want = 0;
               F_Msg := FS.Read_Request (File_FD, Unsigned_64 (Want));
               FSC.Call_Contract
                 (FS_Endpoint, CF.Op_Read, F_Msg.words, F_Msg.tag.length,
                  Loan_Buf, Rep_Msg, Out_K, Deadline_Ms => 2_000);
               exit when Out_K /= FSC.Done;
               Chunk := Natural (Unsigned_64'Min (Rep_Msg.words (0), Unsigned_64 (Want)));
               exit when Chunk = 0;
               declare
                  Src : String (1 .. Chunk) with Import, Address => Loan_Buf.Base;
                  Dst : String (1 .. SP.Backup_Loan_Bytes) with Import, Address => Backup_Loan.Base;
               begin
                  Dst (Pass'Length + Blob_Len + 1 .. Pass'Length + Blob_Len + Chunk) := Src;
               end;
               Blob_Len := Blob_Len + Chunk;
            end;
         end loop;
         Wipe_Loan_Page;
      end;
      FSC.Close_File (FS_Endpoint, File_FD, Ign_Out, Deadline_Ms => 1_000);
      if Blob_Len < 128 then
         Wipe_Backup_Loan;
         Set_Status ("Backup file is empty or truncated.");
         return;
      end if;
      declare
         Dst : String (1 .. SP.Backup_Loan_Bytes) with Import, Address => Backup_Loan.Base;
      begin
         Dst (1 .. Pass'Length) := Pass;
      end;
      declare
         Res : SC.Call_Outcome;
      begin
         SC.Call_Contract
           (Target      => Secrets_Endpoint,
            Op          => FCS.Op_Import_Backup,
            Words       => [Tier_Wire (Active_Tier), Unsigned_64 (Pass'Length), Unsigned_64 (Blob_Len), 0],
            Word_Count  => 4,
            Loan        => Backup_Loan,
            Reply_Words => Msg.words,
            Outcome     => Res,
            Deadline_Ms => 12_000,
            Wipe_After  => True);
         Wipe_Backup_Loan;
         if SC.Succeeded (Res) then
            Refresh_All;
            Set_Status ("Restored " & M.Format_Natural (Natural (Unsigned_64'Min (Msg.words (0), 128))) &
                        " secret(s) from encrypted backup.");
         else
            Set_Status ("Backup restore failed: " & SC.Describe (Res));
         end if;
      end;
   end Execute_Backup_Import;

   procedure Run_Post_Step_Up_Action is
      Act  : constant Step_Up_Action := Pending_SU_Action;
      Name : constant String := Pending_SU_Name (1 .. Pending_SU_Len);
   begin
      Pending_SU_Action := SU_None;
      Pending_SU_Len    := 0;
      Pending_SU_Name   := [others => ' '];
      case Act is
         when SU_None          => null;
         when SU_Reveal        => Execute_Reveal_Now (Name, Copy_To_Clipboard => False);
         when SU_Copy          => Execute_Reveal_Now (Name, Copy_To_Clipboard => True);
         when SU_Export_Backup => Open_Backup_File_Dialog (Is_Export => True);
         when SU_Import_Backup => Open_Backup_File_Dialog (Is_Export => False);
      end case;
   end Run_Post_Step_Up_Action;

   procedure Begin_Step_Up_Or_Run (Act : Step_Up_Action; Name_Str : String := "") is
   begin
      if not Has_Secrets or else Tiers (Active_Tier).Locked then
         Set_Status ("Unlock this vault first.");
         return;
      end if;
      Pending_SU_Action := Act;
      Copy_Text (Pending_SU_Name, Pending_SU_Len, Name_Str);
      if CuBit.Monotonic.Milliseconds + 1_000 < Step_Up_Until_Ms then
         Run_Post_Step_Up_Action;
      else
         Wipe_Secret_Input;
         Clear_Modal_Error;
         Unlock_Mode := Default_Unlock_Mode (Tiers (Active_Tier), Allow_TPM => False);
         Active_Modal := Step_Up_Modal;
         Swallow_Next_Text := True;
      end if;
   end Begin_Step_Up_Or_Run;

   procedure Execute_Step_Up is
      Raw      : constant String := Secret_Edits.Content (Secret_Input);
      Rec_Key  : M.Recovery_Bytes := [others => 0];
      Rec_OK   : Boolean := False;
      Send_Len : Natural := Raw'Length;
      Slot_W   : Unsigned_64 := SP.Slot_Kind_Passphrase;
      KDF_W    : Unsigned_64 := SP.KDF_Mode_PBKDF2_SHA384;
      Dline    : Unsigned_64 := 15_000;
      Msg      : Message;
      Tag      : MessageTag;
   begin
      Clear_Modal_Error;
      if not Has_Secrets or else not Loan_Ready or else Raw'Length = 0 then
         Set_Modal_Error
           (if Unlock_Mode = Factor_HW_Key then "Enter your security key PIN to confirm."
            elsif Unlock_Mode = Factor_Recovery_HKDF then "Enter your recovery key to confirm."
            else "Enter your passphrase to confirm.");
         return;
      end if;
      Wipe_Loan_Page;
      if Unlock_Mode = Factor_Recovery_HKDF then
         M.Parse_Recovery_Key (Raw, Rec_Key, Rec_OK);
         if not Rec_OK then
            Rec_Key := [others => 0];
            Set_Modal_Error ("Check your recovery key (64 hex characters, dashes optional).");
            return;
         end if;
         declare
            Page : M.Byte_Page with Import, Address => Loan_Buf.Base;
         begin
            for I in 0 .. 31 loop
               Page (I) := Rec_Key (I);
            end loop;
         end;
         Rec_Key  := [others => 0];
         Send_Len := 32;
         Slot_W   := SP.Slot_Kind_Recovery_Key;
         KDF_W    := SP.KDF_Mode_HKDF_SHA384;
         Dline    := 5_000;
      elsif Unlock_Mode = Factor_HW_Key then
         if Raw'Length > 63 then
            Set_Modal_Error ("Enter your security key PIN.");
            return;
         end if;
         declare
            Page : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
         begin
            Page (1 .. Raw'Length) := Raw;
         end;
         Slot_W := SP.Slot_Kind_Hardware_Key;
         KDF_W  := SP.KDF_Mode_PBKDF2_SHA384;
         Dline  := 30_000;
      else
         declare
            Page : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
         begin
            Page (1 .. Raw'Length) := Raw;
         end;
      end if;
      Wipe_Secret_Input;
      Call_Secrets
        (SP.Step_Up_Authenticate_Operation, Tier_Wire (Active_Tier),
         Slot_W, Unsigned_64 (Send_Len), KDF_W,
         Use_Loan => True, Timeout_Ms => Dline, Msg => Msg, Tag => Tag);
      Wipe_Loan_Page;
      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Step_Up_Until_Ms := CuBit.Monotonic.Milliseconds + Msg.words (0);
         Clear_Modal_Error;
         Active_Modal := No_Modal;
         Run_Post_Step_Up_Action;
      else
         Set_Modal_Error ("Could not verify: " &
                          (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
                           then Refusal_Message (Msg.words (0)) else "timed out"));
      end if;
   end Execute_Step_Up;

   procedure Answer_Enroll_Waiter (Label : Unsigned_32) is
      Ans : Message := NULL_MESSAGE;
      Ign : Unsigned_64;
      pragma Unreferenced (Ign);
   begin
      if Enroll_Active and then H.Valid (Enroll_Reply) then
         Ans.tag := (label => Label, length => 0, protocol => 0, ipc => <>, reserved => 0);
         Ign := replyCap (Enroll_Reply, Ans);
      end if;
      Enroll_Reply        := H.No_Reply;
      Enroll_Active       := False;
      Enroll_Holder_Len   := 0;
      Enroll_Name_Len     := 0;
      Enroll_Purpose_Len  := 0;
      Enroll_Target_Count := 0;
      Enroll_Target_RLen  := [others => 0];
      Enroll_Target_Row   := [others => [others => ' ']];
      Enroll_Targets_Raw  := [others => 0];
   end Answer_Enroll_Waiter;

   procedure Submit_Enroll_Modal is
      Val  : constant String := Secret_Edits.Content (Secret_Input);
      Need : constant Unsigned_64 :=
        Unsigned_64 (SP.Store_App_Off_Targets)
        + Unsigned_64 (Enroll_Target_Count) * Unsigned_64 (SP.Target_Wire_Entry_Bytes);
      Msg  : Message;
      Tag  : MessageTag;
   begin
      if Val'Length = 0 or else Val'Length > 256 then
         Set_Status ("Enter the secret password before saving.");
         return;
      end if;
      if not Has_Secrets or else not Loan_Ready or else not Enroll_Active then
         Wipe_Secret_Input;
         Answer_Enroll_Waiter (SEP_E.Reply_Error);
         Active_Modal := No_Modal;
         return;
      end if;
      Wipe_Loan_Page;
      declare
         Page : M.Byte_Page with Import, Address => Loan_Buf.Base;
      begin
         for I in 0 .. Enroll_Holder_Len - 1 loop
            Page (SP.Store_App_Off_Holder + I) :=
              Unsigned_8 (Character'Pos (Enroll_Holder (I + 1)));
         end loop;
         Page (SP.Store_App_Off_HLen) := Unsigned_8 (Enroll_Holder_Len);
         for I in 0 .. Enroll_Name_Len - 1 loop
            Page (SP.Store_App_Off_Name + I) :=
              Unsigned_8 (Character'Pos (Enroll_Secret_Name (I + 1)));
         end loop;
         for I in 0 .. Val'Length - 1 loop
            Page (SP.Store_App_Off_Value + I) :=
              Unsigned_8 (Character'Pos (Val (Val'First + I)));
         end loop;
         for I in 0 .. Enroll_Target_Count * 72 - 1 loop
            Page (SP.Store_App_Off_Targets + I) := Enroll_Targets_Raw (I);
         end loop;
      end;
      Wipe_Secret_Input;
      pragma Unreferenced (Need);
      Call_Secrets
        (SP.Store_For_App_Operation, Tier_Wire (Enroll_Tier),
         Unsigned_64 (Enroll_Name_Len), Unsigned_64 (Val'Length),
         Unsigned_64 (Enroll_Target_Count),
         Use_Loan => True, Timeout_Ms => 3_000, Msg => Msg, Tag => Tag);
      Wipe_Loan_Page;
      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Answer_Enroll_Waiter (SEP_E.Reply_Enrolled);
         Active_Tier := Enroll_Tier;
         Active_Modal := No_Modal;
         Refresh_All;
         Set_Status ("Enrolled pinned credential into Trusted Vault.");
      else
         Set_Status ("Could not seal credential: " &
                     (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
                      then Refusal_Message (Msg.words (0)) else "vault locked or unavailable"));
      end if;
   end Submit_Enroll_Modal;

   --  Poll incoming COMP-001 com.cubit-os.secrets.enroll@1 IPC requests without
   --  blocking UI rendering. Verifies the requester's signed package identity
   --  directly via secrets.svc:Identify_Process_Operation (unforgeable!).
   procedure Poll_Enroll_Request (Opened_Sheet : out Boolean) is
      In_Msg  : Message := NULL_MESSAGE;
      From_W  : Unsigned_64;
      From    : Process_ID;
      Saved   : HIPC.Saved_Reply;
      Loan    : MO.Memory := MO.No_Memory;
      Addr    : System.Address := System.Null_Address;
      Mapped  : Unsigned_64 := 0;
      Got_Mem : Boolean := False;
      Id_Msg  : Message;
      Id_Tag  : MessageTag;
   begin
      Opened_Sheet := False;
      if Enroll_Active or else not Has_Secrets or else not Loan_Ready then
         return;
      end if;
      From_W := HIPC.Receive_Request (In_Msg, 0);
      if From_W = 0 or else From_W = Unsigned_64'Last then
         return;
      end if;
      From := From_Word (From_W);
      if In_Msg.tag.label /= SEP_E.Enroll_Request_Operation
        or else In_Msg.words (0) not in 1 .. 64
        or else In_Msg.words (1) > 4
      then
         declare
            Ans : Message := NULL_MESSAGE;
            Ign : Unsigned_64;
            pragma Unreferenced (Ign);
         begin
            Ans.tag := (label => SEP_E.Reply_Error, length => 0, protocol => 0, ipc => <>, reserved => 0);
            Ign := reply (From, Ans);
         end;
         return;
      end if;
      Saved := HIPC.Save_Reply;
      if not Saved.Saved then
         return;
      end if;

      CuBit.Memory_Loans.Map_Offered
        (From, 4_096, Writable => False, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => Got_Mem);
      if not Got_Mem then
         Enroll_Active := True;
         Enroll_Reply  := Saved.Handle;
         Answer_Enroll_Waiter (SEP_E.Reply_Error);
         return;
      end if;

      declare
         package LHP renames CuBit.Login_Helper_Protocol;
         use type LHP.Protocol_Mask;
         Src      : M.Byte_Page with Import, Address => Addr;
         N_Len    : constant Natural := Natural (In_Msg.words (0));
         T_Cnt    : constant Natural := Natural (In_Msg.words (1));
         P_Len    : constant Natural := Natural (Src (SEP_E.Off_Purpose_Len));
         Valid_In : Boolean := True;
      begin
         if P_Len > 64 then
            Valid_In := False;
         end if;
         Enroll_Name_Len     := N_Len;
         Enroll_Target_Count := T_Cnt;
         Enroll_Purpose_Len  := (if Valid_In then P_Len else 0);
         Enroll_Secret_Name  := [others => ' '];
         Enroll_Purpose      := [others => ' '];
         for I in 1 .. N_Len loop
            Enroll_Secret_Name (I) := Character'Val (Src (SEP_E.Off_Name + I - 1));
         end loop;
         if not SP.Valid_Name (Enroll_Secret_Name (1 .. N_Len)) then
            Valid_In := False;
         end if;
         if Valid_In then
            for I in 1 .. P_Len loop
               declare
                  B : constant Unsigned_8 := Src (SEP_E.Off_Purpose + I - 1);
               begin
                  if B not in 32 .. 126 then
                     Valid_In := False;
                     exit;
                  end if;
                  Enroll_Purpose (I) := Character'Val (B);
               end;
            end loop;
         end if;
         Enroll_Targets_Raw := [others => 0];
         Enroll_Target_Row  := [others => [others => ' ']];
         Enroll_Target_RLen := [others => 0];
         --  SEC-029.7 H2: Strictly validate EVERY target (Role = TLS, Port,
         --  explicit non-zero Proto_Mask, Valid_Peer) and store each on its
         --  own dedicated display row so ZERO targets can be hidden off-screen!
         if Valid_In then
            for K in 0 .. T_Cnt - 1 loop
               for B_I in 0 .. 71 loop
                  Enroll_Targets_Raw (K * 72 + B_I) := Src (SEP_E.Off_Targets + K * 72 + B_I);
               end loop;
               declare
                  Base  : constant Natural := K * 72;
                  Role  : constant Unsigned_32 :=
                    Unsigned_32 (Enroll_Targets_Raw (Base))
                    or Shift_Left (Unsigned_32 (Enroll_Targets_Raw (Base + 1)), 8)
                    or Shift_Left (Unsigned_32 (Enroll_Targets_Raw (Base + 2)), 16)
                    or Shift_Left (Unsigned_32 (Enroll_Targets_Raw (Base + 3)), 24);
                  Prt   : constant Natural :=
                    Natural (Enroll_Targets_Raw (Base + 4))
                    + Natural (Enroll_Targets_Raw (Base + 5)) * 256;
                  PL    : constant Natural := Natural (Enroll_Targets_Raw (Base + 6));
                  PMask : constant LHP.Protocol_Mask :=
                    LHP.Protocol_Mask (Enroll_Targets_Raw (Base + 7));
               begin
                  if Unsigned_64 (Role) /= CuBit.TLS_Protocol.Service_Role
                    or else Prt not in 1 .. 65_535
                    or else PL not in 1 .. 64
                    or else not LHP.Valid_Explicit_Protocol_Mask (PMask)
                  then
                     Valid_In := False;
                     exit;
                  end if;
                  declare
                     Host : String (1 .. PL);
                     Proto_Tag : constant String :=
                       (if PMask = (LHP.Proto_Bit_IMAP_Login or LHP.Proto_Bit_SMTP_Auth_Plain) then
                           " [IMAP, SMTP]"
                        elsif PMask = LHP.Proto_Bit_IMAP_Login then
                           " [IMAP]"
                        else
                           " [SMTP]");
                  begin
                     for J in 1 .. PL loop
                        Host (J) := Character'Val (Enroll_Targets_Raw (Base + 8 + J - 1));
                     end loop;
                     if not SP.Valid_Peer (Host) then
                        Valid_In := False;
                        exit;
                     end if;
                     declare
                        Row_S : constant String :=
                          Host & ":" & M.Format_Natural (Prt) & Proto_Tag;
                        Take  : constant Natural := Natural'Min (Row_S'Length, 96);
                     begin
                        Enroll_Target_Row (K + 1) (1 .. Take) :=
                          Row_S (Row_S'First .. Row_S'First + Take - 1);
                        Enroll_Target_RLen (K + 1) := Take;
                     end;
                  end;
               end;
            end loop;
         end if;
         if not Valid_In then
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Enroll_Active := True;
            Enroll_Reply  := Saved.Handle;
            Answer_Enroll_Waiter (SEP_E.Reply_Error);
            return;
         end if;
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);

      --  Query procmgr-attested signed package identity of From via secrets.svc!
      Wipe_Loan_Page;
      Call_Secrets
        (SP.Identify_Process_Operation, From_W, 0, 0, 0,
         Use_Loan => True, Timeout_Ms => 2_000, Msg => Id_Msg, Tag => Id_Tag);
      if Id_Tag = NULL_TAG or else Id_Tag.label /= SP.Reply_OK
        or else Id_Msg.words (0) not in 1 .. 64
      then
         Wipe_Loan_Page;
         Enroll_Active := True;
         Enroll_Reply  := Saved.Handle;
         Answer_Enroll_Waiter (SEP_E.Reply_Error);
         return;
      end if;
      declare
         HL   : constant Natural := Natural (Id_Msg.words (0));
         Page : String (1 .. 64) with Import, Address => Loan_Buf.Base;
      begin
         Enroll_Holder := [others => ' '];
         Enroll_Holder (1 .. HL) := Page (1 .. HL);
         Enroll_Holder_Len := HL;
      end;
      Wipe_Loan_Page;

      Enroll_Tier   := (if In_Msg.words (2) = SP.Tier_Vault then M.Tier_Vault else M.Tier_Domain);
      Enroll_Reply  := Saved.Handle;
      Enroll_Active := True;
      Wipe_Secret_Input;
      Active_Modal  := Enroll_Modal;
      Opened_Sheet  := True;
      Set_Status ("Trusted enrollment requested by " & Enroll_Holder (1 .. Enroll_Holder_Len));
   end Poll_Enroll_Request;

   procedure Execute_Generate_Recovery_Kit is
      Rand_Buf : CuBit.Hardware_Random.Byte_Array (1 .. 32) := [others => 0];
      Rand_OK  : Boolean := False;
      Msg      : Message;
      Tag      : MessageTag;
   begin
      if not Has_Secrets or else not Loan_Ready or else Tiers (Active_Tier).Locked then
         Set_Status ("Unlock your vault first to create a recovery key.");
         return;
      end if;
      CuBit.Hardware_Random.Fill (Rand_Buf, Rand_OK);
      if not Rand_OK then
         Set_Status ("Could not generate recovery key.");
         return;
      end if;
      for I in 0 .. 31 loop
         Recovery_Key (I) := Rand_Buf (I + 1);
      end loop;
      Rand_Buf := [others => 0];
      M.Format_Recovery_Lines (Recovery_Key, Recovery_Line1, Recovery_Line2);
      Recovery_Slot_Enrolled := False;

      Wipe_Loan_Page;
      declare
         Page : M.Byte_Page with Import, Address => Loan_Buf.Base;
      begin
         for I in 0 .. 31 loop
            Page (I) := Recovery_Key (I);
         end loop;
      end;
      Call_Secrets (SP.Enroll_Slot_Operation, Tier_Wire (Active_Tier), SP.Slot_Kind_Recovery_Key, 32,
                    SP.KDF_Mode_HKDF_SHA384, Use_Loan => True, Timeout_Ms => 3_000, Msg => Msg, Tag => Tag);
      Wipe_Loan_Page;

      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Recovery_Slot_Enrolled := True;
         Refresh_All;
         Set_Status ("Recovery key created and saved to your vault.");
         Active_Modal := Recovery_Modal;
      else
         Wipe_Recovery_Buffer;
         Set_Status (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
                     then "Could not save recovery key: " & Refusal_Message (Msg.words (0))
                     else "Recovery key setup timed out.");
      end if;
   end Execute_Generate_Recovery_Kit;

   procedure Execute_Enroll_HWKey_Slot is
   begin
      Refresh_HWKey;
      if not Has_Secrets or else not Loan_Ready or else Tiers (Active_Tier).Locked then
         Set_Status
           (if HW_CCID or else HW_FIDO2
            then "Security key connected. Unlock your vault first."
            else "No USB security key detected.");
         return;
      end if;
      if not HW_Online or else (not HW_CCID and then not HW_FIDO2) then
         Set_Status ("Plug in a USB security key to continue.");
         return;
      end if;
      Pending_HW_Factor := (if HW_CCID then SP.HW_Factor_PIV_ECDH else SP.HW_Factor_FIDO2_HMAC);
      Wipe_Secret_Input;
      Clear_Modal_Error;
      Active_Modal := HW_PIN_Modal;
      Swallow_Next_Text := True;
   end Execute_Enroll_HWKey_Slot;

   procedure Submit_HW_PIN_Modal is
      PIN_Str : constant String := Secret_Edits.Content (Secret_Input);
      Msg     : Message;
      Tag     : MessageTag;
   begin
      Clear_Modal_Error;
      if not Has_Secrets or else not Loan_Ready then
         Wipe_Secret_Input;
         Active_Modal := No_Modal;
         return;
      end if;
      if PIN_Str'Length = 0 or else PIN_Str'Length > 63 then
         Set_Modal_Error ("Enter your security key PIN.");
         return;
      end if;
      Wipe_Loan_Page;
      declare
         Page : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
      begin
         Page (1 .. PIN_Str'Length) := PIN_Str;
      end;
      Wipe_Secret_Input;
      Call_Secrets
        (SP.Enroll_HW_Factor_Operation, Tier_Wire (Active_Tier), Pending_HW_Factor,
         Unsigned_64 (PIN_Str'Length), 0, Use_Loan => True, Timeout_Ms => 30_000,
         Msg => Msg, Tag => Tag);
      Wipe_Loan_Page;
      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Clear_Modal_Error;
         Active_Modal := No_Modal;
         Refresh_All;
         Set_Status ("Security key added to your vault.");
      elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error then
         Set_Modal_Error ("Could not add security key: " & Refusal_Message (Msg.words (0)));
      else
         Set_Modal_Error ("Security key timed out.");
      end if;
   end Submit_HW_PIN_Modal;

   procedure Execute_TPM_Action is
      Msg : Message;
      Tag : MessageTag;
   begin
      if not Has_Secrets then
         return;
      end if;
      if not Tiers (Active_Tier).TPM_Anti_Rollback then
         Set_Status ("No security chip detected on this device.");
         return;
      end if;
      if Tiers (Active_Tier).Locked then
         if not Tiers (Active_Tier).TPM_Sealed then
            Set_Status ("Device unlock is not enabled for this vault yet.");
            return;
         end if;
         Call_Secrets
           (SP.Unlock_HW_Factor_Operation, Tier_Wire (Active_Tier), SP.HW_Factor_TPM2_Seal,
            0, 0, Use_Loan => False, Timeout_Ms => 6_000, Msg => Msg, Tag => Tag);
         if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
            Refresh_All;
            Set_Status (Tier_Title (Active_Tier) & " unlocked.");
         else
            Set_Status ("Could not unlock with this device: " &
                        (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
                         then Refusal_Message (Msg.words (0)) else "timed out"));
         end if;
      else
         Call_Secrets
           (SP.Enroll_HW_Factor_Operation, Tier_Wire (Active_Tier), SP.HW_Factor_TPM2_Seal,
            0, 0, Use_Loan => False, Timeout_Ms => 6_000, Msg => Msg, Tag => Tag);
         if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
            Refresh_All;
            Set_Status ("Vault linked to this device.");
         else
            Set_Status ("Could not link to this device: " &
                        (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
                         then Refusal_Message (Msg.words (0)) else "timed out"));
         end if;
      end if;
   end Execute_TPM_Action;

   procedure Execute_Enroll_TOTP is
      Rand_Buf : CuBit.Hardware_Random.Byte_Array (1 .. 20) := [others => 0];
      Rand_OK  : Boolean := False;
   begin
      if not TOTP_Active then
         CuBit.Hardware_Random.Fill (Rand_Buf, Rand_OK);
         if not Rand_OK then
            Set_Status ("Could not generate authenticator seed.");
            return;
         end if;
         for I in 1 .. 20 loop
            TOTP_Secret (I) := Rand_Buf (I);
         end loop;
         Rand_Buf := [others => 0];
         Auth_TOTP.Encode_Base32 (TOTP_Secret, TOTP_Base32_Buf, TOTP_Base32_Len);
         TOTP_Active := True;
         QR_Show_Manual := False;

         declare
            B32 : constant String := TOTP_Base32_Buf (1 .. TOTP_Base32_Len);
            URI : constant String :=
              "otpauth://totp/CuBit:" & Tier_Tech_Name (Active_Tier)
              & "?secret=" & B32 & "&issuer=CuBit&algorithm=SHA256&digits=6&period=30";
         begin
            Auth_QR.Encode (URI, TOTP_QR_Matrix, TOTP_QR_OK);
            if Has_Secrets and then not Tiers (Active_Tier).Locked then
               Execute_Store_Secret ("auth/totp/vault", B32, Silent => True);
            end if;
         end;
         Refresh_TOTP_Code;
         Set_Status ("Authenticator app ready to scan.");
      end if;
      Active_Modal := QR_Modal;
   end Execute_Enroll_TOTP;

   procedure Open_Create_Wizard is
   begin
      if not Has_Secrets or else Tiers (Active_Tier).Denied then
         Set_Status ("This vault is not available in this zone.");
         return;
      end if;
      Refresh_HWKey;
      Wipe_Secret_Input;
      Wipe_Recovery_Buffer;
      Clear_Modal_Error;
      Wiz_Step     := Wiz_Choose_Method;
      Wiz_Method   := Wiz_Passphrase;
      Focus_Field  := 1;
      Active_Modal := Create_Wizard_Modal;
   end Open_Create_Wizard;

   procedure Execute_Wizard_Create is
      Mat     : constant String := Secret_Edits.Content (Secret_Input);
      Mat_Len : constant Natural := Mat'Length;
      Msg     : Message := NULL_MESSAGE;
      Tag     : MessageTag;
   begin
      Clear_Modal_Error;
      if not Has_Secrets or else not Loan_Ready then
         Set_Modal_Error ("Vault is unavailable in this zone.");
         return;
      end if;

      if Wiz_Method = Wiz_HW_Key then
         Refresh_HWKey;
         if not HW_Online or else (not HW_CCID and then not HW_FIDO2) then
            Set_Modal_Error ("No USB security key detected. Plug it in and try again.");
            return;
         end if;
         if not HW_CCID and then HW_FIDO2 then
            if Mat_Len = 0 or else Mat_Len > 63 then
               Set_Modal_Error ("Enter your security key PIN.");
               return;
            end if;
         else
            if Mat_Len not in 6 .. 8 then
               Set_Modal_Error ("Security key PIN must be 6 to 8 characters.");
               return;
            end if;
         end if;
         Wipe_Loan_Page;
         declare
            Page : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
         begin
            Page (1 .. Mat_Len) := Mat;
         end;
         declare
            Factor_Code : constant Unsigned_64 :=
              (if HW_CCID then SP.HW_Factor_PIV_ECDH else SP.HW_Factor_FIDO2_HMAC);
         begin
            Call_Secrets
              (SP.Unlock_HW_Factor_Operation, Tier_Wire (Active_Tier), Factor_Code,
               Unsigned_64 (Mat_Len), 0, Use_Loan => True, Timeout_Ms => 30_000,
               Msg => Msg, Tag => Tag);
         end;
         Wipe_Loan_Page;
         Wipe_Secret_Input;
         if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
            Clear_Modal_Error;
            Refresh_All;
            CuBit.Log.Info
              ("secrets.app: created " & Tier_Tech_Name (Active_Tier) & " via hardware key");
            Wiz_Step := Wiz_Recovery_Offer;
            Set_Status (Tier_Title (Active_Tier) & " created with security key. Recovery key recommended.");
         elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error then
            Refresh_All;
            Set_Modal_Error ("Security key setup failed: " & Refusal_Message (Msg.words (0)));
         else
            Set_Modal_Error ("Security key setup timed out.");
         end if;
         return;
      end if;

      --  Passphrase creation path
      if Mat_Len < 8 then
         Set_Modal_Error ("Passphrase must be at least 8 characters.");
         Focus_Field := 1;
         return;
      end if;
      if Mat /= Secret_Edits.Content (Confirm_Input) then
         Set_Modal_Error ("Passphrases do not match.");
         Focus_Field := 2;
         Secret_Edits.Select_All (Confirm_Input);
         return;
      end if;

      Wipe_Loan_Page;
      declare
         Page : M.Byte_Page with Import, Address => Loan_Buf.Base;
      begin
         for I in 1 .. Mat_Len loop
            Page (I - 1) := Unsigned_8 (Character'Pos (Mat (Mat'First + I - 1)));
         end loop;
      end;
      Call_Secrets
        (SP.Unlock_Vault_Operation, Tier_Wire (Active_Tier), SP.Slot_Kind_Passphrase,
         Unsigned_64 (Mat_Len), SP.KDF_Mode_PBKDF2_SHA384,
         Use_Loan => True, Timeout_Ms => 20_000, Msg => Msg, Tag => Tag);
      Wipe_Loan_Page;

      --  SEC-029.8: When creating Personal Vault via the wizard on a system
      --  whose System Vault (Tier_System) is not yet persisted on disk (or
      --  locked with the same passphrase), co-initialize Tier_System so any
      --  in-RAM Wi-Fi passphrases are immediately sealed to encrypted storage.
      if Active_Tier = M.Tier_Vault
        and then Tag /= NULL_TAG and then Tag.label = SP.Reply_OK
        and then not Tiers (M.Tier_System).Denied
        and then (not Tiers (M.Tier_System).Persistence_Enabled
                  or else Tiers (M.Tier_System).Locked)
      then
         declare
            Co_Msg : Message := NULL_MESSAGE;
            Co_Tag : MessageTag := NULL_TAG;
         begin
            declare
               Page : M.Byte_Page with Import, Address => Loan_Buf.Base;
            begin
               for I in 1 .. Mat_Len loop
                  Page (I - 1) := Unsigned_8 (Character'Pos (Mat (Mat'First + I - 1)));
               end loop;
            end;
            Call_Secrets
              (SP.Unlock_Vault_Operation, SP.Tier_System, SP.Slot_Kind_Passphrase,
               Unsigned_64 (Mat_Len), SP.KDF_Mode_PBKDF2_SHA384,
               Use_Loan => True, Timeout_Ms => 20_000, Msg => Co_Msg, Tag => Co_Tag);
            Wipe_Loan_Page;
         end;
      end if;

      Wipe_Secret_Input;

      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Clear_Modal_Error;
         Refresh_All;
         CuBit.Log.Info ("secrets.app: created " & Tier_Tech_Name (Active_Tier));
         Wiz_Step := Wiz_Recovery_Offer;
         Set_Status (Tier_Title (Active_Tier) & " created. Recovery key recommended.");
      elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error then
         Refresh_All;
         Focus_Field := 1;
         CuBit.Log.Info ("secrets.app: create refused (" & Refusal_Message (Msg.words (0)) & ")");
         Set_Modal_Error ("Could not create vault: " & Refusal_Message (Msg.words (0)));
      else
         Focus_Field := 1;
         Set_Modal_Error ("Vault creation timed out.");
      end if;
   end Execute_Wizard_Create;

   procedure Execute_Wizard_Generate_Recovery is
      Rand_Buf : CuBit.Hardware_Random.Byte_Array (1 .. 32) := [others => 0];
      Rand_OK  : Boolean := False;
      Msg      : Message;
      Tag      : MessageTag;
   begin
      Clear_Modal_Error;
      if not Has_Secrets or else not Loan_Ready or else Tiers (Active_Tier).Locked then
         Set_Modal_Error ("Vault must be unlocked to generate a recovery key.");
         return;
      end if;
      CuBit.Hardware_Random.Fill (Rand_Buf, Rand_OK);
      if not Rand_OK then
         Set_Modal_Error ("Could not generate random recovery key.");
         return;
      end if;
      for I in 0 .. 31 loop
         Recovery_Key (I) := Rand_Buf (I + 1);
      end loop;
      Rand_Buf := [others => 0];
      M.Format_Recovery_Lines (Recovery_Key, Recovery_Line1, Recovery_Line2);
      Recovery_Slot_Enrolled := False;

      Wipe_Loan_Page;
      declare
         Page : M.Byte_Page with Import, Address => Loan_Buf.Base;
      begin
         for I in 0 .. 31 loop
            Page (I) := Recovery_Key (I);
         end loop;
      end;
      Call_Secrets
        (SP.Enroll_Slot_Operation, Tier_Wire (Active_Tier), SP.Slot_Kind_Recovery_Key, 32,
         SP.KDF_Mode_HKDF_SHA384, Use_Loan => True, Timeout_Ms => 3_000, Msg => Msg, Tag => Tag);
      Wipe_Loan_Page;

      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Recovery_Slot_Enrolled := True;
         Refresh_All;
         CuBit.Log.Info ("secrets.app: enrolled recovery key for " & Tier_Tech_Name (Active_Tier));
         Wiz_Step := Wiz_Recovery_Show;
         Set_Status ("Recovery key created and enrolled in vault.");
      else
         Wipe_Recovery_Buffer;
         Set_Modal_Error
           (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
            then "Could not save recovery key: " & Refusal_Message (Msg.words (0))
            else "Recovery key setup timed out.");
      end if;
   end Execute_Wizard_Generate_Recovery;

   procedure Submit_Create_Wizard is
   begin
      case Wiz_Step is
         when Wiz_Choose_Method =>
            Clear_Modal_Error;
            if Wiz_Method = Wiz_HW_Key then
               Refresh_HWKey;
               if not HW_Online or else (not HW_CCID and then not HW_FIDO2) then
                  Set_Modal_Error ("Insert a PIV or FIDO2 USB security key first, or choose Passphrase.");
                  return;
               end if;
            end if;
            Wipe_Secret_Input;
            Swallow_Next_Text := False;
            Focus_Field := 1;
            Wiz_Step    := Wiz_Credentials;
         when Wiz_Credentials =>
            Execute_Wizard_Create;
         when Wiz_Recovery_Offer =>
            Execute_Wizard_Generate_Recovery;
         when Wiz_Recovery_Show =>
            Wipe_Recovery_Buffer;
            Clear_Modal_Error;
            Active_Modal := No_Modal;
            Set_Status (Tier_Title (Active_Tier) & " ready with recovery key enrolled.");
      end case;
   end Submit_Create_Wizard;

   procedure Open_Unlock_Modal is
   begin
      if not Has_Secrets or else Tiers (Active_Tier).Denied then
         Set_Status ("This vault is not available in this zone.");
         return;
      end if;
      if Is_Fresh_Setup (Tiers (Active_Tier)) then
         Open_Create_Wizard;
         return;
      end if;
      Wipe_Secret_Input;
      Clear_Modal_Error;
      Focus_Field := 1;
      Refresh_HWKey;
      Unlock_Mode := Default_Unlock_Mode (Tiers (Active_Tier), Allow_TPM => True);
      Active_Modal := Unlock_Modal;
   end Open_Unlock_Modal;

   procedure Open_Store_Modal is
      Dummy : Boolean;
   begin
      if not Has_Secrets or else Tiers (Active_Tier).Locked then
         Set_Status ("Unlock your vault first to save a secret.");
         return;
      end if;
      Name_Edits.Initialize (Name_Input, "", Dummy);
      Wipe_Secret_Input;
      Clear_Modal_Error;
      Focus_Field := 1;
      Active_Modal := Store_Modal;
   end Open_Store_Modal;

   ---------------------------------------------------------------------------
   --  4. 3D Beveled Rendering Helpers (100% CuBit.UI Toolkit)
   ---------------------------------------------------------------------------
   procedure Draw_Raised_Box (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) renames CuBit.UI.Draw_Raised_Box;
   procedure Draw_Sunken_Box (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Fill : CuBit.UI.Color; Colors : CuBit.UI.Theme) renames CuBit.UI.Draw_Sunken_Box;
   procedure Draw_Sunken_Bar
     (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Colors : CuBit.UI.Theme; Pct : Natural; Accent : CuBit.UI.Color;
      Stroked : Boolean := False) renames CuBit.UI.Draw_Sunken_Bar;

   procedure Draw_Status_LED (C : CuBit.UI.Canvas; X, Y, Size : Natural; Accent : CuBit.UI.Color; Colors : CuBit.UI.Theme) is
   begin
      CuBit.UI.Fill_Vertical_Gradient (C, (X, Y, Size, Size), CuBit.UI.Scale_Color (Accent, 125, 100), CuBit.UI.Scale_Color (Accent, 72, 100));
      CuBit.UI.Stroke_Rect (C, (X, Y, Size, Size), Colors.highlight, Colors.darkShadow);
      if Size >= 8 then CuBit.UI.Fill_Rect (C, (X + 2, Y + 2, 3, 2), Colors.highlight); end if;
   end Draw_Status_LED;

   function Locked_Amber (Colors : CuBit.UI.Theme) return CuBit.UI.Color is
     (if CuBit.UI.Is_Dark_Theme (Colors) then 16#E0982A# else 16#C67B14#);

   procedure Init_Vector_Icons is
      use type Codec.Decode_Status;

      procedure Load_Button_Icon
        (Ref      : Art.Icon_Ref;
         Target   : out Icons.Icon_Object;
         Warm_Px  : Icons.Cache_Edge;
         Loaded   : out Boolean)
      is
         St : Codec.Decode_Status;
      begin
         Art.Load (Icon_Cat, Ref, Target, St);
         Loaded := St = Codec.OK and then Icons.Is_Loaded (Target);
         if Loaded then
            Icons.Prepare (Target, Warm_Px, Use_Tint => False);
         end if;
      end Load_Button_Icon;
   begin
      Load_Button_Icon (Stock.Trash,     Ico_Btn_Trash,   18, Trash_Icon_OK);
      Load_Button_Icon (Stock.Clipboard, Ico_Btn_Copy,    16, Copy_Icon_OK);
      Load_Button_Icon (Stock.Eye,       Ico_Btn_Eye,     16, Eye_Icon_OK);
      Load_Button_Icon (Stock.Eye_Off,   Ico_Btn_Eye_Off, 18, Eye_Off_Icon_OK);
      Load_Button_Icon (Stock.Save,      Ico_Btn_Save,    18, Save_Icon_OK);
      Load_Button_Icon (Stock.Backup,    Ico_Btn_Backup, 18, Backup_Icon_OK);
      Load_Button_Icon (Stock.Lock,      Ico_Btn_Lock,   18, Lock_Icon_OK);
      Load_Button_Icon (Stock.Key,       Ico_Btn_Unlock, 18, Unlock_Icon_OK);
      Load_Button_Icon (Stock.Key_Safe,  Ico_Btn_Create, 18, Create_Icon_OK);
      Load_Button_Icon (Stock.Qr_Code,   Ico_Btn_QR,     18, QR_Icon_OK);
   end Init_Vector_Icons;

   function Dot_Badge (Fill : CuBit.UI.Color) return IB.Badge is
     ((Form => IB.Dot, Position => IB.Bottom_Right, Fill => Fill, Ink => 16#FFFFFF#));

   --  Standard CuBit blue speech-bubble contextual help (CuBit.UI.Context_Help).
   --  Short first line shows on hover/focus; click or Enter opens full details.
   procedure Draw_Help_Bubble
     (C      : CuBit.UI.Canvas;
      ID     : CuBit.UI.Controls.Control_ID;
      R      : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Title  : String;
      Detail : String)
   is
   begin
      CH.Button
        (C, UI, Controls, Tip_Tbl, Help_Dialog, Help_Art, ID, R, Colors,
         Text  => Detail,
         Title => Title);
   end Draw_Help_Bubble;

   procedure Put_UI (C : CuBit.UI.Canvas; X, Y, W : Natural; Text : String; FG, BG : CuBit.UI.Color) is
      pragma Unreferenced (BG);
   begin
      CuBit.UI.Draw_UI_Text_Transparent
        (CuBit.UI.With_Clip (C, (X, Y, W, CuBit.UI.UI_Text_Height)),
         X, Y, CuBit.UI.Fit_UI_Text (Text, W), FG);
   end Put_UI;

   procedure Put_Code (C : CuBit.UI.Canvas; X, Y, W : Natural; Text : String; FG, BG : CuBit.UI.Color) is
      pragma Unreferenced (BG);
   begin
      CuBit.UI.Draw_Code_Text_Transparent
        (CuBit.UI.With_Clip (C, (X, Y, W, CuBit.UI.Code_Text_Height)),
         X, Y, CuBit.UI.Fit_Code_Text (Text, W), FG);
   end Put_Code;

   ---------------------------------------------------------------------------
   --  5. Menubar Model & Calm 3D Modals + Power-User Technical Details [D]
   ---------------------------------------------------------------------------
   function Build_Menu_Model return Menus.Model is
      Def      : Menus.Model;
      N        : Natural := 0;
      Cur_Info : M.Tier_Summary renames Tiers (Active_Tier);
      Can_Act  : constant Boolean := Has_Secrets and then not Cur_Info.Denied;
      Unlocked : constant Boolean := Can_Act and then not Cur_Info.Locked;
      Sys_OK   : constant Boolean := Has_Secrets and then not Tiers (M.Tier_System).Denied;

      procedure Add
        (Parent : Positive; Cap : Menus.Text; Cmd : Natural; Mn : Character;
         Hint : Keys.Chord := Keys.No_Chord; Shade : KC.Tone := KC.Neutral;
         En : Boolean := True; Chk : Boolean := False)
      is
      begin
         if N < Menus.Max_Items then
            N := N + 1;
            Def.Items (N) :=
              (Parent => Parent, Caption => Cap, Hint => Hint, Shade => Shade,
               Mnemonic => Mn, Command => Cmd, Enabled => En, Checked => Chk, Separator => False);
         end if;
      end Add;

      procedure Sep (Parent : Positive) is
      begin
         if N < Menus.Max_Items then
            N := N + 1;
            Def.Items (N) := (Parent => Parent, Separator => True, others => <>);
         end if;
      end Sep;
   begin
      Def.Menu_Count := 2;
      Def.Menus (1) := (Caption => M_VAULT_LBL'Unrestricted_Access, Mnemonic => 'V');
      Def.Menus (2) := (Caption => M_VIEW_LBL'Unrestricted_Access,  Mnemonic => 'I');

      Add (1, (if Unlocked then MI_LOCK_LBL'Unrestricted_Access
               elsif Is_Fresh_Setup (Cur_Info) then MI_CREATE_LBL'Unrestricted_Access
               else MI_UNLOCK_LBL'Unrestricted_Access),
           CMD_UNLOCK_LOCK, (if Unlocked then 'L' else 'U'),
           (if Unlocked then +Keys.L else +Keys.U),
           (if Unlocked then KC.Danger else KC.Accent), En => Can_Act);
      Add (1, MI_SAVE_LBL'Unrestricted_Access, CMD_SAVE_SECRET, 'S', +Keys.S, KC.Accent, En => Unlocked);
      Sep (1);
      Add (1, MI_HWKEY_LBL'Unrestricted_Access, CMD_SECURITY_KEY, 'K', +Keys.H);
      Add (1, MI_TOTP_LBL'Unrestricted_Access, CMD_AUTHENTICATOR, 'A', +Keys.T);
      Add (1, MI_BACKUP_LBL'Unrestricted_Access, CMD_BACKUP_KEY, 'B', +Keys.R, En => Unlocked);
      Sep (1);
      Add (1, MI_REFRESH_LBL'Unrestricted_Access, CMD_REFRESH, 'F', +Keys.F5);
      Sep (1);
      Add (1, MI_CLOSE_LBL'Unrestricted_Access, CMD_CLOSE_APP, 'X', +Keys.Escape);

      Add (2, MI_PERSONAL_LBL'Unrestricted_Access, CMD_TIER_VAULT, 'P', Chk => Active_Tier = M.Tier_Vault);
      Add (2, MI_ROOM_LBL'Unrestricted_Access, CMD_TIER_DOMAIN, 'R', Chk => Active_Tier = M.Tier_Domain);
      Add (2, MI_SYSTEM_LBL'Unrestricted_Access, CMD_TIER_SYSTEM, 'S', En => Sys_OK, Chk => Active_Tier = M.Tier_System);
      Sep (2);
      Add (2, MI_DETAILS_LBL'Unrestricted_Access, CMD_VIEW_DETAILS, 'D', +Keys.D);

      Def.Item_Count := N;
      return Def;
   end Build_Menu_Model;

   procedure Execute_Menu_Command (Cmd : Natural; Running : in out Boolean) is
   begin
      case Cmd is
         when CMD_UNLOCK_LOCK =>
            if Has_Secrets and then not Tiers (Active_Tier).Denied then
               if Tiers (Active_Tier).Locked then
                  Open_Unlock_Modal;
               else
                  Execute_Lock_Vault;
               end if;
            end if;
         when CMD_SAVE_SECRET   => Open_Store_Modal;
         when CMD_SECURITY_KEY  => Execute_Enroll_HWKey_Slot;
         when CMD_AUTHENTICATOR => Execute_Enroll_TOTP;
         when CMD_BACKUP_KEY    => Execute_Generate_Recovery_Kit;
         when CMD_REFRESH       => Load_Room_Lock_Rules; Refresh_All; Set_Status ("Refreshed.");
         when CMD_CLOSE_APP     => Running := False;
         when CMD_TIER_VAULT    => Active_Tier := M.Tier_Vault;  Refresh_Metadata_List;
         when CMD_TIER_DOMAIN   => Active_Tier := M.Tier_Domain; Refresh_Metadata_List;
         when CMD_TIER_SYSTEM   => Active_Tier := M.Tier_System; Refresh_Metadata_List;
         when CMD_VIEW_DETAILS  => Refresh_All; Active_Modal := Details_Modal;
         when others            => null;
      end case;
   end Execute_Menu_Command;

   procedure Dispatch_Menu_Pointer
     (Hit_Id  : CuBit.UI.Controls.Control_ID;
      Kind    : CuBit.UI.Controls.Pointer_Action;
      Running : in out Boolean;
      Handled : out Boolean)
   is
      Cmd : Natural := 0;
   begin
      Menus.Handle_Pointer (Menu_St, Build_Menu_Model, Controls, MENU_ID_BASE, Hit_Id, Kind, Cmd, Handled);
      if Handled and then Cmd /= 0 then
         Execute_Menu_Command (Cmd, Running);
      end if;
   end Dispatch_Menu_Pointer;

   procedure Render_Create_Wizard_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R, Field1, Field2, Ico_R : CuBit.UI.Rect;
      HW_Ready : constant Boolean := HW_Online and then (HW_CCID or else HW_FIDO2);
   begin
      B.Clear (Modal_Tree);
      case Wiz_Step is
         when Wiz_Choose_Method =>
            B.Begin_Modal (Modal_Tree, "Create " & Tier_Title (Active_Tier) & "  (Step 1 of 3)",
                           Min_Width => 500, Spacing => Metrics.Space_S);
               B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Align => B.Align_Center, Width_Growth => B.Fill);
                  B.Add_Block (Modal_Tree, MODAL_WIZ_ICON_ID, B.Fixed_Hint (36), B.Fixed_Hint (36));
                  B.Begin_Column (Modal_Tree, Spacing => 2, Width_Growth => B.Fill);
                     B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                        B.Add_Label (Modal_Tree, "How do you want to unlock this vault?", B.Heading_Text);
                        B.Add_Block (Modal_Tree, MODAL_INFO_ID, B.Fixed_Hint (CH.Target_Size), B.Fixed_Hint (CH.Target_Size));
                     B.End_Box (Modal_Tree);
                     B.Add_Label (Modal_Tree, "You can add another method anytime.", B.Muted_Text);
                  B.End_Box (Modal_Tree);
               B.End_Box (Modal_Tree);
               B.Begin_Panel (Modal_Tree, Sunken => True, Padding => 10, Spacing => Metrics.Space_S);
                  B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                     B.Add_Block (Modal_Tree, MODAL_WIZ_PASS_ICO_ID, B.Fixed_Hint (26), B.Fixed_Hint (26));
                     B.Add_Radio (Modal_Tree, "Password", Wiz_Method = Wiz_Passphrase, CTL_WIZ_METH_PASS);
                  B.End_Box (Modal_Tree);
                  B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                     B.Add_Block (Modal_Tree, MODAL_WIZ_HW_ICO_ID, B.Fixed_Hint (26), B.Fixed_Hint (26));
                     B.Add_Radio (Modal_Tree, "Security Key", Wiz_Method = Wiz_HW_Key, CTL_WIZ_METH_HW);
                     if HW_Ready then
                        B.Add_Badge (Modal_Tree, "Connected", B.Badge_Good);
                     else
                        B.Add_Badge (Modal_Tree, "Plug in key", B.Badge_Neutral);
                     end if;
                     B.Add_Block (Modal_Tree, MODAL_INFO3_ID, B.Fixed_Hint (CH.Target_Size), B.Fixed_Hint (CH.Target_Size));
                  B.End_Box (Modal_Tree);
                  B.Add_Label
                    (Modal_Tree,
                     (if HW_Ready then "      Your USB security key is ready to use."
                      else "      Use a USB key like a YubiKey."),
                     B.Muted_Text);
               B.End_Box (Modal_Tree);
               if Modal_Error_Len > 0 then
                  B.Add_Badge (Modal_Tree, Modal_Error_Buf (1 .. Modal_Error_Len), B.Badge_Danger);
               end if;
               B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
                  B.Add_Glue (Modal_Tree);
                  BR.Add_Button (Modal_Tree, "Cancel", CTL_MODAL_CANCEL, Shortcut => +Keys.Escape);
                  BR.Add_Button (Modal_Tree, "Next", CTL_MODAL_SUBMIT,
                                 Tone => B.Button_Accent, Shortcut => +Keys.Enter);
               B.End_Box (Modal_Tree);
            B.End_Box (Modal_Tree);

         when Wiz_Credentials =>
            B.Begin_Modal (Modal_Tree,
                           "Create " & Tier_Title (Active_Tier) & "  (Step 2 of 3)",
                           Min_Width => 500, Spacing => Metrics.Space_S);
               if Wiz_Method = Wiz_Passphrase then
                  B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Align => B.Align_Center, Width_Growth => B.Fill);
                     B.Add_Block (Modal_Tree, MODAL_WIZ_ICON_ID, B.Fixed_Hint (36), B.Fixed_Hint (36));
                     B.Add_Label (Modal_Tree, "Set your passphrase", B.Heading_Text);
                     B.Add_Block (Modal_Tree, MODAL_INFO_ID, B.Fixed_Hint (CH.Target_Size), B.Fixed_Hint (CH.Target_Size));
                  B.End_Box (Modal_Tree);
                  B.Add_Label (Modal_Tree, "Passphrase (at least 8 characters):");
                  B.Add_Block (Modal_Tree, CTL_MODAL_FIELD1,
                               B.Expand_Hint (Minimum => 260, Preferred => 440),
                               B.Fixed_Hint (Metrics.Default_Input_Height));
                  if Secret_Edits.Length (Secret_Input) > 0 then
                     declare
                        Str : constant M.Passphrase_Strength :=
                          M.Evaluate_Passphrase_Strength (Secret_Edits.Content (Secret_Input));
                        Tone : constant B.Badge_Tone :=
                          (case Str is
                              when M.Pass_Strong => B.Badge_Good,
                              when M.Pass_Fair   => B.Badge_Neutral,
                              when others        => B.Badge_Danger);
                     begin
                        B.Add_Badge (Modal_Tree, "Strength: " & M.Strength_Label (Str), Tone);
                     end;
                  end if;
                  B.Add_Label (Modal_Tree, "Confirm passphrase:");
                  B.Add_Block (Modal_Tree, CTL_MODAL_FIELD2,
                               B.Expand_Hint (Minimum => 260, Preferred => 440),
                               B.Fixed_Hint (Metrics.Default_Input_Height));
                  if Secret_Edits.Length (Confirm_Input) > 0 then
                     if Secret_Edits.Content (Secret_Input) = Secret_Edits.Content (Confirm_Input)
                       and then Secret_Edits.Length (Secret_Input) >= 8
                     then
                        B.Add_Badge (Modal_Tree, "Passphrases match", B.Badge_Good);
                     elsif Secret_Edits.Content (Secret_Input) /= Secret_Edits.Content (Confirm_Input) then
                        B.Add_Badge (Modal_Tree, "Passphrases do not match yet", B.Badge_Danger);
                     end if;
                  end if;
               else
                  B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Align => B.Align_Center, Width_Growth => B.Fill);
                     B.Add_Block (Modal_Tree, MODAL_WIZ_ICON_ID, B.Fixed_Hint (36), B.Fixed_Hint (36));
                     B.Begin_Column (Modal_Tree, Spacing => 2, Width_Growth => B.Fill);
                        B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_S, Align => B.Align_Center);
                           B.Add_Label (Modal_Tree, "Pair your security key", B.Heading_Text);
                           B.Add_Block (Modal_Tree, MODAL_INFO_ID, B.Fixed_Hint (CH.Target_Size), B.Fixed_Hint (CH.Target_Size));
                        B.End_Box (Modal_Tree);
                        B.Add_Badge (Modal_Tree, "USB Security Key Ready", B.Badge_Good);
                     B.End_Box (Modal_Tree);
                  B.End_Box (Modal_Tree);
                  B.Add_Wrapping_Label
                    (Modal_Tree, "Enter your security key PIN to link it to this vault.", B.Muted_Text);
                  B.Add_Label (Modal_Tree, (if HW_FIDO2 then "Security key PIN:" else "Security key PIN (6-8 digits):"));
                  B.Add_Block (Modal_Tree, CTL_MODAL_FIELD1,
                               B.Expand_Hint (Minimum => 260, Preferred => 440),
                               B.Fixed_Hint (Metrics.Default_Input_Height));
               end if;
               if Modal_Error_Len > 0 then
                  B.Add_Badge (Modal_Tree, Modal_Error_Buf (1 .. Modal_Error_Len), B.Badge_Danger);
               end if;
               B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
                  BR.Add_Button (Modal_Tree, "Back", CTL_WIZ_BACK);
                  B.Add_Glue (Modal_Tree);
                  BR.Add_Button (Modal_Tree, "Cancel", CTL_MODAL_CANCEL, Shortcut => +Keys.Escape);
                  BR.Add_Button (Modal_Tree, "Create Vault", CTL_MODAL_SUBMIT,
                                 Tone => B.Button_Accent, Shortcut => +Keys.Enter);
               B.End_Box (Modal_Tree);
            B.End_Box (Modal_Tree);

         when Wiz_Recovery_Offer =>
            B.Begin_Modal (Modal_Tree, "Create " & Tier_Title (Active_Tier) & "  (Step 3 of 3)",
                           Min_Width => 500, Spacing => Metrics.Space_S);
               B.Add_Badge (Modal_Tree, Tier_Title (Active_Tier) & " created!", B.Badge_Good);
               B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Align => B.Align_Center, Width_Growth => B.Fill);
                  B.Add_Block (Modal_Tree, MODAL_WIZ_ICON_ID, B.Fixed_Hint (36), B.Fixed_Hint (36));
                  B.Add_Label (Modal_Tree, "Recommended: Save a Recovery Key", B.Heading_Text);
                  B.Add_Block (Modal_Tree, MODAL_INFO_ID, B.Fixed_Hint (CH.Target_Size), B.Fixed_Hint (CH.Target_Size));
               B.End_Box (Modal_Tree);
               B.Add_Wrapping_Label
                 (Modal_Tree,
                  "Keep a backup key in case you forget your passphrase or lose your security key.",
                  B.Muted_Text);
               if Wiz_Method = Wiz_HW_Key then
                  B.Add_Badge (Modal_Tree, "Strongly recommended for security keys", B.Badge_Neutral);
               end if;
               if Modal_Error_Len > 0 then
                  B.Add_Badge (Modal_Tree, Modal_Error_Buf (1 .. Modal_Error_Len), B.Badge_Danger);
               end if;
               B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
                  BR.Add_Button (Modal_Tree, "Skip for Now", CTL_WIZ_SKIP);
                  B.Add_Glue (Modal_Tree);
                  BR.Add_Button (Modal_Tree, "Generate Recovery Key", CTL_MODAL_SUBMIT,
                                 Tone => B.Button_Accent, Shortcut => +Keys.Enter);
               B.End_Box (Modal_Tree);
            B.End_Box (Modal_Tree);

         when Wiz_Recovery_Show =>
            B.Begin_Modal (Modal_Tree, "Save Your Recovery Key  (Step 3 of 3)",
                           Min_Width => 500, Spacing => Metrics.Space_S);
               B.Add_Badge (Modal_Tree, "Recovery key saved (2 unlock keys active)", B.Badge_Good);
               B.Begin_Panel (Modal_Tree, Sunken => True, Padding => 10, Spacing => Metrics.Space_XS);
                  B.Add_Label (Modal_Tree, "Write this down and store it somewhere safe:", B.Muted_Text);
                  B.Add_Label (Modal_Tree, Recovery_Line1, B.Code_Text);
                  B.Add_Label (Modal_Tree, Recovery_Line2, B.Code_Text);
               B.End_Box (Modal_Tree);
               B.Add_Wrapping_Label
                 (Modal_Tree,
                  "It will not be shown again once you finish. Manage unlock methods anytime in Unlock & Security.",
                  B.Muted_Text);
               B.Begin_Row (Modal_Tree, Width_Growth => B.Fill);
                  B.Add_Glue (Modal_Tree);
                  BR.Add_Button (Modal_Tree, "I Saved It - Finish", CTL_MODAL_SUBMIT,
                                 Tone => B.Button_Accent, Shortcut => +Keys.Enter);
               B.End_Box (Modal_Tree);
            B.End_Box (Modal_Tree);
      end case;

      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);

      if Wiz_Step /= Wiz_Recovery_Show then
         Ico_R := B.Bounds (Modal_Tree, MODAL_WIZ_ICON_ID);
         if Wiz_Step = Wiz_Choose_Method then
            Art.Draw (Icon_Cat, C, Ico_R, Stock.Secrets);
            Art.Draw (Icon_Cat, C, B.Bounds (Modal_Tree, MODAL_WIZ_PASS_ICO_ID), Stock.Authn);
            Art.Draw
              (Icon_Cat, C, B.Bounds (Modal_Tree, MODAL_WIZ_HW_ICO_ID), Stock.Key_Fob,
               Badge => (if HW_Ready then Dot_Badge (Colors.good) else IB.No_Badge));
            Draw_Help_Bubble
              (C, CTL_HELP_WIZ_VAULT, B.Bounds (Modal_Tree, MODAL_INFO_ID), Colors,
               Title  => "Vault Encryption",
               Detail => "Encrypted with FIPS 140-3 AES-256-GCM" & ASCII.LF &
                         "Secrets are sealed in a CBVT v2 file on disk and encrypted in memory with a per-session key.");
            Draw_Help_Bubble
              (C, CTL_HELP_WIZ_HW, B.Bounds (Modal_Tree, MODAL_INFO3_ID), Colors,
               Title  => "Security Key Unlock",
               Detail => (if HW_FIDO2 then "FIDO2 hmac-secret derived inside secrets.svc"
                          else "PIV Slot 9D P-256 ECDH derived on your key") & ASCII.LF &
                         "Your vault key is derived directly with your USB security key. On a reset key, CuBit generates the on-card key automatically.");
         elsif Wiz_Step = Wiz_Credentials and then Wiz_Method = Wiz_HW_Key then
            Art.Draw (Icon_Cat, C, Ico_R, Stock.Key_Fob, Badge => Dot_Badge (Colors.good));
            Draw_Help_Bubble
              (C, CTL_HELP_WIZ_HW, B.Bounds (Modal_Tree, MODAL_INFO_ID), Colors,
               Title  => "Security Key Setup",
               Detail => (if HW_FIDO2 then "FIDO2 hmac-secret; key never leaves secrets.svc"
                          else "PIV Slot 9D P-256 ECDH; key never leaves secrets.svc") & ASCII.LF &
                         "Enter your key's PIN. If Slot 9D is empty, CuBit generates an ECC P-256 key directly inside your security key.");
         elsif Wiz_Step = Wiz_Credentials then
            Art.Draw (Icon_Cat, C, Ico_R, Stock.Secrets);
            Draw_Help_Bubble
              (C, CTL_HELP_WIZ_PASS, B.Bounds (Modal_Tree, MODAL_INFO_ID), Colors,
               Title  => "Passphrase Encryption",
               Detail => "FIPS 140-3 PBKDF2-HMAC-SHA384 + AES-256-GCM" & ASCII.LF &
                         "Your passphrase is never stored on disk; it unlocks a randomly generated 256-bit vault master key.");
         elsif Wiz_Step = Wiz_Recovery_Offer then
            Art.Draw (Icon_Cat, C, Ico_R, Stock.Private_Key, Badge => Dot_Badge (Colors.good));
            Draw_Help_Bubble
              (C, CTL_HELP_REC, B.Bounds (Modal_Tree, MODAL_INFO_ID), Colors,
               Title  => "Recovery Key",
               Detail => "256-bit offline backup key (HKDF-SHA384)" & ASCII.LF &
                         "Write this down and keep it somewhere safe so you can regain access if you lose your passphrase or security key.");
         end if;
      end if;

      if Wiz_Step = Wiz_Credentials then
         Field1 := B.Bounds (Modal_Tree, CTL_MODAL_FIELD1);
         CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD1, Field1, Mod_R, CuBit.UI.Pointer_Text);
         CuBit.UI.Draw_Text_Edit_Field
           (C, Field1, Colors, Secret_Edits.Content (Secret_Input),
            Secret_Edits.Cursor (Secret_Input) - 1,
            Secret_Edits.Selection_First (Secret_Input) - 1,
            Secret_Edits.Selection_Last (Secret_Input) - 1,
            focused => (Wiz_Method = Wiz_HW_Key or else Focus_Field = 1),
            hot => False, masked => True, mask => CuBit.UI.Per_Character,
            placeholder => (if Wiz_Method = Wiz_Passphrase then "New vault passphrase"
                            elsif HW_FIDO2 then "FIDO2 PIN" else "PIV 6-8 digit PIN"));
         if Wiz_Method = Wiz_Passphrase then
            Field2 := B.Bounds (Modal_Tree, CTL_MODAL_FIELD2);
            CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD2, Field2, Mod_R, CuBit.UI.Pointer_Text);
            CuBit.UI.Draw_Text_Edit_Field
              (C, Field2, Colors, Secret_Edits.Content (Confirm_Input),
               Secret_Edits.Cursor (Confirm_Input) - 1,
               Secret_Edits.Selection_First (Confirm_Input) - 1,
               Secret_Edits.Selection_Last (Confirm_Input) - 1,
               focused => Focus_Field = 2, hot => False, masked => True, mask => CuBit.UI.Per_Character,
               placeholder => "Confirm passphrase");
         end if;
      end if;
   end Render_Create_Wizard_Modal;

   procedure Render_Unlock_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R, Field1   : CuBit.UI.Rect;
      Cur_Info        : M.Tier_Summary renames Tiers (Active_Tier);
      Show_Pass       : constant Boolean := Has_Passphrase_Factor (Cur_Info);
      Show_HW         : constant Boolean := Has_HW_Factor (Cur_Info);
      Show_Rec        : constant Boolean := Has_Recovery_Factor (Cur_Info);
      Show_TPM        : constant Boolean := Cur_Info.TPM_Sealed;
      Multi_Methods   : constant Boolean := Enrolled_Factor_Count (Cur_Info, Include_TPM => True) > 1;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Unlock " & Tier_Title (Active_Tier), Min_Width => 460, Spacing => Metrics.Space_S);
         if Multi_Methods then
            B.Add_Label (Modal_Tree, "How do you want to unlock this vault?", B.Muted_Text);
            B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
               if Show_HW then
                  B.Add_Radio (Modal_Tree, "Security Key", Unlock_Mode = Factor_HW_Key, CTL_MODAL_FACTOR_HW);
               end if;
               if Show_Pass then
                  B.Add_Radio (Modal_Tree, "Passphrase", Unlock_Mode = Factor_Passphrase, CTL_MODAL_FACTOR_PASS);
               end if;
               if Show_Rec then
                  B.Add_Radio (Modal_Tree, "Recovery Key", Unlock_Mode = Factor_Recovery_HKDF, CTL_MODAL_FACTOR_REC);
               end if;
               if Show_TPM then
                  B.Add_Radio (Modal_Tree, "This Device", Unlock_Mode = Factor_TPM, CTL_MODAL_FACTOR_TPM);
               end if;
            B.End_Box (Modal_Tree);
         end if;
         if Unlock_Mode = Factor_TPM then
            B.Add_Wrapping_Label
              (Modal_Tree,
               "Unlock automatically using this device's security chip.",
               B.Muted_Text);
         else
            B.Add_Label (Modal_Tree,
                         (if Unlock_Mode = Factor_HW_Key then "Security key PIN:"
                          elsif Unlock_Mode = Factor_Recovery_HKDF then "Recovery key:"
                          else "Passphrase:"));
            B.Add_Block (Modal_Tree, CTL_MODAL_FIELD1,
                         B.Expand_Hint (Minimum => 240, Preferred => 400),
                         B.Fixed_Hint (Metrics.Default_Input_Height));
         end if;
         if Modal_Error_Len > 0 then
            B.Add_Badge (Modal_Tree, Modal_Error_Buf (1 .. Modal_Error_Len), B.Badge_Danger);
         end if;
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Unlock", CTL_MODAL_SUBMIT,
                           Tone => B.Button_Accent, Shortcut => +Keys.Enter);
            BR.Add_Button (Modal_Tree, "Cancel", CTL_MODAL_CANCEL, Shortcut => +Keys.Escape);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);

      if Unlock_Mode /= Factor_TPM then
         Field1 := B.Bounds (Modal_Tree, CTL_MODAL_FIELD1);
         CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD1, Field1, Mod_R, CuBit.UI.Pointer_Text);
         CuBit.UI.Draw_Text_Edit_Field
           (C, Field1, Colors, Secret_Edits.Content (Secret_Input),
            Secret_Edits.Cursor (Secret_Input) - 1,
            Secret_Edits.Selection_First (Secret_Input) - 1,
            Secret_Edits.Selection_Last (Secret_Input) - 1,
            focused => True, hot => False, masked => True, mask => CuBit.UI.Per_Character,
            placeholder => (if Unlock_Mode = Factor_HW_Key then "Enter security key PIN"
                            elsif Unlock_Mode = Factor_Recovery_HKDF then "XXXX-XXXX-..."
                            else "Enter passphrase"));
      end if;
   end Render_Unlock_Modal;

   procedure Render_HW_PIN_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R, Field_R : CuBit.UI.Rect;
      Is_FIDO : constant Boolean := Pending_HW_Factor = SP.HW_Factor_FIDO2_HMAC;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Pair Security Key", Min_Width => 460, Spacing => Metrics.Space_S);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Align => B.Align_Center, Width_Growth => B.Fill);
            B.Add_Block (Modal_Tree, MODAL_WIZ_ICON_ID, B.Fixed_Hint (36), B.Fixed_Hint (36));
            B.Begin_Column (Modal_Tree, Spacing => 2, Width_Growth => B.Fill);
               B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_S, Align => B.Align_Center);
                  B.Add_Label (Modal_Tree, "Enter your security key PIN", B.Heading_Text);
                  B.Add_Block (Modal_Tree, MODAL_INFO_ID, B.Fixed_Hint (CH.Target_Size), B.Fixed_Hint (CH.Target_Size));
               B.End_Box (Modal_Tree);
               B.Add_Badge (Modal_Tree, "USB Security Key Ready", B.Badge_Good);
            B.End_Box (Modal_Tree);
         B.End_Box (Modal_Tree);
         B.Add_Block (Modal_Tree, CTL_MODAL_FIELD1,
                      B.Expand_Hint (Minimum => 240, Preferred => 400),
                      B.Fixed_Hint (Metrics.Default_Input_Height));
         if Modal_Error_Len > 0 then
            B.Add_Badge (Modal_Tree, Modal_Error_Buf (1 .. Modal_Error_Len), B.Badge_Danger);
         end if;
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Pair Key", CTL_MODAL_SUBMIT,
                           Tone => B.Button_Accent, Shortcut => +Keys.Enter);
            BR.Add_Button (Modal_Tree, "Cancel", CTL_MODAL_CANCEL, Shortcut => +Keys.Escape);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);

      Art.Draw (Icon_Cat, C, B.Bounds (Modal_Tree, MODAL_WIZ_ICON_ID), Stock.Key_Fob, Badge => Dot_Badge (Colors.good));
      Draw_Help_Bubble
        (C, CTL_HELP_PIN, B.Bounds (Modal_Tree, MODAL_INFO_ID), Colors,
         Title  => "Security Key Pairing",
         Detail => (if Is_FIDO then "FIDO2 hmac-secret derived inside secrets.svc"
                    else "PIV Slot 9D P-256 ECDH derived on your key") & ASCII.LF &
                   "Your security key adds a hardware unlock slot to this vault. On a freshly reset key, CuBit generates the on-card key automatically.");

      Field_R := B.Bounds (Modal_Tree, CTL_MODAL_FIELD1);
      CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD1, Field_R, Mod_R, CuBit.UI.Pointer_Text);
      CuBit.UI.Draw_Text_Edit_Field
        (C, Field_R, Colors, Secret_Edits.Content (Secret_Input),
         Secret_Edits.Cursor (Secret_Input) - 1,
         Secret_Edits.Selection_First (Secret_Input) - 1,
         Secret_Edits.Selection_Last (Secret_Input) - 1,
         focused => True, hot => False, masked => True, mask => CuBit.UI.Per_Character,
         placeholder => (if Is_FIDO then "Security key PIN" else "Security key PIN (6-8 digits)"));
   end Render_HW_PIN_Modal;

   procedure Render_Store_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R, Field1, Field2 : CuBit.UI.Rect;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Save a Secret", Min_Width => 450, Spacing => Metrics.Space_S);
         B.Add_Label (Modal_Tree, "Secret name:");
         B.Add_Block (Modal_Tree, CTL_MODAL_FIELD1,
                      B.Expand_Hint (Minimum => 240, Preferred => 400),
                      B.Fixed_Hint (Metrics.Default_Input_Height));
         B.Add_Gap (Modal_Tree, Metrics.Space_XS);
         B.Add_Label (Modal_Tree, "Secret value:");
         B.Add_Block (Modal_Tree, CTL_MODAL_FIELD2,
                      B.Expand_Hint (Minimum => 240, Preferred => 400),
                      B.Fixed_Hint (Metrics.Default_Input_Height));
         B.Add_Gap (Modal_Tree, Metrics.Space_XS);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Save", CTL_MODAL_SUBMIT,
                           Tone => B.Button_Accent, Shortcut => +Keys.Enter);
            BR.Add_Button (Modal_Tree, "Cancel", CTL_MODAL_CANCEL, Shortcut => +Keys.Escape);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);

      Field1 := B.Bounds (Modal_Tree, CTL_MODAL_FIELD1);
      CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD1, Field1, Mod_R, CuBit.UI.Pointer_Text);
      CuBit.UI.Draw_Text_Edit_Field
        (C, Field1, Colors, Name_Edits.Content (Name_Input),
         Name_Edits.Cursor (Name_Input) - 1,
         Name_Edits.Selection_First (Name_Input) - 1,
         Name_Edits.Selection_Last (Name_Input) - 1,
         focused => Focus_Field = 1, hot => False, placeholder => "e.g. wifi/home or api/openai");
      Field2 := B.Bounds (Modal_Tree, CTL_MODAL_FIELD2);
      CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD2, Field2, Mod_R, CuBit.UI.Pointer_Text);
      CuBit.UI.Draw_Text_Edit_Field
        (C, Field2, Colors, Secret_Edits.Content (Secret_Input),
         Secret_Edits.Cursor (Secret_Input) - 1,
         Secret_Edits.Selection_First (Secret_Input) - 1,
         Secret_Edits.Selection_Last (Secret_Input) - 1,
         focused => Focus_Field = 2, hot => False, masked => True, mask => CuBit.UI.Per_Character,
         placeholder => "Enter secret value");
   end Render_Store_Modal;

   procedure Render_Recovery_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R : CuBit.UI.Rect;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Your Recovery Key", Min_Width => 480);
         B.Add_Badge (Modal_Tree,
                      (if Recovery_Slot_Enrolled then "Saved to your vault" else "Recovery key ready"),
                      B.Badge_Good);
         B.Begin_Panel (Modal_Tree, Sunken => True, Padding => 10, Spacing => Metrics.Space_XS);
            B.Add_Label (Modal_Tree, "Write this down and store it somewhere safe:", B.Muted_Text);
            B.Add_Label (Modal_Tree, Recovery_Line1, B.Code_Text);
            B.Add_Label (Modal_Tree, Recovery_Line2, B.Code_Text);
         B.End_Box (Modal_Tree);
         B.Add_Wrapping_Label (Modal_Tree,
                               "It will not be shown again once you close this window.", B.Muted_Text);
         B.Begin_Row (Modal_Tree, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Done", CTL_MODAL_CANCEL,
                           Tone => B.Button_Accent, Shortcut => +Keys.Enter);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);
   end Render_Recovery_Modal;

   procedure Render_QR_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R, QR_R, Bar_R : CuBit.UI.Rect;
      Mod_Px : constant Natural := 4;
      Quiet  : constant Natural := 12;
      QR_Box : constant Natural := Auth_QR.Matrix_Size * Mod_Px + Quiet * 2;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Pair Authenticator App", Min_Width => 480);
         B.Begin_Row (Modal_Tree, Spacing => 16, Align => B.Align_Start, Width_Growth => B.Fill);
            B.Add_Block (Modal_Tree, MODAL_QR_BOX_ID,
                         B.Fixed_Hint (QR_Box), B.Fixed_Hint (QR_Box));
            B.Begin_Column (Modal_Tree, Spacing => Metrics.Space_S, Width_Growth => B.Fill);
               B.Add_Label (Modal_Tree, "Current Code:", B.Muted_Text);
               B.Begin_Panel (Modal_Tree, Sunken => True, Padding => 8);
                  B.Add_Label (Modal_Tree,
                               M.Format_TOTP_6 (TOTP_Code_Now) & "   (" &
                               M.Format_Natural (TOTP_Secs_Left) & "s)", B.Code_Text);
               B.End_Box (Modal_Tree);
               B.Add_Block (Modal_Tree, MODAL_TOTP_BAR_ID,
                            B.Expand_Hint (Minimum => 120), B.Fixed_Hint (10));
               B.Add_Label (Modal_Tree, "Scan with your phone app.", B.Muted_Text);
               if QR_Show_Manual and then TOTP_Base32_Len > 0 then
                  declare
                     First_End : constant Natural := Natural'Min (TOTP_Base32_Len, 16);
                  begin
                     B.Add_Label (Modal_Tree, "Manual Key:", B.Muted_Text);
                     B.Add_Label (Modal_Tree, TOTP_Base32_Buf (1 .. First_End), B.Code_Text);
                     if TOTP_Base32_Len > First_End then
                        B.Add_Label (Modal_Tree, TOTP_Base32_Buf (First_End + 1 .. TOTP_Base32_Len),
                                     B.Code_Text);
                     end if;
                  end;
               else
                  B.Add_Button (Modal_Tree, "Show manual key", CTL_QR_TOGGLE_SEED);
               end if;
            B.End_Box (Modal_Tree);
         B.End_Box (Modal_Tree);
         B.Begin_Row (Modal_Tree, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Done", CTL_MODAL_CANCEL,
                           Tone => B.Button_Accent, Shortcut => +Keys.Escape);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);

      QR_R := B.Bounds (Modal_Tree, MODAL_QR_BOX_ID);
      Draw_Sunken_Box (C, QR_R, 16#FFFFFF#, Colors);
      if TOTP_QR_OK then
         for Row in Auth_QR.Coord loop
            for Col in Auth_QR.Coord loop
               if TOTP_QR_Matrix (Row, Col) then
                  CuBit.UI.Fill_Rect
                    (C, (QR_R.x + Quiet + Col * Mod_Px, QR_R.y + Quiet + Row * Mod_Px, Mod_Px, Mod_Px),
                     16#000000#);
               end if;
            end loop;
         end loop;
      end if;
      Bar_R := B.Bounds (Modal_Tree, MODAL_TOTP_BAR_ID);
      Draw_Sunken_Bar (C, Bar_R, Colors, (TOTP_Secs_Left * 100) / 30,
                       (if TOTP_Secs_Left <= 5 then Colors.danger else Colors.good));
   end Render_QR_Modal;

   procedure Render_Forget_Confirm_Modal
     (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme)
   is
      Mod_R      : CuBit.UI.Rect;
      Target_Str : constant String :=
        (if Pending_Forget_Len > 0 then Pending_Forget_Name (1 .. Pending_Forget_Len) else "secret");
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Delete Secret?", Danger => True, Min_Width => 400);
         B.Add_Wrapping_Label (Modal_Tree, "Permanently delete """ & Target_Str & """?");
         B.Add_Wrapping_Label (Modal_Tree, "This cannot be undone.", B.Muted_Text);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Cancel", CTL_MODAL_CANCEL, Shortcut => +Keys.Escape);
            BR.Add_Button (Modal_Tree, "Delete", CTL_MODAL_SUBMIT,
                           Tone => B.Button_Danger, Shortcut => +Keys.Enter);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);
   end Render_Forget_Confirm_Modal;

   procedure Render_Details_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R    : CuBit.UI.Rect;
      Cur_Info : M.Tier_Summary renames Tiers (Active_Tier);
      Sys_Info : M.Tier_Summary renames Tiers (M.Tier_System);

      procedure Add_KV_Panel (Title, L1, L2, L3 : String) is
      begin
         B.Begin_Panel (Modal_Tree, Sunken => True, Padding => 8, Spacing => Metrics.Space_XS);
            B.Add_Label (Modal_Tree, Title, B.Heading_Text);
            B.Add_Label (Modal_Tree, L1, B.Code_Text, Fill => True);
            B.Add_Label (Modal_Tree, L2, B.Code_Text, Fill => True);
            B.Add_Label (Modal_Tree, L3, B.Muted_Text, Fill => True);
         B.End_Box (Modal_Tree);
      end Add_KV_Panel;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Technical Details (FIPS 140-3 & Vault Internals)",
                     Min_Width => 600, Spacing => Metrics.Space_M);
         Add_KV_Panel
           ("Cryptographic Envelope",
            "Tier: " & Tier_Tech_Name (Active_Tier) & " | CBVT v2 | AES-256-GCM",
            "KDFs: PBKDF2-HMAC-SHA384 (600k) + HKDF-SHA384",
            "Gen #" & M.Format_Natural (Natural (Cur_Info.Generation mod 1_000_000))
            & " | Failed unlocks: " & M.Format_Natural (Natural (Cur_Info.Total_Failures mod 100_000))
            & " | HW-Only: " & (if Cur_Info.Hardware_Only then "On" else "Off"));
         Add_KV_Panel
           ("Key-Encryption Key (KEK) Slots ("
            & M.Format_Natural (M.Enrolled_Slot_Count (Cur_Info.Slot_Mask)) & "/4 Active)",
            "Passphrase: " & (if M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_Passphrase) then "Active" else "Empty")
            & "   | Recovery Key: " & (if M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_Recovery_Key) then "Active" else "Empty"),
            "Hardware Key: " & (if Cur_Info.FIDO2_Enrolled then "FIDO2 hmac-secret"
                                elsif Cur_Info.PIV_ECDH_Enrolled then "PIV 9D ECDH"
                                elsif M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_Hardware_Key) then "Active"
                                else "Empty")
            & " | TPM: " & (if Cur_Info.TPM_Anti_Rollback and then Cur_Info.PCR_Policy_Bound
                            then "PCR-Bound NV"
                            elsif Cur_Info.TPM_Anti_Rollback then "NV Active"
                            else "Degraded (No TPM)"),
            "Anti-lockout: final active KEK slot cannot be revoked.");
         Add_KV_Panel
           ("Services & Tier Isolation",
            "secrets.svc: " & (if Has_Secrets then "Live" else "Off")
            & " | hwkey.svc: " & (if HW_Online then "On" else "Off")
            & " | clock.svc: " & (if Has_Clock then "Live" else "Fallback"),
            "System Tier (Tier_System): "
            & (if Sys_Info.Denied then "TCB Only (Denied)"
               elsif not Sys_Info.Locked then "Unlocked (TCB)" else "Sealed (TCB)")
            & " | IOMMU: " & (if Cur_Info.IOMMU_Active then "Active" else "Degraded"),
            "Values masked at rest (timed reveal/copy) | "
            & M.Format_Natural (Room_Count) & " trust.zone.* rules");
         B.Begin_Row (Modal_Tree, Width_Growth => B.Fill);
            BR.Add_Button (Modal_Tree, "Refresh", CTL_REFRESH, Shortcut => +Keys.F5);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Close", CTL_MODAL_CANCEL,
                           Tone => B.Button_Accent, Shortcut => +Keys.Escape);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);
   end Render_Details_Modal;

   procedure Render_Step_Up_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R, Field_R : CuBit.UI.Rect;
      Cur_Info       : M.Tier_Summary renames Tiers (Active_Tier);
      Show_Pass      : constant Boolean := Has_Passphrase_Factor (Cur_Info);
      Show_HW        : constant Boolean := Has_HW_Factor (Cur_Info);
      Show_Rec       : constant Boolean := Has_Recovery_Factor (Cur_Info);
      Multi_Methods  : constant Boolean := Enrolled_Factor_Count (Cur_Info, Include_TPM => False) > 1;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Confirm Your Identity", Min_Width => 450, Spacing => Metrics.Space_S);
         if Multi_Methods then
            B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
               if Show_HW then
                  B.Add_Radio (Modal_Tree, "Security Key", Unlock_Mode = Factor_HW_Key, CTL_MODAL_FACTOR_HW);
               end if;
               if Show_Pass then
                  B.Add_Radio (Modal_Tree, "Passphrase", Unlock_Mode = Factor_Passphrase, CTL_MODAL_FACTOR_PASS);
               end if;
               if Show_Rec then
                  B.Add_Radio (Modal_Tree, "Recovery Key", Unlock_Mode = Factor_Recovery_HKDF, CTL_MODAL_FACTOR_REC);
               end if;
            B.End_Box (Modal_Tree);
         end if;
         B.Add_Label
           (Modal_Tree,
            (if Unlock_Mode = Factor_HW_Key then "Enter your security key PIN to continue:"
             elsif Unlock_Mode = Factor_Recovery_HKDF then "Enter your recovery key to continue:"
             else "Enter your passphrase to continue:"),
            B.Muted_Text);
         B.Add_Block (Modal_Tree, CTL_MODAL_FIELD1,
                      B.Expand_Hint (Minimum => 240, Preferred => 400),
                      B.Fixed_Hint (Metrics.Default_Input_Height));
         if Modal_Error_Len > 0 then
            B.Add_Badge (Modal_Tree, Modal_Error_Buf (1 .. Modal_Error_Len), B.Badge_Danger);
         end if;
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Confirm", CTL_MODAL_SUBMIT,
                           Tone => B.Button_Accent, Shortcut => +Keys.Enter);
            BR.Add_Button (Modal_Tree, "Cancel", CTL_MODAL_CANCEL, Shortcut => +Keys.Escape);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);

      Field_R := B.Bounds (Modal_Tree, CTL_MODAL_FIELD1);
      CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD1, Field_R, Mod_R, CuBit.UI.Pointer_Text);
      CuBit.UI.Draw_Text_Edit_Field
        (C, Field_R, Colors, Secret_Edits.Content (Secret_Input),
         Secret_Edits.Cursor (Secret_Input) - 1,
         Secret_Edits.Selection_First (Secret_Input) - 1,
         Secret_Edits.Selection_Last (Secret_Input) - 1,
         focused => True, hot => False, masked => True, mask => CuBit.UI.Per_Character,
         placeholder => (if Unlock_Mode = Factor_HW_Key then "Security key PIN"
                         elsif Unlock_Mode = Factor_Recovery_HKDF then "XXXX-XXXX-..."
                         else "Passphrase"));
   end Render_Step_Up_Modal;

   procedure Render_Reveal_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R    : CuBit.UI.Rect;
      Res      : CuBit.UI.Widget_Result;
      Now      : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Rem_S    : constant Natural :=
        (if Reveal_Hide_At_Ms > Now then Natural ((Reveal_Hide_At_Ms - Now + 999) / 1_000) else 0);
      Btn_H    : constant Natural := Metrics.Default_Button_Height;
      Copy_W   : constant Natural :=
        (if Copy_Icon_OK then Icons.Icon_Button_Width ("Copy", 16)
         else CuBit.UI.Widgets.Button_Width ("Copy"));
      Hide_W   : constant Natural :=
        (if Eye_Off_Icon_OK then Icons.Icon_Button_Width ("Hide", 18, +Keys.Escape)
         else CuBit.UI.Widgets.Button_Width ("Hide", +Keys.Escape));
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, Revealed_Name (1 .. Revealed_Name_Len), Min_Width => 450, Spacing => Metrics.Space_S);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_S, Align => B.Align_Center);
            B.Add_Block (Modal_Tree, MODAL_WIZ_ICON_ID, B.Fixed_Hint (24), B.Fixed_Hint (24));
            B.Add_Badge (Modal_Tree, "Hides in " & M.Format_Natural (Rem_S) & "s", B.Badge_Good);
         B.End_Box (Modal_Tree);
         B.Begin_Panel (Modal_Tree, Sunken => True, Padding => 10);
            B.Add_Label (Modal_Tree, Revealed_Value (1 .. Revealed_Val_Len), B.Code_Text);
         B.End_Box (Modal_Tree);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            if Copy_Icon_OK then
               B.Add_Block (Modal_Tree, CTL_REVEAL_COPY, B.Fixed_Hint (Copy_W), B.Fixed_Hint (Btn_H));
            else
               BR.Add_Button (Modal_Tree, "Copy", CTL_REVEAL_COPY);
            end if;
            B.Add_Glue (Modal_Tree);
            if Eye_Off_Icon_OK then
               B.Add_Block (Modal_Tree, CTL_MODAL_CANCEL, B.Fixed_Hint (Hide_W), B.Fixed_Hint (Btn_H));
            else
               BR.Add_Button (Modal_Tree, "Hide", CTL_MODAL_CANCEL,
                              Tone => B.Button_Accent, Shortcut => +Keys.Escape);
            end if;
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);

      Art.Draw (Icon_Cat, C, B.Bounds (Modal_Tree, MODAL_WIZ_ICON_ID), Stock.Eye);
      if Copy_Icon_OK then
         Icons.Icon_Button
           (C, UI, Controls, CTL_REVEAL_COPY, B.Bounds (Modal_Tree, CTL_REVEAL_COPY), Mod_R, Colors,
            Ico_Btn_Copy, Res, Label => "Copy", Icon_Size => 16, Use_Tint => False,
            Accessible_Name => "Copy");
      end if;
      if Eye_Off_Icon_OK then
         Icons.Icon_Button
           (C, UI, Controls, CTL_MODAL_CANCEL, B.Bounds (Modal_Tree, CTL_MODAL_CANCEL), Mod_R, Colors,
            Ico_Btn_Eye_Off, Res, Label => "Hide", Icon_Size => 18, Use_Tint => False,
            Hint => +Keys.Escape, Shade => KC.Accent, Accessible_Name => "Hide");
      end if;
   end Render_Reveal_Modal;

   procedure Render_Backup_Pass_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R, Field_R : CuBit.UI.Rect;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal
        (Modal_Tree,
         (if Backup_Is_Export then "Encrypt Vault Backup" else "Restore Vault Backup"),
         Min_Width => 460);
         B.Add_Label (Modal_Tree, "File: " & Backup_Path_Buf (1 .. Backup_Path_Len), B.Muted_Text);
         B.Add_Label
           (Modal_Tree,
            (if Backup_Is_Export then "Choose a backup passphrase (min 8 chars):"
             else "Enter the backup archive passphrase:"));
         B.Add_Block (Modal_Tree, CTL_MODAL_FIELD1,
                      B.Expand_Hint (Minimum => 240, Preferred => 400),
                      B.Fixed_Hint (Metrics.Default_Input_Height));
         if Backup_Is_Export and then Secret_Edits.Length (Secret_Input) > 0 then
            declare
               Str : constant M.Passphrase_Strength :=
                 M.Evaluate_Passphrase_Strength (Secret_Edits.Content (Secret_Input));
               Tone : constant B.Badge_Tone :=
                 (case Str is
                     when M.Pass_Strong => B.Badge_Good,
                     when M.Pass_Fair   => B.Badge_Neutral,
                     when others        => B.Badge_Danger);
            begin
               B.Add_Badge (Modal_Tree, "Strength: " & M.Strength_Label (Str), Tone);
            end;
         end if;
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, (if Backup_Is_Export then "Export Backup" else "Restore Backup"),
                           CTL_MODAL_SUBMIT, Tone => B.Button_Accent, Shortcut => +Keys.Enter);
            BR.Add_Button (Modal_Tree, "Cancel", CTL_MODAL_CANCEL, Shortcut => +Keys.Escape);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);

      Field_R := B.Bounds (Modal_Tree, CTL_MODAL_FIELD1);
      CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD1, Field_R, Mod_R, CuBit.UI.Pointer_Text);
      CuBit.UI.Draw_Text_Edit_Field
        (C, Field_R, Colors, Secret_Edits.Content (Secret_Input),
         Secret_Edits.Cursor (Secret_Input) - 1,
         Secret_Edits.Selection_First (Secret_Input) - 1,
         Secret_Edits.Selection_Last (Secret_Input) - 1,
         focused => True, hot => False, masked => True, mask => CuBit.UI.Per_Character,
         placeholder => "Backup passphrase");
   end Render_Backup_Pass_Modal;

   procedure Render_Enroll_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R, Field_R : CuBit.UI.Rect;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Save Password for App", Min_Width => 480, Spacing => Metrics.Space_S);
         B.Add_Badge (Modal_Tree, "Requested by: " & M.Friendly_App_Name (Enroll_Holder (1 .. Enroll_Holder_Len)),
                      B.Badge_Good);
         B.Begin_Panel (Modal_Tree, Sunken => True, Padding => 8, Spacing => Metrics.Space_XS);
            B.Add_Label (Modal_Tree, "Item: " & Enroll_Secret_Name (1 .. Enroll_Name_Len));
            if Enroll_Purpose_Len > 0 then
               B.Add_Label (Modal_Tree, Enroll_Purpose (1 .. Enroll_Purpose_Len), B.Muted_Text);
            end if;
            if Enroll_Target_Count > 0 then
               B.Add_Label (Modal_Tree, "Allowed servers:", B.Muted_Text);
               for K in 1 .. Enroll_Target_Count loop
                  if Enroll_Target_RLen (K) > 0 then
                     B.Add_Label (Modal_Tree, "  " & Enroll_Target_Row (K) (1 .. Enroll_Target_RLen (K)),
                                  B.Muted_Text);
                  end if;
               end loop;
            end if;
         B.End_Box (Modal_Tree);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_L, Width_Growth => B.Fill);
            B.Add_Radio (Modal_Tree, "Zone Vault", Enroll_Tier = M.Tier_Domain, CTL_ENROLL_TIER_DM);
            B.Add_Radio (Modal_Tree, "Personal Vault", Enroll_Tier = M.Tier_Vault, CTL_ENROLL_TIER_VL);
         B.End_Box (Modal_Tree);
         B.Add_Label (Modal_Tree, "Password:");
         B.Add_Block (Modal_Tree, CTL_MODAL_FIELD1,
                      B.Expand_Hint (Minimum => 260, Preferred => 420),
                      B.Fixed_Hint (Metrics.Default_Input_Height));
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Save", CTL_MODAL_SUBMIT,
                           Tone => B.Button_Accent, Shortcut => +Keys.Enter);
            BR.Add_Button (Modal_Tree, "Cancel", CTL_MODAL_CANCEL, Shortcut => +Keys.Escape);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);

      Field_R := B.Bounds (Modal_Tree, CTL_MODAL_FIELD1);
      CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD1, Field_R, Mod_R, CuBit.UI.Pointer_Text);
      CuBit.UI.Draw_Text_Edit_Field
        (C, Field_R, Colors, Secret_Edits.Content (Secret_Input),
         Secret_Edits.Cursor (Secret_Input) - 1,
         Secret_Edits.Selection_First (Secret_Input) - 1,
         Secret_Edits.Selection_Last (Secret_Input) - 1,
         focused => True, hot => False, masked => True, mask => CuBit.UI.Per_Character,
         placeholder => "Enter password");
   end Render_Enroll_Modal;

   ---------------------------------------------------------------------------
   --  6. Clean, User-Story-First Main Window
   ---------------------------------------------------------------------------
   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      pragma Unreferenced (Damage);
      C        : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg);
      Colors   : constant CuBit.UI.Theme  := CuBit.UI.Current_Theme;
      Full_R   : constant CuBit.UI.Rect   := CuBit.UI.App.Full_Rect (Win_Arg);
      Menu_H   : constant Natural := Metrics.Menu_Bar_Height;
      Status_H : constant Natural := Metrics.Compact_Row_Height;
      Btn_H    : constant Natural := Metrics.Default_Button_Height;
      Badge_H  : constant Natural := Metrics.Default_Badge_Height;
      Body_Y   : constant Natural := Full_R.y + Menu_H + Metrics.Space_M;
      Body_H   : constant Natural :=
        (if Full_R.h > Menu_H + Status_H + 2 * Metrics.Space_M
         then Full_R.h - Menu_H - Status_H - 2 * Metrics.Space_M else 300);
      Side_W   : constant Natural := 212;
      Menu_R   : constant CuBit.UI.Rect := (Full_R.x, Full_R.y, Full_R.w, Menu_H);
      Side_R   : constant CuBit.UI.Rect := (Metrics.Space_M, Body_Y, Side_W, Body_H);
      Main_X   : constant Natural := Side_R.x + Side_R.w + Metrics.Space_M;
      Main_W   : constant Natural := (if Full_R.w > Main_X + Metrics.Space_M then Full_R.w - Main_X - Metrics.Space_M else 400);
      Main_R   : constant CuBit.UI.Rect := (Main_X, Body_Y, Main_W, Body_H);
      Status_R : constant CuBit.UI.Rect := (0, Full_R.h - Status_H, Full_R.w, Status_H);
      Text_H   : constant Natural := CuBit.UI.UI_Text_Height;
      Dark     : constant Boolean := CuBit.UI.Is_Dark_Theme (Colors);
      Res      : CuBit.UI.Widget_Result;
      Cur_Info : M.Tier_Summary renames Tiers (Active_Tier);
      Unlocked : constant Boolean := Has_Secrets and then not Cur_Info.Denied and then not Cur_Info.Locked;
      Slot_N   : constant Natural := M.Enrolled_Slot_Count (Cur_Info.Slot_Mask);
   begin
      CuBit.UI.State.Begin_Frame (UI);
      CuBit.UI.Controls.Clear (Controls);
      Tips.Clear (Tip_Tbl);
      CuBit.UI.Fill_Rect (C, Full_R, Colors.face);

      -----------------------------------------------------------------------
      --  A. Left Sidebar: My Vaults + Rooms + View Details [D]
      -----------------------------------------------------------------------
      Draw_Raised_Box (C, Side_R, Colors);
      declare
         SX : constant Natural := Side_R.x + 10;
         SW : constant Natural := Side_R.w - 20;
         SY : Natural := Side_R.y + 10;

         procedure Draw_Vault_Row (T : M.Tier_Id; CID : CuBit.UI.Controls.Control_ID) is
            IR     : constant CuBit.UI.Rect := (SX, SY, SW, 52);
            Is_Sel : constant Boolean := T = Active_Tier;
            Is_Hot : constant Boolean :=
              Active_Modal = No_Modal and then
              CuBit.UI.State.Region_Hit (UI, IR);
            Info   : M.Tier_Summary renames Tiers (T);
            FG     : constant CuBit.UI.Color := (if Is_Sel then Colors.selectionText else Colors.text);
            Sub_FG : constant CuBit.UI.Color := (if Is_Sel then Colors.selectionText else Colors.muted);
            LED_C  : constant CuBit.UI.Color :=
              (if not Has_Secrets or else Info.Denied then Colors.danger
               elsif not Info.Locked then Colors.good
               else Locked_Amber (Colors));
            Sub_Tx : constant String :=
              (if not Has_Secrets or else Info.Denied then "Unavailable"
               elsif not Info.Locked then "Unlocked"
               elsif Is_Fresh_Setup (Info) then "Not created"
               else "Locked");
            Hot_Top : constant CuBit.UI.Color :=
              CuBit.UI.Blend (Colors.highlight, Colors.face, (if Dark then 45 else 155));
            Hot_Bot : constant CuBit.UI.Color :=
              CuBit.UI.Blend (Colors.panel, Colors.face, (if Dark then 70 else 55));
         begin
            CuBit.UI.Controls.Add (Controls, CID, IR, Side_R);
            if Is_Sel then
               CuBit.UI.Fill_Vertical_Gradient (C, IR, Colors.activeTitleTop, Colors.activeTitleBottom);
               CuBit.UI.Stroke_Rect (C, IR, Colors.accent, Colors.darkShadow);
               CuBit.UI.Fill_Rect (C, (IR.x + 1, IR.y + 1, IR.w - 2, 1),
                                   CuBit.UI.Blend (Colors.highlight, Colors.activeTitleTop, 95));
            elsif Is_Hot then
               CuBit.UI.Fill_Vertical_Gradient (C, IR, Hot_Top, Hot_Bot);
               CuBit.UI.Stroke_Rect (C, IR, Colors.accent, Colors.shadow);
            else
               Draw_Raised_Box (C, IR, Colors);
            end if;
            declare
               Ico_R : constant CuBit.UI.Rect := (IR.x + 8, IR.y + 11, 30, 30);
            begin
               case T is
                  when M.Tier_Vault  => Art.Draw (Icon_Cat, C, Ico_R, Stock.Secrets, Badge => Dot_Badge (LED_C));
                  when M.Tier_Domain => Art.Draw (Icon_Cat, C, Ico_R, Stock.Zones,   Badge => Dot_Badge (LED_C));
                  when M.Tier_System => Art.Draw (Icon_Cat, C, Ico_R, Stock.System,  Badge => Dot_Badge (LED_C));
               end case;
            end;
            CuBit.UI.Draw_Emphasis_Text_Transparent
              (CuBit.UI.With_Clip (C, (IR.x + 44, IR.y + 6, IR.w - 50, Text_H)),
               IR.x + 44, IR.y + 6, CuBit.UI.Fit_UI_Text (Tier_Title (T), IR.w - 50), FG);
            Put_UI (C, IR.x + 44, IR.y + 25, IR.w - 50, Sub_Tx, Sub_FG, Colors.face);
            SY := SY + 52;
         end Draw_Vault_Row;
      begin
         CuBit.UI.Draw_Emphasis_Text_Transparent (C, SX, SY, "My Vaults", Colors.text);
         SY := SY + Text_H + 6;
         Draw_Vault_Row (M.Tier_Vault, CTL_TIER_VAULT);
         Draw_Vault_Row (M.Tier_Domain, CTL_TIER_DOMAIN);
         if Has_Secrets and then not Tiers (M.Tier_System).Denied then
            Draw_Vault_Row (M.Tier_System, CTL_TIER_SYSTEM);
         end if;

         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_VIEW_DETAILS, (SX, Side_R.y + Side_R.h - Btn_H - 10, SW, Btn_H), Side_R, Colors,
            "Technical Details", Res, retainedInput => True, hint => +Keys.D);
      end;

      Draw_Raised_Box (C, Main_R, Colors);
      declare
         MX : constant Natural := Main_R.x + 14;
         MW : constant Natural := Main_R.w - 28;
         Y  : Natural := Main_R.y + 12;

         Hero_R     : constant CuBit.UI.Rect := (MX, Y, MW, 60);
         Hero_Top   : constant CuBit.UI.Color :=
           CuBit.UI.Blend (Colors.highlight, Colors.panel, (if Dark then 28 else 120));
         Hero_Bot   : constant CuBit.UI.Color :=
           CuBit.UI.Blend (Colors.shadow, Colors.panel, (if Dark then 28 else 22));
         LED_Col    : constant CuBit.UI.Color :=
           (if not Has_Secrets or else Cur_Info.Denied or else Cur_Info.Vault_Missing_Tamper then Colors.danger
            elsif Unlocked then Colors.good else Locked_Amber (Colors));
         Fresh_Cur  : constant Boolean := Is_Fresh_Setup (Cur_Info);
         Hero_Btn_W : constant Natural :=
           Natural'Max (116,
             (if Unlocked then
                (if Lock_Icon_OK then Icons.Icon_Button_Width ("Lock", 18, +Keys.L)
                 else CuBit.UI.Widgets.Button_Width ("Lock", +Keys.L))
              elsif Fresh_Cur then
                (if Create_Icon_OK then Icons.Icon_Button_Width ("Create Vault", 18, +Keys.U)
                 else CuBit.UI.Widgets.Button_Width ("Create Vault", +Keys.U))
              else
                (if Unlock_Icon_OK then Icons.Icon_Button_Width ("Unlock", 18, +Keys.U)
                 else CuBit.UI.Widgets.Button_Width ("Unlock", +Keys.U))));
         Hero_Btn_R : constant CuBit.UI.Rect :=
           (Hero_R.x + Hero_R.w - Hero_Btn_W - 10, Hero_R.y + (Hero_R.h - Btn_H) / 2, Hero_Btn_W, Btn_H);
         Hero_TW    : constant Natural := (if Hero_Btn_R.x > Hero_R.x + 76 then Hero_Btn_R.x - Hero_R.x - 76 else 160);
         Hero_Badge : constant IB.Badge :=
           (if Cur_Info.Vault_Missing_Tamper then
              (Form => IB.Symbol, Position => IB.Bottom_Right, Fill => Colors.danger, Ink => 16#FFFFFF#, Mark => '!')
            else Dot_Badge (LED_Col));
      begin
         CuBit.UI.Fill_Vertical_Gradient (C, Hero_R, Hero_Top, Hero_Bot);
         CuBit.UI.Stroke_Rect (C, Hero_R, Colors.edge, Colors.darkShadow);
         CuBit.UI.Fill_Rect (C, (Hero_R.x + 1, Hero_R.y + 1, Hero_R.w - 2, 1),
                             CuBit.UI.Blend (Colors.highlight, Hero_Top, (if Dark then 45 else 155)));
         declare
            H_Ico_R : constant CuBit.UI.Rect := (Hero_R.x + 12, Hero_R.y + 10, 40, 40);
         begin
            case Active_Tier is
               when M.Tier_Vault  => Art.Draw (Icon_Cat, C, H_Ico_R, Stock.Secrets, Badge => Hero_Badge);
               when M.Tier_Domain => Art.Draw (Icon_Cat, C, H_Ico_R, Stock.Zones,   Badge => Hero_Badge);
               when M.Tier_System => Art.Draw (Icon_Cat, C, H_Ico_R, Stock.System,  Badge => Hero_Badge);
            end case;
         end;
         CuBit.UI.Draw_Emphasis_Text_Transparent
           (CuBit.UI.With_Clip (C, (Hero_R.x + 64, Hero_R.y + 9, Hero_TW, Text_H)),
            Hero_R.x + 64, Hero_R.y + 9,
            CuBit.UI.Fit_UI_Text
              (Tier_Title (Active_Tier)
               & (if not Has_Secrets or else Cur_Info.Denied then " - Unavailable"
                  elsif Cur_Info.Vault_Missing_Tamper then " - TAMPER ALERT"
                  elsif Unlocked then " - Unlocked"
                  elsif Fresh_Cur then " - Not Created"
                  else " - Locked"), Hero_TW),
            (if Cur_Info.Vault_Missing_Tamper then Colors.danger else Colors.text));
         Put_UI (C, Hero_R.x + 64, Hero_R.y + 32, Hero_TW,
                 (if not Has_Secrets or else Cur_Info.Denied then "Not available in this zone."
                  elsif Cur_Info.Vault_Missing_Tamper then "Vault file is missing. Restore from your backup."
                  elsif Unlocked then M.Format_Natural (Slot_N)
                                      & (if Slot_N = 1 then " unlock method set up" else " unlock methods set up")
                  elsif Fresh_Cur then "Set up this vault to start saving passwords and keys."
                  else "Unlock to view or add items."),
                 (if Cur_Info.Vault_Missing_Tamper then Colors.danger else Colors.muted), Hero_Bot);

         if not Has_Secrets or else Cur_Info.Denied then
            CuBit.UI.Widgets.Disabled_Button (C, Hero_Btn_R, Colors, "Locked");
         elsif Unlocked then
            if Lock_Icon_OK then
               Icons.Icon_Button
                 (C, UI, Controls, CTL_HERO_ACTION, Hero_Btn_R, Main_R, Colors, Ico_Btn_Lock, Res,
                  Label => "Lock", Icon_Size => 18, Use_Tint => False,
                  Hint => +Keys.L, Shade => KC.Danger, Accessible_Name => "Lock Vault");
            else
               CuBit.UI.Widgets.Button (C, UI, Controls, CTL_HERO_ACTION, Hero_Btn_R, Main_R, Colors, "Lock", Res, retainedInput => True, hint => +Keys.L, shade => KC.Danger);
            end if;
         elsif Fresh_Cur then
            if Create_Icon_OK then
               Icons.Icon_Button
                 (C, UI, Controls, CTL_HERO_ACTION, Hero_Btn_R, Main_R, Colors, Ico_Btn_Create, Res,
                  Label => "Create Vault", Icon_Size => 18, Use_Tint => False,
                  Hint => +Keys.U, Shade => KC.Accent, Accessible_Name => "Create Vault");
            else
               CuBit.UI.Widgets.Button (C, UI, Controls, CTL_HERO_ACTION, Hero_Btn_R, Main_R, Colors, "Create Vault", Res, retainedInput => True, hint => +Keys.U, shade => KC.Accent);
            end if;
         else
            if Unlock_Icon_OK then
               Icons.Icon_Button
                 (C, UI, Controls, CTL_HERO_ACTION, Hero_Btn_R, Main_R, Colors, Ico_Btn_Unlock, Res,
                  Label => "Unlock", Icon_Size => 18, Use_Tint => False,
                  Hint => +Keys.U, Shade => KC.Accent, Accessible_Name => "Unlock Vault");
            else
               CuBit.UI.Widgets.Button (C, UI, Controls, CTL_HERO_ACTION, Hero_Btn_R, Main_R, Colors, "Unlock", Res, retainedInput => True, hint => +Keys.U, shade => KC.Accent);
            end if;
         end if;
         Y := Y + Hero_R.h + 10;

         --  B2. 3D-Beveled Tab Strip (Saved Secrets | Unlock & Security | Zones & Backups)
         Tab_Strip_Rect := (MX, Y, MW, Tabs.ROW_HEIGHT);
         Tabs.Draw_Strip (C, Tab_Strip_Rect, Colors);
         Tabs.Draw_Tab
           (C, Tab_Strip_Rect, 3, 1, Colors, "Saved Secrets",
            Selected => Active_Tab = M.Tab_Secrets, Hot => Tab_Hover = 1, Close => Tabs.Close_Hidden);
         Tabs.Draw_Tab
           (C, Tab_Strip_Rect, 3, 2, Colors, "Unlock & Security",
            Selected => Active_Tab = M.Tab_SignIn, Hot => Tab_Hover = 2, Close => Tabs.Close_Hidden);
         Tabs.Draw_Tab
           (C, Tab_Strip_Rect, 3, 3, Colors, "Zones & Backups",
            Selected => Active_Tab = M.Tab_Zones_Backup, Hot => Tab_Hover = 3, Close => Tabs.Close_Hidden);
         Y := Y + Tabs.ROW_HEIGHT + 10;

         declare
            Bottom_Lim : constant Natural := Main_R.y + Main_R.h - 10;
            Tab_Avail  : constant Natural := (if Bottom_Lim > Y then Bottom_Lim - Y else 120);
         begin
            if Active_Tab = M.Tab_SignIn then
               --  Tab 2: Unlock & Security (3 Clean Machined 3D Cards + Device Protection)
               CuBit.UI.Draw_Emphasis_Text_Transparent (C, MX, Y, "Ways to Unlock", Colors.text);
               Y := Y + Text_H + 8;
               declare
                  Gap          : constant Natural := 10;
                  Card_W       : constant Natural := (MW - Gap * 2) / 3;
                  Card_H       : constant Natural := 124;
                  C1_R         : constant CuBit.UI.Rect := (MX, Y, Card_W, Card_H);
                  C2_R         : constant CuBit.UI.Rect := (MX + Card_W + Gap, Y, Card_W, Card_H);
                  C3_R         : constant CuBit.UI.Rect := (MX + (Card_W + Gap) * 2, Y, MW - (Card_W + Gap) * 2, Card_H);
                  HW_Ready_Now : constant Boolean := HW_CCID or else HW_PIV_Ready or else HW_FIDO2;
                  Has_HW_Slot  : constant Boolean := M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_Hardware_Key);
                  Has_Rec_Slot : constant Boolean := M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_Recovery_Key);
                  Card_Btn_Y   : constant Natural := Y + Card_H - Btn_H - 8;
               begin
                  Draw_Raised_Box (C, C1_R, Colors);
                  Art.Draw
                    (Icon_Cat, C, (C1_R.x + 10, C1_R.y + 8, 34, 34), Stock.Key_Fob,
                     Badge => (if HW_Ready_Now then Dot_Badge (Colors.good)
                               elsif Has_HW_Slot then Dot_Badge (Colors.accent)
                               else IB.No_Badge));
                  CuBit.UI.Draw_Emphasis_Text_Transparent
                    (CuBit.UI.With_Clip (C, (C1_R.x + 50, C1_R.y + 15, C1_R.w - 86, Text_H)),
                     C1_R.x + 50, C1_R.y + 15, CuBit.UI.Fit_UI_Text ("Security Key", C1_R.w - 86), Colors.text);
                  if Active_Modal = No_Modal then
                     Draw_Help_Bubble
                       (C, CTL_HELP_HWKEY, (C1_R.x + C1_R.w - CH.Target_Size - 4, C1_R.y + 6, CH.Target_Size, CH.Target_Size), Colors,
                        Title  => "Security Key",
                        Detail => "Hardware-derived key via PIV Slot 9D or FIDO2" & ASCII.LF &
                                  "Pair a USB security key (such as a YubiKey) to unlock this vault. On a reset key, CuBit generates the on-card ECC key automatically.");
                  end if;
                  if HW_Ready_Now or else Has_HW_Slot then
                     declare
                        S_Lbl : constant String :=
                          (if HW_Ready_Now then "Connected" else "Paired");
                        SW    : constant Natural :=
                          Natural'Min (C1_R.w - 24, CuBit.UI.Widgets.Badge_Width (S_Lbl));
                     begin
                        CuBit.UI.Widgets.Badge
                          (C, (C1_R.x + 12, C1_R.y + 46, SW, Badge_H), Colors, S_Lbl,
                           style => CuBit.UI.Widgets.Badge_Good);
                     end;
                  else
                     Put_UI (C, C1_R.x + 12, C1_R.y + 48, C1_R.w - 24, "Not plugged in", Colors.muted, Colors.face);
                  end if;
                  CuBit.UI.Widgets.Button
                    (C, UI, Controls, CTL_CARD_HWKEY, (C1_R.x + 10, Card_Btn_Y, C1_R.w - 20, Btn_H), Main_R, Colors,
                     (if Unlocked then "Add Key" else "Check Key"), Res, retainedInput => True, hint => +Keys.H);

                  Draw_Raised_Box (C, C2_R, Colors);
                  Art.Draw
                    (Icon_Cat, C, (C2_R.x + 10, C2_R.y + 8, 34, 34), Stock.Mfa,
                     Badge => (if TOTP_Active or else HW_TOTP_Ready then Dot_Badge (Colors.good)
                               else IB.No_Badge));
                  CuBit.UI.Draw_Emphasis_Text_Transparent
                    (CuBit.UI.With_Clip (C, (C2_R.x + 50, C2_R.y + 15, C2_R.w - 86, Text_H)),
                     C2_R.x + 50, C2_R.y + 15, CuBit.UI.Fit_UI_Text ("Authenticator", C2_R.w - 86), Colors.text);
                  if Active_Modal = No_Modal then
                     Draw_Help_Bubble
                       (C, CTL_HELP_AUTH, (C2_R.x + C2_R.w - CH.Target_Size - 4, C2_R.y + 6, CH.Target_Size, CH.Target_Size), Colors,
                        Title  => "Authenticator App",
                        Detail => "6-digit TOTP-SHA256 verification codes" & ASCII.LF &
                                  "Scan the QR code with an authenticator app on your phone. Codes refresh every 30 seconds.");
                  end if;
                  if TOTP_Active then
                     Draw_Sunken_Box (C, (C2_R.x + 10, C2_R.y + 45, C2_R.w - 20, 22), Colors.field, Colors);
                     Put_Code (C, C2_R.x + 16, C2_R.y + 48, C2_R.w - 32,
                               M.Format_TOTP_6 (TOTP_Code_Now) & "  (" & M.Format_Natural (TOTP_Secs_Left) & "s)",
                               Colors.accent, Colors.field);
                     Draw_Sunken_Bar (C, (C2_R.x + 10, C2_R.y + 70, C2_R.w - 20, 6), Colors, (TOTP_Secs_Left * 100) / 30,
                                      (if TOTP_Secs_Left <= 5 then Colors.danger else Colors.good));
                     if QR_Icon_OK then
                        Icons.Icon_Button
                          (C, UI, Controls, CTL_CARD_TOTP, (C2_R.x + 10, Card_Btn_Y, C2_R.w - 20, Btn_H), Main_R, Colors,
                           Ico_Btn_QR, Res, Label => "Show QR", Icon_Size => 18, Use_Tint => False,
                           Hint => +Keys.Q, Accessible_Name => "Show QR");
                     else
                        CuBit.UI.Widgets.Button
                          (C, UI, Controls, CTL_CARD_TOTP, (C2_R.x + 10, Card_Btn_Y, C2_R.w - 20, Btn_H), Main_R, Colors,
                           "Show QR", Res, retainedInput => True, hint => +Keys.Q);
                     end if;
                  else
                     Put_UI (C, C2_R.x + 12, C2_R.y + 48, C2_R.w - 24,
                             (if HW_TOTP_Ready then "Paired" else "Not set up"),
                             (if HW_TOTP_Ready then Colors.good else Colors.muted), Colors.face);
                     if QR_Icon_OK then
                        Icons.Icon_Button
                          (C, UI, Controls, CTL_CARD_TOTP, (C2_R.x + 10, Card_Btn_Y, C2_R.w - 20, Btn_H), Main_R, Colors,
                           Ico_Btn_QR, Res, Label => "Pair App", Icon_Size => 18, Use_Tint => False,
                           Hint => +Keys.T, Accessible_Name => "Pair Authenticator App");
                     else
                        CuBit.UI.Widgets.Button
                          (C, UI, Controls, CTL_CARD_TOTP, (C2_R.x + 10, Card_Btn_Y, C2_R.w - 20, Btn_H), Main_R, Colors,
                           "Pair App", Res, retainedInput => True, hint => +Keys.T);
                     end if;
                  end if;

                  Draw_Raised_Box (C, C3_R, Colors);
                  Art.Draw
                    (Icon_Cat, C, (C3_R.x + 10, C3_R.y + 8, 34, 34), Stock.Private_Key,
                     Badge => (if Has_Rec_Slot then Dot_Badge (Colors.good) else IB.No_Badge));
                  CuBit.UI.Draw_Emphasis_Text_Transparent
                    (CuBit.UI.With_Clip (C, (C3_R.x + 50, C3_R.y + 15, C3_R.w - 86, Text_H)),
                     C3_R.x + 50, C3_R.y + 15, CuBit.UI.Fit_UI_Text ("Recovery Key", C3_R.w - 86), Colors.text);
                  if Active_Modal = No_Modal then
                     Draw_Help_Bubble
                       (C, CTL_HELP_REC, (C3_R.x + C3_R.w - CH.Target_Size - 4, C3_R.y + 6, CH.Target_Size, CH.Target_Size), Colors,
                        Title  => "Recovery Key",
                        Detail => "256-bit offline recovery key (HKDF-SHA384)" & ASCII.LF &
                                  "Write this key down and store it offline so you can unlock your vault if you forget your passphrase or lose your security key.");
                  end if;
                  Put_UI (C, C3_R.x + 12, C3_R.y + 48, C3_R.w - 24,
                          (if Has_Rec_Slot then "Active" else "Not created"),
                          (if Has_Rec_Slot then Colors.good else Colors.muted), Colors.face);
                  if Unlocked then
                     CuBit.UI.Widgets.Button
                       (C, UI, Controls, CTL_CARD_RECOVERY, (C3_R.x + 10, Card_Btn_Y, C3_R.w - 20, Btn_H), Main_R, Colors,
                        (if Has_Rec_Slot then "New Key" else "Create Key"), Res, retainedInput => True, hint => +Keys.R);
                  else
                     CuBit.UI.Widgets.Disabled_Button (C, (C3_R.x + 10, Card_Btn_Y, C3_R.w - 20, Btn_H), Colors, "Create Key");
                  end if;

                  --  Device Protection Strip (plain language + [i] tooltip for TPM/PCR/IOMMU details)
                  declare
                     TPM_Y     : constant Natural := Y + Card_H + 10;
                     TPM_R     : constant CuBit.UI.Rect := (MX, TPM_Y, MW, 82);
                     Badge_Txt : constant String :=
                       (if Cur_Info.Vault_Missing_Tamper then "Attention"
                        elsif Cur_Info.TPM_Anti_Rollback then "Hardware"
                        else "Standard");
                     BW        : constant Natural := CuBit.UI.Widgets.Badge_Width (Badge_Txt);
                     Btn_Lbl   : constant String :=
                       (if not Cur_Info.TPM_Anti_Rollback then "Unavailable"
                        elsif Unlocked and then Cur_Info.TPM_Sealed then "Re-Link Device"
                        elsif Unlocked then "Link to Device"
                        elsif Cur_Info.TPM_Sealed then "Unlock via Device"
                        else "Unlock First");
                     Btn_W     : constant Natural := CuBit.UI.Widgets.Button_Width (Btn_Lbl);
                     Title_W   : constant Natural := CuBit.UI.UI_Text_Width ("Device Protection");
                  begin
                     Draw_Raised_Box (C, TPM_R, Colors);
                     Art.Draw
                       (Icon_Cat, C, (TPM_R.x + 10, TPM_R.y + 12, 34, 34), Stock.Secure,
                        Badge => (if Cur_Info.Vault_Missing_Tamper then Dot_Badge (Colors.danger)
                                  elsif Cur_Info.TPM_Anti_Rollback then Dot_Badge (Colors.good)
                                  else IB.No_Badge));
                     CuBit.UI.Draw_Emphasis_Text_Transparent
                       (C, TPM_R.x + 52, TPM_R.y + 10, "Device Protection", Colors.text);
                     if Active_Modal = No_Modal then
                        Draw_Help_Bubble
                          (C, CTL_HELP_TPM, (TPM_R.x + 56 + Title_W, TPM_R.y + 3, CH.Target_Size, CH.Target_Size), Colors,
                           Title  => "Device Protection",
                           Detail => "TPM 2.0 anti-rollback & IOMMU memory isolation" & ASCII.LF &
                                     "When a TPM 2.0 security chip is available, CuBit tracks vault generations in hardware NV memory to prevent rollback attacks and can bind this vault to this device.");
                     end if;
                     CuBit.UI.Widgets.Badge
                       (C, (TPM_R.x + TPM_R.w - BW - 12, TPM_R.y + 8, BW, Badge_H), Colors, Badge_Txt,
                        style => (if Cur_Info.Vault_Missing_Tamper then CuBit.UI.Widgets.Badge_Danger
                                  elsif Cur_Info.TPM_Anti_Rollback then CuBit.UI.Widgets.Badge_Good
                                  else CuBit.UI.Widgets.Badge_Neutral));
                     Put_UI
                       (C, TPM_R.x + 52, TPM_R.y + 36, TPM_R.w - Btn_W - 72,
                        (if Cur_Info.Vault_Missing_Tamper
                         then "Vault file is missing. Restore from your backup."
                         elsif Cur_Info.TPM_Anti_Rollback and then Cur_Info.TPM_Sealed
                         then "Protected by this device's security chip."
                         elsif Cur_Info.TPM_Anti_Rollback
                         then "Security chip active. Link this vault for quick device unlock."
                         else "Using software protection (no security chip found)."),
                        (if Cur_Info.Vault_Missing_Tamper then Colors.danger else Colors.muted), Colors.face);
                     if Cur_Info.TPM_Anti_Rollback and then (Unlocked or else Cur_Info.TPM_Sealed) then
                        CuBit.UI.Widgets.Button
                          (C, UI, Controls, CTL_CARD_TPM_SEAL,
                           (TPM_R.x + TPM_R.w - Btn_W - 12, TPM_R.y + TPM_R.h - Btn_H - 10, Btn_W, Btn_H),
                           Main_R, Colors, Btn_Lbl, Res, retainedInput => True);
                     elsif Cur_Info.TPM_Anti_Rollback then
                        CuBit.UI.Widgets.Disabled_Button
                          (C, (TPM_R.x + TPM_R.w - Btn_W - 12, TPM_R.y + TPM_R.h - Btn_H - 10, Btn_W, Btn_H),
                           Colors, Btn_Lbl);
                     end if;
                  end;
               end;

            elsif Active_Tab = M.Tab_Zones_Backup then
               --  Tab 3: Zones & Backups (CuBit.UI.Tables Zone Locks + Vault Backups Card)
               CuBit.UI.Draw_Emphasis_Text_Transparent (C, MX, Y + (Badge_H - Text_H) / 2, "Zone Locks", Colors.text);
               if Policy_Len > 0 then
                  declare
                     PW : constant Natural := CuBit.UI.Widgets.Metadata_Width (Policy_Text (1 .. Policy_Len));
                  begin
                     CuBit.UI.Widgets.Metadata_Item
                       (C, (MX + MW - PW, Y, PW, Badge_H), Colors, Policy_Text (1 .. Policy_Len), muted => True);
                  end;
               end if;
               Y := Y + Badge_H + 6;
               declare
                  Bkp_Card_H : constant Natural := 92;
                  Rules_H    : constant Natural :=
                    Natural'Max (84, (if Bottom_Lim > Y + Bkp_Card_H + 22 then Bottom_Lim - Y - Bkp_Card_H - 22 else 84));
                  Rules_R    : constant CuBit.UI.Rect := (MX, Y, MW, Rules_H);
                  Hdr_H      : constant Natural := Metrics.Compact_Row_Height;
                  Row_H      : constant Natural := 28;
                  List_Y     : constant Natural := Rules_R.y + 2 + Hdr_H;
                  List_H     : constant Natural := (if Rules_R.h > Hdr_H + 4 then Rules_R.h - Hdr_H - 4 else 0);
                  Vis_Rules  : constant Positive := Positive'Max (1, List_H / Row_H);
                  Need_SB    : constant Boolean := Room_Count > Vis_Rules;
                  SB_W       : constant Natural := (if Need_SB then 16 else 0);
                  Max_Top    : constant Natural := (if Room_Count > Vis_Rules then Room_Count - Vis_Rules else 0);
                  Inner_W    : constant Natural := (if Rules_R.w > 4 + SB_W then Rules_R.w - 4 - SB_W else 0);
                  Row_Area   : constant CuBit.UI.Rect := (Rules_R.x + 2, List_Y, Inner_W, List_H);
                  R_Clip     : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (C, Row_Area);
                  Hdr_R      : constant CuBit.UI.Rect :=
                    (Rules_R.x + 2, Rules_R.y + 2, (if Rules_R.w > 4 then Rules_R.w - 4 else 0), Hdr_H);
                  RY         : Natural := List_Y;
               begin
                  if Rules_Top > Max_Top then Rules_Top := Max_Top; end if;
                  Draw_Sunken_Box (C, Rules_R, Colors.field, Colors);
                  if Rules_R.w > 4 and then Rules_R.h > Hdr_H + 2 then
                     Draw_Zones_Header
                       (C, UI, Controls, CTL_ZONES_BASE, Hdr_R, Main_R, Colors,
                        Zones_Cols, Scrollbar_Room => SB_W, Tips => Tip_Tbl'Access);
                  end if;
                  if Need_SB then
                     CuBit.UI.Widgets.Vertical_Scrollbar
                       (C, UI, Controls, CTL_SCROLL_RULES,
                        (Rules_R.x + Rules_R.w - 2 - SB_W, List_Y, SB_W, List_H),
                        Main_R, Colors, 0, Max_Top, Rules_Top, Res,
                        pageSize => Vis_Rules, wheelArea => Row_Area);
                  end if;
                  if Room_Count = 0 then
                     Put_UI (R_Clip, Rules_R.x + 12, RY + 8, (if Inner_W > 20 then Inner_W - 20 else 0),
                             "No zones configured.", Colors.muted, Colors.field);
                  else
                     for I in Rules_Top + 1 .. Room_Count loop
                        exit when RY + Row_H > List_Y + List_H;
                        declare
                           R      : M.Room_Lock_Rule renames Rooms (I);
                           Row_R  : constant CuBit.UI.Rect := (Rules_R.x + 2, RY, Inner_W, Row_H);
                           Alt    : constant Boolean := (I mod 2 = 0);

                           function Zone_Cell (Col : Tables.Column_Index) return String is
                           begin
                              case Col is
                                 when 1      => return R.Label (1 .. R.Label_Len);
                                 when 2      => return M.Lock_Rule_Summary (R);
                                 when others => return "";
                              end case;
                           end Zone_Cell;

                           function Zone_Ink (Col : Tables.Column_Index; Default : CuBit.UI.Color) return CuBit.UI.Color is
                             (if Col = 2 then Colors.muted else Default);

                           procedure Zone_Accessory
                             (Col      : Tables.Column_Index;
                              Cell_C   : CuBit.UI.Canvas;
                              Cell_Box : CuBit.UI.Rect;
                              Selected : Boolean)
                           is
                              pragma Unreferenced (Selected);
                           begin
                              if Col = 1 and then Cell_Box.w >= 20 and then Cell_Box.h >= 12 then
                                 Draw_Status_LED
                                   (Cell_C, Cell_Box.x + 8, Cell_Box.y + (Cell_Box.h - 10) / 2,
                                    10, CuBit.UI.Color (R.Accent_RGB), Colors);
                              end if;
                           end Zone_Accessory;

                           procedure Draw_Zone_Row is new Tables.Draw_Columns_Row_Rich
                             (Cell => Zone_Cell, Ink => Zone_Ink, Draw_Accessory => Zone_Accessory);
                        begin
                           Draw_Zone_Row
                             (R_Clip, Row_R, Colors, Zones_Cols,
                              selected => False, hot => Alt,
                              First_Indent => 18, Tips => Tip_Tbl'Access);
                        end;
                        RY := RY + Row_H;
                     end loop;
                  end if;
                  Y := Y + Rules_H + 12;

                  --  Vault Backups Card (scoped to @home/Recovery/ & @usb:0/)
                  declare
                     Bkp_R  : constant CuBit.UI.Rect := (MX, Y, MW, Bkp_Card_H);
                     Exp_W  : constant Natural :=
                       (if Save_Icon_OK then Icons.Icon_Button_Width ("Export Backup...", 18, +Keys.E)
                        else CuBit.UI.Widgets.Button_Width ("Export Backup...", +Keys.E));
                     Imp_W  : constant Natural :=
                       (if Backup_Icon_OK then Icons.Icon_Button_Width ("Restore Backup...", 18, +Keys.I)
                        else CuBit.UI.Widgets.Button_Width ("Restore Backup...", +Keys.I));
                     Btn_Y  : constant Natural := Bkp_R.y + Bkp_R.h - Btn_H - 10;
                  begin
                     Draw_Raised_Box (C, Bkp_R, Colors);
                     Art.Draw (Icon_Cat, C, (Bkp_R.x + 10, Bkp_R.y + 10, 34, 34), Stock.Backup);
                     declare
                        BT_W : constant Natural := CuBit.UI.UI_Text_Width ("Vault Backups");
                     begin
                        CuBit.UI.Draw_Emphasis_Text_Transparent
                          (C, Bkp_R.x + 52, Bkp_R.y + 10, "Vault Backups", Colors.text);
                        if Active_Modal = No_Modal then
                           Draw_Help_Bubble
                             (C, CTL_HELP_BKP, (Bkp_R.x + 56 + BT_W, Bkp_R.y + 3, CH.Target_Size, CH.Target_Size), Colors,
                              Title  => "Vault Backups",
                              Detail => "Encrypted CBVT v2 backup archive (AES-256-GCM)" & ASCII.LF &
                                        "Export or restore an encrypted copy of this vault in @home/Recovery or on a USB drive (@usb:0).");
                        end if;
                     end;
                     Put_UI (C, Bkp_R.x + 52, Bkp_R.y + 30, Bkp_R.w - 64,
                             "Save or restore a copy of this vault in Recovery or on a USB drive.",
                             Colors.muted, Colors.face);
                     if Save_Icon_OK then
                        Icons.Icon_Button
                          (C, UI, Controls, CTL_BACKUP_EXPORT, (Bkp_R.x + 12, Btn_Y, Exp_W, Btn_H),
                           Main_R, Colors, Ico_Btn_Save, Res,
                           Label => "Export Backup...", Icon_Size => 18,
                           Enabled => Unlocked and then Has_FS, Use_Tint => False,
                           Hint => +Keys.E, Shade => KC.Accent, Accessible_Name => "Export Backup");
                     elsif Unlocked and then Has_FS then
                        CuBit.UI.Widgets.Button
                          (C, UI, Controls, CTL_BACKUP_EXPORT, (Bkp_R.x + 12, Btn_Y, Exp_W, Btn_H),
                           Main_R, Colors, "Export Backup...", Res,
                           retainedInput => True, hint => +Keys.E, shade => KC.Accent);
                     else
                        CuBit.UI.Widgets.Disabled_Button (C, (Bkp_R.x + 12, Btn_Y, Exp_W, Btn_H), Colors, "Export Backup...");
                     end if;
                     if Backup_Icon_OK then
                        Icons.Icon_Button
                          (C, UI, Controls, CTL_BACKUP_IMPORT, (Bkp_R.x + 22 + Exp_W, Btn_Y, Imp_W, Btn_H),
                           Main_R, Colors, Ico_Btn_Backup, Res,
                           Label => "Restore Backup...", Icon_Size => 18,
                           Enabled => Unlocked and then Has_FS, Use_Tint => False,
                           Hint => +Keys.I, Accessible_Name => "Restore Backup");
                     elsif Unlocked and then Has_FS then
                        CuBit.UI.Widgets.Button
                          (C, UI, Controls, CTL_BACKUP_IMPORT, (Bkp_R.x + 22 + Exp_W, Btn_Y, Imp_W, Btn_H),
                           Main_R, Colors, "Restore Backup...", Res,
                           retainedInput => True, hint => +Keys.I);
                     else
                        CuBit.UI.Widgets.Disabled_Button (C, (Bkp_R.x + 22 + Exp_W, Btn_Y, Imp_W, Btn_H), Colors, "Restore Backup...");
                     end if;
                  end;
               end;

            else
               --  Tab 1: Saved Secrets (CuBit.UI.Tables: Item | App | Allowed Servers | Actions)
               CuBit.UI.Draw_Emphasis_Text_Transparent (C, MX, Y + (Badge_H - Text_H) / 2, "Saved Secrets", Colors.text);
               declare
                  Cnt_Txt : constant String := (if Unlocked then M.Format_Natural (Entry_Count) & " saved" else "Locked");
                  CW      : constant Natural := CuBit.UI.Widgets.Metadata_Width (Cnt_Txt, with_dot => True);
               begin
                  CuBit.UI.Widgets.Metadata_Item
                    (C, (MX + MW - CW, Y, CW, Badge_H), Colors, Cnt_Txt,
                     dot_color => (if Unlocked then Colors.good else Colors.muted),
                     with_dot => True, muted => not Unlocked);
               end;
               Y := Y + Badge_H + 6;

               declare
                  Box_H      : constant Natural :=
                    Natural'Max (84, (if Tab_Avail > Badge_H + 6 + Btn_H + 14 then Tab_Avail - Badge_H - 6 - Btn_H - 14 else 84));
                  Box_R      : constant CuBit.UI.Rect := (MX, Y, MW, Box_H);
                  Hdr_H      : constant Natural := Metrics.Compact_Row_Height;
                  Row_H      : constant Natural := 30;
                  List_Y     : constant Natural := Box_R.y + 2 + Hdr_H;
                  List_H     : constant Natural := (if Box_R.h > Hdr_H + 4 then Box_R.h - Hdr_H - 4 else 0);
                  Vis_Rows   : constant Positive := Positive'Max (1, List_H / Row_H);
                  Need_SB    : constant Boolean := Unlocked and then Entry_Count > Vis_Rows;
                  SB_W       : constant Natural := (if Need_SB then 16 else 0);
                  Max_Top    : constant Natural := (if Entry_Count > Vis_Rows then Entry_Count - Vis_Rows else 0);
                  Inner_W    : constant Natural := (if Box_R.w > 4 + SB_W then Box_R.w - 4 - SB_W else 0);
                  Row_Area   : constant CuBit.UI.Rect := (Box_R.x + 2, List_Y, Inner_W, List_H);
                  B_Clip     : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (C, Row_Area);
                  SY         : Natural := List_Y;
                  Bar_Y      : constant Natural := Box_R.y + Box_R.h + 10;
                  Save_W     : constant Natural :=
                    (if Save_Icon_OK then Icons.Icon_Button_Width ("Add Secret", 18, +Keys.S)
                     else CuBit.UI.Widgets.Button_Width ("+ Add Secret", +Keys.S));
                  Rev_W      : constant Natural :=
                    (if Eye_Icon_OK then Icons.Icon_Button_Width ("Reveal", 16)
                     else CuBit.UI.Widgets.Button_Width ("Reveal"));
                  Cpy_W      : constant Natural :=
                    (if Copy_Icon_OK then Icons.Icon_Button_Width ("Copy", 16)
                     else CuBit.UI.Widgets.Button_Width ("Copy"));
                  Del_W      : constant Natural :=
                    (if Trash_Icon_OK then 30 else CuBit.UI.Widgets.Button_Width ("Delete"));
                  Act_W      : constant Natural := Rev_W + Cpy_W + Del_W + 16;
                  Hdr_R      : constant CuBit.UI.Rect :=
                    (Box_R.x + 2, Box_R.y + 2, (if Box_R.w > 4 then Box_R.w - 4 else 0), Hdr_H);
               begin
                  if Entries_Top > Max_Top then Entries_Top := Max_Top; end if;
                  if Secrets_Cols.Minimum (5) /= Act_W then
                     Secrets_Cols.Minimum (5) := Act_W;
                  end if;
                  if Secrets_Cols.Width (5) < Act_W then
                     Secrets_Cols.Width (5) := Act_W;
                  end if;
                  Draw_Sunken_Box (C, Box_R, Colors.field, Colors);
                  if Box_R.w > 4 and then Box_R.h > Hdr_H + 2 then
                     Draw_Secrets_Header
                       (C, UI, Controls, CTL_TABLE_BASE, Hdr_R, Main_R, Colors,
                        Secrets_Cols, Scrollbar_Room => SB_W, Tips => Tip_Tbl'Access);
                     declare
                        En_Hdr_R : constant CuBit.UI.Rect :=
                          Tables.Cell_Rect (Secrets_Cols, 3, (Hdr_R.x, Hdr_R.y, Inner_W, Hdr_R.h));
                     begin
                        Tips.Set_Region
                          (Tip_Tbl, En_Hdr_R,
                           "When enabled, the app is allowed to use this password.");
                     end;
                  end if;

                  if Need_SB then
                     CuBit.UI.Widgets.Vertical_Scrollbar
                       (C, UI, Controls, CTL_SCROLL_ENTRIES,
                        (Box_R.x + Box_R.w - 2 - SB_W, List_Y, SB_W, List_H),
                        Main_R, Colors, 0, Max_Top, Entries_Top, Res,
                        pageSize => Vis_Rows, wheelArea => Row_Area);
                  end if;

                  if not Has_Secrets or else Cur_Info.Denied or else Cur_Info.Locked or else Entry_Count = 0 then
                     Put_UI (B_Clip, Box_R.x + 12, SY + 10, (if Inner_W > 20 then Inner_W - 20 else 0),
                             (if not Has_Secrets or else Cur_Info.Denied then "This vault is not available in this zone."
                              elsif Cur_Info.Locked then "Unlock this vault to view or add items."
                              else "No items yet. Click Add Secret to save a password or key."),
                             Colors.muted, Colors.field);
                  else
                     for I in Entries_Top + 1 .. Entry_Count loop
                        exit when SY + Row_H > List_Y + List_H;
                        declare
                           E         : M.Secret_Entry renames Entries (I);
                           Row_R     : constant CuBit.UI.Rect := (Box_R.x + 2, SY, Inner_W, Row_H);
                           Alt       : constant Boolean := (I mod 2 = 0);
                           Holder_S  : constant String := E.Holder_ID (1 .. E.Holder_Len);
                           Is_Manual : constant Boolean := M.Is_Personal_Secret (Holder_S);
                           App_Label : constant String := M.Friendly_App_Name (Holder_S);

                           function Row_Cell (Col : Tables.Column_Index) return String is
                           begin
                              case Col is
                                 when 1 =>
                                    return E.Name (1 .. E.Name_Len);
                                 when 2 =>
                                    return App_Label;
                                 when 3 =>
                                    return "";
                                 when 4 =>
                                    return (if E.Summary_Len > 0 then E.Targets_Summary (1 .. E.Summary_Len) else "Any");
                                 when others =>
                                    return "";
                              end case;
                           end Row_Cell;

                           function Row_Ink (Col : Tables.Column_Index; Default : CuBit.UI.Color) return CuBit.UI.Color is
                           begin
                              case Col is
                                 when 1 => return (if not Is_Manual and then E.Use_Revoked then Colors.muted else Default);
                                 when 2 => return Colors.muted;
                                 when 4 => return (if E.Summary_Len > 0 then Colors.accent else Colors.muted);
                                 when others => return Default;
                              end case;
                           end Row_Ink;

                           procedure Row_Accessory
                             (Col      : Tables.Column_Index;
                              Cell_C   : CuBit.UI.Canvas;
                              Cell_Box : CuBit.UI.Rect;
                              Selected : Boolean)
                           is
                              pragma Unreferenced (Selected);
                           begin
                              if Col = 1 and then Cell_Box.w >= 26 and then Cell_Box.h >= 20 then
                                 declare
                                    IY : constant Natural := Cell_Box.y + (Cell_Box.h - 20) / 2;
                                 begin
                                    Art.Draw_Native
                                      (Icon_Cat, Cell_C, (Cell_Box.x + 6, IY, 20, 20),
                                       (if not Is_Manual and then E.Use_Revoked
                                        then Stock.Revoke
                                        else Stock.Key));
                                 end;
                              elsif Col = 2 and then E.Holder_Len > 0 then
                                 Tips.Set_Region
                                   (Tip_Tbl, Cell_Box,
                                    "Signed app ID: " & Holder_S);
                              elsif Col = 3 and then Cell_Box.w >= 18 and then Cell_Box.h >= 18 then
                                 declare
                                    CB_Size : constant Natural := 16;
                                    CB_X    : constant Natural := Cell_Box.x + (Cell_Box.w - CB_Size) / 2;
                                    CB_Y    : constant Natural := Cell_Box.y + (Cell_Box.h - CB_Size) / 2;
                                    CB_R    : constant CuBit.UI.Rect := (CB_X, CB_Y, CB_Size, CB_Size);
                                    Chk     : Boolean := (not Is_Manual) and then (not E.Use_Revoked);
                                    CB_Res  : CuBit.UI.Widget_Result;
                                    CB_ID   : constant CuBit.UI.Controls.Control_ID :=
                                      CTL_REVOKE_FIRST + CuBit.UI.Controls.Control_ID (I - 1);
                                 begin
                                    CuBit.UI.Widgets.Checkbox
                                      (Cell_C, UI, Controls, CB_ID, CB_R, Row_Area, Colors,
                                       checked => Chk, result => CB_Res, enabled => not Is_Manual);
                                    if Is_Manual then
                                       Tips.Set_Region
                                         (Tip_Tbl, Cell_Box,
                                          "Personal secret - not shared with an app.");
                                    elsif not E.Use_Revoked then
                                       Tips.Set
                                         (Tip_Tbl, CB_ID,
                                          "When enabled, " & App_Label & " is allowed to use this password.");
                                       Tips.Set_Region
                                         (Tip_Tbl, Cell_Box,
                                          "When enabled, " & App_Label & " is allowed to use this password.");
                                    else
                                       Tips.Set
                                         (Tip_Tbl, CB_ID,
                                          "Disabled - " & App_Label & " cannot use this password until enabled.");
                                       Tips.Set_Region
                                         (Tip_Tbl, Cell_Box,
                                          "Disabled - " & App_Label & " cannot use this password until enabled.");
                                    end if;
                                 end;
                              elsif Col = 5 then
                                 declare
                                    AX : constant Natural := Cell_Box.x + 4;
                                    BY : constant Natural := Cell_Box.y + 2;
                                    BH : constant Natural := (if Cell_Box.h > 4 then Cell_Box.h - 4 else Cell_Box.h);
                                    R1 : constant CuBit.UI.Rect := (AX, BY, Rev_W, BH);
                                    R2 : constant CuBit.UI.Rect := (AX + Rev_W + 4, BY, Cpy_W, BH);
                                    R3 : constant CuBit.UI.Rect := (AX + Rev_W + Cpy_W + 8, BY, Del_W, BH);
                                 begin
                                    if Eye_Icon_OK then
                                       Icons.Icon_Button
                                         (Cell_C, UI, Controls,
                                          CTL_REVEAL_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                                          R1, Row_Area, Colors, Ico_Btn_Eye, Res,
                                          Label           => "Reveal",
                                          Icon_Size       => 16,
                                          Use_Tint        => False,
                                          Accessible_Name => "Reveal");
                                    else
                                       CuBit.UI.Widgets.Button
                                         (Cell_C, UI, Controls, CTL_REVEAL_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                                          R1, Row_Area, Colors, "Reveal", Res, retainedInput => True);
                                    end if;
                                    Tips.Set (Tip_Tbl, CTL_REVEAL_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                                              "Show secret value on screen for 15 seconds.");
                                    if Copy_Icon_OK then
                                       Icons.Icon_Button
                                         (Cell_C, UI, Controls,
                                          CTL_COPY_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                                          R2, Row_Area, Colors, Ico_Btn_Copy, Res,
                                          Label           => "Copy",
                                          Icon_Size       => 16,
                                          Use_Tint        => False,
                                          Accessible_Name => "Copy");
                                    else
                                       CuBit.UI.Widgets.Button
                                         (Cell_C, UI, Controls, CTL_COPY_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                                          R2, Row_Area, Colors, "Copy", Res, retainedInput => True);
                                    end if;
                                    Tips.Set (Tip_Tbl, CTL_COPY_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                                              "Copy to protected clipboard (paste-once, clears in 45s).");
                                    if Trash_Icon_OK then
                                       Icons.Icon_Button
                                         (Cell_C, UI, Controls,
                                          CTL_FORGET_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                                          R3, Row_Area, Colors, Ico_Btn_Trash, Res,
                                          Label           => "",
                                          Icon_Size       => 18,
                                          Use_Tint        => False,
                                          Shade           => KC.Danger,
                                          Accessible_Name => "Delete");
                                    else
                                       CuBit.UI.Widgets.Button
                                         (Cell_C, UI, Controls,
                                          CTL_FORGET_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                                          R3, Row_Area, Colors, "Delete", Res,
                                          retainedInput => True, shade => KC.Danger);
                                    end if;
                                    Tips.Set (Tip_Tbl, CTL_FORGET_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                                              "Permanently delete this secret from the vault.");
                                 end;
                              end if;
                           end Row_Accessory;

                           procedure Draw_Row is new Tables.Draw_Columns_Row_Rich
                             (Cell => Row_Cell, Ink => Row_Ink, Draw_Accessory => Row_Accessory);
                        begin
                           Draw_Row
                             (B_Clip, Row_R, Colors, Secrets_Cols,
                              selected => False, hot => Alt,
                              First_Indent => 24,
                              Tips => Tip_Tbl'Access);
                        end;
                        SY := SY + Row_H;
                     end loop;
                  end if;

                  if Save_Icon_OK then
                     Icons.Icon_Button
                       (C, UI, Controls, CTL_STORE_SECRET, (MX, Bar_Y, Save_W, Btn_H), Main_R, Colors,
                        Ico_Btn_Save, Res,
                        Label => "Add Secret", Icon_Size => 18,
                        Enabled => Unlocked, Use_Tint => False,
                        Hint => +Keys.S, Shade => KC.Accent, Accessible_Name => "Add Secret");
                  elsif Unlocked then
                     CuBit.UI.Widgets.Button (C, UI, Controls, CTL_STORE_SECRET, (MX, Bar_Y, Save_W, Btn_H), Main_R, Colors,
                                              "+ Add Secret", Res, retainedInput => True, hint => +Keys.S, shade => KC.Accent);
                  else
                     CuBit.UI.Widgets.Disabled_Button (C, (MX, Bar_Y, Save_W, Btn_H), Colors, "+ Add Secret");
                  end if;
               end;
            end if;
         end;
      end;

      -----------------------------------------------------------------------
      --  C. Clean Status Bar
      -----------------------------------------------------------------------
      CuBit.UI.Draw_Status_Parts
        (C, Status_R, Colors,
         left  => Status_Text,
         right => "");

      -----------------------------------------------------------------------
      --  D. Standard Menubar (drawn after content so dropdowns win hit-tests)
      -----------------------------------------------------------------------
      declare
         M_Def : constant Menus.Model := Build_Menu_Model;
      begin
         Menus.Draw (C, Controls, Menu_St, M_Def, MENU_ID_BASE, Menu_R, Colors,
                     Popup_Width => Menus.Required_Width (M_Def));
      end;

      -----------------------------------------------------------------------
      --  E. Active 3D Modal Overlay
      -----------------------------------------------------------------------
      case Active_Modal is
         when No_Modal             => null;
         when Create_Wizard_Modal  => Render_Create_Wizard_Modal (C, Full_R, Colors);
         when Unlock_Modal         => Render_Unlock_Modal (C, Full_R, Colors);
         when Store_Modal          => Render_Store_Modal (C, Full_R, Colors);
         when Recovery_Modal       => Render_Recovery_Modal (C, Full_R, Colors);
         when QR_Modal             => Render_QR_Modal (C, Full_R, Colors);
         when Details_Modal        => Render_Details_Modal (C, Full_R, Colors);
         when Forget_Confirm_Modal => Render_Forget_Confirm_Modal (C, Full_R, Colors);
         when Step_Up_Modal        => Render_Step_Up_Modal (C, Full_R, Colors);
         when Reveal_Modal         => Render_Reveal_Modal (C, Full_R, Colors);
         when Backup_Pass_Modal    => Render_Backup_Pass_Modal (C, Full_R, Colors);
         when Enroll_Modal         => Render_Enroll_Modal (C, Full_R, Colors);
         when HW_PIN_Modal         => Render_HW_PIN_Modal (C, Full_R, Colors);
      end case;
      if FD.Is_Open (Backup_Dialog) then
         FD.Draw (C, Backup_Dialog, Colors);
      end if;
      if MD.Is_Open (Help_Dialog) then
         MD.Draw (C, Help_Dialog, Full_R, Colors, UI.pointer.x, UI.pointer.y);
      else
         Tips.Draw (C, Tip_St, Tip_Tbl, Full_R, Colors);
      end if;
      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   ---------------------------------------------------------------------------
   --  7. Keyboard & Pointer Event Handling
   ---------------------------------------------------------------------------
   procedure Close_Active_Modal is
   begin
      Wipe_Secret_Input;
      Clear_Modal_Error;
      Wipe_Recovery_Buffer;
      Wipe_Revealed_Secret;
      if Active_Modal = QR_Modal then
         Wipe_TOTP_State;
      elsif Active_Modal = Enroll_Modal then
         Answer_Enroll_Waiter (SEP_E.Reply_Cancelled);
      end if;
      Pending_Forget_Name := [others => ' '];
      Pending_Forget_Len := 0;
      Active_Modal := No_Modal;
   end Close_Active_Modal;

   procedure Confirm_Forget_Pending is
   begin
      if Pending_Forget_Len > 0 then
         Execute_Row_Op
           (SP.Forget_Operation, Pending_Forget_Name (1 .. Pending_Forget_Len), "Removed");
      end if;
      Close_Active_Modal;
   end Confirm_Forget_Pending;

   procedure Submit_Store_Modal (Require_Nonempty : Boolean) is
      N_Str : constant String := Name_Edits.Content (Name_Input);
      V_Str : constant String := Secret_Edits.Content (Secret_Input);
   begin
      if Require_Nonempty and then N_Str'Length = 0 then
         Focus_Field := 1;
      elsif Require_Nonempty and then V_Str'Length = 0 then
         Focus_Field := 2;
      else
         Execute_Store_Secret (N_Str, V_Str);
         Close_Active_Modal;
      end if;
   end Submit_Store_Modal;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : in     CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Changed  : Boolean := False;
      Menu_Hit : Boolean := False;
   begin
      if MD.Is_Open (Help_Dialog) then
         declare
            Full_R : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
            Ans    : MD.Answer := MD.No_Answer;
         begin
            MD.Layout (Help_Dialog, Full_R);
            case Event.kind is
               when CuBit.UI.App.INPUT_KEY_DOWN =>
                  MD.Handle_Key
                    (Help_Dialog,
                     (Pressed   => CuBit.UI.Input.Key_Of (Event),
                      Modifiers => CuBit.UI.Input.Modifiers_Of (Event)),
                     Ans);
               when CuBit.UI.App.INPUT_TEXT =>
                  if Event.payload0 in 32 .. 126 then
                     MD.Handle_Text (Help_Dialog, [1 => Character'Val (Event.payload0)]);
                  end if;
               when CuBit.UI.App.INPUT_POINTER_DOWN =>
                  MD.Handle_Pointer
                    (Help_Dialog, CuBit.UI.Controls.Pointer_Press,
                     CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               when CuBit.UI.App.INPUT_POINTER_MOVE =>
                  MD.Handle_Pointer
                    (Help_Dialog, CuBit.UI.Controls.Pointer_Move,
                     CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               when CuBit.UI.App.INPUT_POINTER_UP =>
                  MD.Handle_Pointer
                    (Help_Dialog, CuBit.UI.Controls.Pointer_Release,
                     CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               when others =>
                  null;
            end case;
            Dirty := Full_R;
            return;
         end;
      end if;

      if Event.kind in CuBit.UI.App.INPUT_KEY_DOWN | CuBit.UI.App.INPUT_POINTER_DOWN then
         declare
            Tip_Dmg : CuBit.UI.Rect;
         begin
            Tips.Dismiss (Tip_St, Tip_Dmg);
            if Tip_Dmg.w > 0 and then Tip_Dmg.h > 0 then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         declare
            Tip_Dmg : CuBit.UI.Rect;
         begin
            Tips.Pointer_At
              (Tip_St, Tip_Tbl, Controls,
               CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event),
               CuBit.Monotonic.Milliseconds, Tip_Dmg);
            if Tip_Dmg.w > 0 and then Tip_Dmg.h > 0 then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
      end if;

      if FD.Is_Open (Backup_Dialog) then
         declare
            Full_R : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
            DEv    : FD.Dialog_Event := (others => <>);
            DAct   : FD.Dialog_Action := FD.No_Action;
         begin
            case Event.kind is
               when CuBit.UI.App.INPUT_TEXT =>
                  if Event.payload0 in 32 .. 126 then
                     DEv.Kind := FD.Text_Input;
                     DEv.Character_Value := Character'Val (Event.payload0);
                  end if;
               when CuBit.UI.App.INPUT_KEY_DOWN =>
                  case CuBit.UI.Input.Key_Of (Event) is
                     when Keys.Escape    => DEv.Kind := FD.Escape;
                     when Keys.Enter     => DEv.Kind := FD.Enter;
                     when Keys.Tab       => DEv.Kind := FD.Tab;
                     when Keys.Backspace => DEv.Kind := FD.Backspace;
                     when Keys.Delete    => DEv.Kind := FD.Delete;
                     when Keys.Up        => DEv.Kind := FD.Up;
                     when Keys.Down      => DEv.Kind := FD.Down;
                     when Keys.Left      => DEv.Kind := FD.Left;
                     when Keys.Right     => DEv.Kind := FD.Right;
                     when others         => null;
                  end case;
               when CuBit.UI.App.INPUT_POINTER_DOWN =>
                  DEv.Kind := FD.Pointer_Down;
                  DEv.X := CuBit.UI.Input.Pointer_X (Event);
                  DEv.Y := CuBit.UI.Input.Pointer_Y (Event);
               when CuBit.UI.App.INPUT_POINTER_MOVE =>
                  DEv.Kind := FD.Pointer_Move;
                  DEv.X := CuBit.UI.Input.Pointer_X (Event);
                  DEv.Y := CuBit.UI.Input.Pointer_Y (Event);
               when CuBit.UI.App.INPUT_POINTER_UP =>
                  DEv.Kind := FD.Pointer_Up;
                  DEv.X := CuBit.UI.Input.Pointer_X (Event);
                  DEv.Y := CuBit.UI.Input.Pointer_Y (Event);
               when others => null;
            end case;
            if DEv.Kind /= FD.No_Event then
               FD.Handle (Backup_Dialog, DEv, Full_R.w, Full_R.h, DAct);
               case DAct is
                  when FD.Cancelled =>
                     FD.Close (Backup_Dialog);
                  when FD.Select_Place =>
                     Refresh_Backup_Dir (FD.Selected_Place (Backup_Dialog));
                  when FD.Submit =>
                     declare
                        FN : constant String := FD.Filename (Backup_Dialog);
                     begin
                        if FN'Length > 0 then
                           Copy_Text (Backup_Path_Buf, Backup_Path_Len,
                                      Backup_Place_Path (Backup_Dir_Place) & FN);
                           FD.Close (Backup_Dialog);
                           Wipe_Secret_Input;
                           Active_Modal := Backup_Pass_Modal;
                           Swallow_Next_Text := True;
                        end if;
                     end;
                  when others => null;
               end case;
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_TEXT
        and then (Active_Modal in Unlock_Modal | Store_Modal | Step_Up_Modal | Backup_Pass_Modal | Enroll_Modal | HW_PIN_Modal
                  or else (Active_Modal = Create_Wizard_Modal and then Wiz_Step = Wiz_Credentials))
      then
         if Swallow_Next_Text then
            Swallow_Next_Text := False;
            return;
         end if;
         if Event.payload0 in 32 .. 126 then
            declare
               Ch : constant String (1 .. 1) := [1 => Character'Val (Event.payload0)];
            begin
               Clear_Modal_Error;
               if Active_Modal = Store_Modal and then Focus_Field = 1 then
                  if Name_Edits.Length (Name_Input) < Max_Name_Input_Len
                    or else Name_Edits.Selection_Last (Name_Input) > Name_Edits.Selection_First (Name_Input)
                  then
                     Name_Edits.Insert (Name_Input, Ch, Changed);
                  end if;
               elsif Active_Modal = Create_Wizard_Modal
                 and then Wiz_Step = Wiz_Credentials
                 and then Wiz_Method = Wiz_Passphrase
                 and then Focus_Field = 2
               then
                  if Secret_Edits.Length (Confirm_Input) < Max_Secret_Input_Len
                    or else Secret_Edits.Selection_Last (Confirm_Input) > Secret_Edits.Selection_First (Confirm_Input)
                  then
                     Secret_Edits.Insert (Confirm_Input, Ch, Changed);
                  end if;
               else
                  if Secret_Edits.Length (Secret_Input) < Max_Secret_Input_Len
                    or else Secret_Edits.Selection_Last (Secret_Input) > Secret_Edits.Selection_First (Secret_Input)
                  then
                     Secret_Edits.Insert (Secret_Input, Ch, Changed);
                  end if;
               end if;
               if Changed then
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            end;
         end if;
         return;
      end if;

      if Active_Modal /= No_Modal and then Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            K         : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
            Mods      : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
            Shift     : constant Boolean := Mods (Keys.Shift);
            Ctrl      : constant Boolean := Mods (Keys.Ctrl);
            Wire_Mods : constant Unsigned_64 := CuBit.UI.Input.Key_Modifiers (Event);

            procedure Handle_Field_Key (F : in out CuBit.UI.Editor.Edit_State; Max_Len : Positive) is
               R   : constant Ed_Clip.Result :=
                 Ed_Clip.Handle_Key (F, CuBit.UI.App.Surface_ID (Win_Arg), Event.payload0, Wire_Mods);
               OK  : Boolean;
            begin
               if R.Handled then
                  if CuBit.UI.Editor.Length (F) > Max_Len then
                     declare
                        Raw : constant String := CuBit.UI.Editor.Content (F);
                        Knd : constant CuBit.UI.Editor.Sensitivity := CuBit.UI.Editor.Kind_Of (F);
                     begin
                        CuBit.UI.Editor.Initialize (F, Raw (Raw'First .. Raw'First + Max_Len - 1), OK, Kind => Knd);
                     end;
                  end if;
                  return;
               end if;
               case K is
                  when Keys.Backspace => CuBit.UI.Editor.Backspace (F, Changed);
                  when Keys.Delete    => CuBit.UI.Editor.Delete_Forward (F, Changed);
                  when Keys.Left      =>
                     CuBit.UI.Editor.Move (F, (if Ctrl then CuBit.UI.Editor.Move_Word_Left else CuBit.UI.Editor.Move_Left), Shift);
                  when Keys.Right     =>
                     CuBit.UI.Editor.Move (F, (if Ctrl then CuBit.UI.Editor.Move_Word_Right else CuBit.UI.Editor.Move_Right), Shift);
                  when Keys.Home      => CuBit.UI.Editor.Move (F, CuBit.UI.Editor.Move_Start, Shift);
                  when Keys.End_Key   => CuBit.UI.Editor.Move (F, CuBit.UI.Editor.Move_End, Shift);
                  when Keys.A         =>
                     if Ctrl then CuBit.UI.Editor.Select_All (F); end if;
                  when others         => null;
               end case;
            end Handle_Field_Key;
         begin
            if K = Keys.Escape then
               Close_Active_Modal;
            else
               case Active_Modal is
                  when Create_Wizard_Modal =>
                     case Wiz_Step is
                        when Wiz_Choose_Method =>
                           if K = Keys.Enter then Submit_Create_Wizard;
                           elsif K in Keys.Up | Keys.Down | Keys.Tab then
                              Clear_Modal_Error;
                              Wiz_Method := (if Wiz_Method = Wiz_Passphrase then Wiz_HW_Key else Wiz_Passphrase);
                           end if;
                        when Wiz_Credentials =>
                           if Wiz_Method = Wiz_Passphrase then
                              if K = Keys.Enter then
                                 if Focus_Field = 1
                                   and then Secret_Edits.Length (Secret_Input) > 0
                                   and then Secret_Edits.Length (Confirm_Input) = 0
                                 then
                                    Focus_Field := 2;
                                 else
                                    Submit_Create_Wizard;
                                 end if;
                              elsif K = Keys.Tab then
                                 Focus_Field := (if Focus_Field = 1 then 2 else 1);
                              elsif Focus_Field = 2 then
                                 Clear_Modal_Error;
                                 Handle_Field_Key (Confirm_Input, Max_Secret_Input_Len);
                              else
                                 Clear_Modal_Error;
                                 Handle_Field_Key (Secret_Input, Max_Secret_Input_Len);
                              end if;
                           else
                              if K = Keys.Enter then Submit_Create_Wizard;
                              else
                                 Clear_Modal_Error;
                                 Handle_Field_Key (Secret_Input, Max_Secret_Input_Len);
                              end if;
                           end if;
                        when Wiz_Recovery_Offer | Wiz_Recovery_Show =>
                           if K = Keys.Enter then Submit_Create_Wizard; end if;
                     end case;
                  when Unlock_Modal =>
                     if K = Keys.Enter then Execute_Unlock_Vault;
                     elsif K = Keys.Tab then
                        Clear_Modal_Error;
                        Unlock_Mode := (if Unlock_Mode = Factor_Passphrase then Factor_Recovery_HKDF else Factor_Passphrase);
                     elsif Unlock_Mode /= Factor_TPM then
                        Clear_Modal_Error;
                        Handle_Field_Key (Secret_Input, Max_Secret_Input_Len);
                     end if;
                  when Store_Modal =>
                     if K = Keys.Enter then Submit_Store_Modal (Require_Nonempty => True);
                     elsif K = Keys.Tab then Focus_Field := (if Focus_Field = 1 then 2 else 1);
                     elsif Focus_Field = 1 then Handle_Field_Key (Name_Input, Max_Name_Input_Len);
                     else Handle_Field_Key (Secret_Input, Max_Secret_Input_Len);
                     end if;
                  when Recovery_Modal | QR_Modal =>
                     if K = Keys.Enter then Close_Active_Modal; end if;
                  when Forget_Confirm_Modal =>
                     if K = Keys.Enter then Confirm_Forget_Pending; end if;
                  when Details_Modal =>
                     if K in Keys.Enter | Keys.D then Active_Modal := No_Modal;
                     elsif K = Keys.F5 then Load_Room_Lock_Rules; Refresh_All; Set_Status ("Refreshed vault status.");
                     end if;
                  when Step_Up_Modal =>
                     if K = Keys.Enter then Execute_Step_Up;
                     else Handle_Field_Key (Secret_Input, Max_Secret_Input_Len);
                     end if;
                  when Reveal_Modal =>
                     if K = Keys.Enter then Close_Active_Modal; end if;
                  when Backup_Pass_Modal =>
                     if K = Keys.Enter then
                        declare
                           P_Str : constant String := Secret_Edits.Content (Secret_Input);
                        begin
                           Wipe_Secret_Input;
                           Active_Modal := No_Modal;
                           if Backup_Is_Export then Execute_Backup_Export (P_Str);
                           else Execute_Backup_Import (P_Str); end if;
                        end;
                     else Handle_Field_Key (Secret_Input, Max_Secret_Input_Len);
                     end if;
                  when Enroll_Modal =>
                     if K = Keys.Enter then Submit_Enroll_Modal;
                     elsif K = Keys.Tab then
                        Enroll_Tier := (if Enroll_Tier = M.Tier_Domain then M.Tier_Vault else M.Tier_Domain);
                     else Handle_Field_Key (Secret_Input, Max_Secret_Input_Len);
                     end if;
                  when HW_PIN_Modal =>
                     if K = Keys.Enter then Submit_HW_PIN_Modal;
                     else Handle_Field_Key (Secret_Input, Max_Secret_Input_Len);
                     end if;
                  when No_Modal => null;
               end case;
            end if;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            return;
         end;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Chord   : constant Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
            Cmd     : Natural := 0;
            Handled : Boolean := False;
         begin
            Menus.Handle_Chord (Menu_St, Build_Menu_Model, Chord, Cmd, Handled);
            if Handled then
               if Cmd /= 0 then
                  Execute_Menu_Command (Cmd, Running);
                  if Active_Modal in Unlock_Modal | Store_Modal then
                     Swallow_Next_Text := True;
                  end if;
               end if;
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            end if;
         end;
         case CuBit.UI.Input.Key_Of (Event) is
            when Keys.Escape => Running := False;
            when Keys.U =>
               if Has_Secrets and then not Tiers (Active_Tier).Denied and then Tiers (Active_Tier).Locked then
                  Open_Unlock_Modal;
                  if Active_Modal = Unlock_Modal then
                     Swallow_Next_Text := True;
                  end if;
               end if;
            when Keys.L =>
               if Has_Secrets and then not Tiers (Active_Tier).Denied and then not Tiers (Active_Tier).Locked then
                  Execute_Lock_Vault;
               end if;
            when Keys.S =>
               Open_Store_Modal;
               if Active_Modal = Store_Modal then Swallow_Next_Text := True; end if;
            when Keys.R          => Execute_Generate_Recovery_Kit;
            when Keys.H          => Execute_Enroll_HWKey_Slot;
            when Keys.T | Keys.Q => Execute_Enroll_TOTP;
            when Keys.D          => Refresh_All; Active_Modal := Details_Modal;
            when Keys.E          => Begin_Step_Up_Or_Run (SU_Export_Backup);
            when Keys.I          => Begin_Step_Up_Or_Run (SU_Import_Backup);
            when Keys.F5         => Load_Room_Lock_Rules; Refresh_All; Set_Status ("Refreshed.");
            when Keys.Up =>
               if Active_Tier = M.Tier_System then
                  Active_Tier := M.Tier_Domain;
               else
                  Active_Tier := M.Tier_Vault;
               end if;
               Entries_Top := 0;
               Refresh_Metadata_List;
            when Keys.Down =>
               if Active_Tier = M.Tier_Vault then
                  Active_Tier := M.Tier_Domain;
               elsif Has_Secrets and then not Tiers (M.Tier_System).Denied then
                  Active_Tier := M.Tier_System;
               end if;
               Entries_Top := 0;
               Refresh_Metadata_List;
            when others          => return;
         end case;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         declare
            Hit : constant CuBit.UI.Controls.Control_ID :=
              CuBit.UI.Controls.Hit (Controls, CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event));
         begin
            if Hit in CTL_HELP_WIZ_VAULT .. CTL_HELP_PIN then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            end if;
            if Active_Modal = No_Modal then
               Dispatch_Menu_Pointer (Hit, CuBit.UI.Controls.Pointer_Press, Running, Menu_Hit);
               if Menu_Hit then
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               end if;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE and then Active_Modal = No_Modal then
         declare
            PX       : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            PY       : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Hit      : constant CuBit.UI.Controls.Control_ID :=
              CuBit.UI.Controls.Hit (Controls, PX, PY);
            Old_Hot  : constant Natural := Menus.Hot_Title (Menu_St);
            Old_Sel  : constant Natural := Menus.Selected_Item (Menu_St);
            Old_Open : constant Natural := Menus.Open_Menu (Menu_St);
            New_TH   : constant Natural :=
              (if Tab_Strip_Rect.w > 0 then Tabs.Tab_At (Tab_Strip_Rect, 3, PX, PY) else 0);
         begin
            if New_TH /= Tab_Hover then
               Tab_Hover := New_TH;
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
            Dispatch_Menu_Pointer (Hit, CuBit.UI.Controls.Pointer_Move, Running, Menu_Hit);
            if Menu_Hit or else Menus.Hot_Title (Menu_St) /= Old_Hot
              or else Menus.Selected_Item (Menu_St) /= Old_Sel
              or else Menus.Open_Menu (Menu_St) /= Old_Open
            then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         declare
            PX  : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            PY  : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Hit : constant CuBit.UI.Controls.Control_ID :=
              CuBit.UI.Controls.Hit (Controls, PX, PY);
            T_Hit : constant Natural :=
              (if Active_Modal = No_Modal and then Tab_Strip_Rect.w > 0
               then Tabs.Tab_At (Tab_Strip_Rect, 3, PX, PY) else 0);
         begin
            if Active_Modal = No_Modal then
               Dispatch_Menu_Pointer (Hit, CuBit.UI.Controls.Pointer_Release, Running, Menu_Hit);
               if Menu_Hit then
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               end if;
               if T_Hit in 1 .. 3 then
                  Active_Tab := (case T_Hit is
                                    when 1      => M.Tab_Secrets,
                                    when 2      => M.Tab_SignIn,
                                    when others => M.Tab_Zones_Backup);
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               end if;
            end if;
            if Hit in CTL_HELP_WIZ_VAULT .. CTL_HELP_PIN then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            end if;
            if Hit = CTL_MODAL_CANCEL then
               Close_Active_Modal;
            elsif Hit = CTL_WIZ_METH_PASS then Wiz_Method := Wiz_Passphrase; Clear_Modal_Error;
            elsif Hit = CTL_WIZ_METH_HW   then Wiz_Method := Wiz_HW_Key; Refresh_HWKey; Clear_Modal_Error;
            elsif Hit = CTL_WIZ_BACK      then
               Wipe_Secret_Input; Clear_Modal_Error; Focus_Field := 1; Wiz_Step := Wiz_Choose_Method;
            elsif Hit = CTL_WIZ_SKIP      then
               Close_Active_Modal;
               Set_Status (Tier_Title (Active_Tier) & " created and unlocked.");
            elsif Hit = CTL_MODAL_FACTOR_PASS then Unlock_Mode := Factor_Passphrase; Clear_Modal_Error;
            elsif Hit = CTL_MODAL_FACTOR_REC  then Unlock_Mode := Factor_Recovery_HKDF; Clear_Modal_Error;
            elsif Hit = CTL_MODAL_FACTOR_HW   then Unlock_Mode := Factor_HW_Key; Clear_Modal_Error;
            elsif Hit = CTL_MODAL_FACTOR_TPM  then Unlock_Mode := Factor_TPM; Clear_Modal_Error;
            elsif Hit = CTL_ENROLL_TIER_DM    then Enroll_Tier := M.Tier_Domain;
            elsif Hit = CTL_ENROLL_TIER_VL    then Enroll_Tier := M.Tier_Vault;
            elsif Hit = CTL_REVEAL_COPY and then Active_Modal = Reveal_Modal and then Revealed_Val_Len > 0 then
               declare
                  Res : CB.Outcome;
               begin
                  CB.Copy_Text (CuBit.UI.App.Surface_ID (Win_Arg),
                                Revealed_Value (1 .. Revealed_Val_Len), CB.Sensitive, Res);
                  if Res = CB.Done then
                     Set_Status ("Copied to Sensitive clipboard (paste-once, clears in 45s).");
                  else
                     Set_Status ("Sensitive copy result: " & CB.Image (Res));
                  end if;
               end;
            elsif Hit = CTL_QR_TOGGLE_SEED then QR_Show_Manual := not QR_Show_Manual;
            elsif Hit = CTL_MODAL_FIELD1   then Focus_Field := 1;
            elsif Hit = CTL_MODAL_FIELD2   then Focus_Field := 2;
            elsif Hit = CTL_MODAL_SUBMIT   then
               case Active_Modal is
                  when Create_Wizard_Modal  => Submit_Create_Wizard;
                  when Unlock_Modal         => Execute_Unlock_Vault;
                  when Store_Modal          => Submit_Store_Modal (Require_Nonempty => False);
                  when Forget_Confirm_Modal => Confirm_Forget_Pending;
                  when Step_Up_Modal        => Execute_Step_Up;
                  when Backup_Pass_Modal    =>
                     declare
                        P_Str : constant String := Secret_Edits.Content (Secret_Input);
                     begin
                        Wipe_Secret_Input;
                        Active_Modal := No_Modal;
                        if Backup_Is_Export then Execute_Backup_Export (P_Str);
                        else Execute_Backup_Import (P_Str); end if;
                     end;
                  when Enroll_Modal         => Submit_Enroll_Modal;
                  when HW_PIN_Modal         => Submit_HW_PIN_Modal;
                  when others               => null;
               end case;
            elsif Hit = CTL_REFRESH then
               Load_Room_Lock_Rules; Refresh_All; Set_Status ("Refreshed.");
            elsif Active_Modal = No_Modal then
               if Hit = CTL_TIER_VAULT    then Active_Tier := M.Tier_Vault;  Refresh_Metadata_List;
               elsif Hit = CTL_TIER_DOMAIN then Active_Tier := M.Tier_Domain; Refresh_Metadata_List;
               elsif Hit = CTL_TIER_SYSTEM then Active_Tier := M.Tier_System; Refresh_Metadata_List;
               elsif Hit = CTL_HERO_ACTION then
                  if Tiers (Active_Tier).Locked then Open_Unlock_Modal; else Execute_Lock_Vault; end if;
               elsif Hit = CTL_CARD_HWKEY    then Execute_Enroll_HWKey_Slot;
               elsif Hit = CTL_CARD_TPM_SEAL then Execute_TPM_Action;
               elsif Hit = CTL_CARD_TOTP     then Execute_Enroll_TOTP;
               elsif Hit = CTL_CARD_RECOVERY then Execute_Generate_Recovery_Kit;
               elsif Hit = CTL_BACKUP_EXPORT then Begin_Step_Up_Or_Run (SU_Export_Backup);
               elsif Hit = CTL_BACKUP_IMPORT then Begin_Step_Up_Or_Run (SU_Import_Backup);
               elsif Hit = CTL_VIEW_DETAILS  then Refresh_All; Active_Modal := Details_Modal;
               elsif Hit = CTL_STORE_SECRET  then Open_Store_Modal;
               elsif Hit >= CTL_REVEAL_FIRST
                 and then Hit < CTL_REVEAL_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Entries)
               then
                  declare
                     Idx : constant Natural := Natural (Hit - CTL_REVEAL_FIRST) + 1;
                  begin
                     if Idx <= Entry_Count and then Entries (Idx).Name_Len > 0 then
                        Begin_Step_Up_Or_Run (SU_Reveal, Entries (Idx).Name (1 .. Entries (Idx).Name_Len));
                     end if;
                  end;
               elsif Hit >= CTL_COPY_FIRST
                 and then Hit < CTL_COPY_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Entries)
               then
                  declare
                     Idx : constant Natural := Natural (Hit - CTL_COPY_FIRST) + 1;
                  begin
                     if Idx <= Entry_Count and then Entries (Idx).Name_Len > 0 then
                        Begin_Step_Up_Or_Run (SU_Copy, Entries (Idx).Name (1 .. Entries (Idx).Name_Len));
                     end if;
                  end;
               elsif Hit >= CTL_REVOKE_FIRST
                 and then Hit < CTL_REVOKE_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Entries)
               then
                  declare
                     Idx : constant Natural := Natural (Hit - CTL_REVOKE_FIRST) + 1;
                  begin
                     if Idx <= Entry_Count then
                        declare
                           E        : M.Secret_Entry renames Entries (Idx);
                           Holder_S : constant String := E.Holder_ID (1 .. E.Holder_Len);
                        begin
                           if not M.Is_Personal_Secret (Holder_S) then
                              if E.Use_Revoked then
                                 Execute_Row_Op
                                   (SP.Revoke_Use_Operation, E.Name (1 .. E.Name_Len),
                                    "Enabled app access for", Flag_W3 => 1);
                              else
                                 Execute_Row_Op
                                   (SP.Revoke_Use_Operation, E.Name (1 .. E.Name_Len),
                                    "Disabled app access for", Flag_W3 => 0);
                              end if;
                           end if;
                        end;
                     end if;
                  end;
               elsif Hit >= CTL_FORGET_FIRST
                 and then Hit < CTL_FORGET_FIRST + CuBit.UI.Controls.Control_ID (M.Max_Entries)
               then
                  declare
                     Idx : constant Natural := Natural (Hit - CTL_FORGET_FIRST) + 1;
                  begin
                     if Idx <= Entry_Count and then Entries (Idx).Name_Len > 0 then
                        Copy_Text (Pending_Forget_Name, Pending_Forget_Len,
                                   Entries (Idx).Name (1 .. Entries (Idx).Name_Len));
                        Active_Modal := Forget_Confirm_Modal;
                     end if;
                  end;
               end if;
            end if;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
     (Unsigned_64'Min (Next_Poll_Ms, Tips.Next_Deadline (Tip_St)));

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Opened  : Boolean := False;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      Tips.Tick (Tip_St, Tip_Tbl, Now_Ms, Tip_Dmg);
      if Tip_Dmg.w > 0 and then Tip_Dmg.h > 0 then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      Poll_Enroll_Request (Opened);
      if Opened then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if Active_Modal = Reveal_Modal then
         if Now_Ms >= Reveal_Hide_At_Ms then
            Wipe_Revealed_Secret;
            Active_Modal := No_Modal;
            Set_Status ("Revealed secret auto-hidden and zeroized.");
         end if;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if Now_Ms >= Next_Poll_Ms then
         declare
            Prev_HW : constant Boolean := HW_CCID or else HW_FIDO2;
         begin
            Refresh_TOTP_Code;
            Refresh_HWKey;
            Next_Poll_Ms := Now_Ms + POLL_INTERVAL_MS;
            if TOTP_Active or else Active_Modal = QR_Modal
              or else (Active_Modal = Create_Wizard_Modal and then (HW_CCID or else HW_FIDO2) /= Prev_HW)
            then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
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
   CuBit.Logging.Announce ("secrets.app: started", Announced, Startup.Logstore);

   declare
      Sec_Opt : constant HS.Optional_Endpoint := Startup.Secrets;
      HW_Opt  : constant HS.Optional_Endpoint := Startup.Hwkey;
      Clk_Opt : constant HS.Optional_Endpoint := Startup.Clock;
      FS_Opt  : constant HS.Optional_Endpoint := Startup.Filesystem;
   begin
      Has_Secrets := Sec_Opt.Present;
      if Sec_Opt.Present then Secrets_Endpoint := Sec_Opt.Value; end if;
      Has_HWKey := HW_Opt.Present;
      if HW_Opt.Present then HWKey_Endpoint := HW_Opt.Value; end if;
      Has_Clock := Clk_Opt.Present;
      if Clk_Opt.Present then Clock_Endpoint := Clk_Opt.Value; end if;
      Has_FS := FS_Opt.Present;
      if FS_Opt.Present then FS_Endpoint := FS_Opt.Value; end if;
      Has_Procmgr := Startup.Procmgr.Present;
      if Startup.Procmgr.Present then
         Procmgr_Endpoint := CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value);
      end if;
   end;

   HIPC.Accept_Handles (4);
   if Has_Procmgr then
      declare
         Strip_Net : Boolean := False;
         Ready_OK  : Boolean := False;
      begin
         CuBit.Interface_Client.Notify_Ready (Procmgr_Endpoint, As_GUI => True, Strip_Network => Strip_Net, OK => Ready_OK);
      end;
   end if;

   CuBit.Memory_Loans.Create_Mapped (1, Loan_Buf, Loan_Ready);
   Init_Vector_Icons;
   Load_Room_Lock_Rules;
   Refresh_All;

   Set_Status
     (if Has_Secrets then "Vault ready."
      else "Vault unavailable in this zone.");
   Next_Poll_Ms := CuBit.Monotonic.Milliseconds + 250;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Win_Flags, Open_Outcome,
      title            => "Secrets",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);
   if Open_Outcome not in CuBit.UI.App.Opened then
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   Answer_Enroll_Waiter (SEP_E.Reply_Cancelled);
   Wipe_Secret_Input;
   Wipe_Revealed_Secret;
   Wipe_Recovery_Buffer;
   Wipe_TOTP_State;
   Wipe_Loan_Page;
   Wipe_Backup_Loan;
   if Backup_Loan_Ready then
      CuBit.Memory_Loans.Close (Backup_Loan);
   end if;
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
