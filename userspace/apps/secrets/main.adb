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
with CuBit.File_Selection;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Services;
with CuBit.Handles.Startup;
with CuBit.Hardware_Random;
with CuBit.Interface_Client;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Secure_Zero;
with CuBit.Secrets_Protocol;
with CuBit.Secrets_Enroll_Protocol;
with CuBit.Settings;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Boxes;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Clipboard;
with CuBit.UI.Controls;
with CuBit.UI.File_Dialogs;
with CuBit.UI.Input;
with CuBit.UI.Keycaps;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.State;
with CuBit.UI.Tab_Strips;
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
   package SP    renames CuBit.Secrets_Protocol;
   package SEP_E renames CuBit.Secrets_Enroll_Protocol;
   package HWP   renames HWKey_Protocol;
   package Keys  renames CuBit.Keys;
   package KC    renames CuBit.UI.Keycaps;
   package CB    renames CuBit.UI.Clipboard;
   package FD    renames CuBit.UI.File_Dialogs;
   package Tabs  renames CuBit.UI.Tab_Strips;
   package Menus renames CuBit.UI.Menus;
   package Metrics renames CuBit.UI_Metrics;
   package B     renames CuBit.UI.Boxes;
   package BR    renames CuBit.UI.Boxes.Render;
   package CR    renames CuBit.Canonical_Readers;
   package TZ    renames CCL.Setting_Codecs.Trust_Zone;
   package TP    renames CCL.Setting_Codecs.Trust_Policy;
   package M     renames Secrets_Model;

   use type CuBit.Settings.Outcome, Keys.Key, Keys.Chord,
            TP.Policy_Auth_Value, TZ.Zone_Network_Value, TZ.Zone_Auth_Value,
            M.Tier_Id, M.Main_Tab, CB.Outcome, FD.Dialog_Action, FD.Event_Kind, FS.Open_Options;

   package Name_Edits   is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);
   package Secret_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 128);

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
   CTL_SCROLL_ROOMS   : constant CuBit.UI.Controls.Control_ID := 11;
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
   Modal_Tree            : B.Tree (Capacity => 64, Text_Capacity => 2_048);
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
   MI_UNLOCK_LBL      : aliased constant String := "Unlock Vault...";
   MI_LOCK_LBL        : aliased constant String := "Lock Vault";
   MI_SAVE_LBL        : aliased constant String := "Save Secret...";
   MI_HWKEY_LBL       : aliased constant String := "Set Up Security Key";
   MI_TOTP_LBL        : aliased constant String := "Pair Authenticator App...";
   MI_BACKUP_LBL      : aliased constant String := "Create Backup Key...";
   MI_REFRESH_LBL     : aliased constant String := "Refresh";
   MI_CLOSE_LBL       : aliased constant String := "Close";
   MI_PERSONAL_LBL    : aliased constant String := "Personal Vault";
   MI_ROOM_LBL        : aliased constant String := "Current Zone";
   MI_SYSTEM_LBL      : aliased constant String := "System Vault";
   MI_DETAILS_LBL     : aliased constant String := "Technical Details...";

   --  Per-secret row action controls (up to 64 rows each).
   CTL_REVOKE_FIRST  : constant CuBit.UI.Controls.Control_ID := 100; -- 100..163
   CTL_FORGET_FIRST  : constant CuBit.UI.Controls.Control_ID := 200; -- 200..263
   CTL_REVEAL_FIRST  : constant CuBit.UI.Controls.Control_ID := 300; -- 300..363
   CTL_COPY_FIRST    : constant CuBit.UI.Controls.Control_ID := 400; -- 400..463

   type Modal_Mode is
     (No_Modal, Unlock_Modal, Store_Modal, Recovery_Modal, QR_Modal, Details_Modal,
      Forget_Confirm_Modal, Step_Up_Modal, Reveal_Modal, Backup_Pass_Modal, Enroll_Modal,
      HW_PIN_Modal);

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
   Enroll_Target_Count : Natural range 0 .. 4 := 0;
   Enroll_Targets_Raw  : array (0 .. 4 * 72 - 1) of Unsigned_8 := [others => 0];
   Enroll_Target_Text  : String (1 .. 128) := [others => ' '];
   Enroll_Target_TLen  : Natural range 0 .. 128 := 0;
   Enroll_Tier         : M.Tier_Id := M.Tier_Domain;

   type Unlock_Factor_Mode is (Factor_Passphrase, Factor_Recovery_HKDF, Factor_HW_Key, Factor_TPM);
   Pending_HW_Factor : Unsigned_64 := SP.HW_Factor_PIV_ECDH;

   Win      : CuBit.UI.App.Window;
   UI       : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   Menu_St  : Menus.Menu_State;

   Side_Rooms_Top : Natural := 0;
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
   Recovery_Key           : M.Recovery_Bytes := [others => 0];
   Recovery_Line1         : M.Recovery_Line := [others => ' '];
   Recovery_Line2         : M.Recovery_Line := [others => ' '];
   Recovery_Slot_Enrolled : Boolean := False;

   --  Status bar feedback & polling.
   Status_Buf   : String (1 .. 140) := [others => ' '];
   Status_Len   : Natural range 0 .. 140 := 0;
   Next_Poll_Ms : Unsigned_64 := 0;

   function "+" (K : Keys.Key) return Keys.Chord is
     ((Pressed => K, Modifiers => Keys.NO_MODIFIERS));

   function Deadline_After (Delta_Ms : Unsigned_64) return Unsigned_64 is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if Unsigned_64'Last - Now < Delta_Ms then
         return Unsigned_64'Last;
      end if;
      return Now + Delta_Ms;
   end Deadline_After;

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
         when M.Tier_Vault  => "Personal Safe",
         when M.Tier_Domain => "Workspace",
         when M.Tier_System => "System Vault");

   function Tier_Tech_Name (T : M.Tier_Id) return String is
     (case T is
         when M.Tier_Vault  => "Tier_Vault",
         when M.Tier_Domain => "Tier_Domain",
         when M.Tier_System => "Tier_System");

   procedure Wipe_Secret_Input is
      Dummy : Boolean;
      Zeros : constant String (1 .. 128) := [others => ASCII.NUL];
   begin
      Secret_Edits.Initialize (Secret_Input, Zeros, Dummy);
      Secret_Edits.Initialize (Secret_Input, "", Dummy);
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
            return SP.Name (R);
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
   begin
      Msg := NULL_MESSAGE;
      Msg.tag := (label => Op, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => W0, 1 => W1, 2 => W2, 3 => W3];
      if Use_Loan then
         Tag := CuBit.Memory_Loans.Call_Lending
           (Secrets_Endpoint, Msg, Loan_Buf, Writable => True, Deadline => Deadline_After (Timeout_Ms));
      else
         Tag := HIPC.Call (Secrets_Endpoint, Msg, Deadline_After (Timeout_Ms));
      end if;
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
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if not Has_HWKey then
         HW_Online := False;
         return;
      end if;
      Msg.tag := (label => HWP.Op_Status, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := HIPC.Call (HWKey_Endpoint, Msg, Deadline_After (200));
      if Tag /= NULL_TAG and then Tag.label = HWP.Reply_OK then
         HW_Online     := True;
         HW_CCID       := (Msg.words (0) and HWP.Flag_CCID_Present) /= 0;
         HW_PIV_Ready  := (Msg.words (0) and HWP.Flag_PIV_Ready) /= 0;
         HW_FIDO2      := (Msg.words (0) and HWP.Flag_FIDO2_Present) /= 0;
         HW_TOTP_Ready := (Msg.words (0) and HWP.Flag_TOTP_Ready) /= 0;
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
      Mat     : constant String := Secret_Edits.Content (Secret_Input);
      Mat_Len : constant Natural := Mat'Length;
      Send_Len : Natural := Mat_Len;
      Rec_Key  : M.Recovery_Bytes := [others => 0];
      Rec_OK   : Boolean := False;
      Msg     : Message := NULL_MESSAGE;
      Tag     : MessageTag;
      KDF_W   : Unsigned_64;
      Slot_W  : Unsigned_64;
      Dline   : Unsigned_64;
   begin
      if not Has_Secrets or else not Loan_Ready then
         Set_Status ("Vault is unavailable in this zone.");
         return;
      end if;
      if Unlock_Mode = Factor_TPM then
         Call_Secrets
           (SP.Unlock_HW_Factor_Operation, Tier_Wire (Active_Tier), SP.HW_Factor_TPM2_Seal, 0, 0,
            Use_Loan => False, Timeout_Ms => 6_000, Msg => Msg, Tag => Tag);
         Wipe_Secret_Input;
         if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
            Active_Modal := No_Modal;
            Refresh_All;
            Set_Status (Tier_Title (Active_Tier) & " unlocked via TPM 2.0.");
         elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error then
            Refresh_All;
            Set_Status ("TPM 2.0 unlock failed: " & Refusal_Message (Msg.words (0)));
         else
            Set_Status ("TPM 2.0 unlock timed out.");
         end if;
         return;
      elsif Unlock_Mode = Factor_HW_Key then
         if Mat_Len = 0 or else Mat_Len > 63 then
            Set_Status ("Enter your security key PIN first.");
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
            Set_Status (Tier_Title (Active_Tier) & " unlocked via hardware security key.");
         elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error then
            Refresh_All;
            Set_Status ("Security key unlock failed: " & Refusal_Message (Msg.words (0)));
         else
            Set_Status ("Security key unlock timed out.");
         end if;
         return;
      end if;

      if Mat_Len = 0 then
         Set_Status ("Enter your passphrase first.");
         return;
      end if;

      Wipe_Loan_Page;
      if Unlock_Mode = Factor_Passphrase then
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
            Set_Status ("Enter the 64-character hex backup key (dashes optional).");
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
      Wipe_Secret_Input;

      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Active_Modal := No_Modal;
         Refresh_All;
         Set_Status (Tier_Title (Active_Tier) & " unlocked.");
      elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error then
         Refresh_All;
         Set_Status ("Could not unlock: " & Refusal_Message (Msg.words (0)));
      else
         Set_Status ("Unlock timed out.");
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

   procedure Execute_Row_Op (Op : Unsigned_32; Name_Str : String; Verb : String) is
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
      Call_Secrets (Op, Tier_Wire (Active_Tier), 0, Unsigned_64 (NL), 0,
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
      Loc   : constant String := Backup_Place_Path (Place);
      Files : CuBit.File_Selection.File_List;
      Dirs  : CuBit.File_Selection.File_List;
      Msg   : Message;
      Tag   : MessageTag;
   begin
      Backup_Dir_Place := (if Place = 2 then 2 else 1);
      if Has_FS and then Loan_Ready then
         --  Ensure @home/Recovery directory exists on first backup open.
         if Backup_Dir_Place = 1 then
            Wipe_Loan_Page;
            declare
               P : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
            begin
               P (1 .. 14) := "@home/Recovery";
            end;
            Msg := (tag => (label => FS.OP_MKDIR, length => 4, protocol => 0, ipc => <>, reserved => 0),
                    authorityTag => 0, words => [0, 14, 0, 0], senderDomain => <>);
            Tag := CuBit.Memory_Loans.Call_Lending
              (FS_Endpoint, Msg, Loan_Buf, Writable => False, Deadline => Deadline_After (1_500));
         end if;
         --  List files in the chosen scoped folder via Directory.Page.V2.
         Wipe_Loan_Page;
         declare
            P : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
         begin
            P (1 .. Loc'Length) := Loc;
         end;
         Msg := FS.Open_Directory_Request (Loc'Length);
         Tag := CuBit.Memory_Loans.Call_Lending
           (FS_Endpoint, Msg, Loan_Buf, Writable => False, Deadline => Deadline_After (1_500));
         if Tag /= NULL_TAG and then Tag.label = FS.REPLY_OK then
            declare
               package DP renames CuBit.Directory_Pages;
               Dir_H    : constant FS.Directory_Handle := FS.Directory_Handle (Msg.words (0));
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
               Close_Tag : MessageTag;
               pragma Unreferenced (Ended, Resume, Stamp, Obj, Added, Close_Tag);
            begin
               Wipe_Loan_Page;
               Msg := FS.Read_Directory_Page_Request (Dir_H);
               Tag := CuBit.Memory_Loans.Call_Lending
                 (FS_Endpoint, Msg, Loan_Buf, Writable => True, Deadline => Deadline_After (1_500));
               if Tag /= NULL_TAG and then Tag.label = FS.REPLY_OK then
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
               Msg := FS.Close_Directory_Request (Dir_H);
               Close_Tag := capCall (FS_Endpoint, Msg, Deadline_After (1_000));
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
         Title          => (if Is_Export then "Export Encrypted Vault Backup"
                            else "Restore Encrypted Vault Backup"),
         Kind           => "CBVT v2",
         Empty          => "No .cbvt backup files in this folder");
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
            Set_Status ("Step-up expired. Re-enter vault passphrase.");
         else
            Set_Status ("Reveal refused: " &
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
                  Set_Status ("Copied '" & Name_Str & "' (Sensitive: paste-once, auto-clears in 45s).");
               else
                  Set_Status ("Sensitive copy requires focused click/chord (" & CB.Image (Res) & ").");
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
            Set_Status ("Revealing '" & Name_Str & "' (auto-hides in 15s).");
         end if;
      end;
   end Execute_Reveal_Now;

   procedure Execute_Backup_Export (Pass : String) is
      Ready : Boolean := False;
      Msg   : Message := NULL_MESSAGE;
      Tag   : MessageTag;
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
      Msg.tag := (label => SP.Export_Backup_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [Tier_Wire (Active_Tier), Unsigned_64 (Pass'Length), SP.KDF_Mode_PBKDF2_SHA384, 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Secrets_Endpoint, Msg, Backup_Loan, Writable => True, Deadline => Deadline_After (12_000));
      if Tag = NULL_TAG or else Tag.label /= SP.Reply_OK then
         Wipe_Backup_Loan;
         Set_Status ("Backup export refused: " &
                     (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
                      then Refusal_Message (Msg.words (0)) else "timed out"));
         return;
      end if;
      declare
         Blob_Len : constant Natural :=
           Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (SP.Backup_Loan_Bytes)));
         Cnt      : constant Natural := Natural (Unsigned_64'Min (Msg.words (1), 128));
         F_Msg    : Message;
         F_Tag    : MessageTag;
         File_FD  : FS.File_Handle;
      begin
         Wipe_Loan_Page;
         declare
            P : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
         begin
            P (1 .. Path'Length) := Path;
         end;
         F_Msg := FS.Open_Request
           (Path'Length, FS.OPEN_WRITE_ONLY or FS.OPEN_CREATE or FS.OPEN_TRUNCATE);
         F_Tag := CuBit.Memory_Loans.Call_Lending
           (FS_Endpoint, F_Msg, Loan_Buf, Writable => False, Deadline => Deadline_After (2_000));
         Wipe_Loan_Page;
         if F_Tag = NULL_TAG or else F_Tag.label /= FS.REPLY_OK then
            Wipe_Backup_Loan;
            Set_Status ("Could not create backup file: " & Path);
            return;
         end if;
         File_FD := FS.File_Handle (F_Msg.words (0));
         F_Msg := FS.Write_Request (File_FD, Unsigned_64 (Blob_Len));
         F_Tag := CuBit.Memory_Loans.Call_Lending
           (FS_Endpoint, F_Msg, Backup_Loan, Writable => False, Deadline => Deadline_After (3_000));
         Wipe_Backup_Loan;
         declare
            C_Msg : Message := FS.Close_Request (File_FD);
            C_Tag : MessageTag;
            pragma Unreferenced (C_Tag);
         begin
            C_Tag := capCall (FS_Endpoint, C_Msg, Deadline_After (1_000));
         end;
         if F_Tag /= NULL_TAG and then F_Tag.label = FS.REPLY_OK then
            Set_Status ("Exported " & M.Format_Natural (Cnt) & " secret(s) encrypted to " & Path);
         else
            Set_Status ("Failed writing encrypted backup file.");
         end if;
      end;
   end Execute_Backup_Export;

   procedure Execute_Backup_Import (Pass : String) is
      Ready    : Boolean := False;
      Path     : constant String := Backup_Path_Buf (1 .. Backup_Path_Len);
      F_Msg    : Message;
      F_Tag    : MessageTag;
      File_FD  : FS.File_Handle;
      Blob_Len : Natural := 0;
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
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
      declare
         P : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
      begin
         P (1 .. Path'Length) := Path;
      end;
      F_Msg := FS.Open_Request (Path'Length, FS.OPEN_READ_ONLY);
      F_Tag := CuBit.Memory_Loans.Call_Lending
        (FS_Endpoint, F_Msg, Loan_Buf, Writable => False, Deadline => Deadline_After (2_000));
      Wipe_Loan_Page;
      if F_Tag = NULL_TAG or else F_Tag.label /= FS.REPLY_OK then
         Set_Status ("Could not open backup file: " & Path);
         return;
      end if;
      File_FD := FS.File_Handle (F_Msg.words (0));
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
               F_Tag := CuBit.Memory_Loans.Call_Lending
                 (FS_Endpoint, F_Msg, Loan_Buf, Writable => True, Deadline => Deadline_After (2_000));
               exit when F_Tag = NULL_TAG or else F_Tag.label /= FS.REPLY_OK;
               Chunk := Natural (Unsigned_64'Min (F_Msg.words (0), Unsigned_64 (Want)));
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
      declare
         C_Msg : Message := FS.Close_Request (File_FD);
         C_Tag : MessageTag;
         pragma Unreferenced (C_Tag);
      begin
         C_Tag := capCall (FS_Endpoint, C_Msg, Deadline_After (1_000));
      end;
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
      Msg.tag := (label => SP.Import_Backup_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [Tier_Wire (Active_Tier), Unsigned_64 (Pass'Length), Unsigned_64 (Blob_Len), 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Secrets_Endpoint, Msg, Backup_Loan, Writable => True, Deadline => Deadline_After (12_000));
      Wipe_Backup_Loan;
      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Refresh_All;
         Set_Status ("Restored " & M.Format_Natural (Natural (Unsigned_64'Min (Msg.words (0), 128))) &
                     " secret(s) from encrypted backup.");
      else
         Set_Status ("Backup restore failed: " &
                     (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
                      then Refusal_Message (Msg.words (0)) else "timed out"));
      end if;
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
         Set_Status ("Unlock this vault tier first.");
         return;
      end if;
      Pending_SU_Action := Act;
      Copy_Text (Pending_SU_Name, Pending_SU_Len, Name_Str);
      if CuBit.Monotonic.Milliseconds + 1_000 < Step_Up_Until_Ms then
         Run_Post_Step_Up_Action;
      else
         Wipe_Secret_Input;
         Unlock_Mode := Factor_Passphrase;
         Active_Modal := Step_Up_Modal;
         Swallow_Next_Text := True;
      end if;
   end Begin_Step_Up_Or_Run;

   procedure Execute_Step_Up is
      Raw : constant String := Secret_Edits.Content (Secret_Input);
      Msg : Message;
      Tag : MessageTag;
   begin
      if not Has_Secrets or else not Loan_Ready or else Raw'Length = 0 then
         Set_Status ("Enter your vault passphrase to confirm.");
         return;
      end if;
      Wipe_Loan_Page;
      declare
         Page : String (1 .. 4_096) with Import, Address => Loan_Buf.Base;
      begin
         Page (1 .. Raw'Length) := Raw;
      end;
      Wipe_Secret_Input;
      Call_Secrets
        (SP.Step_Up_Authenticate_Operation, Tier_Wire (Active_Tier),
         SP.Slot_Kind_Passphrase, Unsigned_64 (Raw'Length), SP.KDF_Mode_PBKDF2_SHA384,
         Use_Loan => True, Timeout_Ms => 12_000, Msg => Msg, Tag => Tag);
      Wipe_Loan_Page;
      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Step_Up_Until_Ms := CuBit.Monotonic.Milliseconds + Msg.words (0);
         Active_Modal := No_Modal;
         Run_Post_Step_Up_Action;
      else
         Set_Status ("Re-authentication failed: " &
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
      Enroll_Target_TLen  := 0;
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
         Src    : M.Byte_Page with Import, Address => Addr;
         N_Len  : constant Natural := Natural (In_Msg.words (0));
         T_Cnt  : constant Natural := Natural (In_Msg.words (1));
         P_Len  : constant Natural := Natural'Min (Natural (Src (SEP_E.Off_Purpose_Len)), 64);
      begin
         Enroll_Name_Len     := N_Len;
         Enroll_Target_Count := T_Cnt;
         Enroll_Purpose_Len  := P_Len;
         Enroll_Secret_Name  := [others => ' '];
         Enroll_Purpose      := [others => ' '];
         for I in 1 .. N_Len loop
            Enroll_Secret_Name (I) := Character'Val (Src (SEP_E.Off_Name + I - 1));
         end loop;
         for I in 1 .. P_Len loop
            Enroll_Purpose (I) := Character'Val (Src (SEP_E.Off_Purpose + I - 1));
         end loop;
         Enroll_Targets_Raw := [others => 0];
         Enroll_Target_Text := [others => ' '];
         Enroll_Target_TLen := 0;
         for K in 0 .. T_Cnt - 1 loop
            for B_I in 0 .. 71 loop
               Enroll_Targets_Raw (K * 72 + B_I) := Src (SEP_E.Off_Targets + K * 72 + B_I);
            end loop;
            declare
               Base : constant Natural := K * 72;
               Prt  : constant Natural :=
                 Natural (Enroll_Targets_Raw (Base + 4))
                 + Natural (Enroll_Targets_Raw (Base + 5)) * 256;
               PL   : constant Natural := Natural'Min (Natural (Enroll_Targets_Raw (Base + 6)), 64);
               Host : String (1 .. PL);
            begin
               for J in 1 .. PL loop
                  Host (J) := Character'Val (Enroll_Targets_Raw (Base + 8 + J - 1));
               end loop;
               declare
                  Part : constant String :=
                    (if K > 0 then ", " else "") & Host & ":" & M.Format_Natural (Prt);
                  Take : constant Natural :=
                    Natural'Min (Part'Length, Enroll_Target_Text'Length - Enroll_Target_TLen);
               begin
                  if Take > 0 then
                     Enroll_Target_Text (Enroll_Target_TLen + 1 .. Enroll_Target_TLen + Take) :=
                       Part (Part'First .. Part'First + Take - 1);
                     Enroll_Target_TLen := Enroll_Target_TLen + Take;
                  end if;
               end;
            end;
         end loop;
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
         Set_Status ("Unlock your vault first to create a backup key.");
         return;
      end if;
      CuBit.Hardware_Random.Fill (Rand_Buf, Rand_OK);
      if not Rand_OK then
         Set_Status ("Could not generate random backup key.");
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
         Set_Status ("Backup key created and saved to vault.");
         Active_Modal := Recovery_Modal;
      else
         Wipe_Recovery_Buffer;
         Set_Status (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
                     then "Could not save backup key: " & Refusal_Message (Msg.words (0))
                     else "Backup key setup timed out.");
      end if;
   end Execute_Generate_Recovery_Kit;

   procedure Execute_Enroll_HWKey_Slot is
   begin
      Refresh_HWKey;
      if not Has_Secrets or else not Loan_Ready or else Tiers (Active_Tier).Locked then
         Set_Status
           (if HW_CCID or else HW_FIDO2
            then "Security key found. Unlock your vault first."
            else "No USB security key detected.");
         return;
      end if;
      if not HW_Online or else (not HW_CCID and then not HW_FIDO2) then
         Set_Status ("Insert a PIV or FIDO2 USB security key to pair.");
         return;
      end if;
      Pending_HW_Factor := (if HW_FIDO2 then SP.HW_Factor_FIDO2_HMAC else SP.HW_Factor_PIV_ECDH);
      Wipe_Secret_Input;
      Active_Modal := HW_PIN_Modal;
      Swallow_Next_Text := True;
   end Execute_Enroll_HWKey_Slot;

   procedure Submit_HW_PIN_Modal is
      PIN_Str : constant String := Secret_Edits.Content (Secret_Input);
      Msg     : Message;
      Tag     : MessageTag;
   begin
      if not Has_Secrets or else not Loan_Ready then
         Wipe_Secret_Input;
         Active_Modal := No_Modal;
         return;
      end if;
      if PIN_Str'Length = 0 or else PIN_Str'Length > 63 then
         Set_Status ("Enter your security key PIN.");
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
      Active_Modal := No_Modal;
      if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
         Refresh_All;
         Set_Status ("Paired hardware security key directly inside secrets.svc.");
      elsif Tag /= NULL_TAG and then Tag.label = SP.Reply_Error then
         Set_Status ("Hardware key pairing failed: " & Refusal_Message (Msg.words (0)));
      else
         Set_Status ("Hardware key pairing timed out.");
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
         Set_Status ("No TPM 2.0 device detected (Degraded Anti-Rollback).");
         return;
      end if;
      if Tiers (Active_Tier).Locked then
         if not Tiers (Active_Tier).TPM_Sealed then
            Set_Status ("TPM 2.0 sealing is not enrolled for this vault yet.");
            return;
         end if;
         Call_Secrets
           (SP.Unlock_HW_Factor_Operation, Tier_Wire (Active_Tier), SP.HW_Factor_TPM2_Seal,
            0, 0, Use_Loan => False, Timeout_Ms => 6_000, Msg => Msg, Tag => Tag);
         if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
            Refresh_All;
            Set_Status (Tier_Title (Active_Tier) & " unlocked via TPM 2.0.");
         else
            Set_Status ("TPM 2.0 unlock failed: " &
                        (if Tag /= NULL_TAG and then Tag.label = SP.Reply_Error
                         then Refusal_Message (Msg.words (0)) else "timed out"));
         end if;
      else
         Call_Secrets
           (SP.Enroll_HW_Factor_Operation, Tier_Wire (Active_Tier), SP.HW_Factor_TPM2_Seal,
            0, 0, Use_Loan => False, Timeout_Ms => 6_000, Msg => Msg, Tag => Tag);
         if Tag /= NULL_TAG and then Tag.label = SP.Reply_OK then
            Refresh_All;
            Set_Status ("Enrolled TPM 2.0 sealed KEK slot.");
         else
            Set_Status ("TPM 2.0 sealing failed: " &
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

   procedure Open_Unlock_Modal is
   begin
      if not Has_Secrets or else Tiers (Active_Tier).Denied then
         Set_Status ("This vault is not available in this zone.");
         return;
      end if;
      Wipe_Secret_Input;
      Unlock_Mode := Factor_Passphrase;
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

   procedure Bevel_Rect (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Fill : CuBit.UI.Color; Colors : CuBit.UI.Theme) is
   begin
      CuBit.UI.Fill_Rect (C, R, Fill);
      CuBit.UI.Stroke_Rect (C, R, Colors.highlight, Colors.darkShadow);
   end Bevel_Rect;

   procedure Draw_Vault_Safe_Icon (C : CuBit.UI.Canvas; X, Y : Natural; Colors : CuBit.UI.Theme; Accent : CuBit.UI.Color) is
   begin
      Draw_Raised_Box (C, (X, Y, 30, 30), Colors);
      Draw_Sunken_Box (C, (X + 4, Y + 4, 22, 22), Colors.panel, Colors);
      CuBit.UI.Fill_Rect (C, (X + 2, Y + 7, 3, 5), Colors.darkShadow);
      CuBit.UI.Fill_Rect (C, (X + 2, Y + 18, 3, 5), Colors.darkShadow);
      Draw_Status_LED (C, X + 10, Y + 10, 10, Accent, Colors);
      CuBit.UI.Fill_Rect (C, (X + 14, Y + 14, 2, 2), Colors.highlight);
   end Draw_Vault_Safe_Icon;

   function Locked_Amber (Colors : CuBit.UI.Theme) return CuBit.UI.Color is
     (if CuBit.UI.Is_Dark_Theme (Colors) then 16#E0982A# else 16#C67B14#);

   procedure Draw_USB_Key_Icon (C : CuBit.UI.Canvas; X, Y : Natural; Colors : CuBit.UI.Theme; Ready : Boolean) is
      Dark : constant Boolean := CuBit.UI.Is_Dark_Theme (Colors);
      Body_C : constant CuBit.UI.Color :=
        (if Ready then CuBit.UI.Blend (Colors.accent, Colors.darkShadow, (if Dark then 115 else 95))
         else Colors.shadow);
      Contact_C : constant CuBit.UI.Color := Locked_Amber (Colors);
   begin
      Bevel_Rect (C, (X + 2, Y + 8, 9, 10), Colors.edge, Colors);
      Bevel_Rect (C, (X + 10, Y + 5, 18, 16), Body_C, Colors);
      Bevel_Rect (C, (X + 16, Y + 9, 7, 7), Contact_C, Colors);
   end Draw_USB_Key_Icon;

   procedure Draw_Shield_Icon (C : CuBit.UI.Canvas; X, Y : Natural; Colors : CuBit.UI.Theme; Active : Boolean) is
      Top_Col : constant CuBit.UI.Color :=
        (if Active then CuBit.UI.Scale_Color (Colors.accent, 118, 100) else Colors.shadow);
      Bot_Col : constant CuBit.UI.Color :=
        (if Active then CuBit.UI.Scale_Color (Colors.accent, 78, 100) else Colors.darkShadow);
   begin
      CuBit.UI.Fill_Vertical_Gradient (C, (X + 4, Y + 3, 20, 14), Top_Col, Bot_Col);
      CuBit.UI.Fill_Rect (C, (X + 7, Y + 17, 14, 5), Bot_Col);
      CuBit.UI.Fill_Rect (C, (X + 10, Y + 22, 8, 3), Bot_Col);
      CuBit.UI.Stroke_Rect (C, (X + 4, Y + 3, 20, 14), Colors.highlight, Colors.darkShadow);
      CuBit.UI.Fill_Rect (C, (X + 11, Y + 8, 6, 6), Colors.highlight);
   end Draw_Shield_Icon;

   procedure Draw_Recovery_Doc_Icon (C : CuBit.UI.Canvas; X, Y : Natural; Colors : CuBit.UI.Theme) is
   begin
      Bevel_Rect (C, (X + 4, Y + 3, 18, 22), Colors.field, Colors);
      for K in 0 .. 2 loop
         CuBit.UI.Fill_Rect (C, (X + 7, Y + 7 + K * 4, 12 - K * 2, 2), Colors.muted);
      end loop;
      Bevel_Rect (C, (X + 17, Y + 14, 8, 8), Locked_Amber (Colors), Colors);
   end Draw_Recovery_Doc_Icon;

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

      Add (1, (if Unlocked then MI_LOCK_LBL'Unrestricted_Access else MI_UNLOCK_LBL'Unrestricted_Access),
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

   procedure Render_Unlock_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R, Field_R : CuBit.UI.Rect;
      Cur_Info : M.Tier_Summary renames Tiers (Active_Tier);
      Has_HW_Enrolled : constant Boolean := Cur_Info.FIDO2_Enrolled or else Cur_Info.PIV_ECDH_Enrolled;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Unlock " & Tier_Title (Active_Tier), Min_Width => 500);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Radio (Modal_Tree, "Passphrase", Unlock_Mode = Factor_Passphrase, CTL_MODAL_FACTOR_PASS);
            B.Add_Radio (Modal_Tree, "Backup Key", Unlock_Mode = Factor_Recovery_HKDF, CTL_MODAL_FACTOR_REC);
            if Has_HW_Enrolled then
               B.Add_Radio (Modal_Tree, "Security Key", Unlock_Mode = Factor_HW_Key, CTL_MODAL_FACTOR_HW);
            end if;
            if Cur_Info.TPM_Sealed then
               B.Add_Radio (Modal_Tree, "TPM 2.0", Unlock_Mode = Factor_TPM, CTL_MODAL_FACTOR_TPM);
            end if;
         B.End_Box (Modal_Tree);
         if Unlock_Mode = Factor_TPM then
            B.Add_Wrapping_Label
              (Modal_Tree,
               "Unseals the vault key directly inside Ring-3 tpm.drv and secrets.svc.",
               B.Muted_Text);
         else
            B.Add_Label (Modal_Tree,
                         (if Unlock_Mode = Factor_Passphrase then "Enter your vault passphrase:"
                          elsif Unlock_Mode = Factor_HW_Key then "Enter your security key PIN (touch key if prompted):"
                          else "Enter your 256-bit backup key:"));
            B.Add_Block (Modal_Tree, CTL_MODAL_FIELD1,
                         B.Expand_Hint (Minimum => 240, Preferred => 420),
                         B.Fixed_Hint (Metrics.Default_Input_Height));
            if Unlock_Mode = Factor_Passphrase
              and then Secret_Edits.Length (Secret_Input) > 0
            then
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
         Field_R := B.Bounds (Modal_Tree, CTL_MODAL_FIELD1);
         CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD1, Field_R, Mod_R, CuBit.UI.Pointer_Text);
         CuBit.UI.Draw_Text_Edit_Field
           (C, Field_R, Colors, Secret_Edits.Content (Secret_Input),
            Secret_Edits.Cursor (Secret_Input) - 1,
            Secret_Edits.Selection_First (Secret_Input) - 1,
            Secret_Edits.Selection_Last (Secret_Input) - 1,
            focused => True, hot => False, masked => True, mask => CuBit.UI.Per_Character,
            placeholder => (if Unlock_Mode = Factor_Passphrase then "Vault passphrase"
                            elsif Unlock_Mode = Factor_HW_Key then "Security key PIN"
                            else "Backup key"));
      end if;
   end Render_Unlock_Modal;

   procedure Render_HW_PIN_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R, Field_R : CuBit.UI.Rect;
      Is_FIDO : constant Boolean := Pending_HW_Factor = SP.HW_Factor_FIDO2_HMAC;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal
        (Modal_Tree,
         (if Is_FIDO then "Pair FIDO2 Security Key (hmac-secret)"
          else "Pair PIV Security Key (Slot 9D ECDH)"),
         Min_Width => 460);
         B.Add_Wrapping_Label
           (Modal_Tree,
            "Enter your security key PIN. Raw hardware key material is derived directly inside secrets.svc and never enters this app.",
            B.Muted_Text);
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
            BR.Add_Button (Modal_Tree, "Pair Key", CTL_MODAL_SUBMIT,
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
         placeholder => (if Is_FIDO then "FIDO2 PIN" else "PIV 6-8 digit PIN"));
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
         B.Add_Wrapping_Label (Modal_Tree,
                               "Stored encrypted. Once saved, it cannot be viewed again.", B.Muted_Text);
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
      B.Begin_Modal (Modal_Tree, "Your Backup Key", Min_Width => 480);
         B.Add_Badge (Modal_Tree,
                      (if Recovery_Slot_Enrolled then "Saved to your vault" else "Backup key ready"),
                      B.Badge_Good);
         B.Begin_Panel (Modal_Tree, Sunken => True, Padding => 10, Spacing => Metrics.Space_XS);
            B.Add_Label (Modal_Tree, "Write this down and store it somewhere safe:", B.Muted_Text);
            B.Add_Label (Modal_Tree, Recovery_Line1, B.Code_Text);
            B.Add_Label (Modal_Tree, Recovery_Line2, B.Code_Text);
         B.End_Box (Modal_Tree);
         B.Add_Wrapping_Label (Modal_Tree,
                               "Cleared from memory as soon as you close this window.", B.Muted_Text);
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
      B.Begin_Modal (Modal_Tree, "Remove Secret?", Danger => True, Min_Width => 400);
         B.Add_Wrapping_Label (Modal_Tree, "Permanently delete """ & Target_Str & """?");
         B.Add_Wrapping_Label (Modal_Tree, "This cannot be undone after sealing the vault.", B.Muted_Text);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Cancel", CTL_MODAL_CANCEL, Shortcut => +Keys.Escape);
            BR.Add_Button (Modal_Tree, "Remove", CTL_MODAL_SUBMIT,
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
            "Write-only metadata | " & M.Format_Natural (Room_Count) & " trust.zone.* rules");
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
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Confirm Your Identity", Min_Width => 450);
         B.Add_Badge (Modal_Tree, "Server-side 30s step-up required", B.Badge_Good);
         B.Add_Wrapping_Label
           (Modal_Tree,
            "Re-enter your vault passphrase to authorize this sensitive action for 30 seconds.",
            B.Muted_Text);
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
            BR.Add_Button (Modal_Tree, "Verify", CTL_MODAL_SUBMIT,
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
         placeholder => "Vault passphrase");
   end Render_Step_Up_Modal;

   procedure Render_Reveal_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R : CuBit.UI.Rect;
      Now   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Rem_S : constant Natural :=
        (if Reveal_Hide_At_Ms > Now then Natural ((Reveal_Hide_At_Ms - Now + 999) / 1_000) else 0);
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Revealed Secret (Protected Window)", Min_Width => 470);
         B.Add_Badge (Modal_Tree, "Auto-hides and wipes in " & M.Format_Natural (Rem_S) & "s", B.Badge_Good);
         B.Add_Label (Modal_Tree, "Secret: " & Revealed_Name (1 .. Revealed_Name_Len), B.Muted_Text);
         B.Begin_Panel (Modal_Tree, Sunken => True, Padding => 10);
            B.Add_Label (Modal_Tree, Revealed_Value (1 .. Revealed_Val_Len), B.Code_Text);
         B.End_Box (Modal_Tree);
         B.Add_Wrapping_Label
           (Modal_Tree,
            "Screen capture is blocked (protected_frames). Zeroized automatically on timeout or close.",
            B.Muted_Text);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            BR.Add_Button (Modal_Tree, "Copy Once (45s)", CTL_REVEAL_COPY);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Hide Now", CTL_MODAL_CANCEL,
                           Tone => B.Button_Accent, Shortcut => +Keys.Escape);
         B.End_Box (Modal_Tree);
      B.End_Box (Modal_Tree);
      B.Arrange_Modal (Modal_Tree, Full_R, Mod_R);
      BR.Draw (C, UI, Controls, Modal_Tree, Colors, Mod_R, Retained_Input => True);
   end Render_Reveal_Modal;

   procedure Render_Backup_Pass_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R, Field_R : CuBit.UI.Rect;
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal
        (Modal_Tree,
         (if Backup_Is_Export then "Encrypt Vault Backup (CBVT v2)" else "Decrypt Vault Backup (CBVT v2)"),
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
      B.Begin_Modal (Modal_Tree, "Trusted Secret Enrollment", Min_Width => 500, Spacing => Metrics.Space_S);
         B.Add_Badge (Modal_Tree, "Verified caller: " & Enroll_Holder (1 .. Enroll_Holder_Len), B.Badge_Good);
         B.Begin_Panel (Modal_Tree, Sunken => True, Padding => 8, Spacing => Metrics.Space_XS);
            B.Add_Label (Modal_Tree, "Secret Name: " & Enroll_Secret_Name (1 .. Enroll_Name_Len));
            if Enroll_Purpose_Len > 0 then
               B.Add_Label (Modal_Tree, Enroll_Purpose (1 .. Enroll_Purpose_Len), B.Muted_Text);
            end if;
            B.Add_Label
              (Modal_Tree,
               (if Enroll_Target_TLen > 0
                then "Pinned servers: " & Enroll_Target_Text (1 .. Enroll_Target_TLen)
                else "Pinned servers: none"),
               B.Muted_Text);
         B.End_Box (Modal_Tree);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_L, Width_Growth => B.Fill);
            B.Add_Radio (Modal_Tree, "This Zone (Default)", Enroll_Tier = M.Tier_Domain, CTL_ENROLL_TIER_DM);
            B.Add_Radio (Modal_Tree, "Safe Deposit Box", Enroll_Tier = M.Tier_Vault, CTL_ENROLL_TIER_VL);
         B.End_Box (Modal_Tree);
         B.Add_Label (Modal_Tree, "Password (sealed in secrets.svc; never exposed to caller):");
         B.Add_Block (Modal_Tree, CTL_MODAL_FIELD1,
                      B.Expand_Hint (Minimum => 260, Preferred => 440),
                      B.Fixed_Hint (Metrics.Default_Input_Height));
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Save to Vault", CTL_MODAL_SUBMIT,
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
         placeholder => "Enter app password");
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
            Draw_Status_LED (C, IR.x + 10, IR.y + 17, 11, LED_C, Colors);
            CuBit.UI.Draw_Emphasis_Text_Transparent
              (CuBit.UI.With_Clip (C, (IR.x + 28, IR.y + 5, IR.w - 34, Text_H)),
               IR.x + 28, IR.y + 5, CuBit.UI.Fit_UI_Text (Tier_Title (T), IR.w - 34), FG);
            Put_UI (C, IR.x + 28, IR.y + 24, IR.w - 34, Sub_Tx, Sub_FG, Colors.face);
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

         SY := SY + 8;
         CuBit.UI.Draw_Emphasis_Text_Transparent (C, SX, SY, "Zones", Colors.muted);
         SY := SY + Text_H + 6;
         declare
            Details_Y : constant Natural := Side_R.y + Side_R.h - Btn_H - 10;
            Zone_H : constant Natural := (if Details_Y > SY + 10 then Details_Y - SY - 10 else 40);
            Zone_R : constant CuBit.UI.Rect := (SX, SY, SW, Zone_H);
            Row_H  : constant Natural := Text_H + 6;
            Vis_N  : constant Positive := Positive'Max (1, (if Zone_R.h > 10 then (Zone_R.h - 10) / Row_H else 1));
            Need_SB : constant Boolean := Room_Count > Vis_N;
            SB_W   : constant Natural := (if Need_SB then 16 else 0);
            Max_Top : constant Natural := (if Room_Count > Vis_N then Room_Count - Vis_N else 0);
            Inner_W : constant Natural := (if Zone_R.w > 4 + SB_W then Zone_R.w - 4 - SB_W else 0);
            Z_Clip : constant CuBit.UI.Canvas :=
              CuBit.UI.With_Clip (C, (Zone_R.x + 2, Zone_R.y + 2, Inner_W, (if Zone_R.h > 4 then Zone_R.h - 4 else 0)));
            ZY     : Natural := Zone_R.y + 6;
         begin
            if Side_Rooms_Top > Max_Top then
               Side_Rooms_Top := Max_Top;
            end if;
            Draw_Sunken_Box (C, Zone_R, Colors.field, Colors);
            if Need_SB then
               CuBit.UI.Widgets.Vertical_Scrollbar
                 (C, UI, Controls, CTL_SCROLL_ROOMS,
                  (Zone_R.x + Zone_R.w - 2 - SB_W, Zone_R.y + 2, SB_W, Zone_R.h - 4),
                  Side_R, Colors, 0, Max_Top, Side_Rooms_Top, Res,
                  pageSize => Vis_N, wheelArea => Zone_R);
            end if;
            for I in Side_Rooms_Top + 1 .. Room_Count loop
               exit when ZY + Text_H + 2 > Zone_R.y + Zone_R.h - 3;
               Draw_Status_LED (Z_Clip, Zone_R.x + 10, ZY + 4, 9, CuBit.UI.Color (Rooms (I).Accent_RGB), Colors);
               Put_UI (Z_Clip, Zone_R.x + 25, ZY,
                       (if Inner_W > 28 then Inner_W - 28 else 0),
                       Rooms (I).Label (1 .. Rooms (I).Label_Len), Colors.text, Colors.field);
               ZY := ZY + Row_H;
            end loop;
         end;
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_VIEW_DETAILS, (SX, Side_R.y + Side_R.h - Btn_H - 10, SW, Btn_H), Side_R, Colors,
            "View Details", Res, retainedInput => True, hint => +Keys.D);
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
         Hero_Btn_W : constant Natural :=
           Natural'Max (112,
             (if Unlocked then CuBit.UI.Widgets.Button_Width ("Lock", +Keys.L)
              else CuBit.UI.Widgets.Button_Width ("Unlock", +Keys.U)));
         Hero_Btn_R : constant CuBit.UI.Rect :=
           (Hero_R.x + Hero_R.w - Hero_Btn_W - 10, Hero_R.y + (Hero_R.h - Btn_H) / 2, Hero_Btn_W, Btn_H);
         Hero_TW    : constant Natural := (if Hero_Btn_R.x > Hero_R.x + 86 then Hero_Btn_R.x - Hero_R.x - 86 else 160);
      begin
         CuBit.UI.Fill_Vertical_Gradient (C, Hero_R, Hero_Top, Hero_Bot);
         CuBit.UI.Stroke_Rect (C, Hero_R, Colors.edge, Colors.darkShadow);
         CuBit.UI.Fill_Rect (C, (Hero_R.x + 1, Hero_R.y + 1, Hero_R.w - 2, 1),
                             CuBit.UI.Blend (Colors.highlight, Hero_Top, (if Dark then 45 else 155)));
         Draw_Status_LED (C, Hero_R.x + 12, Hero_R.y + 23, 14, LED_Col, Colors);
         Draw_Vault_Safe_Icon (C, Hero_R.x + 34, Hero_R.y + 15, Colors, LED_Col);
         CuBit.UI.Draw_Emphasis_Text_Transparent
           (CuBit.UI.With_Clip (C, (Hero_R.x + 74, Hero_R.y + 9, Hero_TW, Text_H)),
            Hero_R.x + 74, Hero_R.y + 9,
            CuBit.UI.Fit_UI_Text
              (Tier_Title (Active_Tier)
               & (if not Has_Secrets or else Cur_Info.Denied then " - Unavailable"
                  elsif Cur_Info.Vault_Missing_Tamper then " - TAMPER ALERT"
                  elsif Unlocked then " - Unlocked" else " - Locked"), Hero_TW),
            (if Cur_Info.Vault_Missing_Tamper then Colors.danger else Colors.text));
         Put_UI (C, Hero_R.x + 74, Hero_R.y + 32, Hero_TW,
                 (if not Has_Secrets or else Cur_Info.Denied then "This zone does not have access to your vault."
                  elsif Cur_Info.Vault_Missing_Tamper then "Vault file deleted while TPM counter > 0. Restore from backup."
                  elsif Unlocked then "Open for this session  |  " & M.Format_Natural (Slot_N)
                                      & (if Slot_N = 1 then " unlock key active" else " unlock keys active")
                  else "Encrypted on disk. Unlock to save or manage secrets."),
                 (if Cur_Info.Vault_Missing_Tamper then Colors.danger else Colors.muted), Hero_Bot);

         if not Has_Secrets or else Cur_Info.Denied then
            CuBit.UI.Widgets.Disabled_Button (C, Hero_Btn_R, Colors, "Locked");
         elsif Unlocked then
            CuBit.UI.Widgets.Button (C, UI, Controls, CTL_HERO_ACTION, Hero_Btn_R, Main_R, Colors, "Lock", Res, retainedInput => True, hint => +Keys.L, shade => KC.Danger);
         else
            CuBit.UI.Widgets.Button (C, UI, Controls, CTL_HERO_ACTION, Hero_Btn_R, Main_R, Colors, "Unlock", Res, retainedInput => True, hint => +Keys.U, shade => KC.Accent);
         end if;
         Y := Y + Hero_R.h + 10;

         --  B2. 3D-Beveled Tab Strip (Saved Secrets | Sign-In & Hardware | Zone Locks & Backup)
         Tab_Strip_Rect := (MX, Y, MW, Tabs.ROW_HEIGHT);
         Tabs.Draw_Strip (C, Tab_Strip_Rect, Colors);
         Tabs.Draw_Tab
           (C, Tab_Strip_Rect, 3, 1, Colors, "Saved Secrets",
            Selected => Active_Tab = M.Tab_Secrets, Hot => Tab_Hover = 1, Close => Tabs.Close_Hidden);
         Tabs.Draw_Tab
           (C, Tab_Strip_Rect, 3, 2, Colors, "Sign-In & Hardware",
            Selected => Active_Tab = M.Tab_SignIn, Hot => Tab_Hover = 2, Close => Tabs.Close_Hidden);
         Tabs.Draw_Tab
           (C, Tab_Strip_Rect, 3, 3, Colors, "Zone Locks & Backup",
            Selected => Active_Tab = M.Tab_Zones_Backup, Hot => Tab_Hover = 3, Close => Tabs.Close_Hidden);
         Y := Y + Tabs.ROW_HEIGHT + 10;

         declare
            Bottom_Lim : constant Natural := Main_R.y + Main_R.h - 10;
            Tab_Avail  : constant Natural := (if Bottom_Lim > Y then Bottom_Lim - Y else 120);
         begin
            if Active_Tab = M.Tab_SignIn then
               --  Tab 2: Sign-In & Hardware (3 Clean Machined 3D Cards)
               CuBit.UI.Draw_Emphasis_Text_Transparent (C, MX, Y, "Unlock Factors & Authenticators", Colors.text);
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
                  Draw_USB_Key_Icon (C, C1_R.x + 10, C1_R.y + 10, Colors, HW_Ready_Now or else Has_HW_Slot);
                  CuBit.UI.Draw_Emphasis_Text_Transparent
                    (CuBit.UI.With_Clip (C, (C1_R.x + 44, C1_R.y + 14, C1_R.w - 50, Text_H)),
                     C1_R.x + 44, C1_R.y + 14, CuBit.UI.Fit_UI_Text ("Security Key", C1_R.w - 50), Colors.text);
                  Put_UI (C, C1_R.x + 12, C1_R.y + 46, C1_R.w - 24,
                          (if HW_Ready_Now then "USB key ready" elsif Has_HW_Slot then "Paired with vault" else "Not plugged in"),
                          (if HW_Ready_Now then Colors.good elsif Has_HW_Slot then Colors.accent else Colors.muted), Colors.face);
                  CuBit.UI.Widgets.Button
                    (C, UI, Controls, CTL_CARD_HWKEY, (C1_R.x + 10, Card_Btn_Y, C1_R.w - 20, Btn_H), Main_R, Colors,
                     (if Unlocked then "Set Up Key" else "Check Key"), Res, retainedInput => True, hint => +Keys.H);

                  Draw_Raised_Box (C, C2_R, Colors);
                  Draw_Shield_Icon (C, C2_R.x + 10, C2_R.y + 10, Colors, TOTP_Active or else HW_TOTP_Ready);
                  CuBit.UI.Draw_Emphasis_Text_Transparent
                    (CuBit.UI.With_Clip (C, (C2_R.x + 42, C2_R.y + 14, C2_R.w - 48, Text_H)),
                     C2_R.x + 42, C2_R.y + 14, CuBit.UI.Fit_UI_Text ("Authenticator", C2_R.w - 48), Colors.text);
                  if TOTP_Active then
                     Draw_Sunken_Box (C, (C2_R.x + 10, C2_R.y + 41, C2_R.w - 20, 22), Colors.field, Colors);
                     Put_Code (C, C2_R.x + 16, C2_R.y + 44, C2_R.w - 32,
                               M.Format_TOTP_6 (TOTP_Code_Now) & "  (" & M.Format_Natural (TOTP_Secs_Left) & "s)",
                               Colors.accent, Colors.field);
                     Draw_Sunken_Bar (C, (C2_R.x + 10, C2_R.y + 66, C2_R.w - 20, 6), Colors, (TOTP_Secs_Left * 100) / 30,
                                      (if TOTP_Secs_Left <= 5 then Colors.danger else Colors.good));
                     CuBit.UI.Widgets.Button
                       (C, UI, Controls, CTL_CARD_TOTP, (C2_R.x + 10, Card_Btn_Y, C2_R.w - 20, Btn_H), Main_R, Colors,
                        "Show QR", Res, retainedInput => True, hint => +Keys.Q);
                  else
                     Put_UI (C, C2_R.x + 12, C2_R.y + 46, C2_R.w - 24,
                             (if HW_TOTP_Ready then "Paired" else "Not set up"),
                             (if HW_TOTP_Ready then Colors.good else Colors.muted), Colors.face);
                     CuBit.UI.Widgets.Button
                       (C, UI, Controls, CTL_CARD_TOTP, (C2_R.x + 10, Card_Btn_Y, C2_R.w - 20, Btn_H), Main_R, Colors,
                        "Pair App", Res, retainedInput => True, hint => +Keys.T);
                  end if;

                  Draw_Raised_Box (C, C3_R, Colors);
                  Draw_Recovery_Doc_Icon (C, C3_R.x + 10, C3_R.y + 10, Colors);
                  CuBit.UI.Draw_Emphasis_Text_Transparent
                    (CuBit.UI.With_Clip (C, (C3_R.x + 42, C3_R.y + 14, C3_R.w - 48, Text_H)),
                     C3_R.x + 42, C3_R.y + 14, CuBit.UI.Fit_UI_Text ("Backup Key", C3_R.w - 48), Colors.text);
                  Put_UI (C, C3_R.x + 12, C3_R.y + 46, C3_R.w - 24,
                          (if Has_Rec_Slot then "Backup saved" else "Not created yet"),
                          (if Has_Rec_Slot then Colors.good else Colors.muted), Colors.face);
                  if Unlocked then
                     CuBit.UI.Widgets.Button
                       (C, UI, Controls, CTL_CARD_RECOVERY, (C3_R.x + 10, Card_Btn_Y, C3_R.w - 20, Btn_H), Main_R, Colors,
                        (if Has_Rec_Slot then "New Backup" else "Create Backup"), Res, retainedInput => True, hint => +Keys.R);
                  else
                     CuBit.UI.Widgets.Disabled_Button (C, (C3_R.x + 10, Card_Btn_Y, C3_R.w - 20, Btn_H), Colors, "Create Backup");
                  end if;

                  --  SEC-029.4: TPM 2.0 Hardware Anti-Rollback & Sealing Status Strip
                  declare
                     TPM_Y     : constant Natural := Y + Card_H + 10;
                     TPM_R     : constant CuBit.UI.Rect := (MX, TPM_Y, MW, 88);
                     Badge_Txt : constant String :=
                       (if Cur_Info.Vault_Missing_Tamper then "TAMPER: Vault Missing"
                        elsif Cur_Info.TPM_Anti_Rollback and then Cur_Info.PCR_Policy_Bound
                        then "PCR-Bound TPM: Active"
                        elsif Cur_Info.TPM_Anti_Rollback then "TPM Anti-Rollback: Active"
                        else "Degraded Anti-Rollback (No TPM)");
                     BW        : constant Natural := CuBit.UI.Widgets.Badge_Width (Badge_Txt);
                     Btn_Lbl   : constant String :=
                       (if not Cur_Info.TPM_Anti_Rollback then "TPM Unavailable"
                        elsif Unlocked and then Cur_Info.TPM_Sealed then "Re-Seal to TPM"
                        elsif Unlocked then "Seal to TPM 2.0"
                        elsif Cur_Info.TPM_Sealed then "Unlock via TPM"
                        else "Unlock Vault First");
                     Btn_W     : constant Natural := CuBit.UI.Widgets.Button_Width (Btn_Lbl);
                  begin
                     Draw_Raised_Box (C, TPM_R, Colors);
                     CuBit.UI.Draw_Emphasis_Text_Transparent
                       (C, TPM_R.x + 12, TPM_R.y + 10, "Hardware Anti-Rollback & TPM 2.0 Sealing", Colors.text);
                     CuBit.UI.Widgets.Badge
                       (C, (TPM_R.x + TPM_R.w - BW - 12, TPM_R.y + 8, BW, Badge_H), Colors, Badge_Txt,
                        style => (if Cur_Info.TPM_Anti_Rollback and then not Cur_Info.Vault_Missing_Tamper
                                  then CuBit.UI.Widgets.Badge_Good
                                  else CuBit.UI.Widgets.Badge_Danger));
                     Put_UI
                       (C, TPM_R.x + 12, TPM_R.y + 34, TPM_R.w - Btn_W - 32,
                        (if Cur_Info.Vault_Missing_Tamper
                         then "Vault blob missing while TPM NV floor > 0; fresh create refused."
                         elsif Cur_Info.TPM_Anti_Rollback and then Cur_Info.TPM_Sealed
                         then "PCR-bound NV counter active; TPM 2.0 sealed slot enrolled."
                         elsif Cur_Info.TPM_Anti_Rollback
                         then "PCR-bound NV counter active. You can seal this vault to TPM 2.0."
                         else "No TPM 2.0 detected — rollback protection is software-only."),
                        (if Cur_Info.Vault_Missing_Tamper then Colors.danger else Colors.muted), Colors.face);
                     Put_UI
                       (C, TPM_R.x + 12, TPM_R.y + 58, TPM_R.w - Btn_W - 32,
                        (if Cur_Info.IOMMU_Active
                         then "DMA Protection (IOMMU): Active — PCIe DMA isolated."
                         else "Degraded DMA (No IOMMU) — PCIe DMA isolation off."),
                        (if Cur_Info.IOMMU_Active then Colors.good else Locked_Amber (Colors)), Colors.face);
                     if Cur_Info.TPM_Anti_Rollback and then (Unlocked or else Cur_Info.TPM_Sealed) then
                        CuBit.UI.Widgets.Button
                          (C, UI, Controls, CTL_CARD_TPM_SEAL,
                           (TPM_R.x + TPM_R.w - Btn_W - 12, TPM_R.y + TPM_R.h - Btn_H - 10, Btn_W, Btn_H),
                           Main_R, Colors, Btn_Lbl, Res, retainedInput => True);
                     else
                        CuBit.UI.Widgets.Disabled_Button
                          (C, (TPM_R.x + TPM_R.w - Btn_W - 12, TPM_R.y + TPM_R.h - Btn_H - 10, Btn_W, Btn_H),
                           Colors, Btn_Lbl);
                     end if;
                  end;
               end;

            elsif Active_Tab = M.Tab_Zones_Backup then
               --  Tab 3: Zone Locks + Encrypted CBVT v2 Backup & Restore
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
                    Natural'Max (72, (if Bottom_Lim > Y + Bkp_Card_H + 22 then Bottom_Lim - Y - Bkp_Card_H - 22 else 72));
                  Rules_R    : constant CuBit.UI.Rect := (MX, Y, MW, Rules_H);
                  Row_H      : constant Natural := 26;
                  Vis_Rules  : constant Positive := Positive'Max (1, (if Rules_R.h > 8 then (Rules_R.h - 8) / Row_H else 1));
                  Need_SB    : constant Boolean := Room_Count > Vis_Rules;
                  SB_W       : constant Natural := (if Need_SB then 16 else 0);
                  Max_Top    : constant Natural := (if Room_Count > Vis_Rules then Room_Count - Vis_Rules else 0);
                  Inner_W    : constant Natural := (if Rules_R.w > 4 + SB_W then Rules_R.w - 4 - SB_W else 0);
                  R_Clip     : constant CuBit.UI.Canvas :=
                    CuBit.UI.With_Clip (C, (Rules_R.x + 2, Rules_R.y + 2, Inner_W, (if Rules_R.h > 4 then Rules_R.h - 4 else 0)));
                  RY         : Natural := Rules_R.y + 4;
               begin
                  if Rules_Top > Max_Top then Rules_Top := Max_Top; end if;
                  Draw_Sunken_Box (C, Rules_R, Colors.panel, Colors);
                  if Need_SB then
                     CuBit.UI.Widgets.Vertical_Scrollbar
                       (C, UI, Controls, CTL_SCROLL_RULES,
                        (Rules_R.x + Rules_R.w - 2 - SB_W, Rules_R.y + 2, SB_W, Rules_R.h - 4),
                        Main_R, Colors, 0, Max_Top, Rules_Top, Res,
                        pageSize => Vis_Rules, wheelArea => Rules_R);
                  end if;
                  if Room_Count = 0 then
                     Put_UI (R_Clip, Rules_R.x + 10, RY + 8, Inner_W - 16, "No zones configured.", Colors.muted, Colors.panel);
                  else
                     for I in Rules_Top + 1 .. Room_Count loop
                        exit when RY + Row_H > Rules_R.y + Rules_R.h - 2;
                        declare
                           R      : M.Room_Lock_Rule renames Rooms (I);
                           Rule_X : constant Natural := Rules_R.x + 156;
                           Rule_W : constant Natural :=
                             (if Rules_R.x + 2 + Inner_W > Rule_X + 6 then Rules_R.x + 2 + Inner_W - Rule_X - 6 else 80);
                        begin
                           Draw_Status_LED (R_Clip, Rules_R.x + 10, RY + 7, 10, CuBit.UI.Color (R.Accent_RGB), Colors);
                           Put_UI (R_Clip, Rules_R.x + 26, RY + 2, 124, R.Label (1 .. R.Label_Len), Colors.text, Colors.panel);
                           Draw_Sunken_Box (R_Clip, (Rule_X, RY + 1, Rule_W, 24), Colors.field, Colors);
                           CuBit.UI.Draw_UI_Text_Transparent
                             (CuBit.UI.With_Clip (R_Clip, (Rule_X + 2, RY + 3, (if Rule_W > 4 then Rule_W - 4 else 0), 20)),
                              Rule_X + 8, RY + 2,
                              CuBit.UI.Fit_UI_Text (M.Lock_Rule_Summary (R), (if Rule_W > 14 then Rule_W - 14 else 16)),
                              Colors.text);
                           RY := RY + Row_H;
                        end;
                     end loop;
                  end if;
                  Y := Y + Rules_H + 12;

                  --  Encrypted CBVT v2 Backup & Restore Card (scoped to @home/Recovery/ & @usb:0/)
                  declare
                     Bkp_R  : constant CuBit.UI.Rect := (MX, Y, MW, Bkp_Card_H);
                     Exp_W  : constant Natural := CuBit.UI.Widgets.Button_Width ("Export Encrypted Backup...", +Keys.E);
                     Imp_W  : constant Natural := CuBit.UI.Widgets.Button_Width ("Restore Backup...", +Keys.I);
                     Btn_Y  : constant Natural := Bkp_R.y + Bkp_R.h - Btn_H - 10;
                  begin
                     Draw_Raised_Box (C, Bkp_R, Colors);
                     CuBit.UI.Draw_Emphasis_Text_Transparent
                       (C, Bkp_R.x + 12, Bkp_R.y + 10, "Encrypted Vault Backup (CBVT v2 AES-256-GCM)", Colors.text);
                     Put_UI (C, Bkp_R.x + 12, Bkp_R.y + 30, Bkp_R.w - 24,
                             "Scoped strictly to @home/Recovery/ and @usb:0/. Step-up authentication required.",
                             Colors.muted, Colors.face);
                     if Unlocked and then Has_FS then
                        CuBit.UI.Widgets.Button
                          (C, UI, Controls, CTL_BACKUP_EXPORT, (Bkp_R.x + 12, Btn_Y, Exp_W, Btn_H),
                           Main_R, Colors, "Export Encrypted Backup...", Res,
                           retainedInput => True, hint => +Keys.E, shade => KC.Accent);
                        CuBit.UI.Widgets.Button
                          (C, UI, Controls, CTL_BACKUP_IMPORT, (Bkp_R.x + 22 + Exp_W, Btn_Y, Imp_W, Btn_H),
                           Main_R, Colors, "Restore Backup...", Res,
                           retainedInput => True, hint => +Keys.I);
                     else
                        CuBit.UI.Widgets.Disabled_Button (C, (Bkp_R.x + 12, Btn_Y, Exp_W, Btn_H), Colors, "Export Encrypted Backup...");
                        CuBit.UI.Widgets.Disabled_Button (C, (Bkp_R.x + 22 + Exp_W, Btn_Y, Imp_W, Btn_H), Colors, "Restore Backup...");
                     end if;
                  end;
               end;

            else
               --  Tab 1: Saved Secrets (full vertical canvas, Holder_ID + Pinned Targets + Reveal/Copy/Revoke/Remove)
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
                  Save_W     : constant Natural := CuBit.UI.Widgets.Button_Width ("+ Save Secret", +Keys.S);
                  Act_W      : constant Natural := 248;
                  Data_W     : constant Natural := (if Inner_W > Act_W + 16 then Inner_W - Act_W - 16 else 120);
                  Name_W     : constant Natural := (Data_W * 38) / 100;
                  Hold_W     : constant Natural := (Data_W * 32) / 100;
                  Tgt_W      : constant Natural := (if Data_W > Name_W + Hold_W + 16 then Data_W - Name_W - Hold_W - 16 else 0);
                  Name_X     : constant Natural := Box_R.x + 10;
                  Hold_X     : constant Natural := Name_X + Name_W + 8;
                  Tgt_X      : constant Natural := Hold_X + Hold_W + 8;
                  Act_X      : constant Natural := Box_R.x + 2 + Inner_W - Act_W;
                  Hdr_Top    : constant CuBit.UI.Color :=
                    CuBit.UI.Blend (Colors.highlight, Colors.panel, (if Dark then 22 else 115));
                  Hdr_Bot    : constant CuBit.UI.Color :=
                    CuBit.UI.Blend (Colors.shadow, Colors.panel, (if Dark then 28 else 22));
               begin
                  if Entries_Top > Max_Top then Entries_Top := Max_Top; end if;
                  Draw_Sunken_Box (C, Box_R, Colors.field, Colors);
                  if Box_R.w > 4 and then Box_R.h > Hdr_H + 2 then
                     CuBit.UI.Fill_Vertical_Gradient (C, (Box_R.x + 2, Box_R.y + 2, Box_R.w - 4, Hdr_H), Hdr_Top, Hdr_Bot);
                     CuBit.UI.Fill_Rect (C, (Box_R.x + 2, Box_R.y + 2 + Hdr_H - 1, Box_R.w - 4, 1), Colors.edge);
                     Put_UI (C, Name_X, Box_R.y + 2 + (Hdr_H - Text_H) / 2, Name_W, "Secret", Colors.muted, Hdr_Top);
                     Put_UI (C, Hold_X, Box_R.y + 2 + (Hdr_H - Text_H) / 2, Hold_W, "App Identity", Colors.muted, Hdr_Top);
                     if Tgt_W >= 60 then
                        Put_UI (C, Tgt_X, Box_R.y + 2 + (Hdr_H - Text_H) / 2, Tgt_W, "Pinned Servers", Colors.muted, Hdr_Top);
                     end if;
                     Put_UI (C, Act_X, Box_R.y + 2 + (Hdr_H - Text_H) / 2, Act_W, "Actions", Colors.muted, Hdr_Top);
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
                             (if not Has_Secrets or else Cur_Info.Denied then "Vault access is not enabled for this zone."
                              elsif Cur_Info.Locked then "Unlock this vault to manage secrets."
                              else "No saved secrets yet. Click + Save Secret or enroll from Mail."),
                             Colors.muted, Colors.field);
                  else
                     for I in Entries_Top + 1 .. Entry_Count loop
                        exit when SY + Row_H > List_Y + List_H;
                        declare
                           E      : M.Secret_Entry renames Entries (I);
                           Row_BG : constant CuBit.UI.Color := (if I mod 2 = 0 then Colors.panel else Colors.field);
                           Row_R  : constant CuBit.UI.Rect := (Box_R.x + 2, SY, Inner_W, Row_H);
                           Text_Y : constant Natural := SY + (Row_H - Text_H) / 2;
                        begin
                           CuBit.UI.Fill_Rect (B_Clip, Row_R, Row_BG);
                           CuBit.UI.Fill_Rect (B_Clip, (Row_R.x, Row_R.y + Row_R.h - 1, Row_R.w, 1), Colors.edge);
                           Put_UI (B_Clip, Name_X, Text_Y, Name_W,
                                   E.Name (1 .. E.Name_Len) & (if E.Use_Revoked then " [Revoked]" else ""),
                                   (if E.Use_Revoked then Colors.danger else Colors.text), Row_BG);
                           Put_UI (B_Clip, Hold_X, Text_Y, Hold_W,
                                   (if E.Holder_Len > 0 then E.Holder_ID (1 .. E.Holder_Len) else "-"),
                                   Colors.muted, Row_BG);
                           if Tgt_W >= 60 then
                              Put_UI (B_Clip, Tgt_X, Text_Y, Tgt_W,
                                      (if E.Summary_Len > 0 then E.Targets_Summary (1 .. E.Summary_Len) else "None"),
                                      Colors.accent, Row_BG);
                           end if;
                           CuBit.UI.Widgets.Button
                             (B_Clip, UI, Controls, CTL_REVEAL_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                              (Act_X, SY + 2, 58, Row_H - 4), Row_Area, Colors, "Reveal", Res, retainedInput => True);
                           CuBit.UI.Widgets.Button
                             (B_Clip, UI, Controls, CTL_COPY_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                              (Act_X + 61, SY + 2, 52, Row_H - 4), Row_Area, Colors, "Copy", Res, retainedInput => True);
                           CuBit.UI.Widgets.Button
                             (B_Clip, UI, Controls, CTL_REVOKE_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                              (Act_X + 116, SY + 2, 62, Row_H - 4), Row_Area, Colors, "Revoke", Res, retainedInput => True);
                           CuBit.UI.Widgets.Button
                             (B_Clip, UI, Controls, CTL_FORGET_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                              (Act_X + 181, SY + 2, 64, Row_H - 4), Row_Area, Colors, "Remove", Res, retainedInput => True, shade => KC.Danger);
                        end;
                        SY := SY + Row_H;
                     end loop;
                  end if;

                  if Unlocked then
                     CuBit.UI.Widgets.Button (C, UI, Controls, CTL_STORE_SECRET, (MX, Bar_Y, Save_W, Btn_H), Main_R, Colors,
                                              "+ Save Secret", Res, retainedInput => True, hint => +Keys.S, shade => KC.Accent);
                  else
                     CuBit.UI.Widgets.Disabled_Button (C, (MX, Bar_Y, Save_W, Btn_H), Colors, "+ Save Secret");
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
         right => Tier_Title (Active_Tier));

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
      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   ---------------------------------------------------------------------------
   --  7. Keyboard & Pointer Event Handling
   ---------------------------------------------------------------------------
   procedure Close_Active_Modal is
   begin
      Wipe_Secret_Input;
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
        and then Active_Modal in Unlock_Modal | Store_Modal | Step_Up_Modal | Backup_Pass_Modal | Enroll_Modal | HW_PIN_Modal
      then
         if Swallow_Next_Text then
            Swallow_Next_Text := False;
            return;
         end if;
         if Event.payload0 in 32 .. 126 then
            declare
               Ch : constant String (1 .. 1) := [1 => Character'Val (Event.payload0)];
            begin
               if Active_Modal = Store_Modal and then Focus_Field = 1 then
                  Name_Edits.Insert (Name_Input, Ch, Changed);
               else
                  Secret_Edits.Insert (Secret_Input, Ch, Changed);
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
            K : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
         begin
            if K = Keys.Escape then
               Close_Active_Modal;
            else
               case Active_Modal is
                  when Unlock_Modal =>
                     if K = Keys.Enter then Execute_Unlock_Vault;
                     elsif K = Keys.Tab then
                        Unlock_Mode := (if Unlock_Mode = Factor_Passphrase then Factor_Recovery_HKDF else Factor_Passphrase);
                     elsif K = Keys.Backspace then Secret_Edits.Backspace (Secret_Input, Changed);
                     end if;
                  when Store_Modal =>
                     if K = Keys.Enter then Submit_Store_Modal (Require_Nonempty => True);
                     elsif K = Keys.Tab then Focus_Field := (if Focus_Field = 1 then 2 else 1);
                     elsif K = Keys.Backspace then
                        if Focus_Field = 1 then Name_Edits.Backspace (Name_Input, Changed);
                        else Secret_Edits.Backspace (Secret_Input, Changed);
                        end if;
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
                     elsif K = Keys.Backspace then Secret_Edits.Backspace (Secret_Input, Changed);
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
                     elsif K = Keys.Backspace then Secret_Edits.Backspace (Secret_Input, Changed);
                     end if;
                  when Enroll_Modal =>
                     if K = Keys.Enter then Submit_Enroll_Modal;
                     elsif K = Keys.Tab then
                        Enroll_Tier := (if Enroll_Tier = M.Tier_Domain then M.Tier_Vault else M.Tier_Domain);
                     elsif K = Keys.Backspace then Secret_Edits.Backspace (Secret_Input, Changed);
                     end if;
                  when HW_PIN_Modal =>
                     if K = Keys.Enter then Submit_HW_PIN_Modal;
                     elsif K = Keys.Backspace then Secret_Edits.Backspace (Secret_Input, Changed);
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
                  Swallow_Next_Text := True;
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

      if Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN and then Active_Modal = No_Modal then
         declare
            Hit : constant CuBit.UI.Controls.Control_ID :=
              CuBit.UI.Controls.Hit (Controls, CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event));
         begin
            Dispatch_Menu_Pointer (Hit, CuBit.UI.Controls.Pointer_Press, Running, Menu_Hit);
            if Menu_Hit then
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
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
            if Hit = CTL_MODAL_CANCEL then
               Close_Active_Modal;
            elsif Hit = CTL_MODAL_FACTOR_PASS then Unlock_Mode := Factor_Passphrase;
            elsif Hit = CTL_MODAL_FACTOR_REC  then Unlock_Mode := Factor_Recovery_HKDF;
            elsif Hit = CTL_MODAL_FACTOR_HW   then Unlock_Mode := Factor_HW_Key;
            elsif Hit = CTL_MODAL_FACTOR_TPM  then Unlock_Mode := Factor_TPM;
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
                        Execute_Row_Op
                          (SP.Revoke_Use_Operation, Entries (Idx).Name (1 .. Entries (Idx).Name_Len),
                           "Revoked access for");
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

   function Next_Deadline return Unsigned_64 is (Next_Poll_Ms);

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Opened  : Boolean := False;
   begin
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
         Refresh_TOTP_Code;
         Refresh_HWKey;
         Next_Poll_Ms := Now_Ms + POLL_INTERVAL_MS;
         if TOTP_Active or else Active_Modal = QR_Modal then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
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
         pragma Unreferenced (Strip_Net, Ready_OK);
      begin
         CuBit.Interface_Client.Notify_Ready (Procmgr_Endpoint, As_GUI => True, Strip_Network => Strip_Net, OK => Ready_OK);
      end;
   end if;

   CuBit.Memory_Loans.Create_Mapped (1, Loan_Buf, Loan_Ready);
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
