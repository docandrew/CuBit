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
with Auth_QR;
with Auth_TOTP;
with CCL.Setting_Codecs.Trust_Policy;
with CCL.Setting_Codecs.Trust_Zone;
with CuBit.Canonical_Readers;
with CuBit.Clocks;
with CuBit.Console_Route;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Startup;
with CuBit.Hardware_Random;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Secrets_Protocol;
with CuBit.Settings;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Boxes;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.Keycaps;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.State;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with HWKey_Protocol;
with Secrets_Model;
with Startup;

procedure Main is
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package HS   renames CuBit.Handles.Startup;
   package SP   renames CuBit.Secrets_Protocol;
   package HWP  renames HWKey_Protocol;
   package Keys renames CuBit.Keys;
   package KC   renames CuBit.UI.Keycaps;
   package Menus renames CuBit.UI.Menus;
   package Metrics renames CuBit.UI_Metrics;
   package B    renames CuBit.UI.Boxes;
   package BR   renames CuBit.UI.Boxes.Render;
   package CR   renames CuBit.Canonical_Readers;
   package TZ   renames CCL.Setting_Codecs.Trust_Zone;
   package TP   renames CCL.Setting_Codecs.Trust_Policy;
   package M    renames Secrets_Model;

   use type CuBit.Settings.Outcome, Keys.Key, Keys.Chord,
            TP.Policy_Auth_Value, TZ.Zone_Network_Value, TZ.Zone_Auth_Value,
            M.Tier_Id;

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

   --  Per-secret row action controls (up to 64 rows).
   CTL_REVOKE_FIRST  : constant CuBit.UI.Controls.Control_ID := 100; -- 100..163
   CTL_FORGET_FIRST  : constant CuBit.UI.Controls.Control_ID := 200; -- 200..263

   type Modal_Mode is
     (No_Modal, Unlock_Modal, Store_Modal, Recovery_Modal, QR_Modal, Details_Modal, Forget_Confirm_Modal);

   Pending_Forget_Name : String (1 .. M.Max_Name_Len) := [others => ' '];
   Pending_Forget_Len  : Natural range 0 .. M.Max_Name_Len := 0;

   type Unlock_Factor_Mode is (Factor_Passphrase, Factor_Recovery_HKDF);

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
   Secrets_Endpoint : H.Endpoint := H.No_Endpoint;
   HWKey_Endpoint   : H.Endpoint := H.No_Endpoint;
   Clock_Endpoint   : H.Endpoint := H.No_Endpoint;

   --  Reusable 4 KiB memory loan buffer for IPC.
   Loan_Buf   : CuBit.Memory_Loans.Buffer;
   Loan_Ready : Boolean := False;

   --  Live 3-tier Vault state & write-only secret metadata.
   Active_Tier : M.Tier_Id := M.Tier_Vault;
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
      Zeros : constant String (1 .. 128) := [others => ' '];
   begin
      Secret_Edits.Initialize (Secret_Input, Zeros, Dummy);
      Secret_Edits.Initialize (Secret_Input, "", Dummy);
   end Wipe_Secret_Input;

   procedure Wipe_Loan_Page is
   begin
      if Loan_Ready then
         declare
            Bytes : M.Byte_Page with Import, Address => Loan_Buf.Base;
         begin
            Bytes := [others => 0];
         end;
      end if;
   end Wipe_Loan_Page;

   procedure Wipe_Recovery_Buffer is
   begin
      Recovery_Key := [others => 0];
      Recovery_Line1 := [others => ' '];
      Recovery_Line2 := [others => ' '];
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
      --  SEC-027.3: Never fabricate an unrecoverable random keyslot stub;
      --  hardware-bound KEK wrapping requires hwkey.svc PIV/HMAC-secret KDF.
      Set_Status ("Security key detected; hardware-backed KEK wrapping requires hwkey.svc pairing.");
   end Execute_Enroll_HWKey_Slot;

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
   begin
      B.Clear (Modal_Tree);
      B.Begin_Modal (Modal_Tree, "Unlock " & Tier_Title (Active_Tier), Min_Width => 450);
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_L, Width_Growth => B.Fill);
            B.Add_Radio (Modal_Tree, "Passphrase", Unlock_Mode = Factor_Passphrase, CTL_MODAL_FACTOR_PASS);
            B.Add_Radio (Modal_Tree, "256-bit Backup Key", Unlock_Mode = Factor_Recovery_HKDF, CTL_MODAL_FACTOR_REC);
         B.End_Box (Modal_Tree);
         B.Add_Label (Modal_Tree,
                      (if Unlock_Mode = Factor_Passphrase then "Enter your vault passphrase:"
                       else "Enter your 256-bit backup key:"));
         B.Add_Block (Modal_Tree, CTL_MODAL_FIELD1,
                      B.Expand_Hint (Minimum => 240, Preferred => 400),
                      B.Fixed_Hint (Metrics.Default_Input_Height));
         B.Begin_Row (Modal_Tree, Spacing => Metrics.Space_M, Width_Growth => B.Fill);
            B.Add_Glue (Modal_Tree);
            BR.Add_Button (Modal_Tree, "Unlock", CTL_MODAL_SUBMIT,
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
         placeholder => (if Unlock_Mode = Factor_Passphrase then "Vault passphrase" else "Backup key"));
   end Render_Unlock_Modal;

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
            "Hardware Key: " & (if M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_Hardware_Key) then "Active" else "Empty")
            & " | TPM Boot: " & (if M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_TPM_Boot) then "Active" else "Empty"),
            "Anti-lockout: final active KEK slot cannot be revoked.");
         Add_KV_Panel
           ("Services & Tier Isolation",
            "secrets.svc: " & (if Has_Secrets then "Live" else "Off")
            & " | hwkey.svc: " & (if HW_Online then "On" else "Off")
            & " | clock.svc: " & (if Has_Clock then "Live" else "Fallback"),
            "System Tier (Tier_System): "
            & (if Sys_Info.Denied then "TCB Only (Denied)"
               elsif not Sys_Info.Locked then "Unlocked (TCB)" else "Sealed (TCB)"),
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
           (if not Has_Secrets or else Cur_Info.Denied then Colors.danger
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
                  elsif Unlocked then " - Unlocked" else " - Locked"), Hero_TW),
            Colors.text);
         Put_UI (C, Hero_R.x + 74, Hero_R.y + 32, Hero_TW,
                 (if not Has_Secrets or else Cur_Info.Denied then "This zone does not have access to your vault."
                  elsif Unlocked then "Open for this session  |  " & M.Format_Natural (Slot_N)
                                      & (if Slot_N = 1 then " unlock key active" else " unlock keys active")
                  else "Encrypted on disk. Unlock to save or manage secrets."), Colors.muted, Hero_Bot);

         if not Has_Secrets or else Cur_Info.Denied then
            CuBit.UI.Widgets.Disabled_Button (C, Hero_Btn_R, Colors, "Locked");
         elsif Unlocked then
            CuBit.UI.Widgets.Button (C, UI, Controls, CTL_HERO_ACTION, Hero_Btn_R, Main_R, Colors, "Lock", Res, retainedInput => True, hint => +Keys.L, shade => KC.Danger);
         else
            CuBit.UI.Widgets.Button (C, UI, Controls, CTL_HERO_ACTION, Hero_Btn_R, Main_R, Colors, "Unlock", Res, retainedInput => True, hint => +Keys.U, shade => KC.Accent);
         end if;
         Y := Y + Hero_R.h + 12;

         --  B2. Sign-In & Backup (3 Clean Machined 3D Cards)
         CuBit.UI.Draw_Emphasis_Text_Transparent (C, MX, Y, "Sign-In & Backup", Colors.text);
         Y := Y + Text_H + 6;
         declare
            Gap          : constant Natural := 10;
            Card_W       : constant Natural := (MW - Gap * 2) / 3;
            Card_H       : constant Natural := 112;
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
         end;
         Y := Y + 124;

         --  Dynamically partition remaining vertical budget between Room Locks
         --  and Saved Secrets so controls never overflow Main_R at MIN_HEIGHT.
         declare
            Bottom_Lim : constant Natural := Main_R.y + Main_R.h - 10;
            Save_Bar_Reserve : constant Natural := Btn_H + 10;
            Headers_Reserve  : constant Natural := (Badge_H + 6) * 2 + 12;
            Avail_Boxes : constant Natural :=
              (if Bottom_Lim > Y + Headers_Reserve + Save_Bar_Reserve
               then Bottom_Lim - Y - Headers_Reserve - Save_Bar_Reserve else 120);
            Desired_Rules_H : constant Natural := Natural'Max (52, Natural'Min (Room_Count, 4) * 26 + 8);
            Rules_Cap_H : constant Natural := Natural'Max (52, (Avail_Boxes * 42) / 100);
            Rules_H : constant Natural := Natural'Min (Desired_Rules_H, Rules_Cap_H);
            Box_H   : constant Natural := (if Avail_Boxes > Rules_H then Avail_Boxes - Rules_H else 64);
         begin
            --  B3. Zone Locks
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
               Rules_R   : constant CuBit.UI.Rect := (MX, Y, MW, Rules_H);
               Row_H     : constant Natural := 26;
               Vis_Rules : constant Positive := Positive'Max (1, (if Rules_R.h > 8 then (Rules_R.h - 8) / Row_H else 1));
               Need_SB   : constant Boolean := Room_Count > Vis_Rules;
               SB_W      : constant Natural := (if Need_SB then 16 else 0);
               Max_Top   : constant Natural := (if Room_Count > Vis_Rules then Room_Count - Vis_Rules else 0);
               Inner_W   : constant Natural := (if Rules_R.w > 4 + SB_W then Rules_R.w - 4 - SB_W else 0);
               R_Clip    : constant CuBit.UI.Canvas :=
                 CuBit.UI.With_Clip (C, (Rules_R.x + 2, Rules_R.y + 2, Inner_W, (if Rules_R.h > 4 then Rules_R.h - 4 else 0)));
               RY        : Natural := Rules_R.y + 4;
            begin
               if Rules_Top > Max_Top then
                  Rules_Top := Max_Top;
               end if;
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
            end;

            --  B4. Saved Secrets (machined column header + scrollable rows)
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
               Box_R      : constant CuBit.UI.Rect := (MX, Y, MW, Box_H);
               Hdr_H      : constant Natural := Metrics.Compact_Row_Height;
               Row_H      : constant Natural := 28;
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
               --  Proportional column anchors inside Inner_W
               Act_W      : constant Natural := 148;
               Stat_W     : constant Natural := 86;
               Data_W     : constant Natural := (if Inner_W > Act_W + Stat_W + 16 then Inner_W - Act_W - Stat_W - 16 else 120);
               Name_W     : constant Natural := (Data_W * 56) / 100;
               Hold_W     : constant Natural := (if Data_W > Name_W + 8 then Data_W - Name_W - 8 else 0);
               Name_X     : constant Natural := Box_R.x + 10;
               Hold_X     : constant Natural := Name_X + Name_W + 8;
               State_X    : constant Natural := Hold_X + Hold_W + 8;
               Rev_X      : constant Natural := Box_R.x + 2 + Inner_W - Act_W;
               Fgt_X      : constant Natural := Rev_X + 72;
               Hdr_Top    : constant CuBit.UI.Color :=
                 CuBit.UI.Blend (Colors.highlight, Colors.panel, (if Dark then 22 else 115));
               Hdr_Bot    : constant CuBit.UI.Color :=
                 CuBit.UI.Blend (Colors.shadow, Colors.panel, (if Dark then 28 else 22));
            begin
               if Entries_Top > Max_Top then
                  Entries_Top := Max_Top;
               end if;
               Draw_Sunken_Box (C, Box_R, Colors.field, Colors);
               --  Machined column header band
               if Box_R.w > 4 and then Box_R.h > Hdr_H + 2 then
                  CuBit.UI.Fill_Vertical_Gradient (C, (Box_R.x + 2, Box_R.y + 2, Box_R.w - 4, Hdr_H), Hdr_Top, Hdr_Bot);
                  CuBit.UI.Fill_Rect (C, (Box_R.x + 2, Box_R.y + 2 + Hdr_H - 1, Box_R.w - 4, 1), Colors.edge);
                  Put_UI (C, Name_X, Box_R.y + 2 + (Hdr_H - Text_H) / 2, Name_W, "Secret", Colors.muted, Hdr_Top);
                  if Hold_W >= 48 then
                     Put_UI (C, Hold_X, Box_R.y + 2 + (Hdr_H - Text_H) / 2, Hold_W, "Holder", Colors.muted, Hdr_Top);
                  end if;
                  Put_UI (C, State_X, Box_R.y + 2 + (Hdr_H - Text_H) / 2, Stat_W, "Status", Colors.muted, Hdr_Top);
                  Put_UI (C, Rev_X, Box_R.y + 2 + (Hdr_H - Text_H) / 2, Act_W, "Actions", Colors.muted, Hdr_Top);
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
                           elsif Cur_Info.Locked then "Unlock your vault to save or manage secrets."
                           else "No saved secrets yet. Click + Save Secret to add one."),
                          Colors.muted, Colors.field);
               else
                  for I in Entries_Top + 1 .. Entry_Count loop
                     exit when SY + Row_H > List_Y + List_H;
                     declare
                        E       : M.Secret_Entry renames Entries (I);
                        H_Lbl   : constant String := M.Holder_Label (E.Holder_Role);
                        Row_BG  : constant CuBit.UI.Color := (if I mod 2 = 0 then Colors.panel else Colors.field);
                        Row_R   : constant CuBit.UI.Rect := (Box_R.x + 2, SY, Inner_W, Row_H);
                        Text_Y  : constant Natural := SY + (Row_H - Text_H) / 2;
                     begin
                        CuBit.UI.Fill_Rect (B_Clip, Row_R, Row_BG);
                        CuBit.UI.Fill_Rect (B_Clip, (Row_R.x, Row_R.y + Row_R.h - 1, Row_R.w, 1), Colors.edge);
                        Put_UI (B_Clip, Name_X, Text_Y, Name_W, E.Name (1 .. E.Name_Len), Colors.text, Row_BG);
                        if H_Lbl'Length > 0 and then Hold_W >= 48 then
                           Put_UI (B_Clip, Hold_X, Text_Y, Hold_W, "For " & H_Lbl, Colors.muted, Row_BG);
                        end if;
                        Put_UI (B_Clip, State_X, Text_Y, Stat_W,
                                (if E.Use_Revoked then "Revoked" else "Protected"),
                                (if E.Use_Revoked then Colors.danger else Colors.good), Row_BG);
                        CuBit.UI.Widgets.Button
                          (B_Clip, UI, Controls, CTL_REVOKE_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                           (Rev_X, SY + 2, 68, Row_H - 4), Row_Area, Colors, "Revoke", Res, retainedInput => True);
                        CuBit.UI.Widgets.Button
                          (B_Clip, UI, Controls, CTL_FORGET_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                           (Fgt_X, SY + 2, 72, Row_H - 4), Row_Area, Colors, "Remove", Res, retainedInput => True, shade => KC.Danger);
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
      end case;
      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   ---------------------------------------------------------------------------
   --  7. Keyboard & Pointer Event Handling
   ---------------------------------------------------------------------------
   procedure Close_Active_Modal is
   begin
      Wipe_Secret_Input;
      Wipe_Recovery_Buffer;
      if Active_Modal = QR_Modal then
         Wipe_TOTP_State;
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
      if Event.kind = CuBit.UI.App.INPUT_TEXT and then Active_Modal in Unlock_Modal | Store_Modal then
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
            Hit      : constant CuBit.UI.Controls.Control_ID :=
              CuBit.UI.Controls.Hit (Controls, CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event));
            Old_Hot  : constant Natural := Menus.Hot_Title (Menu_St);
            Old_Sel  : constant Natural := Menus.Selected_Item (Menu_St);
            Old_Open : constant Natural := Menus.Open_Menu (Menu_St);
         begin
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
            Hit : constant CuBit.UI.Controls.Control_ID :=
              CuBit.UI.Controls.Hit (Controls, CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event));
         begin
            if Active_Modal = No_Modal then
               Dispatch_Menu_Pointer (Hit, CuBit.UI.Controls.Pointer_Release, Running, Menu_Hit);
               if Menu_Hit then
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  return;
               end if;
            end if;
            if Hit = CTL_MODAL_CANCEL then
               Close_Active_Modal;
            elsif Hit = CTL_MODAL_FACTOR_PASS then Unlock_Mode := Factor_Passphrase;
            elsif Hit = CTL_MODAL_FACTOR_REC  then Unlock_Mode := Factor_Recovery_HKDF;
            elsif Hit = CTL_QR_TOGGLE_SEED then QR_Show_Manual := not QR_Show_Manual;
            elsif Hit = CTL_MODAL_FIELD1   then Focus_Field := 1;
            elsif Hit = CTL_MODAL_FIELD2   then Focus_Field := 2;
            elsif Hit = CTL_MODAL_SUBMIT   then
               case Active_Modal is
                  when Unlock_Modal         => Execute_Unlock_Vault;
                  when Store_Modal          => Submit_Store_Modal (Require_Nonempty => False);
                  when Forget_Confirm_Modal => Confirm_Forget_Pending;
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
               elsif Hit = CTL_CARD_TOTP     then Execute_Enroll_TOTP;
               elsif Hit = CTL_CARD_RECOVERY then Execute_Generate_Recovery_Kit;
               elsif Hit = CTL_VIEW_DETAILS  then Refresh_All; Active_Modal := Details_Modal;
               elsif Hit = CTL_STORE_SECRET  then Open_Store_Modal;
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
      Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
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
   begin
      Has_Secrets := Sec_Opt.Present;
      if Sec_Opt.Present then
         Secrets_Endpoint := Sec_Opt.Value;
      end if;
      Has_HWKey := HW_Opt.Present;
      if HW_Opt.Present then
         HWKey_Endpoint := HW_Opt.Value;
      end if;
      Has_Clock := Clk_Opt.Present;
      if Clk_Opt.Present then
         Clock_Endpoint := Clk_Opt.Value;
      end if;
   end;

   CuBit.Memory_Loans.Create_Mapped (1, Loan_Buf, Loan_Ready);
   Load_Room_Lock_Rules;
   Refresh_All;

   Set_Status
     (if Has_Secrets then "Vault ready."
      else "Vault unavailable in this zone.");
   Next_Poll_Ms := CuBit.Monotonic.Milliseconds + POLL_INTERVAL_MS;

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
   Wipe_Secret_Input;
   Wipe_Recovery_Buffer;
   Wipe_TOTP_State;
   Wipe_Loan_Page;
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
