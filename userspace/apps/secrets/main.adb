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
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.Keycaps;
with CuBit.UI.Layout.Stacks;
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
   package Stacks renames CuBit.UI.Layout.Stacks;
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
   CTL_STORE_SECRET  : constant CuBit.UI.Controls.Control_ID := 9;
   CTL_REFRESH       : constant CuBit.UI.Controls.Control_ID := 10;

   --  Modal controls.
   CTL_MODAL_FIELD1      : constant CuBit.UI.Controls.Control_ID := 20;
   CTL_MODAL_FIELD2      : constant CuBit.UI.Controls.Control_ID := 21;
   CTL_MODAL_FACTOR_PASS : constant CuBit.UI.Controls.Control_ID := 22;
   CTL_MODAL_FACTOR_REC  : constant CuBit.UI.Controls.Control_ID := 23;
   CTL_MODAL_SUBMIT      : constant CuBit.UI.Controls.Control_ID := 24;
   CTL_MODAL_CANCEL      : constant CuBit.UI.Controls.Control_ID := 25;
   CTL_QR_TOGGLE_SEED    : constant CuBit.UI.Controls.Control_ID := 26;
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
   MI_ROOM_LBL        : aliased constant String := "Current Room";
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
         Set_Status ("Vault is unavailable in this room.");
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
         Set_Status ("This vault is not available in this room.");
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
   procedure Draw_Modal_Frame
     (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme; MW, MH : Natural;
      Title : String; Mod_R : out CuBit.UI.Rect; Danger : Boolean := False) renames CuBit.UI.Draw_Modal_Frame;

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

   procedure Draw_USB_Key_Icon (C : CuBit.UI.Canvas; X, Y : Natural; Colors : CuBit.UI.Theme; Ready : Boolean) is
   begin
      Bevel_Rect (C, (X + 2, Y + 8, 9, 10), Colors.edge, Colors);
      Bevel_Rect (C, (X + 10, Y + 5, 18, 16), (if Ready then 16#263238# else Colors.shadow), Colors);
      Bevel_Rect (C, (X + 16, Y + 9, 7, 7), 16#D4A017#, Colors);
   end Draw_USB_Key_Icon;

   procedure Draw_Shield_Icon (C : CuBit.UI.Canvas; X, Y : Natural; Colors : CuBit.UI.Theme; Active : Boolean) is
      Top_Col : constant CuBit.UI.Color := (if Active then 16#3B82F6# else Colors.shadow);
      Bot_Col : constant CuBit.UI.Color := (if Active then 16#1D4ED8# else Colors.darkShadow);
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
      Bevel_Rect (C, (X + 17, Y + 14, 8, 8), 16#D97706#, Colors);
   end Draw_Recovery_Doc_Icon;

   procedure Put_UI (C : CuBit.UI.Canvas; X, Y, W : Natural; Text : String; FG, BG : CuBit.UI.Color) is
   begin
      CuBit.UI.Draw_UI_Text_Fitted (C, (X, Y, W, CuBit.UI.UI_Text_Height), X, Y, Text, FG, BG);
   end Put_UI;

   procedure Put_Code (C : CuBit.UI.Canvas; X, Y, W : Natural; Text : String; FG, BG : CuBit.UI.Color) is
   begin
      CuBit.UI.Draw_Code_Text_Fitted (C, (X, Y, W, CuBit.UI.Code_Text_Height), X, Y, Text, FG, BG);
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
      Mod_R       : CuBit.UI.Rect;
      Res         : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
      Btn_H       : constant Natural := Metrics.Default_Button_Height;
      Inp_H       : constant Natural := Metrics.Default_Input_Height;
      Lbl_H       : constant Natural := Metrics.Default_Label_Height;
      Factor_Idx  : Natural := Unlock_Factor_Mode'Pos (Unlock_Mode);
      Body_S      : Stacks.VStack;
      Row_B, F_B  : Stacks.Box;
   begin
      Draw_Modal_Frame (C, Full_R, Colors, Natural'Min (470, Full_R.w - 40), 212,
                        "Unlock " & Tier_Title (Active_Tier), Mod_R);
      Body_S := Stacks.Make_VStack
        (Stacks.To_Box ((Mod_R.x + 16, Mod_R.y + 40,
                         (if Mod_R.w > 32 then Mod_R.w - 32 else 0),
                         (if Mod_R.h > 88 then Mod_R.h - 88 else 0))),
         Gap => 6);

      Stacks.Take_Top (Body_S, Metrics.Default_Row_Height, Row_B);
      declare
         Rad_S : Stacks.HStack := Stacks.Make_HStack (Row_B, Gap => 12);
      begin
         Stacks.Take_Left (Rad_S, 140, F_B);
         CuBit.UI.Widgets.Radio_Button
           (C, UI, Controls, CTL_MODAL_FACTOR_PASS, Stacks.To_Rect (F_B), Mod_R, Colors,
            "Passphrase", 0, Factor_Idx, Res);
         Stacks.Take_Left (Rad_S, 210, F_B);
         CuBit.UI.Widgets.Radio_Button
           (C, UI, Controls, CTL_MODAL_FACTOR_REC, Stacks.To_Rect (F_B), Mod_R, Colors,
            "256-bit Backup Key", 1, Factor_Idx, Res);
      end;
      if Factor_Idx <= Unlock_Factor_Mode'Pos (Unlock_Factor_Mode'Last) then
         Unlock_Mode := Unlock_Factor_Mode'Val (Factor_Idx);
      end if;

      Stacks.Take_Top (Body_S, Lbl_H, Row_B);
      CuBit.UI.Widgets.Label
        (C, Stacks.To_Rect (Row_B), Colors,
         (if Unlock_Mode = Factor_Passphrase then "Enter your vault passphrase:"
          else "Enter your 256-bit backup key:"));

      Stacks.Take_Top (Body_S, Inp_H, Row_B);
      declare
         Field_R : constant CuBit.UI.Rect := Stacks.To_Rect (Row_B);
      begin
         CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD1, Field_R, Mod_R, CuBit.UI.Pointer_Text);
         CuBit.UI.Draw_Text_Edit_Field
           (C, Field_R, Colors, Secret_Edits.Content (Secret_Input),
            Secret_Edits.Cursor (Secret_Input) - 1,
            Secret_Edits.Selection_First (Secret_Input) - 1,
            Secret_Edits.Selection_Last (Secret_Input) - 1,
            focused => True, hot => False, masked => True, mask => CuBit.UI.Per_Character,
            placeholder => (if Unlock_Mode = Factor_Passphrase then "Vault passphrase" else "Backup key"));
      end;

      declare
         Btn_S : Stacks.HStack := Stacks.Make_HStack
           (Stacks.To_Box ((Mod_R.x + 16, Mod_R.y + Mod_R.h - Btn_H - 12,
                            (if Mod_R.w > 32 then Mod_R.w - 32 else 0), Btn_H)),
            Gap => 8);
         Sub_B, Can_B : Stacks.Box;
      begin
         Stacks.Take_Right (Btn_S, CuBit.UI.Widgets.Button_Width ("Cancel", +Keys.Escape), Can_B);
         Stacks.Take_Right (Btn_S, CuBit.UI.Widgets.Button_Width ("Unlock", +Keys.Enter), Sub_B);
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_MODAL_SUBMIT, Stacks.To_Rect (Sub_B), Mod_R, Colors,
            "Unlock", Res, retainedInput => True, hint => +Keys.Enter, shade => KC.Accent);
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_MODAL_CANCEL, Stacks.To_Rect (Can_B), Mod_R, Colors,
            "Cancel", Res, retainedInput => True, hint => +Keys.Escape);
      end;
   end Render_Unlock_Modal;

   procedure Render_Store_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R  : CuBit.UI.Rect;
      Res    : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
      Btn_H  : constant Natural := Metrics.Default_Button_Height;
      Inp_H  : constant Natural := Metrics.Default_Input_Height;
      Lbl_H  : constant Natural := Metrics.Default_Label_Height;
      Body_S : Stacks.VStack;
      Row_B  : Stacks.Box;
   begin
      Draw_Modal_Frame (C, Full_R, Colors, Natural'Min (470, Full_R.w - 40), 252, "Save a Secret", Mod_R);
      Body_S := Stacks.Make_VStack
        (Stacks.To_Box ((Mod_R.x + 16, Mod_R.y + 40,
                         (if Mod_R.w > 32 then Mod_R.w - 32 else 0),
                         (if Mod_R.h > 88 then Mod_R.h - 88 else 0))),
         Gap => 5);

      Stacks.Take_Top (Body_S, Lbl_H, Row_B);
      CuBit.UI.Widgets.Label (C, Stacks.To_Rect (Row_B), Colors, "Secret name:");
      Stacks.Take_Top (Body_S, Inp_H, Row_B);
      declare
         Field1 : constant CuBit.UI.Rect := Stacks.To_Rect (Row_B);
      begin
         CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD1, Field1, Mod_R, CuBit.UI.Pointer_Text);
         CuBit.UI.Draw_Text_Edit_Field
           (C, Field1, Colors, Name_Edits.Content (Name_Input),
            Name_Edits.Cursor (Name_Input) - 1,
            Name_Edits.Selection_First (Name_Input) - 1,
            Name_Edits.Selection_Last (Name_Input) - 1,
            focused => Focus_Field = 1, hot => False, placeholder => "e.g. wifi/home or api/openai");
      end;

      Stacks.Skip_V (Body_S, 4);
      Stacks.Take_Top (Body_S, Lbl_H, Row_B);
      CuBit.UI.Widgets.Label (C, Stacks.To_Rect (Row_B), Colors, "Secret value:");
      Stacks.Take_Top (Body_S, Inp_H, Row_B);
      declare
         Field2 : constant CuBit.UI.Rect := Stacks.To_Rect (Row_B);
      begin
         CuBit.UI.Controls.Add (Controls, CTL_MODAL_FIELD2, Field2, Mod_R, CuBit.UI.Pointer_Text);
         CuBit.UI.Draw_Text_Edit_Field
           (C, Field2, Colors, Secret_Edits.Content (Secret_Input),
            Secret_Edits.Cursor (Secret_Input) - 1,
            Secret_Edits.Selection_First (Secret_Input) - 1,
            Secret_Edits.Selection_Last (Secret_Input) - 1,
            focused => Focus_Field = 2, hot => False, masked => True, mask => CuBit.UI.Per_Character,
            placeholder => "Enter secret value");
      end;

      Stacks.Skip_V (Body_S, 4);
      Stacks.Take_Top (Body_S, Lbl_H, Row_B);
      CuBit.UI.Widgets.Label
        (C, Stacks.To_Rect (Row_B), Colors,
         "Stored encrypted. Once saved, it cannot be viewed again.", muted => True);

      declare
         Btn_S : Stacks.HStack := Stacks.Make_HStack
           (Stacks.To_Box ((Mod_R.x + 16, Mod_R.y + Mod_R.h - Btn_H - 12,
                            (if Mod_R.w > 32 then Mod_R.w - 32 else 0), Btn_H)),
            Gap => 8);
         Sub_B, Can_B : Stacks.Box;
      begin
         Stacks.Take_Right (Btn_S, CuBit.UI.Widgets.Button_Width ("Cancel", +Keys.Escape), Can_B);
         Stacks.Take_Right (Btn_S, CuBit.UI.Widgets.Button_Width ("Save", +Keys.Enter), Sub_B);
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_MODAL_SUBMIT, Stacks.To_Rect (Sub_B), Mod_R, Colors,
            "Save", Res, retainedInput => True, hint => +Keys.Enter, shade => KC.Accent);
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_MODAL_CANCEL, Stacks.To_Rect (Can_B), Mod_R, Colors,
            "Cancel", Res, retainedInput => True, hint => +Keys.Escape);
      end;
   end Render_Store_Modal;

   procedure Render_Recovery_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R   : CuBit.UI.Rect;
      Sheet_R : CuBit.UI.Rect;
      Res     : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
      Btn_H   : constant Natural := Metrics.Default_Button_Height;
      Body_S  : Stacks.VStack;
      Row_B   : Stacks.Box;
   begin
      Draw_Modal_Frame (C, Full_R, Colors, Natural'Min (500, Full_R.w - 40), 252, "Your Backup Key", Mod_R);
      Body_S := Stacks.Make_VStack
        (Stacks.To_Box ((Mod_R.x + 16, Mod_R.y + 40,
                         (if Mod_R.w > 32 then Mod_R.w - 32 else 0),
                         (if Mod_R.h > 88 then Mod_R.h - 88 else 0))),
         Gap => 8);

      Stacks.Take_Top (Body_S, Metrics.Default_Badge_Height, Row_B);
      CuBit.UI.Widgets.Badge
        (C, Stacks.To_Rect (Row_B), Colors,
         (if Recovery_Slot_Enrolled then "Saved to your vault" else "Backup key ready"),
         style => CuBit.UI.Widgets.Badge_Good);

      Stacks.Take_Top (Body_S, 72, Row_B);
      Sheet_R := Stacks.To_Rect (Row_B);
      Draw_Sunken_Box (C, Sheet_R, Colors.field, Colors);
      CuBit.UI.Draw_UI_Text (C, Sheet_R.x + 12, Sheet_R.y + 6, "Write this down and store it somewhere safe:", Colors.muted, Colors.field);
      Put_Code (C, Sheet_R.x + 12, Sheet_R.y + 28, Sheet_R.w - 24, Recovery_Line1, Colors.text, Colors.field);
      Put_Code (C, Sheet_R.x + 12, Sheet_R.y + 46, Sheet_R.w - 24, Recovery_Line2, Colors.text, Colors.field);

      Stacks.Take_Top (Body_S, Metrics.Default_Label_Height, Row_B);
      CuBit.UI.Widgets.Label
        (C, Stacks.To_Rect (Row_B), Colors,
         "Cleared from memory as soon as you close this window.", muted => True);

      declare
         Btn_S : Stacks.HStack := Stacks.Make_HStack
           (Stacks.To_Box ((Mod_R.x + 16, Mod_R.y + Mod_R.h - Btn_H - 12,
                            (if Mod_R.w > 32 then Mod_R.w - 32 else 0), Btn_H)),
            Gap => 8);
         Done_B : Stacks.Box;
      begin
         Stacks.Take_Right (Btn_S, CuBit.UI.Widgets.Button_Width ("Done", +Keys.Enter), Done_B);
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_MODAL_CANCEL, Stacks.To_Rect (Done_B), Mod_R, Colors,
            "Done", Res, retainedInput => True, hint => +Keys.Enter, shade => KC.Accent);
      end;
   end Render_Recovery_Modal;

   procedure Render_QR_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Mod_R  : CuBit.UI.Rect;
      Res    : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
      Btn_H  : constant Natural := Metrics.Default_Button_Height;
      Mod_Px : constant Natural := 4;
      Quiet  : constant Natural := 12;
      QR_Box : constant Natural := Auth_QR.Matrix_Size * Mod_Px + Quiet * 2;
      QR_X, QR_Y, Info_X, Info_W, IY : Natural;
   begin
      Draw_Modal_Frame (C, Full_R, Colors, Natural'Min (500, Full_R.w - 40), 286, "Pair Authenticator App", Mod_R);
      QR_X := Mod_R.x + 18;
      QR_Y := Mod_R.y + 44;
      Info_X := QR_X + QR_Box + 18;
      Info_W := (if Mod_R.x + Mod_R.w > Info_X + 16 then Mod_R.x + Mod_R.w - Info_X - 16 else 120);
      IY := QR_Y;

      Draw_Sunken_Box (C, (QR_X, QR_Y, QR_Box, QR_Box), 16#FFFFFF#, Colors);
      if TOTP_QR_OK then
         for Row in Auth_QR.Coord loop
            for Col in Auth_QR.Coord loop
               if TOTP_QR_Matrix (Row, Col) then
                  CuBit.UI.Fill_Rect (C, (QR_X + Quiet + Col * Mod_Px, QR_Y + Quiet + Row * Mod_Px, Mod_Px, Mod_Px), 16#000000#);
               end if;
            end loop;
         end loop;
      end if;

      CuBit.UI.Widgets.Label (C, (Info_X, IY, Info_W, Metrics.Default_Label_Height), Colors, "Current Code:", muted => True);
      Draw_Sunken_Box (C, (Info_X, IY + 22, Info_W, 36), Colors.field, Colors);
      Put_Code (C, Info_X + 12, IY + 31, Info_W - 24,
                M.Format_TOTP_6 (TOTP_Code_Now) & "   (" & M.Format_Natural (TOTP_Secs_Left) & "s)",
                Colors.accent, Colors.field);
      Draw_Sunken_Bar (C, (Info_X, IY + 66, Info_W, 10), Colors, (TOTP_Secs_Left * 100) / 30,
                       (if TOTP_Secs_Left <= 5 then Colors.danger else Colors.good));
      CuBit.UI.Widgets.Label (C, (Info_X, IY + 84, Info_W, Metrics.Default_Label_Height), Colors, "Scan with your phone app.", muted => True);
      IY := IY + 108;

      if QR_Show_Manual and then TOTP_Base32_Len > 0 then
         declare
            First_End : constant Natural := Natural'Min (TOTP_Base32_Len, 16);
         begin
            CuBit.UI.Widgets.Label (C, (Info_X, IY, Info_W, Metrics.Default_Label_Height), Colors, "Manual Key:", muted => True);
            Put_Code (C, Info_X, IY + 18, Info_W, TOTP_Base32_Buf (1 .. First_End), Colors.text, Colors.face);
            if TOTP_Base32_Len > First_End then
               Put_Code (C, Info_X, IY + 34, Info_W, TOTP_Base32_Buf (First_End + 1 .. TOTP_Base32_Len), Colors.text, Colors.face);
            end if;
         end;
      else
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_QR_TOGGLE_SEED, (Info_X, IY, CuBit.UI.Widgets.Button_Width ("Show manual key"), Btn_H), Mod_R, Colors,
            "Show manual key", Res, retainedInput => True);
      end if;

      declare
         Btn_S : Stacks.HStack := Stacks.Make_HStack
           (Stacks.To_Box ((Mod_R.x + 16, Mod_R.y + Mod_R.h - Btn_H - 12,
                            (if Mod_R.w > 32 then Mod_R.w - 32 else 0), Btn_H)),
            Gap => 8);
         Done_B : Stacks.Box;
      begin
         Stacks.Take_Right (Btn_S, CuBit.UI.Widgets.Button_Width ("Done", +Keys.Escape), Done_B);
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_MODAL_CANCEL, Stacks.To_Rect (Done_B), Mod_R, Colors,
            "Done", Res, retainedInput => True, hint => +Keys.Escape, shade => KC.Accent);
      end;
   end Render_QR_Modal;

   procedure Render_Forget_Confirm_Modal
     (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme)
   is
      Mod_R      : CuBit.UI.Rect;
      Res        : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
      Btn_H      : constant Natural := Metrics.Default_Button_Height;
      Target_Str : constant String :=
        (if Pending_Forget_Len > 0 then Pending_Forget_Name (1 .. Pending_Forget_Len) else "secret");
      Body_S     : Stacks.VStack;
      Row_B      : Stacks.Box;
   begin
      Draw_Modal_Frame (C, Full_R, Colors, 430, 166, "Remove Secret?", Mod_R, Danger => True);
      Body_S := Stacks.Make_VStack
        (Stacks.To_Box ((Mod_R.x + 14, Mod_R.y + 42,
                         (if Mod_R.w > 28 then Mod_R.w - 28 else 0),
                         (if Mod_R.h > 88 then Mod_R.h - 88 else 0))),
         Gap => 4);
      Stacks.Take_Top (Body_S, Metrics.Default_Label_Height, Row_B);
      CuBit.UI.Widgets.Label (C, Stacks.To_Rect (Row_B), Colors, "Permanently delete """ & Target_Str & """?");
      Stacks.Take_Top (Body_S, Metrics.Default_Label_Height, Row_B);
      CuBit.UI.Widgets.Label (C, Stacks.To_Rect (Row_B), Colors, "This cannot be undone after sealing the vault.", muted => True);

      declare
         Btn_S : Stacks.HStack := Stacks.Make_HStack
           (Stacks.To_Box ((Mod_R.x + 14, Mod_R.y + Mod_R.h - Btn_H - 12,
                            (if Mod_R.w > 28 then Mod_R.w - 28 else 0), Btn_H)),
            Gap => 8);
         Rem_B, Can_B : Stacks.Box;
      begin
         Stacks.Take_Right (Btn_S, CuBit.UI.Widgets.Button_Width ("Remove", +Keys.Enter), Rem_B);
         Stacks.Take_Right (Btn_S, CuBit.UI.Widgets.Button_Width ("Cancel", +Keys.Escape), Can_B);
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_MODAL_CANCEL, Stacks.To_Rect (Can_B), Mod_R, Colors,
            "Cancel", Res, retainedInput => True, hint => +Keys.Escape);
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_MODAL_SUBMIT, Stacks.To_Rect (Rem_B), Mod_R, Colors,
            "Remove", Res, retainedInput => True, hint => +Keys.Enter, shade => KC.Danger);
      end;
   end Render_Forget_Confirm_Modal;

   procedure Render_Details_Modal (C : CuBit.UI.Canvas; Full_R : CuBit.UI.Rect; Colors : CuBit.UI.Theme) is
      Code_H   : constant Natural := CuBit.UI.Code_Text_Height;
      Box_H    : constant Natural := 28 + Code_H * 3 + 6;
      Btn_H    : constant Natural := Metrics.Default_Button_Height;
      Mod_R    : CuBit.UI.Rect;
      Res      : CuBit.UI.Widget_Result;
      pragma Warnings (Off, Res);
      Cur_Info : M.Tier_Summary renames Tiers (Active_Tier);
      Sys_Info : M.Tier_Summary renames Tiers (M.Tier_System);
      Body_S   : Stacks.VStack;

      procedure Draw_KV_Box (Title, L1, L2, L3 : String) is
         Row_B : Stacks.Box;
         Box_R : CuBit.UI.Rect;
      begin
         Stacks.Take_Top (Body_S, Box_H, Row_B);
         Box_R := Stacks.To_Rect (Row_B);
         Draw_Sunken_Box (C, Box_R, Colors.field, Colors);
         CuBit.UI.Draw_UI_Text (C, Box_R.x + 10, Box_R.y + 5, Title, Colors.accent, Colors.field);
         Put_Code (C, Box_R.x + 10, Box_R.y + 25, Box_R.w - 20, L1, Colors.text, Colors.field);
         Put_Code (C, Box_R.x + 10, Box_R.y + 25 + Code_H, Box_R.w - 20, L2, Colors.text, Colors.field);
         Put_Code (C, Box_R.x + 10, Box_R.y + 25 + 2 * Code_H, Box_R.w - 20, L3, Colors.muted, Colors.field);
      end Draw_KV_Box;
   begin
      Draw_Modal_Frame (C, Full_R, Colors, Natural'Min (650, Full_R.w - 40), 44 + (Box_H + 10) * 3 + 48,
                        "Technical Details (FIPS 140-3 & Vault Internals)", Mod_R);
      Body_S := Stacks.Make_VStack
        (Stacks.To_Box ((Mod_R.x + 14, Mod_R.y + 38,
                         (if Mod_R.w > 28 then Mod_R.w - 28 else 0),
                         (if Mod_R.h > 86 then Mod_R.h - 86 else 0))),
         Gap => 10);

      Draw_KV_Box
        ("Cryptographic Envelope",
         "Tier: " & Tier_Tech_Name (Active_Tier) & " | CBVT v2 | AES-256-GCM",
         "KDFs: PBKDF2-HMAC-SHA384 (600k) + HKDF-SHA384",
         "Gen #" & M.Format_Natural (Natural (Cur_Info.Generation mod 1_000_000))
         & " | Failed unlocks: " & M.Format_Natural (Natural (Cur_Info.Total_Failures mod 100_000))
         & " | HW-Only: " & (if Cur_Info.Hardware_Only then "On" else "Off"));
      Draw_KV_Box
        ("Key-Encryption Key (KEK) Slots ("
         & M.Format_Natural (M.Enrolled_Slot_Count (Cur_Info.Slot_Mask)) & "/4 Active)",
         "Passphrase: " & (if M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_Passphrase) then "Active" else "Empty")
         & "   | Recovery Key: " & (if M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_Recovery_Key) then "Active" else "Empty"),
         "Hardware Key: " & (if M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_Hardware_Key) then "Active" else "Empty")
         & " | TPM Boot: " & (if M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_TPM_Boot) then "Active" else "Empty"),
         "Anti-lockout: final active KEK slot cannot be revoked.");
      Draw_KV_Box
        ("Services & Tier Isolation",
         "secrets.svc: " & (if Has_Secrets then "Live" else "Off")
         & " | hwkey.svc: " & (if HW_Online then "On" else "Off")
         & " | clock.svc: " & (if Has_Clock then "Live" else "Fallback"),
         "System Tier (Tier_System): "
         & (if Sys_Info.Denied then "TCB Only (Denied)"
            elsif not Sys_Info.Locked then "Unlocked (TCB)" else "Sealed (TCB)"),
         "Write-only metadata | " & M.Format_Natural (Room_Count) & " trust.zone.* rules");

      declare
         Btn_S : Stacks.HStack := Stacks.Make_HStack
           (Stacks.To_Box ((Mod_R.x + 14, Mod_R.y + Mod_R.h - Btn_H - 12,
                            (if Mod_R.w > 28 then Mod_R.w - 28 else 0), Btn_H)),
            Gap => 8);
         Ref_B, Cls_B : Stacks.Box;
      begin
         Stacks.Take_Left (Btn_S, CuBit.UI.Widgets.Button_Width ("Refresh", +Keys.F5), Ref_B);
         Stacks.Take_Right (Btn_S, CuBit.UI.Widgets.Button_Width ("Close", +Keys.Escape), Cls_B);
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_REFRESH, Stacks.To_Rect (Ref_B), Mod_R, Colors,
            "Refresh", Res, retainedInput => True, hint => +Keys.F5);
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_MODAL_CANCEL, Stacks.To_Rect (Cls_B), Mod_R, Colors,
            "Close", Res, retainedInput => True, hint => +Keys.Escape, shade => KC.Accent);
      end;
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
      Status_H : constant Natural := 24;
      Body_Y   : constant Natural := Full_R.y + Menu_H + 8;
      Body_H   : constant Natural := (if Full_R.h > Menu_H + Status_H + 16 then Full_R.h - Menu_H - Status_H - 16 else 300);
      Side_W   : constant Natural := 204;
      Menu_R   : constant CuBit.UI.Rect := (Full_R.x, Full_R.y, Full_R.w, Menu_H);
      Side_R   : constant CuBit.UI.Rect := (8, Body_Y, Side_W, Body_H);
      Main_X   : constant Natural := Side_R.x + Side_R.w + 8;
      Main_W   : constant Natural := (if Full_R.w > Main_X + 8 then Full_R.w - Main_X - 8 else 400);
      Main_R   : constant CuBit.UI.Rect := (Main_X, Body_Y, Main_W, Body_H);
      Status_R : constant CuBit.UI.Rect := (0, Full_R.h - Status_H, Full_R.w, Status_H);
      Text_H   : constant Natural := CuBit.UI.UI_Text_Height;
      Res      : CuBit.UI.Widget_Result;
      Cur_Info : M.Tier_Summary renames Tiers (Active_Tier);
      Unlocked : constant Boolean := Has_Secrets and then not Cur_Info.Denied and then not Cur_Info.Locked;
      Slot_N   : constant Natural := M.Enrolled_Slot_Count (Cur_Info.Slot_Mask);
   begin
      CuBit.UI.Controls.Clear (Controls);
      CuBit.UI.Fill_Rect (C, Full_R, Colors.face);

      -----------------------------------------------------------------------
      --  A. Left Sidebar: My Vaults + Rooms + View Details [D]
      -----------------------------------------------------------------------
      Draw_Raised_Box (C, Side_R, Colors);
      declare
         SX : constant Natural := Side_R.x + 10;
         SW : constant Natural := Side_R.w - 20;
         SY : Natural := Side_R.y + 12;

         procedure Draw_Vault_Row (T : M.Tier_Id; CID : CuBit.UI.Controls.Control_ID) is
            IR     : constant CuBit.UI.Rect := (SX, SY, SW, 46);
            Is_Sel : constant Boolean := T = Active_Tier;
            Info   : M.Tier_Summary renames Tiers (T);
            BG     : constant CuBit.UI.Color := (if Is_Sel then Colors.activeTitleTop else Colors.face);
            BG_Sub : constant CuBit.UI.Color := (if Is_Sel then Colors.activeTitleBottom else Colors.face);
            FG     : constant CuBit.UI.Color := (if Is_Sel then Colors.selectionText else Colors.text);
            Sub_FG : constant CuBit.UI.Color := (if Is_Sel then Colors.selectionText else Colors.muted);
            LED_C  : constant CuBit.UI.Color :=
              (if not Has_Secrets or else Info.Denied then Colors.danger
               elsif not Info.Locked then Colors.good
               else 16#D97706#);
            Sub_Tx : constant String :=
              (if not Has_Secrets or else Info.Denied then "Unavailable"
               elsif not Info.Locked then "Unlocked"
               else "Locked");
         begin
            CuBit.UI.Controls.Add (Controls, CID, IR, Side_R);
            if Is_Sel then
               CuBit.UI.Fill_Vertical_Gradient (C, IR, Colors.activeTitleTop, Colors.activeTitleBottom);
               CuBit.UI.Stroke_Rect (C, IR, Colors.highlight, Colors.darkShadow);
            else
               Draw_Raised_Box (C, IR, Colors);
            end if;
            Draw_Status_LED (C, IR.x + 10, IR.y + 17, 11, LED_C, Colors);
            Put_UI (C, IR.x + 28, IR.y + 6, IR.w - 34, Tier_Title (T), FG, BG);
            Put_UI (C, IR.x + 28, IR.y + 24, IR.w - 34, Sub_Tx, Sub_FG, BG_Sub);
            SY := SY + 52;
         end Draw_Vault_Row;
      begin
         CuBit.UI.Draw_UI_Text (C, SX, SY, "My Vaults", Colors.text, Colors.face);
         SY := SY + Text_H + 6;
         Draw_Vault_Row (M.Tier_Vault, CTL_TIER_VAULT);
         Draw_Vault_Row (M.Tier_Domain, CTL_TIER_DOMAIN);
         if Has_Secrets and then not Tiers (M.Tier_System).Denied then
            Draw_Vault_Row (M.Tier_System, CTL_TIER_SYSTEM);
         end if;

         SY := SY + 8;
         CuBit.UI.Draw_UI_Text (C, SX, SY, "Rooms", Colors.muted, Colors.face);
         SY := SY + Text_H + 5;
         declare
            Zone_H : constant Natural := (if Side_R.y + Side_R.h > SY + 48 then Side_R.y + Side_R.h - SY - 48 else 40);
            Zone_R : constant CuBit.UI.Rect := (SX, SY, SW, Zone_H);
            Z_Clip : constant CuBit.UI.Canvas :=
              CuBit.UI.With_Clip (C, (Zone_R.x + 2, Zone_R.y + 2, Zone_R.w - 4, Zone_R.h - 4));
            ZY     : Natural := Zone_R.y + 8;
         begin
            Draw_Sunken_Box (C, Zone_R, Colors.field, Colors);
            for I in 1 .. Room_Count loop
               exit when ZY + Text_H + 5 > Zone_R.y + Zone_R.h - 4;
               Draw_Status_LED (Z_Clip, Zone_R.x + 10, ZY + 3, 9, CuBit.UI.Color (Rooms (I).Accent_RGB), Colors);
               Put_UI (Z_Clip, Zone_R.x + 25, ZY, Zone_R.w - 32, Rooms (I).Label (1 .. Rooms (I).Label_Len), Colors.text, Colors.field);
               ZY := ZY + Text_H + 6;
            end loop;
         end;
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTL_VIEW_DETAILS, (SX, Side_R.y + Side_R.h - 38, SW, 28), Side_R, Colors,
            "View Details", Res, retainedInput => True, hint => +Keys.D);
      end;

      Draw_Raised_Box (C, Main_R, Colors);
      declare
         MX : constant Natural := Main_R.x + 14;
         MW : constant Natural := Main_R.w - 28;
         Y  : Natural := Main_R.y + 12;

         Hero_R     : constant CuBit.UI.Rect := (MX, Y, MW, 60);
         Hero_Top   : constant CuBit.UI.Color := CuBit.UI.Color (M.Scale_RGB (Unsigned_32 (Colors.face), 107, 100));
         Hero_Bot   : constant CuBit.UI.Color := CuBit.UI.Color (M.Scale_RGB (Unsigned_32 (Colors.face), 92, 100));
         LED_Col    : constant CuBit.UI.Color :=
           (if not Has_Secrets or else Cur_Info.Denied then Colors.danger
            elsif Unlocked then Colors.good else 16#D97706#);
         Hero_Btn_R : constant CuBit.UI.Rect := (Hero_R.x + Hero_R.w - 134, Hero_R.y + 14, 124, 32);
         Hero_TW    : constant Natural := (if Hero_Btn_R.x > Hero_R.x + 86 then Hero_Btn_R.x - Hero_R.x - 86 else 160);
      begin
         CuBit.UI.Fill_Vertical_Gradient (C, Hero_R, Hero_Top, Hero_Bot);
         CuBit.UI.Stroke_Rect (C, Hero_R, Colors.highlight, Colors.darkShadow);
         CuBit.UI.Stroke_Rect (C, (Hero_R.x + 1, Hero_R.y + 1, Hero_R.w - 2, Hero_R.h - 2), Colors.edge, Colors.shadow);
         Draw_Status_LED (C, Hero_R.x + 12, Hero_R.y + 23, 14, LED_Col, Colors);
         Draw_Vault_Safe_Icon (C, Hero_R.x + 34, Hero_R.y + 15, Colors, LED_Col);
         Put_UI (C, Hero_R.x + 74, Hero_R.y + 10, Hero_TW,
                 Tier_Title (Active_Tier)
                 & (if not Has_Secrets or else Cur_Info.Denied then " - Unavailable"
                    elsif Unlocked then " - Unlocked" else " - Locked"), Colors.text, Hero_Top);
         Put_UI (C, Hero_R.x + 74, Hero_R.y + 32, Hero_TW,
                 (if not Has_Secrets or else Cur_Info.Denied then "This room does not have access to your vault."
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
         Y := Y + Hero_R.h + 14;

         --  B2. Sign-In & Backup (3 Clean 3D Cards)
         CuBit.UI.Draw_UI_Text (C, MX, Y, "Sign-In & Backup", Colors.text, Colors.face);
         Y := Y + Text_H + 6;
         declare
            Gap          : constant Natural := 10;
            Card_W       : constant Natural := (MW - Gap * 2) / 3;
            Card_H       : constant Natural := 108;
            C1_R         : constant CuBit.UI.Rect := (MX, Y, Card_W, Card_H);
            C2_R         : constant CuBit.UI.Rect := (MX + Card_W + Gap, Y, Card_W, Card_H);
            C3_R         : constant CuBit.UI.Rect := (MX + (Card_W + Gap) * 2, Y, MW - (Card_W + Gap) * 2, Card_H);
            HW_Ready_Now : constant Boolean := HW_CCID or else HW_PIV_Ready or else HW_FIDO2;
            Has_HW_Slot  : constant Boolean := M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_Hardware_Key);
            Has_Rec_Slot : constant Boolean := M.Has_Slot (Cur_Info.Slot_Mask, M.Slot_Bit_Recovery_Key);
         begin
            Draw_Raised_Box (C, C1_R, Colors);
            Draw_USB_Key_Icon (C, C1_R.x + 10, C1_R.y + 10, Colors, HW_Ready_Now or else Has_HW_Slot);
            Put_UI (C, C1_R.x + 44, C1_R.y + 14, C1_R.w - 50, "Security Key", Colors.text, Colors.face);
            Put_UI (C, C1_R.x + 12, C1_R.y + 46, C1_R.w - 24,
                    (if HW_Ready_Now then "USB key ready" elsif Has_HW_Slot then "Paired with vault" else "Not plugged in"),
                    (if HW_Ready_Now then Colors.good elsif Has_HW_Slot then Colors.accent else Colors.muted), Colors.face);
            CuBit.UI.Widgets.Button
              (C, UI, Controls, CTL_CARD_HWKEY, (C1_R.x + 10, C1_R.y + C1_R.h - 34, C1_R.w - 20, 26), Main_R, Colors,
               (if Unlocked then "Set Up Key" else "Check Key"), Res, retainedInput => True, hint => +Keys.H);

            Draw_Raised_Box (C, C2_R, Colors);
            Draw_Shield_Icon (C, C2_R.x + 10, C2_R.y + 10, Colors, TOTP_Active or else HW_TOTP_Ready);
            Put_UI (C, C2_R.x + 42, C2_R.y + 14, C2_R.w - 48, "Authenticator", Colors.text, Colors.face);
            if TOTP_Active then
               Draw_Sunken_Box (C, (C2_R.x + 10, C2_R.y + 41, C2_R.w - 20, 22), Colors.field, Colors);
               Put_Code (C, C2_R.x + 16, C2_R.y + 44, C2_R.w - 32,
                         M.Format_TOTP_6 (TOTP_Code_Now) & "  (" & M.Format_Natural (TOTP_Secs_Left) & "s)",
                         Colors.accent, Colors.field);
               Draw_Sunken_Bar (C, (C2_R.x + 10, C2_R.y + 66, C2_R.w - 20, 6), Colors, (TOTP_Secs_Left * 100) / 30,
                                (if TOTP_Secs_Left <= 5 then Colors.danger else Colors.good));
               CuBit.UI.Widgets.Button
                 (C, UI, Controls, CTL_CARD_TOTP, (C2_R.x + 10, C2_R.y + C2_R.h - 34, C2_R.w - 20, 26), Main_R, Colors,
                  "Show QR", Res, retainedInput => True, hint => +Keys.Q);
            else
               Put_UI (C, C2_R.x + 12, C2_R.y + 46, C2_R.w - 24,
                       (if HW_TOTP_Ready then "Paired" else "Not set up"),
                       (if HW_TOTP_Ready then Colors.good else Colors.muted), Colors.face);
               CuBit.UI.Widgets.Button
                 (C, UI, Controls, CTL_CARD_TOTP, (C2_R.x + 10, C2_R.y + C2_R.h - 34, C2_R.w - 20, 26), Main_R, Colors,
                  "Pair App", Res, retainedInput => True, hint => +Keys.T);
            end if;

            Draw_Raised_Box (C, C3_R, Colors);
            Draw_Recovery_Doc_Icon (C, C3_R.x + 10, C3_R.y + 10, Colors);
            Put_UI (C, C3_R.x + 42, C3_R.y + 14, C3_R.w - 48, "Backup Key", Colors.text, Colors.face);
            Put_UI (C, C3_R.x + 12, C3_R.y + 46, C3_R.w - 24,
                    (if Has_Rec_Slot then "Backup saved" else "Not created yet"),
                    (if Has_Rec_Slot then Colors.good else Colors.muted), Colors.face);
            if Unlocked then
               CuBit.UI.Widgets.Button
                 (C, UI, Controls, CTL_CARD_RECOVERY, (C3_R.x + 10, C3_R.y + C3_R.h - 34, C3_R.w - 20, 26), Main_R, Colors,
                  (if Has_Rec_Slot then "New Backup" else "Create Backup"), Res, retainedInput => True, hint => +Keys.R);
            else
               CuBit.UI.Widgets.Disabled_Button (C, (C3_R.x + 10, C3_R.y + C3_R.h - 34, C3_R.w - 20, 26), Colors, "Create Backup");
            end if;
         end;
         Y := Y + 122;

         --  B3. Room Locks
         CuBit.UI.Draw_UI_Text (C, MX, Y + 1, "Room Locks", Colors.text, Colors.face);
         if Policy_Len > 0 then
            declare
               PW : constant Natural := CuBit.UI.UI_Text_Width (Policy_Text (1 .. Policy_Len)) + 16;
            begin
               CuBit.UI.Widgets.Badge (C, (MX + MW - PW, Y, PW, 20), Colors, Policy_Text (1 .. Policy_Len),
                                       style => CuBit.UI.Widgets.Badge_Neutral);
            end;
         end if;
         Y := Y + 24;

         declare
            Max_Vis_Rooms : constant Natural := Natural'Min (Room_Count, 5);
            Rules_H       : constant Natural := Natural'Max (54, Max_Vis_Rooms * 26 + 8);
            Rules_R       : constant CuBit.UI.Rect := (MX, Y, MW, Rules_H);
            R_Clip        : constant CuBit.UI.Canvas :=
              CuBit.UI.With_Clip (C, (Rules_R.x + 2, Rules_R.y + 2, Rules_R.w - 4, Rules_R.h - 4));
            RY            : Natural := Rules_R.y + 4;
         begin
            Draw_Sunken_Box (C, Rules_R, Colors.panel, Colors);
            if Room_Count = 0 then
               CuBit.UI.Draw_UI_Text (R_Clip, Rules_R.x + 10, RY + 8, "No rooms configured.", Colors.muted, Colors.panel);
            else
               for I in 1 .. Max_Vis_Rooms loop
                  declare
                     R      : M.Room_Lock_Rule renames Rooms (I);
                     Rule_X : constant Natural := Rules_R.x + 156;
                     Rule_W : constant Natural := (if Rules_R.w > 164 then Rules_R.w - 164 else 120);
                  begin
                     Draw_Status_LED (R_Clip, Rules_R.x + 10, RY + 7, 10, CuBit.UI.Color (R.Accent_RGB), Colors);
                     Put_UI (R_Clip, Rules_R.x + 26, RY + 2, 124, R.Label (1 .. R.Label_Len), Colors.text, Colors.panel);
                     Draw_Sunken_Box (R_Clip, (Rule_X, RY + 1, Rule_W, 24), Colors.field, Colors);
                     CuBit.UI.Draw_UI_Text_Transparent
                       (CuBit.UI.With_Clip (R_Clip, (Rule_X + 2, RY + 3, Rule_W - 4, 20)),
                        Rule_X + 8, RY + 2,
                        CuBit.UI.Fit_UI_Text (M.Lock_Rule_Summary (R), (if Rule_W > 14 then Rule_W - 14 else 16)),
                        Colors.text);
                     RY := RY + 26;
                  end;
               end loop;
            end if;
            Y := Y + Rules_H + 14;
         end;

         --  B4. Saved Secrets
         CuBit.UI.Draw_UI_Text (C, MX, Y + 1, "Saved Secrets", Colors.text, Colors.face);
         declare
            Cnt_Txt : constant String := (if Unlocked then M.Format_Natural (Entry_Count) & " saved" else "Locked");
            CW      : constant Natural := CuBit.UI.UI_Text_Width (Cnt_Txt) + 18;
         begin
            CuBit.UI.Widgets.Badge (C, (MX + MW - CW, Y, CW, 20), Colors, Cnt_Txt,
                                    style => (if Unlocked then CuBit.UI.Widgets.Badge_Good else CuBit.UI.Widgets.Badge_Neutral));
         end;
         Y := Y + 24;

         declare
            Box_H  : constant Natural := (if Main_R.y + Main_R.h > Y + 48 then Main_R.y + Main_R.h - Y - 48 else 64);
            Box_R  : constant CuBit.UI.Rect := (MX, Y, MW, Box_H);
            B_Clip : constant CuBit.UI.Canvas :=
              CuBit.UI.With_Clip (C, (Box_R.x + 2, Box_R.y + 2, Box_R.w - 4, Box_R.h - 4));
            SY     : Natural := Box_R.y + 6;
            Bar_Y  : constant Natural := Box_R.y + Box_R.h + 8;
         begin
            Draw_Sunken_Box (C, Box_R, Colors.field, Colors);
            if not Has_Secrets or else Cur_Info.Denied or else Cur_Info.Locked or else Entry_Count = 0 then
               Put_UI (B_Clip, Box_R.x + 12, SY + 6, Box_R.w - 24,
                       (if not Has_Secrets or else Cur_Info.Denied then "Vault access is not enabled for this room."
                        elsif Cur_Info.Locked then "Unlock your vault to save or manage secrets."
                        else "No saved secrets yet. Click + Save Secret to add one."),
                       Colors.muted, Colors.field);
            else
               for I in 1 .. Entry_Count loop
                  exit when SY + 28 > Box_R.y + Box_R.h - 4;
                  declare
                     E       : M.Secret_Entry renames Entries (I);
                     H_Lbl   : constant String := M.Holder_Label (E.Holder_Role);
                     Row_BG  : constant CuBit.UI.Color := (if I mod 2 = 0 then Colors.panel else Colors.field);
                     Row_R   : constant CuBit.UI.Rect := (Box_R.x + 4, SY, Box_R.w - 8, 26);
                     Fgt_X   : constant Natural := Row_R.x + Row_R.w - 76;
                     Rev_X   : constant Natural := Fgt_X - 74;
                     State_X : constant Natural := (if Rev_X > Row_R.x + 280 then Rev_X - 102 else Row_R.x + 220);
                     Hold_X  : constant Natural := Row_R.x + 190;
                  begin
                     CuBit.UI.Fill_Rect (B_Clip, Row_R, Row_BG);
                     Put_UI (B_Clip, Row_R.x + 10, SY + 4, 174, E.Name (1 .. E.Name_Len), Colors.text, Row_BG);
                     if H_Lbl'Length > 0 and then Hold_X + 80 < State_X then
                        Put_UI (B_Clip, Hold_X, SY + 4, State_X - Hold_X - 8, "For " & H_Lbl, Colors.muted, Row_BG);
                     end if;
                     if State_X + 80 < Rev_X then
                        Put_UI (B_Clip, State_X, SY + 4, Rev_X - State_X - 6,
                                (if E.Use_Revoked then "Revoked" else "Protected"),
                                (if E.Use_Revoked then Colors.danger else Colors.good), Row_BG);
                     end if;
                     CuBit.UI.Widgets.Button
                       (C, UI, Controls, CTL_REVOKE_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                        (Rev_X, SY + 2, 68, 22), Main_R, Colors, "Revoke", Res, retainedInput => True);
                     CuBit.UI.Widgets.Button
                       (C, UI, Controls, CTL_FORGET_FIRST + CuBit.UI.Controls.Control_ID (I - 1),
                        (Fgt_X, SY + 2, 72, 22), Main_R, Colors, "Remove", Res, retainedInput => True, shade => KC.Danger);
                  end;
                  SY := SY + 28;
               end loop;
            end if;

            if Unlocked then
               CuBit.UI.Widgets.Button (C, UI, Controls, CTL_STORE_SECRET, (MX, Bar_Y, 162, 28), Main_R, Colors,
                                        "+ Save Secret", Res, retainedInput => True, hint => +Keys.S, shade => KC.Accent);
            else
               CuBit.UI.Widgets.Disabled_Button (C, (MX, Bar_Y, 162, 28), Colors, "+ Save Secret");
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
      end case;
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
            when Keys.Up         => Active_Tier := M.Tier_Vault; Refresh_Metadata_List;
            when Keys.Down       => Active_Tier := M.Tier_Domain; Refresh_Metadata_List;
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
      else "Vault unavailable in this room.");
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
