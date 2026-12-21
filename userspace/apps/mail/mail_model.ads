------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Strongly-typed application state model for CuBit Mail & Contacts
--  (mail.app, APP-010.16). Uses distinct Ada index/count types so mailbox
--  indices, visible list rows, account slots, and contact indices cannot be
--  conflated at compile time.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Mail;

package Mail_Model is

   Max_Messages : constant := 48;
   Max_Contacts : constant := 24;
   Max_Accounts : constant := 4;
   Max_Raw_Len  : constant := 4096;

   --  Distinct domain index & count types (compile-time range & mixup safety)
   type Email_Count is range 0 .. Max_Messages;
   subtype Email_Index is Email_Count range 1 .. Max_Messages;
   No_Email : constant Email_Count := 0;

   type Visible_Count_Type is range 0 .. Max_Messages;
   subtype Visible_Index is Visible_Count_Type range 1 .. Max_Messages;

   type Account_Count_Type is range 0 .. Max_Accounts;
   subtype Account_Index is Account_Count_Type range 1 .. Max_Accounts;
   No_Account : constant Account_Count_Type := 0;

   type Contact_Count_Type is range 0 .. Max_Contacts;
   subtype Contact_Index is Contact_Count_Type range 1 .. Max_Contacts;
   No_Contact : constant Contact_Count_Type := 0;

   type Link_Count_Type is range 0 .. CuBit.Mail.Max_Links;
   subtype Link_Index is Link_Count_Type range 1 .. CuBit.Mail.Max_Links;
   No_Link : constant Link_Count_Type := 0;

   type Port_Number is range 1 .. 65535;
   type IMAP_UID is new Natural;

   type Mailbox_Kind is
     (Box_Inbox,
      Box_VIP,
      Box_Sent,
      Box_Drafts,
      Box_Archive,
      Box_Quarantine,
      Box_Trash);

   type View_Mode is (Mode_Mail, Mode_Contacts, Mode_Compose);

   type Provider_Preset is
     (Preset_Test_Server,
      Preset_Fastmail,
      Preset_Gmail,
      Preset_iCloud,
      Preset_Custom);

   type Account_Info is record
      Display_Name : String (1 .. 64) := [others => ' '];
      Name_Len     : Natural range 0 .. 64 := 0;
      Address      : String (1 .. 64) := [others => ' '];
      Addr_Len     : Natural range 0 .. 64 := 0;
      Username     : String (1 .. 64) := [others => ' '];
      User_Len     : Natural range 0 .. 64 := 0;
      IMAP_Host    : String (1 .. 64) := [others => ' '];
      IMAP_Len     : Natural range 0 .. 64 := 0;
      IMAP_Port    : Port_Number := 993;
      SMTP_Host    : String (1 .. 64) := [others => ' '];
      SMTP_Len     : Natural range 0 .. 64 := 0;
      SMTP_Port    : Port_Number := 465;
      Secret_Key        : String (1 .. 64) := [others => ' '];
      Secret_Len        : Natural range 0 .. 64 := 0;
      --  SEC-029.7: mail.app NEVER holds account password plaintext in RAM.
      --  Credentials are enrolled directly in secrets.svc via secrets.app and
      --  authenticated via a per-protocol Login Helper (imap-login.app / smtp-login.app) borrowing
      --  an untouched TLS connection from pure-L6 tls.svc.
      Password_Enrolled : Boolean := False;
      Protocol     : String (1 .. 8) := [others => ' '];
      Proto_Len    : Natural range 0 .. 8 := 0;
      Connected    : Boolean := False;
      Syncing      : Boolean := False;
      Last_Error   : String (1 .. 96) := [others => ' '];
      Err_Len      : Natural range 0 .. 96 := 0;
   end record;

   type Account_Array is array (Account_Index) of Account_Info;

   type Thread_Item is record
      ID             : Email_Index := 1;
      Server_UID     : IMAP_UID := 0;
      Mailbox        : Mailbox_Kind := Box_Inbox;
      Account_Idx    : Account_Index := 1;
      Unread         : Boolean := False;
      Starred_VIP    : Boolean := False;
      Invite_Added   : Boolean := False;
      Todo_Pushed    : Boolean := False;
      Parsed         : CuBit.Mail.Parsed_Message;
      Raw_Source     : String (1 .. Max_Raw_Len) := [others => ' '];
      Raw_Len        : Natural range 0 .. Max_Raw_Len := 0;
   end record;

   type Thread_Array is array (Email_Index) of Thread_Item;
   type Contact_Array is array (Contact_Index) of CuBit.Mail.Contact_Record;
   type Visible_Array is array (Visible_Index) of Email_Count;

   type Pending_Alert is record
      Ready      : Boolean := False;
      Title      : String (1 .. 64) := [others => ' '];
      Title_Len  : Natural range 0 .. 64 := 0;
      Detail     : String (1 .. 96) := [others => ' '];
      Detail_Len : Natural range 0 .. 96 := 0;
   end record;

   type Pending_Send_Item is record
      Ready       : Boolean := False;
      Account_Idx : Account_Index := 1;
      To_Addr     : String (1 .. 128) := [others => ' '];
      To_Len      : Natural range 0 .. 128 := 0;
      Subject     : String (1 .. 160) := [others => ' '];
      Subj_Len    : Natural range 0 .. 160 := 0;
      Body_Text   : String (1 .. 2048) := [others => ' '];
      Body_Len    : Natural range 0 .. 2048 := 0;
   end record;

   type App_State is record
      Accounts         : Account_Array;
      Account_Count    : Account_Count_Type := 0;
      Active_Account   : Account_Count_Type := No_Account;
      Threads          : Thread_Array;
      Thread_Count     : Email_Count := 0;
      Contacts         : Contact_Array;
      Contact_Count    : Contact_Count_Type := 0;

      Active_Mailbox   : Mailbox_Kind := Box_Inbox;
      Active_Mode      : View_Mode := Mode_Mail;
      Selected_Thread  : Email_Count := No_Email;
      Selected_Link    : Link_Count_Type := No_Link;
      Selected_Contact : Contact_Count_Type := No_Contact;
      Show_Source      : Boolean := False;

      --  Search query (supports from:, unread, attachment, phish, or text)
      Search_Text      : String (1 .. 96) := [others => ' '];
      Search_Len       : Natural range 0 .. 96 := 0;
      Visible_IDs      : Visible_Array := [others => No_Email];
      Visible_Count    : Visible_Count_Type := 0;

      --  Compose fields
      Compose_To       : String (1 .. 96) := [others => ' '];
      Compose_To_Len   : Natural range 0 .. 96 := 0;
      Compose_Subj     : String (1 .. 128) := [others => ' '];
      Compose_Subj_Len : Natural range 0 .. 128 := 0;
      Compose_Body     : String (1 .. 2048) := [others => ' '];
      Compose_Body_Len : Natural range 0 .. 2048 := 0;

      --  Toggleable Desktop Notifications (suppressed for Quarantine/Phishing)
      Alerts_Enabled   : Boolean := True;
      Alert_Queue      : Pending_Alert;

      --  Pending outbound SMTP message (drained by main.adb -> Mail_Net)
      Outbound_Queue   : Pending_Send_Item;

      --  One-click Notes To-Do export queue (com.cubit-os.notes.todos)
      Pending_Todo     : String (1 .. 192) := [others => ' '];
      Pending_Todo_Len : Natural range 0 .. 192 := 0;

      --  Last copied URL & vault status
      Copied_URL       : String (1 .. CuBit.Mail.Max_URL_Len) := [others => ' '];
      Copied_URL_Len   : Natural range 0 .. CuBit.Mail.Max_URL_Len := 0;
      Vault_Sealed     : Boolean := False;
      Synced_Secs_Ago  : Natural := 0;
      Sync_In_Flight   : Boolean := False;

      --  Last isolated docs.app attachment preview output
      Preview_Title    : String (1 .. 80) := [others => ' '];
      Preview_T_Len    : Natural range 0 .. 80 := 0;
      Preview_Text     : String (1 .. 1024) := [others => ' '];
      Preview_Len      : Natural range 0 .. 1024 := 0;
      Preview_Open     : Boolean := False;

      Status_Note      : String (1 .. 140) := [others => ' '];
      Status_Len       : Natural range 0 .. 140 := 0;
   end record;

   procedure Initialize (M : out App_State; Seed_Demo : Boolean := False);
   procedure Rebuild_Visible (M : in out App_State);
   procedure Set_Status (M : in out App_State; Text : String);

   function Mailbox_Label (Box : Mailbox_Kind) return String;
   function Provider_Label (P : Provider_Preset) return String;
   function Short_Date (Raw_Date : String) return String;
   function Mailbox_Count (M : App_State; Box : Mailbox_Kind) return Email_Count;
   function Unread_Count (M : App_State; Box : Mailbox_Kind) return Email_Count;
   function Total_Unread (M : App_State) return Email_Count;

   --  Account management & provider presets
   procedure Preset_Defaults
     (Preset    : Provider_Preset;
      IMAP_Host : out String; IMAP_Len : out Natural; IMAP_Port : out Port_Number;
      SMTP_Host : out String; SMTP_Len : out Natural; SMTP_Port : out Port_Number;
      Def_User  : out String; User_Len : out Natural);

   procedure Add_Or_Update_Account
     (M            : in out App_State;
      Edit_Idx     : Account_Count_Type; -- No_Account = append new
      Display_Name : String;
      Address      : String;
      Username     : String;
      IMAP_Host    : String;
      IMAP_Port    : Port_Number;
      SMTP_Host    : String;
      SMTP_Port    : Port_Number;
      Slot_Out     : out Account_Count_Type;
      OK           : out Boolean);

   procedure Remove_Account (M : in out App_State; Idx : Account_Index);
   procedure Set_Password_Enrolled (M : in out App_State; Idx : Account_Index; Enrolled : Boolean);

   procedure Select_Mailbox (M : in out App_State; Box : Mailbox_Kind);
   procedure Select_Thread (M : in out App_State; Idx : Email_Index);
   procedure Step_Thread (M : in out App_State; Delta_Rows : Integer);
   procedure Set_Search (M : in out App_State; Query : String);

   procedure Archive_Selected (M : in out App_State);
   procedure Delete_Selected (M : in out App_State);
   procedure Quarantine_Selected (M : in out App_State);
   procedure Toggle_Star_Selected (M : in out App_State);
   procedure Toggle_Source (M : in out App_State);
   procedure Toggle_Alerts (M : in out App_State);
   procedure Set_Alerts (M : in out App_State; Enabled : Boolean);
   procedure Copy_Selected_Link (M : in out App_State);
   procedure Push_Selected_To_Notes (M : in out App_State);
   procedure Accept_Selected_Invite (M : in out App_State);

   procedure Save_Draft
     (M       : in out App_State;
      To_Addr : String;
      Subject : String;
      Body_T  : String;
      Saved   : out Boolean);

   procedure Send_Quick_Reply (M : in out App_State; Text : String; Sent : out Boolean);
   procedure Send_Composed
     (M       : in out App_State;
      To_Addr : String;
      Subject : String;
      Body_T  : String;
      Sent    : out Boolean);

   --  Build Reply / Reply All / Forward recipient list for selected thread
   function Reply_Recipient (M : App_State; Reply_All : Boolean) return String;

   --  Contacts CRUD
   procedure Add_Contact
     (M      : in out App_State;
      Name   : String;
      Email  : String;
      Org    : String;
      Note   : String;
      Is_VIP : Boolean;
      Added  : out Boolean);
   procedure Delete_Selected_Contact (M : in out App_State);

   procedure Ingest_Incoming
     (M           : in out App_State;
      Raw_RFC5322 : String;
      Account     : Account_Index := 1;
      Added_Idx   : out Email_Count);

   procedure Ingest_Synced_Message
     (M           : in out App_State;
      Account     : Account_Index;
      Box         : Mailbox_Kind;
      Server_UID  : IMAP_UID;
      Unread      : Boolean;
      Raw_RFC5322 : String;
      Added_New   : out Boolean);

   procedure Extract_Attachment_Payload
     (T       : Thread_Item;
      Att_Idx : Positive;
      Payload : out String;
      Pay_Len : out Natural);

   procedure Set_Attachment_Preview
     (M     : in out App_State;
      Title : String;
      Text  : String);
   procedure Close_Attachment_Preview (M : in out App_State);

   procedure Apply_Local_Classification
     (M          : in out App_State;
      Thread_Idx : Email_Index;
      Category   : CuBit.Mail.Triage_Category;
      Note       : String);

   procedure Consume_Pending_Alert (M : in out App_State; Alert : out Pending_Alert);
   procedure Consume_Pending_Todo (M : in out App_State; Text : out String; Len : out Natural);
   procedure Consume_Pending_Send (M : in out App_State; Item : out Pending_Send_Item);

   procedure Format_Accounts_Config (M : App_State; Out_Buf : out String; Out_Len : out Natural);
   procedure Parse_Accounts_Config (M : in out App_State; Data : String);

   procedure Format_Contacts_VCard (M : App_State; Out_Buf : out String; Out_Len : out Natural);
   procedure Parse_Contacts_VCard (M : in out App_State; Data : String);

   procedure Seal_Cache_Blob
     (M       : App_State;
      Key     : CuBit.Mail.Vault_Key;
      Nonce   : CuBit.Mail.Vault_Nonce;
      Out_Buf : out CuBit.Mail.Octet_Array;
      Out_Len : out Natural;
      OK      : out Boolean);

   procedure Open_Cache_Blob
     (M    : in out App_State;
      Key  : CuBit.Mail.Vault_Key;
      Blob : CuBit.Mail.Octet_Array;
      OK   : out Boolean);

   function Derive_Zone_Vault_Key (Seed : String) return CuBit.Mail.Vault_Key;
   function Make_Nonce (Stamp : Interfaces.Unsigned_64; Counter : Natural) return CuBit.Mail.Vault_Nonce;

end Mail_Model;
