------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Application state model for CuBit Mail & Contacts (mail.app, APP-010.16).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Mail;

package Mail_Model is

   Max_Messages : constant := 32;
   Max_Contacts : constant := 24;
   Max_Accounts : constant := 4;

   type Mailbox_Kind is
     (Box_Inbox,
      Box_VIP,
      Box_Sent,
      Box_Drafts,
      Box_Archive,
      Box_Quarantine);

   type View_Mode is (Mode_Mail, Mode_Contacts, Mode_Compose);

   type Account_Info is record
      Address   : String (1 .. 64) := [others => ' '];
      Addr_Len  : Natural range 0 .. 64 := 0;
      Protocol  : String (1 .. 8) := [others => ' '];
      Proto_Len : Natural range 0 .. 8 := 0;
      Connected : Boolean := True;
   end record;

   type Account_Array is array (1 .. Max_Accounts) of Account_Info;

   type Thread_Item is record
      ID             : Positive := 1;
      Mailbox        : Mailbox_Kind := Box_Inbox;
      Account_Idx    : Positive range 1 .. Max_Accounts := 1;
      Unread         : Boolean := False;
      Starred_VIP    : Boolean := False;
      Invite_Added   : Boolean := False;
      Todo_Pushed    : Boolean := False;
      Parsed         : CuBit.Mail.Parsed_Message;
      Raw_Source     : String (1 .. 1536) := [others => ' '];
      Raw_Len        : Natural range 0 .. 1536 := 0;
   end record;

   type Thread_Array is array (1 .. Max_Messages) of Thread_Item;
   type Contact_Array is array (1 .. Max_Contacts) of CuBit.Mail.Contact_Record;
   type Visible_Array is array (1 .. Max_Messages) of Natural;

   type Pending_Alert is record
      Ready      : Boolean := False;
      Title      : String (1 .. 64) := [others => ' '];
      Title_Len  : Natural range 0 .. 64 := 0;
      Detail     : String (1 .. 96) := [others => ' '];
      Detail_Len : Natural range 0 .. 96 := 0;
   end record;

   type App_State is record
      Accounts        : Account_Array;
      Account_Count   : Natural range 0 .. Max_Accounts := 0;
      Threads         : Thread_Array;
      Thread_Count    : Natural range 0 .. Max_Messages := 0;
      Contacts        : Contact_Array;
      Contact_Count   : Natural range 0 .. Max_Contacts := 0;

      Active_Mailbox  : Mailbox_Kind := Box_Inbox;
      Active_Mode     : View_Mode := Mode_Mail;
      Selected_Thread : Natural range 0 .. Max_Messages := 0;
      Selected_Link   : Natural range 0 .. CuBit.Mail.Max_Links := 0;
      Selected_Contact : Natural range 0 .. Max_Contacts := 0;
      Show_Source     : Boolean := False;

      --  Search query (supports from:, unread, attachment, phish, or text)
      Search_Text     : String (1 .. 96) := [others => ' '];
      Search_Len      : Natural range 0 .. 96 := 0;
      Visible_IDs     : Visible_Array := [others => 0];
      Visible_Count   : Natural range 0 .. Max_Messages := 0;

      --  Quick reply & compose fields
      Reply_Text      : String (1 .. 256) := [others => ' '];
      Reply_Len       : Natural range 0 .. 256 := 0;
      Compose_To      : String (1 .. 96) := [others => ' '];
      Compose_To_Len  : Natural range 0 .. 96 := 0;
      Compose_Subj    : String (1 .. 128) := [others => ' '];
      Compose_Subj_Len : Natural range 0 .. 128 := 0;
      Compose_Body    : String (1 .. 512) := [others => ' '];
      Compose_Body_Len : Natural range 0 .. 512 := 0;

      --  Toggleable Desktop Notifications (suppressed for Quarantine/Phishing)
      Alerts_Enabled  : Boolean := True;
      Alert_Queue     : Pending_Alert;

      --  One-click Notes To-Do export queue (com.cubit-os.notes.todos)
      Pending_Todo    : String (1 .. 192) := [others => ' '];
      Pending_Todo_Len : Natural range 0 .. 192 := 0;

      --  Last copied URL (Phishing Link Guard) & vault status
      Copied_URL      : String (1 .. CuBit.Mail.Max_URL_Len) := [others => ' '];
      Copied_URL_Len  : Natural range 0 .. CuBit.Mail.Max_URL_Len := 0;
      Vault_Sealed    : Boolean := False;
      Synced_Secs_Ago : Natural := 12;

      Status_Note     : String (1 .. 140) := [others => ' '];
      Status_Len      : Natural range 0 .. 140 := 0;
   end record;

   procedure Initialize (M : out App_State; Seed_Demo : Boolean := False);
   procedure Rebuild_Visible (M : in out App_State);

   function Mailbox_Label (Box : Mailbox_Kind) return String;
   function Mailbox_Count (M : App_State; Box : Mailbox_Kind) return Natural;
   function Unread_Count (M : App_State; Box : Mailbox_Kind) return Natural;
   function Total_Unread (M : App_State) return Natural;

   procedure Select_Mailbox (M : in out App_State; Box : Mailbox_Kind);
   procedure Select_Thread (M : in out App_State; Idx : Positive);
   procedure Step_Thread (M : in out App_State; Delta_Rows : Integer);
   procedure Set_Search (M : in out App_State; Query : String);

   procedure Archive_Selected (M : in out App_State);
   procedure Delete_Selected (M : in out App_State);
   procedure Quarantine_Selected (M : in out App_State);
   procedure Toggle_Source (M : in out App_State);
   procedure Toggle_Alerts (M : in out App_State);
   procedure Set_Alerts (M : in out App_State; Enabled : Boolean);
   procedure Copy_Selected_Link (M : in out App_State);
   procedure Push_Selected_To_Notes (M : in out App_State);
   procedure Accept_Selected_Invite (M : in out App_State);
   procedure Send_Quick_Reply (M : in out App_State; Text : String; Sent : out Boolean);
   procedure Send_Composed
     (M       : in out App_State;
      To_Addr : String;
      Subject : String;
      Body_T  : String;
      Sent    : out Boolean);

   --  Ingest an incoming RFC 5322 email (runs anti-phishing & queues desktop
   --  notification only when Alerts_Enabled and NOT Phishing/Quarantine).
   procedure Ingest_Incoming
     (M         : in out App_State;
      Raw_RFC5322 : String;
      Account   : Positive := 1;
      Added_Idx : out Natural);

   --  Local LLM/ML categorization hook (ML-001): updates category + note locally.
   procedure Apply_Local_Classification
     (M         : in out App_State;
      Thread_Idx : Positive;
      Category  : CuBit.Mail.Triage_Category;
      Note      : String);

   procedure Consume_Pending_Alert (M : in out App_State; Alert : out Pending_Alert);
   procedure Consume_Pending_Todo (M : in out App_State; Text : out String; Len : out Natural);

end Mail_Model;
