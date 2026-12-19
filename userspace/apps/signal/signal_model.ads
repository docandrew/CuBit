------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  State model for CuBit Signal Messenger (signal.app, APP-010.15).
--  Backed by official `signalapp/libsignal` v0.99.4 (PQXDH ML-KEM-1024 +
--  Double Ratchet + 60-digit Safety Numbers + AES-256-GCM local vault)
--  and toggleable CuBit Desktop Notifications.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Signal;

package Signal_Model is
   MAX_CHATS      : constant := 12;
   MAX_MSGS       : constant := 24;
   MAX_NAME_LEN   : constant := 40;
   MAX_PEER_LEN   : constant := 32;
   MAX_TEXT_LEN   : constant := 220;
   MAX_TIME_LEN   : constant := 12;

   type Chat_Filter is (Filter_All, Filter_Groups, Filter_Unread);
   type Drawer_Tab is (Tab_Security, Tab_Link_QR, Tab_About);
   type Disappear_Timer is (Timer_Off, Timer_5m, Timer_1h, Timer_1d, Timer_1w);

   type Message_Item is record
      Active       : Boolean := False;
      Outgoing     : Boolean := False;
      Delivered    : Boolean := True;
      Read_Receipt : Boolean := False;
      PQXDH_Init   : Boolean := False; -- True if PreKeySignalMessage (ML-KEM-1024)
      Cipher_Bytes : Natural := 0;
      Sender       : String (1 .. MAX_NAME_LEN) := [others => ' '];
      Sender_Len   : Natural := 0;
      Time_Str     : String (1 .. MAX_TIME_LEN) := [others => ' '];
      Time_Len     : Natural := 0;
      Body_Text    : String (1 .. MAX_TEXT_LEN) := [others => ' '];
      Body_Len     : Natural := 0;
   end record;

   type Message_Array is array (1 .. MAX_MSGS) of Message_Item;

   type Chat_Thread is record
      Active         : Boolean := False;
      Is_Group       : Boolean := False;
      Muted          : Boolean := False;
      Verified       : Boolean := False;
      PQXDH_Active   : Boolean := False;
      Unread_Count   : Natural := 0;
      Timer          : Disappear_Timer := Timer_Off;
      Avatar_Color   : Interfaces.Unsigned_32 := 16#FF1F_6F8B#;
      Initials       : String (1 .. 2) := "??";
      Name           : String (1 .. MAX_NAME_LEN) := [others => ' '];
      Name_Len       : Natural := 0;
      Peer_ID        : String (1 .. MAX_PEER_LEN) := [others => ' '];
      Peer_Len       : Natural := 0;
      Safety_Digits  : String (1 .. 60) := [others => '0'];
      Last_Time      : String (1 .. MAX_TIME_LEN) := [others => ' '];
      Last_Time_Len  : Natural := 0;
      Msg_Count      : Natural := 0;
      Messages       : Message_Array;
      --  Live peer Signal account for real E2EE PQXDH/Double Ratchet verification
      Peer_Acct      : CuBit.Signal.Account;
   end record;

   type Chat_Array is array (1 .. MAX_CHATS) of Chat_Thread;

   type Pending_Alert is record
      Ready      : Boolean := False;
      Title      : String (1 .. 48) := [others => ' '];
      Title_Len  : Natural := 0;
      Detail     : String (1 .. 96) := [others => ' '];
      Detail_Len : Natural := 0;
   end record;

   type App_State is limited record
      Local_Acct      : CuBit.Signal.Account;
      Local_ID        : String (1 .. MAX_PEER_LEN) := [others => ' '];
      Local_ID_Len    : Natural := 0;
      Link_URI        : String (1 .. 160) := [others => ' '];
      Link_URI_Len    : Natural := 0;
      Link_QR         : CuBit.Signal.QR_Matrix := [others => [others => False]];

      Chats           : Chat_Array;
      Chat_Count      : Natural := 0;
      Selected_Chat   : Positive := 1;
      Filter          : Chat_Filter := Filter_All;
      Search_Query    : String (1 .. 64) := [others => ' '];
      Search_Len      : Natural := 0;

      --  Clean 2-pane default; About/Security/Link QR drawer hidden until toggled!
      Drawer_Open     : Boolean := False;
      Drawer_Active   : Drawer_Tab := Tab_Security;

      --  Toggleable Desktop Notifications (wired to CuBit.UI.App.Post_Notification)
      Desktop_Alerts  : Boolean := True;
      Alerts_Posted   : Natural := 0;
      Last_Alert      : Pending_Alert;

      --  Real AES-256-GCM vault verification & telemetry
      Vault_Sealed    : Boolean := False;
      Vault_Bytes     : Natural := 0;
      Total_Encrypted : Natural := 0;
      Total_Decrypted : Natural := 0;

      Status_Text     : String (1 .. 140) := [others => ' '];
      Status_Len      : Natural := 0;
   end record;

   procedure Initialize (M : in out App_State; Seed_Demo : Boolean := False);
   procedure Shutdown (M : in out App_State);

   procedure Select_Chat (M : in out App_State; Idx : Positive);
   procedure Toggle_Desktop_Alerts (M : in out App_State);
   procedure Set_Desktop_Alerts (M : in out App_State; Enabled : Boolean);
   procedure Toggle_Chat_Mute (M : in out App_State);
   procedure Toggle_About_Drawer (M : in out App_State; Tab : Drawer_Tab := Tab_Security);
   procedure Mark_Active_Verified (M : in out App_State);
   procedure Reset_Active_Session (M : in out App_State);
   procedure Cycle_Disappear_Timer (M : in out App_State);
   procedure Set_Disappear_Timer (M : in out App_State; T : Disappear_Timer);

   --  Encrypts via real libsignal-protocol Double Ratchet / PQXDH & appends to active thread
   procedure Send_Text
     (M    : in out App_State;
      Text : String;
      Ok   : out Boolean);

   --  Encrypts from peer -> decrypts on local libsignal-protocol account;
   --  populates M.Last_Alert if Desktop_Alerts is True and chat is unmuted!
   procedure Receive_Peer_Message
     (M        : in out App_State;
      Chat_Idx : Positive;
      Text     : String;
      Time_S   : String := "18:04";
      Ok       : out Boolean);

   procedure Consume_Pending_Alert
     (M     : in out App_State;
      Alert : out Pending_Alert);

   --  Filters & accessors
   function Matches_Filter (M : App_State; Idx : Positive) return Boolean;
   function Total_Unread (M : App_State) return Natural;
   function Chat_Name (C : Chat_Thread) return String;
   function Chat_Peer_ID (C : Chat_Thread) return String;
   function Chat_Preview (C : Chat_Thread) return String;
   function Msg_Body (Msg : Message_Item) return String;
   function Msg_Time (Msg : Message_Item) return String;
   function Msg_Sender (Msg : Message_Item) return String;
   function Timer_Label (T : Disappear_Timer) return String;
   function Status_Str (M : App_State) return String;
   function Link_URI_Str (M : App_State) return String;
end Signal_Model;
