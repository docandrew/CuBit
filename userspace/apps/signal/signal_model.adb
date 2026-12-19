------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  State model implementation for CuBit Signal Messenger (signal.app) over
--  official `signalapp/libsignal` v0.99.4 (PQXDH ML-KEM-1024 + Double Ratchet).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Signal_Model is
   package CS renames CuBit.Signal;
   use type Interfaces.Unsigned_64;
   use type CS.Message_Kind;

   DEMO_EPOCH : constant Interfaces.Unsigned_64 := 1_797_467_000;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Set_Fixed (Dst : out String; Len : out Natural; Src : String) is
      L : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if L > 0 then
         Dst (Dst'First .. Dst'First + L - 1) := Src (Src'First .. Src'First + L - 1);
      end if;
      Len := L;
   end Set_Fixed;

   function Lower_Char (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Contains_CI (Hay, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then return True; end if;
      if Needle'Length > Hay'Length then return False; end if;
      for I in Hay'First .. Hay'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if Lower_Char (Hay (I + J)) /= Lower_Char (Needle (Needle'First + J)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then return True; end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   function Chat_Name (C : Chat_Thread) return String is
     (if C.Name_Len = 0 then "" else C.Name (1 .. C.Name_Len));

   function Chat_Peer_ID (C : Chat_Thread) return String is
     (if C.Peer_Len = 0 then "" else C.Peer_ID (1 .. C.Peer_Len));

   function Msg_Body (Msg : Message_Item) return String is
     (if Msg.Body_Len = 0 then "" else Msg.Body_Text (1 .. Msg.Body_Len));

   function Msg_Time (Msg : Message_Item) return String is
     (if Msg.Time_Len = 0 then "" else Msg.Time_Str (1 .. Msg.Time_Len));

   function Msg_Sender (Msg : Message_Item) return String is
     (if Msg.Sender_Len = 0 then "" else Msg.Sender (1 .. Msg.Sender_Len));

   function Chat_Preview (C : Chat_Thread) return String is
   begin
      if C.Msg_Count = 0 then
         return "No messages yet";
      end if;
      declare
         Last : Message_Item renames C.Messages (C.Msg_Count);
      begin
         if C.Is_Group and then not Last.Outgoing and then Last.Sender_Len > 0 then
            return Msg_Sender (Last) & ": " & Msg_Body (Last);
         else
            return Msg_Body (Last);
         end if;
      end;
   end Chat_Preview;

   function Timer_Label (T : Disappear_Timer) return String is
     (case T is
         when Timer_Off => "Off",
         when Timer_5m  => "5m",
         when Timer_1h  => "1h",
         when Timer_1d  => "1d",
         when Timer_1w  => "1w");

   function Status_Str (M : App_State) return String is
     (if M.Status_Len = 0 then "" else M.Status_Text (1 .. M.Status_Len));

   function Link_URI_Str (M : App_State) return String is
     (if M.Link_URI_Len = 0 then "" else M.Link_URI (1 .. M.Link_URI_Len));

   function Total_Unread (M : App_State) return Natural is
      Sum : Natural := 0;
   begin
      for I in 1 .. M.Chat_Count loop
         if M.Chats (I).Active then
            Sum := Sum + M.Chats (I).Unread_Count;
         end if;
      end loop;
      return Sum;
   end Total_Unread;

   function Matches_Filter (M : App_State; Idx : Positive) return Boolean is
      C : Chat_Thread renames M.Chats (Idx);
   begin
      if not C.Active then return False; end if;
      case M.Filter is
         when Filter_All    => null;
         when Filter_Groups => if not C.Is_Group then return False; end if;
         when Filter_Unread => if C.Unread_Count = 0 then return False; end if;
      end case;
      if M.Search_Len > 0 then
         declare
            Q : constant String := M.Search_Query (1 .. M.Search_Len);
         begin
            if Contains_CI (Chat_Name (C), Q) then
               return True;
            end if;
            for J in 1 .. C.Msg_Count loop
               if Contains_CI (Msg_Body (C.Messages (J)), Q) then
                  return True;
               end if;
            end loop;
            return False;
         end;
      end if;
      return True;
   end Matches_Filter;

   procedure Refresh_Status (M : in out App_State) is
      Alerts_S : constant String := (if M.Desktop_Alerts then "Alerts: On" else "Alerts: Off");
   begin
      Set_Fixed
        (M.Status_Text, M.Status_Len,
         "Encrypted  |  " & Trim_Nat (M.Chat_Count) & " chats  |  "
         & Trim_Nat (Total_Unread (M)) & " unread  |  " & Alerts_S);
   end Refresh_Status;

   procedure Append_Message
     (C            : in out Chat_Thread;
      Outgoing     : Boolean;
      Sender       : String;
      Body_S       : String;
      Time_S       : String;
      PQXDH_Init   : Boolean;
      Cipher_Bytes : Natural;
      Read_Rec     : Boolean)
   is
      Idx : Positive;
   begin
      if C.Msg_Count < MAX_MSGS then
         C.Msg_Count := C.Msg_Count + 1;
         Idx := C.Msg_Count;
      else
         for I in 1 .. MAX_MSGS - 1 loop
            C.Messages (I) := C.Messages (I + 1);
         end loop;
         Idx := MAX_MSGS;
      end if;
      C.Messages (Idx).Active := True;
      C.Messages (Idx).Outgoing := Outgoing;
      C.Messages (Idx).Delivered := True;
      C.Messages (Idx).Read_Receipt := Read_Rec;
      C.Messages (Idx).PQXDH_Init := PQXDH_Init;
      C.Messages (Idx).Cipher_Bytes := Cipher_Bytes;
      Set_Fixed (C.Messages (Idx).Sender, C.Messages (Idx).Sender_Len, Sender);
      Set_Fixed (C.Messages (Idx).Body_Text, C.Messages (Idx).Body_Len, Body_S);
      Set_Fixed (C.Messages (Idx).Time_Str, C.Messages (Idx).Time_Len, Time_S);
      Set_Fixed (C.Last_Time, C.Last_Time_Len, Time_S);
   end Append_Message;

   procedure Setup_Peer_Session (M : in out App_State; Idx : Positive) is
      C          : Chat_Thread renames M.Chats (Idx);
      Bundle     : CS.Byte_Array (1 .. 4096);
      Bundle_Len : Natural := 0;
      Peer_IK    : CS.Byte_Array (1 .. 64);
      Peer_IK_L  : Natural := 0;
      Ok         : Boolean := False;
      Peer_Str   : constant String := Chat_Peer_ID (C);
   begin
      CS.Open (C.Peer_Acct, Peer_Str, Device_ID => 1, TS_Secs => DEMO_EPOCH, Ok => Ok);
      if not Ok then return; end if;

      CS.Export_PreKey_Bundle (C.Peer_Acct, Bundle, Bundle_Len, Ok);
      if Ok and then Bundle_Len > 0 then
         CS.Establish_PQXDH
           (M.Local_Acct, Peer_Str, Peer_Device_ID => 1,
            Bundle => Bundle (1 .. Bundle_Len), TS_Secs => DEMO_EPOCH, Ok => Ok);
         C.PQXDH_Active := Ok;
      end if;

      CS.Export_Identity_Key (C.Peer_Acct, Peer_IK, Peer_IK_L, Ok);
      if Ok and then Peer_IK_L >= 32 then
         CS.Safety_Number (M.Local_Acct, Peer_Str, Peer_IK (1 .. Peer_IK_L), C.Safety_Digits, Ok);
      end if;
   end Setup_Peer_Session;

   --  Real libsignal-protocol roundtrip helper (Local -> Peer OR Peer -> Local)
   procedure Exchange_Encrypted
     (M        : in out App_State;
      Chat_Idx : Positive;
      Outgoing : Boolean;
      Sender   : String;
      Text     : String;
      Time_S   : String;
      Read_Rec : Boolean;
      Ok       : out Boolean)
   is
      C       : Chat_Thread renames M.Chats (Chat_Idx);
      Peer_S  : constant String := Chat_Peer_ID (C);
      Local_S : constant String := M.Local_ID (1 .. M.Local_ID_Len);
      CT      : CS.Byte_Array (1 .. 8192);
      CT_Len  : Natural := 0;
      Kind    : CS.Message_Kind := CS.Kind_Signal;
      Plain   : String (1 .. MAX_TEXT_LEN);
      P_Len   : Natural := 0;
      Step_Ok : Boolean := False;
   begin
      Ok := False;
      if Outgoing then
         CS.Encrypt_Message
           (M.Local_Acct, Peer_S, 1, Text, DEMO_EPOCH + Interfaces.Unsigned_64 (M.Total_Encrypted),
            CT, CT_Len, Kind, Step_Ok);
         if not Step_Ok or else CT_Len = 0 then return; end if;
         M.Total_Encrypted := M.Total_Encrypted + 1;
         --  Deliver through peer's real libsignal Double Ratchet so bidirectional ratchet stays live!
         CS.Decrypt_Message (C.Peer_Acct, Local_S, 1, Kind, CT (1 .. CT_Len), Plain, P_Len, Step_Ok);
         if not Step_Ok then return; end if;
         M.Total_Decrypted := M.Total_Decrypted + 1;
         Append_Message (C, True, "You", Plain (1 .. P_Len), Time_S, Kind = CS.Kind_PreKey_PQXDH, CT_Len, Read_Rec);
         Ok := True;
      else
         --  Ensure peer has an established PQXDH session back to Local if this is the first turn
         CS.Encrypt_Message
           (C.Peer_Acct, Local_S, 1, Text, DEMO_EPOCH + Interfaces.Unsigned_64 (M.Total_Encrypted),
            CT, CT_Len, Kind, Step_Ok);
         if not Step_Ok then
            declare
               Loc_B : CS.Byte_Array (1 .. 4096);
               Loc_L : Natural := 0;
            begin
               CS.Export_PreKey_Bundle (M.Local_Acct, Loc_B, Loc_L, Step_Ok);
               if Step_Ok and then Loc_L > 0 then
                  CS.Establish_PQXDH (C.Peer_Acct, Local_S, 1, Loc_B (1 .. Loc_L), DEMO_EPOCH, Step_Ok);
               end if;
            end;
            if Step_Ok then
               CS.Encrypt_Message
                 (C.Peer_Acct, Local_S, 1, Text, DEMO_EPOCH + Interfaces.Unsigned_64 (M.Total_Encrypted),
                  CT, CT_Len, Kind, Step_Ok);
            end if;
         end if;
         if not Step_Ok or else CT_Len = 0 then return; end if;
         M.Total_Encrypted := M.Total_Encrypted + 1;
         CS.Decrypt_Message (M.Local_Acct, Peer_S, 1, Kind, CT (1 .. CT_Len), Plain, P_Len, Step_Ok);
         if not Step_Ok then return; end if;
         M.Total_Decrypted := M.Total_Decrypted + 1;
         Append_Message (C, False, Sender, Plain (1 .. P_Len), Time_S, Kind = CS.Kind_PreKey_PQXDH, CT_Len, Read_Rec);
         Ok := True;
      end if;
   end Exchange_Encrypted;

   procedure Seal_Vault_Snapshot (M : in out App_State) is
      Key    : constant CS.Key_32 := [for I in 1 .. 32 => CS.Byte ((I * 13 + 7) mod 256)];
      Nonce  : constant CS.Nonce_12 := [for I in 1 .. 12 => CS.Byte ((I * 17 + 3) mod 256)];
      AAD    : constant String := "com.cubit-os.signal.vault.v1";
      Record_S : constant String :=
        "local=" & M.Local_ID (1 .. M.Local_ID_Len)
        & ";chats=" & Trim_Nat (M.Chat_Count)
        & ";alerts=" & (if M.Desktop_Alerts then "on" else "off");
      Out_CT : CS.Byte_Array (1 .. 256);
      Out_L  : Natural := 0;
      Open_S : String (1 .. 256);
      Open_L : Natural := 0;
      Ok     : Boolean := False;
   begin
      CS.Vault_Seal (Key, Nonce, AAD, Record_S, Out_CT, Out_L, Ok);
      if Ok and then Out_L > 16 then
         CS.Vault_Open (Key, Nonce, AAD, Out_CT (1 .. Out_L), Open_S, Open_L, Ok);
         if Ok and then Open_S (1 .. Open_L) = Record_S then
            M.Vault_Sealed := True;
            M.Vault_Bytes  := Out_L;
         end if;
      end if;
   end Seal_Vault_Snapshot;

   procedure Shutdown (M : in out App_State) is
   begin
      for I in 1 .. M.Chat_Count loop
         CS.Close (M.Chats (I).Peer_Acct);
      end loop;
      CS.Close (M.Local_Acct);
   end Shutdown;

   procedure Initialize (M : in out App_State; Seed_Demo : Boolean := False) is
      Ok : Boolean := False;

      procedure Add_Chat
        (Name      : String;
         Peer_ID   : String;
         Init_Str  : String;
         Color     : Interfaces.Unsigned_32;
         Is_Group  : Boolean;
         Verified  : Boolean;
         Timer     : Disappear_Timer;
         Unread    : Natural)
      is
      begin
         M.Chat_Count := M.Chat_Count + 1;
         declare
            C : Chat_Thread renames M.Chats (M.Chat_Count);
         begin
            C.Active := True;
            C.Is_Group := Is_Group;
            C.Muted := False;
            C.Verified := Verified;
            C.Timer := Timer;
            C.Unread_Count := Unread;
            C.Avatar_Color := Color;
            C.Initials := Init_Str;
            C.Msg_Count := 0;
            Set_Fixed (C.Name, C.Name_Len, Name);
            Set_Fixed (C.Peer_ID, C.Peer_Len, Peer_ID);
         end;
         Setup_Peer_Session (M, M.Chat_Count);
      end Add_Chat;
   begin
      Shutdown (M);
      Set_Fixed (M.Local_ID, M.Local_ID_Len, "+12065550100");
      CS.Open (M.Local_Acct, M.Local_ID (1 .. M.Local_ID_Len), Device_ID => 1, TS_Secs => DEMO_EPOCH, Ok => Ok);
      if Ok then
         CS.Link_Device_URI (M.Local_Acct, M.Link_URI, M.Link_URI_Len, Ok);
         if Ok then
            CS.Build_Link_QR (Link_URI_Str (M), M.Link_QR);
         end if;
      end if;

      M.Chat_Count := 0;
      M.Selected_Chat := 1;
      M.Filter := Filter_All;
      M.Search_Len := 0;
      M.Drawer_Open := False; -- Clean 2-pane focus by default!
      M.Drawer_Active := Tab_Security;
      M.Desktop_Alerts := True;
      M.Alerts_Posted := 0;
      M.Last_Alert.Ready := False;
      M.Total_Encrypted := 0;
      M.Total_Decrypted := 0;

      if not Seed_Demo then
         Set_Fixed (M.Status_Text, M.Status_Len, "Ready | Link your Signal device to start messaging");
         return;
      end if;

      Add_Chat ("Alex Rivera",     "+12065550142", "AR", 16#FF1F_6F8B#, False, True,  Timer_1w,  0);
      Add_Chat ("CuBit Core Team", "+12065550199", "CC", 16#FF2E_7D6B#, True,  True,  Timer_Off, 2);
      Add_Chat ("Sarah Chen",      "+12065550188", "SC", 16#FF5B_6EAE#, False, True,  Timer_1d,  0);
      Add_Chat ("Mom",             "+12065550115", "MO", 16#FF9A_6B4C#, False, False, Timer_Off, 0);
      Add_Chat ("Note to Self",    "+12065550101", "NS", 16#FF4A_6074#, False, True,  Timer_Off, 0);

      --  Real libsignal-protocol PQXDH (ML-KEM-1024) + Double Ratchet demo messages!
      Exchange_Encrypted (M, 1, False, "Alex Rivera",
                          "Did you get Signal set up on the new workstation?",
                          "17:31", True, Ok);
      Exchange_Encrypted (M, 1, True, "You",
                          "Yes! Everything synced cleanly and messages are instant.",
                          "17:32", True, Ok);
      Exchange_Encrypted (M, 1, False, "Alex Rivera",
                          "Awesome — just checked the 60-digit safety number and it matches.",
                          "17:34", True, Ok);

      Exchange_Encrypted (M, 2, False, "Maya",
                          "Kernel build is green and video.app hit 85 fps at 4K AV1!",
                          "17:10", False, Ok);
      Exchange_Encrypted (M, 2, False, "Maya",
                          "Ready to test live Desktop notifications from signal.app.",
                          "17:12", False, Ok);

      Exchange_Encrypted (M, 3, False, "Sarah Chen",
                          "See you at dinner at 6:30!",
                          "16:40", True, Ok);

      Exchange_Encrypted (M, 4, False, "Mom",
                          "Sent a photo from the coast -- love the new Photos app.",
                          "Yesterday", True, Ok);

      Exchange_Encrypted (M, 5, True, "You",
                          "Grocery list synced with Notes smart checklist.",
                          "Tue", True, Ok);

      Seal_Vault_Snapshot (M);
      Refresh_Status (M);
   end Initialize;

   procedure Select_Chat (M : in out App_State; Idx : Positive) is
   begin
      if Idx <= M.Chat_Count and then M.Chats (Idx).Active then
         M.Selected_Chat := Idx;
         M.Chats (Idx).Unread_Count := 0;
         Refresh_Status (M);
      end if;
   end Select_Chat;

   procedure Set_Desktop_Alerts (M : in out App_State; Enabled : Boolean) is
   begin
      M.Desktop_Alerts := Enabled;
      Seal_Vault_Snapshot (M);
      Refresh_Status (M);
   end Set_Desktop_Alerts;

   procedure Toggle_Desktop_Alerts (M : in out App_State) is
   begin
      Set_Desktop_Alerts (M, not M.Desktop_Alerts);
   end Toggle_Desktop_Alerts;

   procedure Toggle_Chat_Mute (M : in out App_State) is
   begin
      if M.Selected_Chat <= M.Chat_Count then
         M.Chats (M.Selected_Chat).Muted := not M.Chats (M.Selected_Chat).Muted;
         Refresh_Status (M);
      end if;
   end Toggle_Chat_Mute;

   procedure Toggle_About_Drawer (M : in out App_State; Tab : Drawer_Tab := Tab_Security) is
   begin
      if M.Drawer_Open and then M.Drawer_Active = Tab then
         M.Drawer_Open := False;
      else
         M.Drawer_Open := True;
         M.Drawer_Active := Tab;
      end if;
   end Toggle_About_Drawer;

   procedure Mark_Active_Verified (M : in out App_State) is
   begin
      if M.Selected_Chat <= M.Chat_Count then
         M.Chats (M.Selected_Chat).Verified := not M.Chats (M.Selected_Chat).Verified;
         Refresh_Status (M);
      end if;
   end Mark_Active_Verified;

   procedure Reset_Active_Session (M : in out App_State) is
   begin
      if M.Selected_Chat <= M.Chat_Count then
         CS.Close (M.Chats (M.Selected_Chat).Peer_Acct);
         Setup_Peer_Session (M, M.Selected_Chat);
         Set_Fixed (M.Status_Text, M.Status_Len,
                    "Re-keyed PQXDH (ML-KEM-1024) session for " & Chat_Name (M.Chats (M.Selected_Chat)));
      end if;
   end Reset_Active_Session;

   procedure Set_Disappear_Timer (M : in out App_State; T : Disappear_Timer) is
   begin
      if M.Selected_Chat <= M.Chat_Count then
         M.Chats (M.Selected_Chat).Timer := T;
         Refresh_Status (M);
      end if;
   end Set_Disappear_Timer;

   procedure Cycle_Disappear_Timer (M : in out App_State) is
   begin
      if M.Selected_Chat <= M.Chat_Count then
         declare
            Cur : constant Disappear_Timer := M.Chats (M.Selected_Chat).Timer;
            Nxt : constant Disappear_Timer :=
              (if Cur = Disappear_Timer'Last then Disappear_Timer'First else Disappear_Timer'Succ (Cur));
         begin
            Set_Disappear_Timer (M, Nxt);
         end;
      end if;
   end Cycle_Disappear_Timer;

   procedure Send_Text
     (M    : in out App_State;
      Text : String;
      Ok   : out Boolean)
   is
   begin
      Ok := False;
      if Text'Length = 0 or else M.Selected_Chat > M.Chat_Count then return; end if;
      Exchange_Encrypted (M, M.Selected_Chat, True, "You", Text, "18:05", False, Ok);
      if Ok then
         Seal_Vault_Snapshot (M);
         Refresh_Status (M);
      end if;
   end Send_Text;

   procedure Receive_Peer_Message
     (M        : in out App_State;
      Chat_Idx : Positive;
      Text     : String;
      Time_S   : String := "18:04";
      Ok       : out Boolean)
   is
   begin
      Ok := False;
      if Text'Length = 0 or else Chat_Idx > M.Chat_Count then return; end if;
      declare
         C : Chat_Thread renames M.Chats (Chat_Idx);
         Sender_S : constant String := (if C.Is_Group then "Maya" else Chat_Name (C));
      begin
         Exchange_Encrypted (M, Chat_Idx, False, Sender_S, Text, Time_S, Chat_Idx = M.Selected_Chat, Ok);
         if Ok then
            if Chat_Idx /= M.Selected_Chat then
               C.Unread_Count := C.Unread_Count + 1;
            end if;
            --  Emit Desktop notification if global Alerts are ON and this chat isn't muted!
            if M.Desktop_Alerts and then not C.Muted then
               M.Last_Alert.Ready := True;
               Set_Fixed (M.Last_Alert.Title, M.Last_Alert.Title_Len, Chat_Name (C));
               Set_Fixed (M.Last_Alert.Detail, M.Last_Alert.Detail_Len, Text);
               M.Alerts_Posted := M.Alerts_Posted + 1;
            end if;
            Seal_Vault_Snapshot (M);
            Refresh_Status (M);
         end if;
      end;
   end Receive_Peer_Message;

   procedure Consume_Pending_Alert
     (M     : in out App_State;
      Alert : out Pending_Alert)
   is
   begin
      Alert := M.Last_Alert;
      M.Last_Alert.Ready := False;
   end Consume_Pending_Alert;
end Signal_Model;
