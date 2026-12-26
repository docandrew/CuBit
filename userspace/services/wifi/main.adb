------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  wifi.svc: the Wi-Fi connection manager and supplicant (NET-WIFI-001
--  W3/W4, docs/wifi.md "Process structure"). A Wi-Fi driver (rtw89.drv)
--  attaches to it (CuBit.Wifi_Driver); a controller holding the "wifi"
--  endpoint (the console) joins, leaves, asks the status and stores a
--  passphrase (CuBit.Wifi_Control).
--
--  @description
--  Split by authority: passphrases live encrypted in secrets.svc (Tier_System,
--  wifi/*); wifi.svc derives PMKs, KCKs and KEKs and scrubs all passphrase/PMK
--  buffers immediately with CuBit.Secure_Zero; the driver gets only temporal
--  keys installed into hardware. The join itself is Wifi_Station (no I/O); this is its shell:
--  the driver's grant (frames both ways and its scan block), its parked
--  Command_Wait (answered with the next queued command), the controller's
--  calls, and the clock for the join's deadlines.
--
--  The IPC graph stays a DAG: wifi.svc never calls or submits to the
--  driver or the controller; it only answers.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with System.Machine_Code;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Foundation;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with CuBit.Kernel_ABI;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with Memory_Object_ABI;
with CuBit.Log;
with CuBit.Hardware_Random;
with CuBit.Monotonic;
with CuBit.Net_Link;
with CuBit.Secure_Zero;
with CuBit.Wifi_Driver;
with CuBit.Wifi_Control;
with CuBit.Wifi_Scan;
with CuBit.Wifi_Report;
with Wifi_Secrets_Client;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA384;
with Domain_Identities;
with Service_Handoff_ABI;
with Wifi_Handoff_ABI;
with WiFi_Crypto.Legacy_WPA2;
with Wifi_MLME;
with IEEE80211_Data;
with Wifi_EAPOL;
with Wifi_Handshake;
with Wifi_Station;
with Wifi_Failover;
with Startup;

procedure Main is
   package NL renames CuBit.Net_Link;
   package D renames CuBit.Wifi_Driver;
   package C renames CuBit.Wifi_Control;
   package WS renames CuBit.Wifi_Scan;
   package WR renames CuBit.Wifi_Report;
   package ST renames Wifi_Station;
   package WF renames Wifi_Failover;
   package SHA renames Service_Handoff_ABI;
   package WHA renames Wifi_Handoff_ABI;
   package M renames Wifi_MLME;
   package H renames Wifi_Handshake;
   package E renames Wifi_EAPOL;
   package W2 renames WiFi_Crypto.Legacy_WPA2;
   package Ring renames CuBit.Wifi_Driver.Rings;
   package WSC renames Wifi_Secrets_Client;
   use type System.Address;
   use type NL.Hardware_Address;
   use type D.Frame_Kind;
   use type C.State;
   use type ST.Security;
   use type ST.Mgmt_Note;
   use type M.Failure;
   use type ST.Output_Kind;
   use type WF.Next_Action;
   use type WSC.Secret_Outcome;

   REPLY_OK  : constant Unsigned_32 := CuBit.Kernel_ABI.Reply_OK;
   REPLY_ERR : constant Unsigned_32 := CuBit.Kernel_ABI.Reply_Error;
   The_Handle : constant D.Handle := 1;

   --  The limits joins run under (docs/wifi.md "MLME state machine"):
   --  rtw89/mac80211-like retry budgets, spelled out here, not defaults.
   Join_Limits : constant M.Limits :=
     (Frame_Timeout => 200, Frame_Attempts => 3, Handshake_Timeout => 3_000);
   Beacon_Timeout : constant M.Milliseconds := 2_000;
   Keepalive_Interval_Ms : constant M.Milliseconds := 25_000;

   procedure Say (Text : String; Warn : Boolean := False) is
   begin
      if Warn then
         CuBit.Log.Warning (Text);
      else
         CuBit.Log.Info (Text);
      end if;
   end Say;

   function Image (V : Unsigned_64) return String is
      S : constant String := Unsigned_64'Image (V);
   begin
      return S (S'First + 1 .. S'Last);
   end Image;

   Hex_Digits : constant String := "0123456789abcdef";

   function Hex16 (V : Unsigned_16) return String is
     [for I in 1 .. 4 => Hex_Digits (Natural (Shift_Right (V, 4 * (4 - I)) and 16#F#) + 1)];

   function BSSID_Text (A : NL.Hardware_Address) return String is
      R : String (1 .. 17) := "00:00:00:00:00:00";
   begin
      for I in 0 .. 5 loop
         R (I * 3 + 1) := Hex_Digits (Natural (Shift_Right (A (I), 4)) + 1);
         R (I * 3 + 2) := Hex_Digits (Natural (A (I) and 16#0F#) + 1);
      end loop;
      return R;
   end BSSID_Text;

   function IEEE80211_Status_Text (Code : Unsigned_16) return String is
     (case Code is
        when 0  => "success",
        when 1  => "unspecified",
        when 10 => "capabilities unsupported",
        when 12 => "association denied",
        when 13 => "auth algorithm unsupported",
        when 14 => "auth sequence out of order",
        when 15 => "challenge failure",
        when 16 => "auth timeout",
        when 17 => "AP busy / max stations",
        when 18 => "basic rates unsupported",
        when 40 => "invalid IE",
        when 41 => "invalid group cipher",
        when 42 => "invalid pairwise cipher",
        when 43 => "invalid AKMP",
        when others => "status");

   function IEEE80211_Reason_Text (Code : Unsigned_16) return String is
     (case Code is
        when 1  => "unspecified",
        when 2  => "prev auth no longer valid",
        when 3  => "station leaving",
        when 4  => "inactivity",
        when 5  => "AP busy",
        when 6  => "class 2 frame from nonauth STA",
        when 7  => "class 3 frame from nonassoc STA",
        when 15 => "4-way handshake timeout",
        when 16 => "group key handshake timeout",
        when 23 => "802.1X auth failed",
        when 34 => "disassoc low ack / QoS",
        when others => "reason");

   function Mgmt_Detail (Cts : ST.Statistics) return String is
     (case Cts.Last_Mgmt is
        when ST.None => "",
        when ST.Auth_Refused =>
          " 802.11-auth-status=" & Image (Unsigned_64 (Cts.Last_Status))
          & " (" & IEEE80211_Status_Text (Cts.Last_Status) & ")",
        when ST.Assoc_Refused =>
          " 802.11-assoc-status=" & Image (Unsigned_64 (Cts.Last_Status))
          & " (" & IEEE80211_Status_Text (Cts.Last_Status) & ")",
        when ST.Deauthenticated =>
          " 802.11-deauth-reason=" & Image (Unsigned_64 (Cts.Last_Status))
          & " (" & IEEE80211_Reason_Text (Cts.Last_Status) & ")",
        when ST.Disassociated =>
          " 802.11-disassoc-reason=" & Image (Unsigned_64 (Cts.Last_Status))
          & " (" & IEEE80211_Reason_Text (Cts.Last_Status) & ")",
        when ST.RSN_Refused => " rsn-policy-refused");

   function Note_Text (N : ST.EAPOL_Note) return String is
     (case N is
        when ST.None => "none",
        when ST.Not_Expected => "ignored (no handshake under way)",
        when ST.Sent_Message_2 => "message 1 accepted, message 2 sent",
        when ST.Sent_Message_4 => "message 3 accepted, message 4 sent, keys installed",
        when ST.Sent_Group_2 => "group message 1 accepted, group message 2 sent",
        when ST.Ignored => "ignored (not for this state)",
        when ST.Replay_Refused => "refused: replay counter not newer",
        when ST.MIC_Failed => "refused: MIC check failed (wrong passphrase?)",
        when ST.Nonce_Changed => "refused: ANonce changed",
        when ST.RSN_Mismatch => "refused: RSN element differs from the beacon's",
        when ST.Key_Data_Refused => "refused: key data did not unwrap",
        when ST.Malformed => "refused: malformed EAPOL-Key",
        when ST.Group_Cipher_Refused => "refused: group cipher not CCMP");

   function SSID_Text (S : C.SSID) return String is
      R : String (1 .. S.Length);
   begin
      for I in 1 .. S.Length loop
         R (I) := (if S.Octets (I) in 32 .. 126 then Character'Val (S.Octets (I)) else '?');
      end loop;
      return R;
   end SSID_Text;

   ---------------------------------------------------------------------------
   --  The driver
   ---------------------------------------------------------------------------
   Driver_PID : Process_ID := No_Process;
   Driver_Waker : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;
   Grant_Base : System.Address := System.Null_Address;
   Radio_Buf  : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Own_Address : NL.Hardware_Address := NL.No_Address;
   Receiving  : Ring.Consumer := Ring.New_Consumer;
   Sending    : Ring.Producer := Ring.New_Producer;

   --  Commands for the driver, oldest first (each taken by Command_Wait).
   Queue_Capacity : constant := 16;
   type Command_Queue is array (1 .. Queue_Capacity) of ST.Output;
   Queue : Command_Queue;
   Queued : Natural range 0 .. Queue_Capacity := 0;
   --  Frames were put in the transmit ring since the last answer.
   Frames_Waiting : Boolean := False;

   function Word_At (Offset : Natural) return System.Address is
     (Grant_Base + Storage_Offset (Offset));

   procedure Fence is
   begin
      System.Machine_Code.Asm ("mfence", Clobber => "memory", Volatile => True);
   end Fence;

   function Load32 (Offset : Natural) return Unsigned_32 is
      Cell : Unsigned_32 with Volatile, Import, Address => Word_At (Offset);
   begin
      return Cell;
   end Load32;

   procedure Store32 (Offset : Natural; Value : Unsigned_32) is
      Cell : Unsigned_32 with Volatile, Import, Address => Word_At (Offset);
   begin
      Cell := Value;
   end Store32;

   --  Put a frame in the transmit ring.
   procedure Send_Frame (Kind : D.Frame_Kind; Frame : ST.Frame_Buffer; Length : Natural) is
      OK : Boolean;
   begin
      if Grant_Base = System.Null_Address or else Length not in 1 .. D.Maximum_Frame then
         return;
      end if;
      Ring.Accept_Consumed (Sending, Ring.Index (Load32 (D.Transmit_Header_At + D.Consumed_At)), OK);
      if not OK or else Ring.Space (Sending) = 0 then
         Say ("wifi: transmit ring full, frame dropped", Warn => True);
         return;
      end if;
      declare
         Slot_At : constant Natural := D.Transmit_Slots_At + Ring.Next_Slot (Sending) * D.Slot_Bytes;
         Bytes : array (0 .. D.Slot_Bytes - 1) of Unsigned_8 with Import, Volatile, Address => Word_At (Slot_At);
      begin
         for I in 0 .. Length - 1 loop
            Bytes (D.Frame_At + I) := Frame (I);
         end loop;
         Store32 (Slot_At + D.Length_At, Unsigned_32 (Length));
         Store32 (Slot_At + D.Kind_At, Unsigned_32 (D.Frame_Kind'Enum_Rep (Kind)));
      end;
      Ring.Commit (Sending);
      Fence;
      Store32 (D.Transmit_Header_At + D.Produced_At, Unsigned_32 (Sending.Produced));
      Frames_Waiting := True;
   end Send_Frame;

   procedure Enqueue (O : ST.Output) is
   begin
      if Queued = Queue_Capacity then
         Say ("wifi: driver command queue full", Warn => True);
         return;
      end if;
      Queued := Queued + 1;
      Queue (Queued) := O;
   end Enqueue;

   procedure Wake_Driver is
      Ignore : Unsigned_64;
   begin
      if CuBit.Handles.Notifications.Valid (Driver_Waker) then
         Ignore := CuBit.Handles.Notifications.Wake (Driver_Waker);
      end if;
   end Wake_Driver;

   --  Reply immediately to Command_Wait with the next command, Transmit, or
   --  REPLY_OK (length=0) when nothing is queued.
   procedure Reply_Next_Command (To : Process_ID) is
      Msg : Message := NULL_MESSAGE;
      Ignore : Unsigned_64;
   begin
      if Queued > 0 then
         declare
            O : constant ST.Output := Queue (1);
         begin
            Queue (1 .. Queued - 1) := Queue (2 .. Queued);
            Queued := Queued - 1;
            case O.Kind is
               when ST.Do_Join =>
                  declare
                     W : constant D.Words2 := D.Encode (O.Join);
                  begin
                     Msg.tag := (label => D.Label (D.Join), length => 2, protocol => 0, ipc => <>, reserved => 0);
                     Msg.words := [W (0), W (1), 0, 0];
                  end;
               when ST.Do_Associated =>
                  Msg.tag := (label => D.Label (D.Associated), length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Msg.words := [D.Associated_Word (O.AID, O.Interval), 0, 0, 0];
               when ST.Do_Install_Key =>
                  declare
                     W : constant D.Words4 := D.Encode (O.Key);
                  begin
                     Msg.tag := (label => D.Label (D.Install_Key), length => 4, protocol => 0, ipc => <>,
                                 reserved => 0);
                     Msg.words := [W (0), W (1), W (2), W (3)];
                  end;
               when ST.Do_Port =>
                  Msg.tag := (label => D.Label (D.Port), length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Msg.words := [Unsigned_64 (D.Port_State'Enum_Rep (O.Port)), 0, 0, 0];
               when ST.Do_Leave =>
                  Msg.tag := (label => D.Label (D.Leave), length => 0, protocol => 0, ipc => <>, reserved => 0);
               when ST.Send_Management | ST.Send_EAPOL =>
                  Msg.tag := (label => REPLY_OK, length => 0, protocol => 0, ipc => <>, reserved => 0);
            end case;
         end;
      elsif Frames_Waiting then
         Msg.tag := (label => D.Label (D.Transmit), length => 0, protocol => 0, ipc => <>, reserved => 0);
      else
         Msg.tag := (label => REPLY_OK, length => 0, protocol => 0, ipc => <>, reserved => 0);
      end if;
      Frames_Waiting := False;
      Ignore := reply (To, Msg);
   end Reply_Next_Command;

   ---------------------------------------------------------------------------
   --  The station
   ---------------------------------------------------------------------------
   Station : ST.Station;
   Joined_SSID : C.SSID;
   Failover : WF.Policy := WF.Initial;
   Reached_Handshake : Boolean := False;
   Keepalive_Due : M.Milliseconds := 0;
   Last_Driver_Check : M.Milliseconds := 0;

   --  Stateful live hot-swap handoff (Service_Handoff_ABI / Wifi_Handoff_ABI).
   Handoff_Phase : SHA.Handoff_Phase := SHA.Phase_Running;
   Handoff_Gen   : Unsigned_64 := 0;
   Handoff_Cap   : CuBit.Handles.Memory_Objects.Memory :=
     CuBit.Handles.Memory_Objects.No_Memory;
   Handoff_Exit  : Boolean := False;

   procedure Send_Null_Keepalive (BSSID : NL.Hardware_Address) is
      package DT renames IEEE80211_Data;
      Null_Frame : DT.Octets (0 .. DT.Header_Bytes - 1);
      Length : Natural;
      Buf : ST.Frame_Buffer := [others => 0];
   begin
      if Driver_PID = No_Process or else Grant_Base = System.Null_Address then
         return;
      end if;
      DT.Build_Null_Data
        (BSSID => [for I in DT.Address'Range => BSSID (I)],
         Own   => [for I in DT.Address'Range => Own_Address (I)],
         Frame => Null_Frame, Length => Length);
      for I in 0 .. Length - 1 loop
         Buf (I) := Null_Frame (I);
      end loop;
      Send_Frame (D.Management, Buf, Length);
      Wake_Driver;
   end Send_Null_Keepalive;

   function Effective_State return C.State is
     (if Driver_PID = No_Process then C.No_Radio
      elsif ST.State_Of (Station) = C.Idle and then Failover.Active then C.Joining
      else ST.State_Of (Station));

   procedure Perform (L : ST.Outputs) is
   begin
      for I in 1 .. L.Count loop
         case L.Items (I).Kind is
            when ST.Send_Management => Send_Frame (D.Management, L.Items (I).Frame, L.Items (I).Length);
            when ST.Send_EAPOL      => Send_Frame (D.EAPOL, L.Items (I).Frame, L.Items (I).Length);
            when others             => Enqueue (L.Items (I));
         end case;
      end loop;
      if L.Count > 0 then
         Wake_Driver;
      end if;
   end Perform;

   function Now return M.Milliseconds is (CuBit.Monotonic.Milliseconds);

   --  The driver's scan block, read under its seqlock.
   procedure Read_Scan (Result : out WS.Scan_Result; Valid : out Boolean) is
      Block : WS.Block;
      Before, After : Unsigned_32;
   begin
      Valid := False;
      Result := (others => <>);
      if Grant_Base = System.Null_Address then
         return;
      end if;
      for Attempt in 1 .. 4 loop
         Before := Load32 (D.Scan_At + WS.Generation_Word * WS.Word_Bytes);
         Fence;
         for W in WS.Block_Word_Index loop
            Block (W) := Load32 (D.Scan_At + W * WS.Word_Bytes);
         end loop;
         Fence;
         After := Load32 (D.Scan_At + WS.Generation_Word * WS.Word_Bytes);
         if Before = After and then Before mod 2 = 0 and then Before /= 0 then
            declare
               R : constant WS.Decoded_Result := WS.Decode (Block);
            begin
               if R.Valid then
                  Result := R.Item;
                  Valid := True;
               end if;
               return;
            end;
         end if;
      end loop;
   end Read_Scan;

   --  The passphrase for SSID, fetched from secrets.svc, turned into the PMK,
   --  then immediately scrubbed with CuBit.Secure_Zero.
   procedure Make_PMK (S : C.SSID; PMK : out H.PMK_Value; Found : out Boolean) is
      Pass_Buf : String (1 .. C.Passphrase_Length'Last) := [others => ' '];
      Pass_Len : Natural := 0;
      Outcome  : WSC.Secret_Outcome;
   begin
      PMK := [others => 0];
      Found := False;
      WSC.Read_Passphrase (S, Pass_Buf, Pass_Len, Outcome);
      if Outcome /= WSC.Done or else Pass_Len not in C.Passphrase_Length then
         CuBit.Secure_Zero.Wipe_String (Pass_Buf);
         return;
      end if;
      declare
         Pass : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Pass_Len) - 1);
         Name : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (S.Length) - 1);
         Key  : W2.PMK;
      begin
         for I in Pass'Range loop
            Pass (I) := Character'Pos (Pass_Buf (1 + Natural (I)));
         end loop;
         CuBit.Secure_Zero.Wipe_String (Pass_Buf);
         for I in Name'Range loop
            Name (I) := SPARKNaCl.Byte (S.Octets (Natural (I) + 1));
         end loop;
         W2.Passphrase_To_PMK (Key, Pass, Name);
         for I in PMK'Range loop
            PMK (I) := Unsigned_8 (Key (SPARKNaCl.N32 (I)));
         end loop;
         SPARKNaCl.Sanitize (Key);
         SPARKNaCl.Sanitize (Pass);
         Found := True;
      end;
   end Make_PMK;

   procedure Join_Candidate (S : C.SSID; Why : out C.Refusal; Started : out Boolean) is
      Scan : WS.Scan_Result;
      Valid : Boolean;
      Found_Cand, Was_Penalized : Boolean := False;
      Best : Natural := 0;
      PMK : H.PMK_Value := [others => 0];
      Nonce_Bytes : CuBit.Hardware_Random.Byte_Array (1 .. E.Nonce_Bytes);
      S_Nonce : E.Nonce := [others => 0];
      Kind : ST.Security;
      L : ST.Outputs;
      Accepted, Found, Random_OK : Boolean;
   begin
      Started := False;
      Why := C.No_Radio;
      if Driver_PID = No_Process then
         return;
      end if;
      Read_Scan (Scan, Valid);
      Why := C.Not_Found;
      if not Valid then
         return;
      end if;
      WF.Select_Candidate (Failover, Scan, S, Now, Found_Cand, Best, Was_Penalized);
      if not Found_Cand then
         return;
      end if;
      if Scan.Entries (Best).RSN then
         Kind := ST.WPA2_PSK;
      elsif WS.Privacy (Scan.Entries (Best)) then
         Why := C.Not_Joinable;   --  WEP or WPA1: never
         return;
      else
         Kind := ST.Open;
      end if;
      if Kind = ST.WPA2_PSK then
         Make_PMK (S, PMK, Found);
         if not Found then
            CuBit.Secure_Zero.Wipe_Span (PMK'Address, PMK'Length);
            Why := C.No_Passphrase;
            return;
         end if;
         CuBit.Hardware_Random.Fill (Nonce_Bytes, Random_OK);
         if not Random_OK then
            CuBit.Secure_Zero.Wipe_Span (PMK'Address, PMK'Length);
            CuBit.Secure_Zero.Wipe_Span (Nonce_Bytes'Address, Nonce_Bytes'Length);
            Why := C.Not_Joinable;
            return;
         end if;
         S_Nonce := [for I in E.Nonce'Range => Nonce_Bytes (I + 1)];
         CuBit.Secure_Zero.Wipe_Span (Nonce_Bytes'Address, Nonce_Bytes'Length);
      end if;
      ST.Join (Station, Scan.Entries (Best), Kind, PMK, S_Nonce, Now, L, Accepted);
      CuBit.Secure_Zero.Wipe_Span (PMK'Address, PMK'Length);
      CuBit.Secure_Zero.Wipe_Span (S_Nonce'Address, S_Nonce'Length);
      if not Accepted then
         Why := C.Busy;
         return;
      end if;
      Joined_SSID := S;
      Reached_Handshake := False;
      Started := True;
      Say ("wifi: joining """ & SSID_Text (S) & """ bssid="
           & BSSID_Text (Scan.Entries (Best).BSSID) & " channel "
           & Image (Unsigned_64 (Scan.Entries (Best).Channel))
           & (if Kind = ST.WPA2_PSK then " wpa2-psk" else " open")
           & " (attempt " & Image (Unsigned_64 (Failover.Attempts)) & "/"
           & Image (Unsigned_64 (WF.Max_Attempts))
           & (if Was_Penalized then ", retry" else "") & ")");
      Perform (L);
   end Join_Candidate;

   procedure Join (S : C.SSID; Why : out C.Refusal; Started : out Boolean) is
   begin
      WF.Begin_Join (Failover, S);
      Join_Candidate (S, Why, Started);
      if not Started then
         WF.Cancel (Failover);
      end if;
   end Join;

   procedure Handle_Failover is
      Cur_State : constant C.State :=
        (if Driver_PID = No_Process then C.No_Radio else ST.State_Of (Station));
      Scan : WS.Scan_Result;
      Valid : Boolean;
      Has_Fresh : Boolean := False;
      Action : WF.Next_Action;
      Why : C.Refusal;
      Started : Boolean;
      T : constant WS.BSS_Entry := ST.Target_Of (Station);
      Now_Ms : constant M.Milliseconds := Now;

      function Scan_Has_Fresh return Boolean is
      begin
         Read_Scan (Scan, Valid);
         if Valid and then WS.Normal (Scan) then
            for I in 1 .. Scan.Summary.Count loop
               if WF.Matches (Scan.Entries (I), Failover.Target)
                 and then Scan.Entries (I).BSSID /= T.BSSID
                 and then not WF.Is_Penalized (Failover, Scan.Entries (I).BSSID, Now_Ms)
               then
                  return True;
               end if;
            end loop;
         end if;
         return False;
      end Scan_Has_Fresh;

      procedure Handle_Unstarted (Reason : C.Refusal) is
         use type C.Refusal;
      begin
         if Failover.Desired and then Failover.Was_Connected
           and then Reason not in C.No_Passphrase | C.Not_Joinable
         then
            WF.Schedule_Reconnect_Backoff (Failover, Now_Ms);
            Say ("wifi: """ & SSID_Text (Failover.Target)
                 & """ unavailable (" & C.Refusal'Image (Reason)
                 & "), retrying in "
                 & Image (Failover.Backoff_Until - Now_Ms) & " ms");
         else
            WF.Cancel (Failover);
         end if;
      end Handle_Unstarted;
   begin
      if Cur_State = C.No_Radio then
         Keepalive_Due := 0;
         return;
      end if;
      if Cur_State = C.Handshaking then
         Reached_Handshake := True;
      elsif Cur_State = C.Connected then
         WF.Note_Connected (Failover);
         if Keepalive_Due = 0 then
            Keepalive_Due := Now_Ms + Keepalive_Interval_Ms;
         elsif Now_Ms >= Keepalive_Due then
            Send_Null_Keepalive (T.BSSID);
            Keepalive_Due := Now_Ms + Keepalive_Interval_Ms;
         end if;
         return;
      end if;

      Keepalive_Due := 0;

      --  A scheduled backoff timer elapsed: attempt the next candidate now.
      if Cur_State = C.Idle and then WF.Backoff_Ready (Failover, Now_Ms) then
         WF.Clear_Backoff (Failover);
         Join_Candidate (Failover.Target, Why, Started);
         if not Started then
            Handle_Unstarted (Why);
         end if;
         return;
      end if;

      --  A previously-connected network dropped unexpectedly (for example AP
      --  inactivity/QoS disassociation or AP reboot): honor user intent and
      --  automatically reconnect until the user leaves, forgets, or switches.
      if Cur_State = C.Idle and then not Failover.Active
        and then Failover.Desired and then Failover.Was_Connected
        and then ST.Last_Failure (Station) not in M.None | M.Left
      then
         Say ("wifi: connection lost on bssid=" & BSSID_Text (T.BSSID)
              & " ch=" & Image (Unsigned_64 (T.Channel))
              & " failure=" & M.Failure'Image (ST.Last_Failure (Station))
              & Mgmt_Detail (ST.Counts (Station))
              & "; reconnecting to """ & SSID_Text (Failover.Target) & """",
              Warn => True);
         Has_Fresh := Scan_Has_Fresh;
         WF.Note_Disconnected
           (Failover, T.BSSID, ST.Last_Failure (Station), Has_Fresh, Now_Ms, Action);
         case Action is
            when WF.Retry_Now =>
               Join_Candidate (Failover.Target, Why, Started);
               if not Started then
                  Handle_Unstarted (Why);
               end if;
            when WF.Wait_Backoff =>
               Say ("wifi: reconnecting to """ & SSID_Text (Failover.Target)
                    & """ in " & Image (Failover.Backoff_Until - Now_Ms) & " ms");
            when WF.Give_Up =>
               null;
         end case;
         return;
      end if;

      --  A join attempt ended in failure while failover is active.
      if Cur_State = C.Idle and then Failover.Active and then Failover.Backoff_Until = 0
        and then ST.Last_Failure (Station) /= M.None
      then
         Say ("wifi: attempt failed on bssid=" & BSSID_Text (T.BSSID)
              & " ch=" & Image (Unsigned_64 (T.Channel))
              & " failure=" & M.Failure'Image (ST.Last_Failure (Station))
              & Mgmt_Detail (ST.Counts (Station)),
              Warn => True);
         Has_Fresh := Scan_Has_Fresh;
         WF.Note_Failure
           (Failover, T.BSSID, ST.Last_Failure (Station),
            Reached_Handshake, Has_Fresh, Now_Ms, Action);
         case Action is
            when WF.Retry_Now =>
               Say ("wifi: failing over to alternate BSSID for """
                    & SSID_Text (Failover.Target) & """");
               Join_Candidate (Failover.Target, Why, Started);
               if not Started then
                  Handle_Unstarted (Why);
               end if;
            when WF.Wait_Backoff =>
               Say ("wifi: backing off "
                    & Image (Failover.Backoff_Until - Now_Ms)
                    & " ms before "
                    & (if Failover.Was_Connected then "reconnect" else "retry "
                       & Image (Unsigned_64 (Failover.Attempts)) & "/"
                       & Image (Unsigned_64 (WF.Max_Attempts)))
                    & " for """ & SSID_Text (Failover.Target) & """");
            when WF.Give_Up =>
               null;
         end case;
      end if;
   end Handle_Failover;

   function Failure_Of (F : M.Failure) return C.Failure is
     (case F is
        when M.None => C.None,
        when M.Authentication_Refused => C.Authentication_Refused,
        when M.Authentication_Timeout => C.Authentication_Timeout,
        when M.Association_Refused => C.Association_Refused,
        when M.Association_Timeout => C.Association_Timeout,
        when M.Handshake_Failed => C.Handshake_Failed,
        when M.Handshake_Timeout => C.Handshake_Timeout,
        when M.Deauthenticated => C.Deauthenticated,
        when M.Disassociated => C.Disassociated,
        when M.Left => C.Left);

   ---------------------------------------------------------------------------
   --  Watchers (CuBit.Wifi_Control Watch): parked replies, answered with a
   --  report written into each watcher's lent page when it changed.
   ---------------------------------------------------------------------------
   --  Advanced by every change a watcher sees; never 0 (a watcher's first
   --  Seen of 0 is answered at once).
   Report_Generation : Unsigned_32 := 1;

   procedure Advance is
   begin
      Report_Generation := (if Report_Generation = Unsigned_32'Last then 1 else Report_Generation + 1);
   end Advance;

   type Watcher is record
      Present  : Boolean := False;
      Handle   : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
      Client   : Process_ID := No_Process;
      Page_Mem : CuBit.Handles.Memory_Objects.Memory :=
        CuBit.Handles.Memory_Objects.No_Memory;
      Seen     : Unsigned_32 := 0;
   end record;
   Watchers : array (1 .. C.Maximum_Watchers) of Watcher;

   type Waker_Watcher is record
      Present : Boolean := False;
      Client  : Process_ID := No_Process;
      Waker   : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;
   end record;
   Waker_Watchers : array (1 .. C.Maximum_Watchers) of Waker_Watcher;
   Last_Rung_Generation : Unsigned_32 := 0;

   procedure Ring_Waker_Watchers is
      package N renames CuBit.Handles.Notifications;
      Status : Unsigned_64;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      if Last_Rung_Generation = Report_Generation then
         return;
      end if;
      Last_Rung_Generation := Report_Generation;
      for W of Waker_Watchers loop
         if W.Present and then N.Valid (W.Waker) then
            Status := N.Wake (W.Waker);
            if Status /= N.ABI.Signalled then
               Ignore_Close := N.Close (W.Waker);
               W := (others => <>);
            end if;
         end if;
      end loop;
   end Ring_Waker_Watchers;

   function Watched return Boolean is
     ((for some W of Watchers => W.Present)
      or else (for some W of Waker_Watchers => W.Present));

   --  Which SSIDs have a stored passphrase: read from Config once per SSID
   --  and kept (set again by Set_Passphrase and Forget). A named ceiling;
   --  when full it starts over (the next reports read Config again).
   Remembered_Ceiling : constant := 2 * WS.Maximum_Entries;
   type Remembered_Entry is record
      Name  : C.SSID;
      Known : Boolean := False;
   end record;
   Remembered_Cache : array (1 .. Remembered_Ceiling) of Remembered_Entry;
   Remembered_Count : Natural range 0 .. Remembered_Ceiling := 0;

   function Same_SSID (A, B : C.SSID) return Boolean is
     (A.Length = B.Length and then (for all I in 1 .. A.Length => A.Octets (I) = B.Octets (I)));

   procedure Note_Remembered (S : C.SSID; Known : Boolean) is
   begin
      for I in 1 .. Remembered_Count loop
         if Same_SSID (Remembered_Cache (I).Name, S) then
            Remembered_Cache (I).Known := Known;
            return;
         end if;
      end loop;
      if Remembered_Count = Remembered_Ceiling then
         Remembered_Count := 0;
      end if;
      Remembered_Count := Remembered_Count + 1;
      Remembered_Cache (Remembered_Count) := (Name => S, Known => Known);
   end Note_Remembered;

   function SSID_Of (E : WS.BSS_Entry) return C.SSID is
      S : C.SSID;
   begin
      S.Length := E.Length;
      for I in 1 .. E.Length loop
         S.Octets (I) := E.SSID (I);
      end loop;
      return S;
   end SSID_Of;

   function Is_Remembered (S : C.SSID) return Boolean is
   begin
      if WSC.Consume_Just_Arrived then
         Remembered_Count := 0;
      end if;
      if S.Length = 0 then
         return False;
      end if;
      for I in 1 .. Remembered_Count loop
         if Same_SSID (Remembered_Cache (I).Name, S) then
            return Remembered_Cache (I).Known;
         end if;
      end loop;
      declare
         Known   : Boolean := False;
         Outcome : WSC.Secret_Outcome;
      begin
         WSC.Has_Passphrase (S, Known, Outcome);
         if Outcome = WSC.Done then
            Note_Remembered (S, Known);
         end if;
         return Known;
      end;
   end Is_Remembered;

   --  The scan generation the last report carried (the driver's seqlock).
   Reported_Scan : Unsigned_32 := 0;

   function Scan_Generation return Unsigned_32 is
     (if Grant_Base = System.Null_Address then 0
      else Load32 (D.Scan_At + WS.Generation_Word * WS.Word_Bytes));

   --  A newer, settled scan advances the report; if we are waiting to
   --  reconnect to a previously-connected SSID after a hot-swap or drop,
   --  wake reconnect promptly so we join on the very first fresh scan pass.
   procedure Look_At_Scan is
      G : constant Unsigned_32 := Scan_Generation;
      Now_Ms : constant M.Milliseconds := Now;
   begin
      if G /= Reported_Scan and then G mod 2 = 0 then
         Reported_Scan := G;
         if Failover.Active and then Failover.Desired and then Failover.Was_Connected
           and then ST.State_Of (Station) = C.Idle
           and then Failover.Backoff_Until > Now_Ms
         then
            Failover.Backoff_Until := Now_Ms;
         end if;
         Advance;
      end if;
   end Look_At_Scan;

   function Current_Report return WR.Report is
      R : WR.Report;
      Scan : WS.Scan_Result;
      Valid : Boolean;
      State : constant C.State := Effective_State;
   begin
      R.Generation := Report_Generation;
      R.State := State;
      R.Failure := Failure_Of (ST.Last_Failure (Station));
      if State in C.Joining .. C.Connected and then WS.Normal (ST.Target_Of (Station)) then
         R.Target_Valid := True;
         R.Target := ST.Target_Of (Station);
      end if;
      Read_Scan (Scan, Valid);
      if Valid and then WS.Normal (Scan) then
         R.Scan := Scan;
         R.Scan_Generation := Scan_Generation;
         for I in 1 .. Scan.Summary.Count loop
            R.Remembered (I) := Scan.Entries (I).RSN and then Is_Remembered (SSID_Of (Scan.Entries (I)));
         end loop;
      end if;
      return R;
   end Current_Report;

   --  Answer every parked watcher whose report is out of date.
   procedure Answer_Watchers is
      Have : Boolean := False;
      R : WR.Report;
   begin
      for W of Watchers loop
         if W.Present and then W.Seen /= Report_Generation then
            if not Have then
               R := Current_Report;
               Have := True;
            end if;
            declare
               package MO renames CuBit.Handles.Memory_Objects;
               package MA renames Memory_Object_ABI;
               use type MA.Outcome;
               Address : System.Address := System.Null_Address;
               Acquired : Boolean := False;
               Ignore : Unsigned_64;
               Msg : Message := NULL_MESSAGE;
            begin
               if MO.Valid (W.Page_Mem)
                 and then MO.Page_Count_Of (W.Page_Mem) * 4_096 >= C.Page_Bytes
                 and then MO.Map (W.Page_Mem, Writable => True, Address => Address) = MA.Done
                 and then Address /= System.Null_Address
               then
                  Acquired := True;
               end if;
               if Acquired and then WR.Normal (R) then
                  declare
                     Page : WR.Words with Import, Volatile, Address => Address;
                  begin
                     Page := WR.Encode (R);
                  end;
                  CuBit.Memory_Loans.Close_Mapped (W.Page_Mem);
                  Msg.tag := (label => REPLY_OK, length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Msg.words (0) := Unsigned_64 (Report_Generation);
               else
                  CuBit.Memory_Loans.Close_Mapped (W.Page_Mem);
                  Msg.tag := (label => REPLY_ERR, length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Msg.words (0) := Unsigned_64 (C.Refusal'Enum_Rep (C.Malformed));
               end if;
               Ignore := replyCap (W.Handle, Msg);
               W := (others => <>);
            end;
         end if;
      end loop;
      Ring_Waker_Watchers;
   end Answer_Watchers;

   Last_State : C.State := C.No_Radio;
   Last_Failure : M.Failure := M.None;

   procedure Report_State is
      State : constant C.State := Effective_State;
      T : constant WS.BSS_Entry := ST.Target_Of (Station);
   begin
      if State /= Last_State or else ST.Last_Failure (Station) /= Last_Failure then
         Last_Failure := ST.Last_Failure (Station);
         Advance;
      end if;
      if State /= Last_State then
         Last_State := State;
         Say ("wifi: " & (case State is
                            when C.No_Radio => "no radio",
                            when C.Idle => "idle (" & M.Failure'Image (ST.Last_Failure (Station)) & ")"
                              & (if ST.Last_Failure (Station) not in M.None | M.Left
                                 then " bssid=" & BSSID_Text (T.BSSID) & " ch="
                                      & Image (Unsigned_64 (T.Channel)) & Mgmt_Detail (ST.Counts (Station))
                                 else ""),
                            when C.Joining =>
                              (if Failover.Was_Connected then "reconnecting" else "joining"),
                            when C.Handshaking => "4-way handshake",
                            when C.Connected => "connected to """ & SSID_Text (Joined_SSID) & """ bssid="
                              & BSSID_Text (T.BSSID) & " ch=" & Image (Unsigned_64 (T.Channel))),
              Warn => State = C.Idle and then ST.Last_Failure (Station) /= M.None
                      and then ST.Last_Failure (Station) /= M.Left);
      end if;
   end Report_State;

   --  Frames the driver put in the receive ring.
   procedure Drain_Receive is
      OK : Boolean;
      L : ST.Outputs;
   begin
      if Grant_Base = System.Null_Address then
         return;
      end if;
      Fence;
      Ring.Accept_Produced (Receiving, Ring.Index (Load32 (D.Receive_Header_At + D.Produced_At)), OK);
      if not OK then
         Say ("wifi: driver receive index refused", Warn => True);
         return;
      end if;
      while Receiving.Available > 0 loop
         declare
            Slot_At : constant Natural := D.Receive_Slots_At + Ring.Head_Slot (Receiving) * D.Slot_Bytes;
            Length : constant Unsigned_32 := Load32 (Slot_At + D.Length_At);
            Kind_Word : constant Unsigned_32 := Load32 (Slot_At + D.Kind_At);
         begin
            if D.Fits (Length) then
               declare
                  Bytes : array (0 .. D.Slot_Bytes - 1) of Unsigned_8 with Import, Volatile, Address => Word_At (Slot_At);
                  Frame : ST.Frame_Bytes (0 .. Natural (Length) - 1);
               begin
                  for I in Frame'Range loop
                     Frame (I) := Bytes (D.Frame_At + I);
                  end loop;
                  if Kind_Word = D.Frame_Kind'Enum_Rep (D.Management) and then Frame'Length <= 4_096 then
                     ST.Management (Station, Frame, Now, L);
                     Perform (L);
                  elsif Kind_Word = D.Frame_Kind'Enum_Rep (D.EAPOL) and then Frame'Length <= E.Maximum_Frame then
                     ST.EAPOL (Station, Frame, Now, L);
                     Say ("wifi: eapol rx len=" & Image (Unsigned_64 (Frame'Length)) & " key-info=0x"
                          & Hex16 (if Frame'Length > E.Key_Information_At + 1
                                   then Shift_Left (Unsigned_16 (Frame (E.Key_Information_At)), 8)
                                        or Unsigned_16 (Frame (E.Key_Information_At + 1)) else 0)
                          & " -> " & Note_Text (ST.Counts (Station).Last_EAPOL),
                          Warn => ST.Counts (Station).Last_EAPOL not in
                                    ST.Sent_Message_2 | ST.Sent_Message_4 | ST.Sent_Group_2);
                     Perform (L);
                  end if;
               end;
            end if;
         end;
         Ring.Release (Receiving);
      end loop;
      Store32 (D.Receive_Header_At + D.Consumed_At, Unsigned_32 (Receiving.Consumed));
   end Drain_Receive;

   ---------------------------------------------------------------------------
   --  Requests
   ---------------------------------------------------------------------------
   procedure Answer (To : Process_ID; Label : Unsigned_32; W0, W1 : Unsigned_64 := 0) is
      Ignore : Unsigned_64;
   begin
      Ignore := reply (To, (tag => (label => Label, length => 2, protocol => 0, ipc => <>, reserved => 0),
                            authorityTag => 0, words => [W0, W1, 0, 0], senderDomain => <>));
   end Answer;

   procedure Refuse (To : Process_ID; Why : C.Refusal) is
   begin
      Answer (To, REPLY_ERR, Unsigned_64 (C.Refusal'Enum_Rep (Why)));
   end Refuse;

   Grant_Pages : constant := D.Grant_Pages;

   procedure Detach_Driver is
      package N renames CuBit.Handles.Notifications;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      if Driver_PID = No_Process then
         return;
      end if;
      if N.Valid (Driver_Waker) then
         Ignore_Close := N.Close (Driver_Waker);
         Driver_Waker := N.No_Waker;
      end if;
      CuBit.Memory_Loans.Close (Radio_Buf);
      Grant_Base := System.Null_Address;
      Driver_PID := No_Process;
      Own_Address := NL.No_Address;
      Receiving := Ring.New_Consumer;
      Sending := Ring.New_Producer;
      Queued := 0;
      Frames_Waiting := False;
      Keepalive_Due := 0;
      Reported_Scan := 0;
      Reached_Handshake := False;
      ST.Reset (Station, NL.No_Address, Join_Limits, Beacon_Timeout);
      if Failover.Desired and then Failover.Was_Connected then
         Failover.Active := True;
         Failover.Backoff_Until := Now + 500;
      end if;
      Say ("wifi: radio detached");
      Advance;
   end Detach_Driver;

   procedure Check_Driver_Detached (Force : Boolean := False) is
      package MO renames CuBit.Handles.Memory_Objects;
      package MA renames Memory_Object_ABI;
      use type MA.Outcome;
      Now_Ms : constant M.Milliseconds := Now;
      Desc   : MO.Description;
   begin
      if Driver_PID = No_Process then
         return;
      end if;
      if not Force and then Now_Ms < Last_Driver_Check + 50 then
         return;
      end if;
      Last_Driver_Check := Now_Ms;
      if not CuBit.Memory_Loans.Ready (Radio_Buf)
        or else MO.Describe (Radio_Buf.Mem, MA.Counts_View, Desc) /= MA.Done
        or else (Desc.Value and (2 ** MA.Half_Bits - 1)) <= 1
      then
         Detach_Driver;
      end if;
   end Check_Driver_Detached;

   procedure Attach (From : Process_ID; Msg : Message) is
      package HIPC renames CuBit.Handles.IPC;
      package N renames CuBit.Handles.Notifications;
      OK : Boolean;
      Offered : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 1);
      Own_Waker : N.Waker := N.No_Waker;
      Waker_Out : N.ABI.Outcome;
      Reply_Msg : Message;
      Reply_Res : HIPC.Reply_Result;
      Ignore_Close : Boolean;
      use type N.ABI.Outcome;
      use type HIPC.Reply_Outcome;
   begin
      if Driver_PID /= No_Process then
         Check_Driver_Detached (Force => True);
      end if;
      if Driver_PID /= No_Process or else not NL.Valid_Address_Word (Msg.words (0)) then
         if Offered.Count >= 1 then
            declare
               Ignored : constant HIPC.Close_Result := HIPC.Close (HIPC.Carried_At (Offered, 1));
               pragma Unreferenced (Ignored);
            begin
               null;
            end;
         end if;
         Answer (From, REPLY_ERR);
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (Unsigned_64 (Grant_Pages), Radio_Buf, OK);
      if not OK then
         if Offered.Count >= 1 then
            declare
               Ignored : constant HIPC.Close_Result := HIPC.Close (HIPC.Carried_At (Offered, 1));
               pragma Unreferenced (Ignored);
            begin
               null;
            end;
         end if;
         Answer (From, REPLY_ERR);
         return;
      end if;
      Grant_Base := Radio_Buf.Base;
      if Offered.Count >= 1 then
         declare
            Taken : constant HIPC.Accepted_Waker := HIPC.Accept_Waker (HIPC.Carried_At (Offered, 1));
         begin
            if Taken.OK then
               Driver_Waker := Taken.Value;
            else
               declare
                  Ignored : constant HIPC.Close_Result := HIPC.Close (HIPC.Carried_At (Offered, 1));
                  pragma Unreferenced (Ignored);
               begin
                  null;
               end;
            end if;
         end;
      end if;
      Driver_PID := From;
      Own_Address := NL.Address_Of (Msg.words (0));
      Receiving := Ring.New_Consumer;
      Sending := Ring.New_Producer;
      ST.Reset (Station, Own_Address, Join_Limits, Beacon_Timeout);
      if Failover.Desired and then Failover.Was_Connected then
         Failover.Active := True;
         Failover.Backoffs := 0;
         Failover.Backoff_Until := Now + 250;
         Joined_SSID := Failover.Target;
      else
         WF.Cancel (Failover);
      end if;
      Reached_Handshake := False;
      Keepalive_Due := 0;
      Reported_Scan := 0;
      Reply_Msg := (tag => (label => REPLY_OK, length => 2, protocol => 0, ipc => <>, reserved => 0),
                    authorityTag => 0,
                    words => [The_Handle, 0, 0, 0], senderDomain => <>);
      Waker_Out := N.Mint_Thread_Waker (Badge => 1, Grant => False, Result => Own_Waker);
      if Waker_Out = N.ABI.Ok then
         Reply_Res := HIPC.Reply_With
           (From, Reply_Msg, [1 => HIPC.Moved (Own_Waker),
                              2 => CuBit.Memory_Loans.Lend (Radio_Buf, Writable => True)]);
         if Reply_Res.Outcome /= HIPC.Transferred then
            Ignore_Close := N.Close (Own_Waker);
            Reply_Res := HIPC.Reply_With
              (From, Reply_Msg, [1 => CuBit.Memory_Loans.Lend (Radio_Buf, Writable => True)]);
         end if;
      else
         Reply_Res := HIPC.Reply_With
           (From, Reply_Msg, [1 => CuBit.Memory_Loans.Lend (Radio_Buf, Writable => True)]);
      end if;
      Say ("wifi: radio attached");
      Advance;
   end Attach;

   procedure Driver_Request (From : Process_ID; Msg : Message) is
      L : ST.Outputs;
   begin
      case D.Operation_Of (Msg.tag.label) is
         when D.Attach =>
            Attach (From, Msg);
         when D.Receive_Doorbell =>
            if From = Driver_PID then
               Drain_Receive;
            end if;
         when D.Command_Wait =>
            if From /= Driver_PID then
               Answer (From, REPLY_ERR);
               return;
            end if;
            Reply_Next_Command (From);
         when D.Command_Done =>
            if From = Driver_PID
              and then Msg.words (2) /= Unsigned_64 (D.Outcome'Enum_Rep (D.Done))
            then
               Say ("wifi: driver refused command 0x" & Image (Msg.words (1)) & " outcome "
                    & Image (Msg.words (2)), Warn => True);
               WF.Cancel (Failover);
               Keepalive_Due := 0;
               ST.Radio_Fault (Station, Now, L);
               Perform (L);
            end if;
            Answer (From, REPLY_OK);
      end case;
   end Driver_Request;

   procedure Store_Passphrase (From : Process_ID; Msg : Message) is
      SSID_Bytes : constant Unsigned_64 := Msg.words (2) and 16#FF#;
      Pass_Bytes : constant Unsigned_64 := Shift_Right (Msg.words (2), C.Passphrase_Shift) and 16#FF#;
      Page_Mem : CuBit.Handles.Memory_Objects.Memory :=
        CuBit.Handles.Memory_Objects.No_Memory;
      Address : System.Address;
      Mapped_Bytes : Unsigned_64;
      Acquired : Boolean;
      Outcome : WSC.Secret_Outcome;
   begin
      if SSID_Bytes not in 1 .. C.Maximum_SSID
        or else Pass_Bytes not in Unsigned_64 (C.Passphrase_Length'First) .. Unsigned_64 (C.Passphrase_Length'Last)
      then
         Refuse (From, C.Malformed);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (From, C.Page_Bytes, Writable => False, Mem => Page_Mem,
         Base => Address, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired then
         Refuse (From, C.Malformed);
         return;
      end if;
      declare
         Page      : String (1 .. C.Page_Bytes) with Import, Volatile, Address => Address;
         S         : C.SSID;
         Pass_Buf  : String (1 .. Natural (Pass_Bytes)) := [others => ' '];
         Printable : Boolean := True;
      begin
         S.Length := Natural (SSID_Bytes);
         for I in 1 .. S.Length loop
            S.Octets (I) := Character'Pos (Page (I));
         end loop;
         for I in Pass_Buf'Range loop
            Pass_Buf (I) := Page (S.Length + I);
            Printable := Printable and then Character'Pos (Pass_Buf (I)) in C.First_Printable .. C.Last_Printable;
         end loop;
         CuBit.Memory_Loans.Close_Mapped (Page_Mem);
         if not Printable then
            CuBit.Secure_Zero.Wipe_String (Pass_Buf);
            Refuse (From, C.Malformed);
            return;
         end if;
         WSC.Store_Passphrase (S, Pass_Buf, Outcome);
         CuBit.Secure_Zero.Wipe_String (Pass_Buf);
         if Outcome = WSC.Done then
            Note_Remembered (S, True);
            Advance;
            Say ("wifi: passphrase stored in secrets.svc for """ & SSID_Text (S) & """");
            Answer (From, REPLY_OK);
         else
            Refuse (From, C.Not_Stored);
         end if;
      end;
   end Store_Passphrase;


   --  Park a watch (answered at once when the report is newer than Seen, or
   --  when the caller offered a notification waker for IPC rev 2).
   procedure Park_Watch (From : Process_ID; Msg : Message) is
      package HIPC renames CuBit.Handles.IPC;
      package MO renames CuBit.Handles.Memory_Objects;
      package N renames CuBit.Handles.Notifications;
      Taken : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 2);
      Has_Waker : Boolean := False;
      Offered_Waker : N.Waker := N.No_Waker;
      Mem_Carried : HIPC.Carried;
      Has_Mem : Boolean := False;
      Ignore_Close : Boolean;
      Ignore_C : HIPC.Close_Result;
      pragma Unreferenced (Ignore_Close, Ignore_C);
   begin
      for K in 1 .. Taken.Count loop
         declare
            Carried : constant HIPC.Carried := HIPC.Carried_At (Taken, K);
            Accepted : constant HIPC.Accepted_Waker := HIPC.Accept_Waker (Carried);
         begin
            if Accepted.OK and then not Has_Waker then
               Has_Waker := True;
               Offered_Waker := Accepted.Value;
            elsif not Has_Mem then
               Mem_Carried := Carried;
               Has_Mem := True;
            else
               Ignore_C := HIPC.Close (Carried);
            end if;
         end;
      end loop;
      if Msg.words (1) > Unsigned_64 (Unsigned_32'Last) or else not Has_Mem then
         if Has_Waker then
            Ignore_Close := N.Close (Offered_Waker);
         end if;
         if Has_Mem then
            Ignore_C := HIPC.Close (Mem_Carried);
         end if;
         Refuse (From, C.Malformed);
         return;
      end if;
      if Has_Waker then
         declare
            Free : Natural := 0;
            Seen : constant Unsigned_32 := Unsigned_32 (Msg.words (1));
            Page_Mem : MO.Memory := MO.No_Memory;
            Address : System.Address;
            Mapped_Bytes : Unsigned_64;
            Acquired : Boolean;
            R : WR.Report;
         begin
            --  Validate and install the waker slot before replying.
            for I in Waker_Watchers'Range loop
               if Waker_Watchers (I).Present and then Waker_Watchers (I).Client = From then
                  Free := I;
                  exit;
               elsif not Waker_Watchers (I).Present and then Free = 0 then
                  Free := I;
               end if;
            end loop;
            if Free = 0 then
               Ignore_Close := N.Close (Offered_Waker);
               Ignore_C := HIPC.Close (Mem_Carried);
               Refuse (From, C.Busy);
               return;
            end if;
            if Waker_Watchers (Free).Present and then N.Valid (Waker_Watchers (Free).Waker) then
               Ignore_Close := N.Close (Waker_Watchers (Free).Waker);
            end if;
            Waker_Watchers (Free) := (Present => True, Client => From, Waker => Offered_Waker);
            if Seen = Report_Generation then
               Ignore_C := HIPC.Close (Mem_Carried);
               Answer (From, REPLY_OK, Unsigned_64 (Report_Generation));
               return;
            end if;
            R := Current_Report;
            CuBit.Memory_Loans.Map_Carried
              (Mem_Carried, C.Page_Bytes, Writable => True, Mem => Page_Mem,
               Base => Address, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
            if Acquired and then WR.Normal (R) then
               declare
                  Page : WR.Words with Import, Volatile, Address => Address;
               begin
                  Page := WR.Encode (R);
               end;
               CuBit.Memory_Loans.Close_Mapped (Page_Mem);
               Answer (From, REPLY_OK, Unsigned_64 (Report_Generation));
            else
               CuBit.Memory_Loans.Close_Mapped (Page_Mem);
               Refuse (From, C.Malformed);
            end if;
         end;
         return;
      end if;
      declare
         AM : constant HIPC.Accepted_Memory := HIPC.Accept_Memory (Mem_Carried);
      begin
         if not AM.OK then
            Ignore_C := HIPC.Close (Mem_Carried);
            Refuse (From, C.Malformed);
            return;
         end if;
         for W of Watchers loop
            if not W.Present then
               declare
                  Saved : constant CuBit.Handles.IPC.Saved_Reply := CuBit.Handles.IPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     Ignore_Close := MO.Close (AM.Value);
                     Refuse (From, C.Busy);
                     return;
                  end if;
                  W := (Present => True, Handle => Saved.Handle, Client => From,
                        Page_Mem => AM.Value,
                        Seen => Unsigned_32 (Msg.words (1)));
               end;
               Answer_Watchers;
               return;
            end if;
         end loop;
         Ignore_Close := MO.Close (AM.Value);
         Refuse (From, C.Busy);
      end;
   end Park_Watch;

   procedure Close_Handoff_Capsule (Revoke_Object : Boolean) is
      package MO renames CuBit.Handles.Memory_Objects;
      package MA renames Memory_Object_ABI;
      Ignore_MO : MA.Outcome;
      Ignore_Cl : Boolean;
      pragma Unreferenced (Ignore_MO, Ignore_Cl);
   begin
      if MO.Valid (Handoff_Cap) then
         if Revoke_Object then
            Ignore_MO := MO.Revoke (Handoff_Cap);
         end if;
         Ignore_Cl := MO.Close (Handoff_Cap);
         Handoff_Cap := MO.No_Memory;
      end if;
   end Close_Handoff_Capsule;

   procedure Handle_Handoff (Sender : Process_ID; Req : Message; Handled : out Boolean) is
      package MO   renames CuBit.Handles.Memory_Objects;
      package MA   renames Memory_Object_ABI;
      package HIPC renames CuBit.Handles.IPC;
      use type MA.Outcome, SHA.Decode_Status, HIPC.Reply_Outcome;

      procedure Reply_H (OK : Boolean; W0, W1, W2 : Unsigned_64 := 0) is
         Ans : Message := NULL_MESSAGE;
         Ign : Unsigned_64;
         pragma Unreferenced (Ign);
      begin
         Ans.tag := (label => (if OK then REPLY_OK else REPLY_ERR), length => 3,
                     protocol => 0, ipc => <>, reserved => 0);
         Ans.words := [0 => W0, 1 => W1, 2 => W2, 3 => 0];
         Ign := reply (Sender, Ans);
      end Reply_H;
   begin
      Handled := False;
      if Req.tag.label not in SHA.Op_Handoff_Export | SHA.Op_Handoff_Adopt |
                              SHA.Op_Handoff_Resume | SHA.Op_Handoff_Commit
      then
         return;
      end if;
      Handled := True;

      if Sender = No_Process
        or else Domain_Identities."/=" (Req.senderDomain, Domain_Identities.System_Domain)
        or else (Sender /= Registered_Driver (DRIVER_PROCMGR)
                 and then Sender /= Registered_Driver (DRIVER_DEVMGR))
      then
         Reply_H (False);
         return;
      end if;

      if Req.tag.label = SHA.Op_Handoff_Export then
         declare
            Quiesced    : Boolean := False;
            Now_Ms      : constant M.Milliseconds := Now;
            Pen_Cnt     : Natural := 0;
            Off_State   : constant Natural := SHA.Header_Bytes + 2 * SHA.Section_Entry_Bytes;
            State_Len   : constant Natural := WHA.State_Record_Bytes;
            Off_Pen     : constant Natural := Off_State + ((State_Len + 7) / 8) * 8;
            Pen_Len     : Natural := 0;
            Total_Bytes : Natural := 0;
            Pages_Need  : MA.Page_Count := 1;
            Cap         : MO.Memory := MO.No_Memory;
            Map_Addr    : System.Address := System.Null_Address;
            MO_St       : MA.Outcome;
            Ignore_MO   : MA.Outcome;
            Ignore_Cl   : Boolean;
            pragma Unreferenced (Ignore_MO, Ignore_Cl);
         begin
            if not SHA.Admits_Mutations (Handoff_Phase) then
               Reply_H (False);
               return;
            end if;
            SHA.Enter_Quiesced_Standby (Handoff_Phase, Quiesced);
            if not Quiesced then
               Reply_H (False);
               return;
            end if;
            Close_Handoff_Capsule (Revoke_Object => True);

            for I in WF.Penalty_Index loop
               if Failover.Penalties (I).Used and then Now_Ms < Failover.Penalties (I).Until_Ms
                 and then Pen_Cnt < WHA.Max_Penalties
               then
                  Pen_Cnt := Pen_Cnt + 1;
               end if;
            end loop;

            Pen_Len     := Pen_Cnt * WHA.Penalty_Record_Bytes;
            Total_Bytes := Off_Pen + ((Pen_Len + 7) / 8) * 8;
            Pages_Need  := MA.Page_Count ((Total_Bytes + 4095) / 4096);
            MO_St := MO.Create (MO.Own_Process, Pages_Need, Writable => True, Item => Cap, Grant => True);
            if MO_St /= MA.Done then
               SHA.Resume_From_Standby (Handoff_Phase, Quiesced);
               Reply_H (False);
               return;
            end if;
            MO_St := MO.Map (Cap, Writable => True, Address => Map_Addr);
            if MO_St /= MA.Done or else Map_Addr = System.Null_Address then
               Ignore_Cl := MO.Close (Cap);
               SHA.Resume_From_Standby (Handoff_Phase, Quiesced);
               Reply_H (False);
               return;
            end if;

            declare
               Buf   : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Map_Addr;
               Hdr   : SHA.Capsule_Header :=
                 (Magic         => SHA.Capsule_Magic,
                  ABI_Major_Ver => SHA.ABI_Major,
                  ABI_Minor_Ver => SHA.ABI_Minor,
                  Service_Kind  => SHA.Service_Wifi,
                  Digest_Alg    => SHA.Digest_Alg_SHA384,
                  Flags         => 0,
                  Generation    => Handoff_Gen + 1,
                  Total_Bytes   => Unsigned_64 (Total_Bytes),
                  Section_Count => 2,
                  Dir_Offset    => SHA.Header_Bytes,
                  Source_PID    => 0,
                  Timestamp_Ms  => Now_Ms,
                  Digest        => SHA.Zero_Digest);
               St    : WHA.Wifi_State_Record :=
                 (Desired       => Failover.Desired and then Failover.Target.Length in 1 .. WHA.Max_SSID_Bytes,
                  Was_Connected => Failover.Was_Connected and then Failover.Desired
                                   and then Failover.Target.Length in 1 .. WHA.Max_SSID_Bytes,
                  Backoffs      => Unsigned_8 (Failover.Backoffs),
                  SSID_Len      => (if Failover.Desired then WHA.SSID_Length (Failover.Target.Length) else 0),
                  SSID          => [others => 0]);
               W_Pen : Natural := 0;
               Copy  : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_Bytes - 1));
               Dig   : SPARKTLSCrypto.Hashing.SHA384.Digest;
            begin
               Buf := [others => 0];
               for K in 1 .. St.SSID_Len loop
                  St.SSID (K) := Failover.Target.Octets (K);
               end loop;
               SHA.Encode_Section_Entry
                 (Buf, 0, (Kind => WHA.Sec_Wifi_State, Version => WHA.Section_Version_V1, Flags => 0,
                           Offset => Unsigned_64 (Off_State), Length => Unsigned_64 (State_Len)));
               SHA.Encode_Section_Entry
                 (Buf, 1, (Kind => WHA.Sec_Wifi_Penalties, Version => WHA.Section_Version_V1, Flags => 0,
                           Offset => Unsigned_64 (Off_Pen), Length => Unsigned_64 (Pen_Len)));
               WHA.Encode_State (Buf, Off_State, St);
               for I in WF.Penalty_Index loop
                  exit when W_Pen >= Pen_Cnt;
                  if Failover.Penalties (I).Used and then Now_Ms < Failover.Penalties (I).Until_Ms then
                     declare
                        Rec : constant WHA.Penalty_Record :=
                          (BSSID        => [for K in WHA.BSSID_Bytes'Range => Failover.Penalties (I).BSSID (K)],
                           Remaining_Ms => Unsigned_64'Min (600_000, Failover.Penalties (I).Until_Ms - Now_Ms));
                     begin
                        WHA.Encode_Penalty (Buf, Off_Pen + W_Pen * WHA.Penalty_Record_Bytes, Rec);
                        W_Pen := W_Pen + 1;
                     end;
                  end if;
               end loop;
               SHA.Encode_Header (Buf, Hdr);
               for I in 0 .. Total_Bytes - 1 loop
                  Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
               end loop;
               SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy);
               for I in SHA.Digest_Index loop
                  Hdr.Digest (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
               end loop;
               SHA.Encode_Header (Buf, Hdr);
            end;

            Ignore_MO := MO.Unmap (Cap);
            Handoff_Cap := Cap;
            Handoff_Gen := Handoff_Gen + 1;

            declare
               Ans : Message := NULL_MESSAGE;
               Sent : HIPC.Reply_Result;
            begin
               Ans.tag := (label => REPLY_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
               Ans.words := [0 => Unsigned_64 (Total_Bytes), 1 => 0, 2 => Handoff_Gen, 3 => 0];
               Sent := HIPC.Reply_With
                 (Sender, Ans,
                  [1 => HIPC.Copied (MO.Copy (Cap, (Read => True, Grant => True, others => False)))]);
               if Sent.Outcome /= HIPC.Transferred then
                  Close_Handoff_Capsule (Revoke_Object => True);
                  SHA.Resume_From_Standby (Handoff_Phase, Quiesced);
                  Reply_H (False);
               end if;
            end;
         end;

      elsif Req.tag.label = SHA.Op_Handoff_Adopt then
         declare
            Cap_Bytes : constant Unsigned_64 := Req.words (0);
            Rec       : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 1);
            Acc       : HIPC.Accepted_Memory;
            Cap       : MO.Memory := MO.No_Memory;
            Map_Addr  : System.Address := System.Null_Address;
            MO_St     : MA.Outcome;
            Ignore_MO : MA.Outcome;
            Ignore_Cl : Boolean;
            Adopted   : Boolean := False;
            pragma Unreferenced (Ignore_MO, Ignore_Cl);
         begin
            if Rec.Count = 1 and then Cap_Bytes >= SHA.Header_Bytes and then Cap_Bytes <= 65_536 then
               Acc := HIPC.Accept_Memory (HIPC.Carried_At (Rec, 1));
               if Acc.OK then
                  Cap := Acc.Value;
                  MO_St := MO.Map (Cap, Writable => False, Address => Map_Addr);
                  if MO_St = MA.Done and then Map_Addr /= System.Null_Address then
                     declare
                        Total_N : constant Natural := Natural (Cap_Bytes);
                        Buf     : SHA.Byte_Buffer (0 .. Total_N - 1) with Import, Address => Map_Addr;
                        Hdr     : SHA.Capsule_Header;
                        Dir     : SHA.Section_Directory;
                        St_Dec  : SHA.Decode_Status;
                        Copy    : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_N - 1));
                        Dig     : SPARKTLSCrypto.Hashing.SHA384.Digest;
                        Calc    : SHA.Digest_Bytes;
                        W_St    : WHA.Wifi_State_Record;
                        Have_St : Boolean := False;
                        Pens    : WHA.Penalty_Array (1 .. WHA.Max_Penalties) := [others => <>];
                        Pen_N   : Natural := 0;
                        Dec_All : Boolean := True;
                     begin
                        SHA.Decode_Header (Buf, Hdr, St_Dec);
                        if St_Dec = SHA.Status_OK and then Hdr.Service_Kind = SHA.Service_Wifi
                          and then Hdr.Total_Bytes = Cap_Bytes
                        then
                           for I in 0 .. Total_N - 1 loop
                              if I in SHA.Digest_Field_Offset .. SHA.Digest_Field_End then
                                 Copy (SPARKNaCl.N32 (I)) := 0;
                              else
                                 Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
                              end if;
                           end loop;
                           SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy);
                           for I in SHA.Digest_Index loop
                              Calc (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
                           end loop;
                           if SHA.Digests_Equal (Hdr.Digest, Calc) then
                              SHA.Decode_And_Validate_Directory (Buf, Hdr, Dir, St_Dec);
                              if St_Dec = SHA.Status_OK then
                                 for S_I in 0 .. Natural (Hdr.Section_Count) - 1 loop
                                    declare
                                       Ent  : SHA.Section_Entry renames Dir (S_I);
                                       Off  : constant Natural := Natural (Ent.Offset);
                                       Len  : constant Natural := Natural (Ent.Length);
                                       OK_I : Boolean;
                                    begin
                                       if Ent.Kind = WHA.Sec_Wifi_State and then Len >= WHA.State_Record_Bytes then
                                          WHA.Decode_State (Buf, Off, W_St, OK_I);
                                          if OK_I then
                                             Have_St := True;
                                          else
                                             Dec_All := False;
                                          end if;
                                       elsif Ent.Kind = WHA.Sec_Wifi_Penalties then
                                          Pen_N := Natural'Min (Len / WHA.Penalty_Record_Bytes, WHA.Max_Penalties);
                                          for K in 1 .. Pen_N loop
                                             WHA.Decode_Penalty
                                               (Buf, Off + (K - 1) * WHA.Penalty_Record_Bytes, Pens (K), OK_I);
                                             if not OK_I then Dec_All := False; end if;
                                          end loop;
                                       end if;
                                    end;
                                 end loop;
                                 if Dec_All and then Have_St then
                                    declare
                                       Now_Ms : constant M.Milliseconds := Now;
                                    begin
                                       WF.Cancel (Failover);
                                       if W_St.Desired then
                                          Failover.Desired := True;
                                          Failover.Was_Connected := W_St.Was_Connected;
                                          Failover.Target.Length := W_St.SSID_Len;
                                          for K in 1 .. W_St.SSID_Len loop
                                             Failover.Target.Octets (K) := W_St.SSID (K);
                                          end loop;
                                          Failover.Backoffs := 0;
                                          Joined_SSID := Failover.Target;
                                          if Failover.Was_Connected then
                                             Failover.Active := True;
                                             Failover.Backoff_Until := Now_Ms + 250;
                                          end if;
                                       end if;
                                       for K in 1 .. Pen_N loop
                                          declare
                                             B : constant NL.Hardware_Address :=
                                               [for J in NL.Octet_Index => Pens (K).BSSID (J)];
                                             Exp : constant M.Milliseconds :=
                                               (if Pens (K).Remaining_Ms > M.Milliseconds'Last - Now_Ms
                                                then M.Milliseconds'Last
                                                else Now_Ms + Pens (K).Remaining_Ms);
                                          begin
                                             Failover.Penalties (K) := (Used => True, BSSID => B, Until_Ms => Exp);
                                          end;
                                       end loop;
                                       Handoff_Gen := Hdr.Generation;
                                       Handoff_Phase := SHA.Phase_Running;
                                       Adopted := True;
                                       Say ("wifi: adopted SHA-384 handoff capsule"
                                            & (if Failover.Desired then " desired=""" & SSID_Text (Failover.Target) & """"
                                               else " idle"));
                                       Advance;
                                    end;
                                 end if;
                              end if;
                           end if;
                        end if;
                     end;
                     Ignore_MO := MO.Unmap (Cap);
                  end if;
                  Ignore_Cl := MO.Close (Cap);
               end if;
            end if;
            Reply_H (Adopted, Handoff_Gen, 0, 0);
         end;

      elsif Req.tag.label = SHA.Op_Handoff_Resume then
         declare
            OK : Boolean := False;
         begin
            SHA.Resume_From_Standby (Handoff_Phase, OK);
            Close_Handoff_Capsule (Revoke_Object => False);
            Reply_H (OK, Handoff_Gen, 0, 0);
         end;

      elsif Req.tag.label = SHA.Op_Handoff_Commit then
         declare
            OK : Boolean := False;
         begin
            SHA.Commit_Cutover (Handoff_Phase, OK);
            Close_Handoff_Capsule (Revoke_Object => False);
            if OK then
               Handoff_Exit := True;
            end if;
            Reply_H (OK, Handoff_Gen, 0, 0);
         end;
      end if;
   end Handle_Handoff;

   procedure Control_Request (From : Process_ID; Msg : Message) is
      L : ST.Outputs;
   begin
      case C.Operation_Of (Msg.tag.label) is
         when C.Join =>
            declare
               S : constant C.Decoded_SSID := C.Decode ([Msg.words (0), Msg.words (1), Msg.words (2), Msg.words (3)]);
               Why : C.Refusal;
               Started : Boolean;
            begin
               if not S.Valid then
                  Refuse (From, C.Malformed);
                  return;
               end if;
               Join (S.Item, Why, Started);
               if Started then
                  Answer (From, REPLY_OK);
               else
                  Refuse (From, Why);
               end if;
            end;
         when C.Leave =>
            WF.Cancel (Failover);
            Keepalive_Due := 0;
            ST.Leave (Station, Now, L);
            Perform (L);
            Answer (From, REPLY_OK);
         when C.Status =>
            declare
               State : constant C.State := Effective_State;
               T : constant WS.BSS_Entry := ST.Target_Of (Station);
               Active : constant Boolean := State in C.Joining .. C.Connected;
            begin
               Answer (From, REPLY_OK,
                       Unsigned_64 (C.State'Enum_Rep (State))
                       or Shift_Left (Unsigned_64 (C.Failure'Pos (Failure_Of (ST.Last_Failure (Station)))),
                                      C.Failure_Shift)
                       or (if Active then Shift_Left (Unsigned_64 (WS.Band'Enum_Rep (T.On_Band)), C.Band_Shift)
                           or Shift_Left (Unsigned_64 (T.Channel), C.Channel_Shift) else 0),
                       (if Active then NL.Address_Word (T.BSSID) else 0));
            end;
         when C.Set_Passphrase =>
            Store_Passphrase (From, Msg);
         when C.Watch =>
            Park_Watch (From, Msg);
         when C.Refresh =>
            Look_At_Scan;
            Answer (From, REPLY_OK);
         when C.Forget =>
            declare
               S : constant C.Decoded_SSID :=
                 C.Decode ([Msg.words (0), Msg.words (1), Msg.words (2), Msg.words (3)]);
               Outcome : WSC.Secret_Outcome;
            begin
               if not S.Valid then
                  Refuse (From, C.Malformed);
                  return;
               end if;
               WSC.Forget_Passphrase (S.Item, Outcome);
               if Outcome = WSC.Done then
                  if (Failover.Active or else Failover.Desired)
                    and then Same_SSID (Failover.Target, S.Item)
                  then
                     WF.Cancel (Failover);
                  end if;
                  Note_Remembered (S.Item, False);
                  Advance;
                  Say ("wifi: passphrase forgotten from secrets.svc for """ & SSID_Text (S.Item) & """");
                  Answer (From, REPLY_OK);
               else
                  Refuse (From, C.Not_Stored);
               end if;
            end;
      end case;
   end Control_Request;

   procedure Init_Wifi (OK : out Boolean) is
   begin
      Say ("wifi: starting");
      WSC.Initialize
        (Present  => Startup.Secrets.Present,
         Endpoint => (if Startup.Secrets.Present then Startup.Secrets.Value
                      else CuBit.Handles.No_Endpoint));
      ST.Reset (Station, NL.No_Address, Join_Limits, Beacon_Timeout);
      OK := True;
   end Init_Wifi;

   procedure On_Wifi_Registered is
   begin
      CuBit.Foundation.Runtime.Report_Driver_Ready (Startup.Ready, Ready => True);
   end On_Wifi_Registered;

   function Dispatch_Handoff
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean) return Boolean
   is
      Handled : Boolean := False;
   begin
      Handle_Handoff (From, Request, Handled);
      if Handoff_Exit then
         Done := True;
      end if;
      return Handled;
   end Dispatch_Handoff;

   procedure Dispatch_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      if D.Is_Operation (Request.tag.label) then
         Driver_Request (From, Request);
      elsif C.Is_Operation (Request.tag.label) then
         Control_Request (From, Request);
      else
         Answer (From, REPLY_ERR);
      end if;
   end Dispatch_Request;

   procedure Tick_Wifi
     (Now_Ms : CuBit.Foundation.Milliseconds;
      Done   : in out Boolean)
   is
      pragma Unreferenced (Done);
      L : ST.Outputs;
   begin
      Check_Driver_Detached (Force => False);
      Drain_Receive;
      if ST.Deadline (Station) /= 0 and then M.Milliseconds (Now_Ms) >= ST.Deadline (Station) then
         ST.Tick (Station, M.Milliseconds (Now_Ms), L);
         Perform (L);
      end if;
      Look_At_Scan;
      Handle_Failover;
      Report_State;
      if Watched then
         Answer_Watchers;
      end if;
   end Tick_Wifi;

   function Wifi_Deadline
     (Now_Ms : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      pragma Unreferenced (Now_Ms);
      St_Due : constant M.Milliseconds := ST.Deadline (Station);
      Fo_Due : constant M.Milliseconds :=
        (if Driver_PID /= No_Process and then Failover.Active then Failover.Backoff_Until else 0);
      Ka_Due : constant M.Milliseconds :=
        (if Driver_PID /= No_Process and then ST.State_Of (Station) = C.Connected
         then Keepalive_Due else 0);
      Due_1 : constant M.Milliseconds :=
        (if St_Due = 0 then Fo_Due
         elsif Fo_Due = 0 then St_Due
         else M.Milliseconds'Min (St_Due, Fo_Due));
      Due : constant M.Milliseconds :=
        (if Due_1 = 0 then Ka_Due
         elsif Ka_Due = 0 then Due_1
         else M.Milliseconds'Min (Due_1, Ka_Due));
   begin
      if Due = 0 then
         return CuBit.Foundation.Runtime.Wait_Forever_Ms;
      else
         return CuBit.Foundation.Milliseconds (Due);
      end if;
   end Wifi_Deadline;

   procedure Quiesce_Wifi is
      package MO renames CuBit.Handles.Memory_Objects;
      package N renames CuBit.Handles.Notifications;
      Ignore_Close : Boolean;
      Ignore_Reply_Close : CuBit.Handles.IPC.Close_Result;
      pragma Unreferenced (Ignore_Close, Ignore_Reply_Close);
   begin
      if Handoff_Exit then
         Say ("wifi: handoff cutover committed, retiring");
      else
         Say ("wifi: quiescing");
      end if;

      Detach_Driver;
      Close_Handoff_Capsule (Revoke_Object => False);

      for W of Watchers loop
         if W.Present then
            if MO.Valid (W.Page_Mem) then
               CuBit.Memory_Loans.Close_Mapped (W.Page_Mem);
            end if;
            if CuBit.Handles.Valid (W.Handle) then
               Ignore_Reply_Close := CuBit.Handles.IPC.Close (W.Handle);
            end if;
            W := (others => <>);
         end if;
      end loop;

      for W of Waker_Watchers loop
         if W.Present then
            if N.Valid (W.Waker) then
               Ignore_Close := N.Close (W.Waker);
            end if;
            W := (others => <>);
         end if;
      end loop;

      WSC.Close;

      --  Scrub any temporary passphrase, PMK, temporal key, and session buffers.
      CuBit.Secure_Zero.Wipe_Span (Station'Address, Natural (Station'Size / 8));
      ST.Reset (Station, NL.No_Address, Join_Limits, Beacon_Timeout);
      CuBit.Secure_Zero.Wipe_Span (Queue'Address, Natural (Queue'Size / 8));
      Queued := 0;
      Frames_Waiting := False;
      CuBit.Secure_Zero.Wipe_Span (Joined_SSID'Address, Natural (Joined_SSID'Size / 8));
      CuBit.Secure_Zero.Wipe_Span (Failover'Address, Natural (Failover'Size / 8));
      Failover := WF.Initial;
      CuBit.Secure_Zero.Wipe_Span (Remembered_Cache'Address, Natural (Remembered_Cache'Size / 8));
      Remembered_Count := 0;
   end Quiesce_Wifi;

   package Wifi_Service is new CuBit.Foundation.Service
     (Service_Role        => CuBit.Foundation.Role_ID (CuBit.Messages.DRIVER_WIFI),
      Max_Carried_Handles => 4,
      Init                => Init_Wifi,
      On_Registered       => On_Wifi_Registered,
      Handle_Request      => Dispatch_Request,
      Tick                => Tick_Wifi,
      Next_Deadline       => Wifi_Deadline,
      Quiesce             => Quiesce_Wifi,
      Handle_Handoff      => Dispatch_Handoff);
begin
   Wifi_Service.Run (Startup.Registration);
end Main;
