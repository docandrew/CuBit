------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  hwkey.svc (Slice C): System-domain Hardware Security Key (SPARKPIV over
--  USB CCID via xhci.drv) and RFC 6238 TOTP 2FA authentication broker.
--
--  @description
--  Responsibilities:
--    1. Discovers live xhci.drv USB CCID endpoints through devmgr
--       (USB_CCID_Protocol.Op_Devmgr_Get_CCID -> badged CCID_Badge endpoint).
--    2. Drives SPARKPIV (PIV.CCID + PIV) over USB bulk IN/OUT transfers
--       (never exposing raw USB or PIV private keys to apps).
--    3. Evaluates PIV challenge-response and RFC 6238 TOTP 2FA unlocks via
--       proved HWKey_Policy and pushes Principal_Claims updates to procmgr
--       (Domain_Control_ABI.Op_Domain_Update_Claims).
--    4. Watches USB security key presence every 250 ms; on unplug, evaluates
--       HWKey_Policy.Evaluate_Key_Removal to immediately lock Vault claims
--       and/or Freeze BYOD Work Zones in procmgr.
--    5. Exposes System-only non-exportable PIV signing (Op_Sign) for mTLS
--       client authentication (tls.svc / ccl-remote).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Clocks;
with CuBit.Console_Route;
with CuBit.Domain_Control_IPC;
with CuBit.Hardware_Random;
with CuBit.Log;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Waits;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Services;
with CuBit.Memory_Loans;
with Domain_Control_ABI;
with Domain_Identities;
with Domain_Policy;
with Auth_TOTP;
with HWKey_Policy;
with HWKey_Protocol;
with USB_CCID_Protocol;
with PIV;
with PIV.CCID;
with Startup;

procedure HWKey_Main is
   package H renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package ML renames CuBit.Memory_Loans;
   package DCA renames Domain_Control_ABI;
   package DCI renames CuBit.Domain_Control_IPC;
   package DI renames Domain_Identities;
   package DP renames Domain_Policy;
   package HP renames HWKey_Policy;
   package P renames HWKey_Protocol;
   package CP renames USB_CCID_Protocol;

   use type DP.Auth_Strength;
   use type DP.Presence_Kind;
   use type DP.Principal_Id_Value;
   use type HP.Fingerprint_32;
   use type HP.Unlock_Status;
   use type PIV.Byte;
   use type PIV.Status;
   use type PIV.Index;

   Max_PIV_Signature : constant := 1024;

   Poll_Interval_Ms : constant Unsigned_64 := 250;
   --  Larger than xhci.drv's CCID_Timeout_Ms (5_000 ms) so hwkey does not
   --  abandon an in-flight USB CCID transfer while xhci is still waiting.
   IPC_Timeout_Ms   : constant Unsigned_64 := 6_500;

   ---------------------------------------------------------------------------
   --  USB CCID controller endpoints (discovered via devmgr)
   ---------------------------------------------------------------------------
   Max_Controllers : constant := 8;
   type Controller_Array is array (1 .. Max_Controllers) of H.Endpoint;
   Controllers      : Controller_Array := [others => H.No_Endpoint];
   Controller_Count : Natural := 0;
   Active_Ctrl      : Natural := 0;

   CCID_Loan        : ML.Buffer := ML.Empty_Buffer;
   USB_CCID_Present : Boolean := False;
   USB_CCID_Gen     : Unsigned_64 := 0;
   Last_Known_Pres  : Boolean := False;

   ---------------------------------------------------------------------------
   --  Deterministic in-process simulated PIV token (for headless KVM tests
   --  when no physical YubiKey smartcard applet is attached to QEMU).
   --  Exercises the exact same PIV.CCID.Reader + PIV.* + HWKey_Policy path!
   ---------------------------------------------------------------------------
   Mock_Attached : Boolean := False;
   Mock_PIN_OK   : Boolean := False;
   Mock_Resp     : PIV.Bytes (0 .. 511) := [others => 0];
   Mock_Resp_Len : PIV.Index := 0;
   Mock_Gen      : Unsigned_64 := 0;

   --  Simulated X.509 certificate payload returned by Mock PIV slot 9A.
   Mock_Cert_Bytes : constant PIV.Bytes (0 .. 15) :=
     [16#30#, 16#82#, 16#00#, 16#0C#,
      16#43#, 16#55#, 16#42#, 16#49#,
      16#54#, 16#50#, 16#49#, 16#56#,
      16#39#, 16#41#, 16#00#, 16#01#];

   procedure Mock_Set_Data_Block (Seq : PIV.Byte; Body_Bytes : PIV.Bytes) is
   begin
      Mock_Resp := [others => 0];
      Mock_Resp (0) := 16#80#; --  RDR_to_PC_DataBlock
      Mock_Resp (1) := PIV.Byte (Body_Bytes'Length mod 256);
      Mock_Resp (2) := PIV.Byte ((Body_Bytes'Length / 256) mod 256);
      Mock_Resp (6) := Seq;
      Mock_Resp (7) := 0;
      Mock_Resp (8) := 0;
      if Body_Bytes'Length > 0 then
         for I in PIV.Index range 0 .. PIV.Index (Body_Bytes'Length) - 1 loop
            Mock_Resp (10 + I) := Body_Bytes (Body_Bytes'First + I);
         end loop;
      end if;
      Mock_Resp_Len := 10 + PIV.Index (Body_Bytes'Length);
   end Mock_Set_Data_Block;

   procedure Mock_Bulk_Out (Data : PIV.Bytes; OK : out Boolean) is
      Msg_Type : constant PIV.Byte := Data (Data'First);
      Seq      : constant PIV.Byte := Data (Data'First + 6);
      Payload_Len : constant PIV.Index :=
        PIV.Index (Data (Data'First + 1)) + 256 * PIV.Index (Data (Data'First + 2));
   begin
      OK := Mock_Attached;
      if not Mock_Attached then
         return;
      end if;
      if Msg_Type = 16#62# then
         --  PC_to_RDR_IccPowerOn -> ATR
         Mock_Set_Data_Block (Seq, [16#3B#, 16#FD#, 16#13#, 16#00#, 16#00#, 16#81#, 16#31#]);
      elsif Msg_Type = 16#6F# and then Payload_Len >= 4 then
         declare
            INS : constant PIV.Byte := Data (Data'First + 11);
         begin
            if INS = 16#A4# then
               Mock_Set_Data_Block (Seq, [16#90#, 16#00#]);
            elsif INS = 16#20# and then Payload_Len >= 13 then
               if Data (Data'First + 15) = Character'Pos ('1')
                 and then Data (Data'First + 16) = Character'Pos ('2')
                 and then Data (Data'First + 17) = Character'Pos ('3')
                 and then Data (Data'First + 18) = Character'Pos ('4')
                 and then Data (Data'First + 19) = Character'Pos ('5')
                 and then Data (Data'First + 20) = Character'Pos ('6')
               then
                  Mock_PIN_OK := True;
                  Mock_Set_Data_Block (Seq, [16#90#, 16#00#]);
               else
                  Mock_Set_Data_Block (Seq, [16#63#, 16#C2#]);
               end if;
            elsif INS = 16#CB# then
               --  GET DATA cert TLV: 53 17 { 70 10 <Mock_Cert_Bytes>, 71 01 00, FE 00 } 90 00
               declare
                  Resp : PIV.Bytes (0 .. 26);
               begin
                  Resp (0) := 16#53#;
                  Resp (1) := 16#17#;
                  Resp (2) := 16#70#;
                  Resp (3) := 16#10#;
                  for I in Mock_Cert_Bytes'Range loop
                     Resp (4 + I) := Mock_Cert_Bytes (I);
                  end loop;
                  Resp (20) := 16#71#;
                  Resp (21) := 16#01#;
                  Resp (22) := 16#00#;
                  Resp (23) := 16#FE#;
                  Resp (24) := 16#00#;
                  Resp (25) := 16#90#;
                  Resp (26) := 16#00#;
                  Mock_Set_Data_Block (Seq, Resp);
               end;
            elsif INS = 16#87# then
               if not Mock_PIN_OK then
                  Mock_Set_Data_Block (Seq, [16#69#, 16#82#]);
               else
                  Mock_Set_Data_Block
                    (Seq,
                     [16#7C#, 16#0A#, 16#82#, 16#08#,
                      16#30#, 16#06#, 16#02#, 16#01#, 16#42#, 16#02#, 16#01#, 16#99#,
                      16#90#, 16#00#]);
               end if;
            else
               Mock_Set_Data_Block (Seq, [16#6D#, 16#00#]);
            end if;
         end;
      else
         OK := False;
      end if;
   end Mock_Bulk_Out;

   procedure Mock_Bulk_In (Data : out PIV.Bytes; Len : out PIV.Index; OK : out Boolean) is
   begin
      Data := [others => 0];
      Len := 0;
      if not Mock_Attached or else Mock_Resp_Len > Data'Length then
         OK := False;
         return;
      end if;
      if Mock_Resp_Len > 0 then
         for I in PIV.Index range 0 .. Mock_Resp_Len - 1 loop
            Data (Data'First + I) := Mock_Resp (I);
         end loop;
      end if;
      Len := Mock_Resp_Len;
      OK := True;
   end Mock_Bulk_In;

   ---------------------------------------------------------------------------
   --  Hardware USB CCID bulk adapter via xhci.drv
   ---------------------------------------------------------------------------
   procedure Transport_Bulk_Out (Data : PIV.Bytes; OK : out Boolean) is
      Req, Rep : Message;
      Answered : Boolean;
      Copied   : System.Address;
      pragma Unreferenced (Copied);
   begin
      if Mock_Attached then
         Mock_Bulk_Out (Data, OK);
         return;
      end if;
      OK := False;
      if Active_Ctrl = 0 or else not ML.Ready (CCID_Loan)
        or else Data'Length = 0 or else Data'Length > CP.Max_Frame_Bytes
      then
         return;
      end if;
      declare
         Buf : array (0 .. CP.Max_Frame_Bytes - 1) of Unsigned_8
           with Import, Address => CCID_Loan.Base;
      begin
         for I in 0 .. Data'Length - 1 loop
            Buf (I) := Unsigned_8 (Data (Data'First + PIV.Index (I)));
         end loop;
      end;
      Req :=
        (tag => (label => CP.Op_CCID_Bulk_Out, length => 1,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => Unsigned_64 (Data'Length), others => 0],
         senderDomain => <>);
      ML.Call_Lending
        (Target   => Controllers (Active_Ctrl),
         Item     => CCID_Loan,
         Writable => False,
         Request  => Req,
         Reply    => Rep,
         OK       => Answered,
         Deadline => Deadline_After (IPC_Timeout_Ms));
      --  Scrub outgoing APDU bytes (may contain VERIFY PIN) from the shared page.
      declare
         Buf : array (0 .. CP.Max_Frame_Bytes - 1) of Unsigned_8
           with Import, Address => CCID_Loan.Base;
      begin
         for I in 0 .. Data'Length - 1 loop
            Buf (I) := 0;
         end loop;
         pragma Inspection_Point (Buf);
      end;
      OK := Answered and then Rep.tag.label = CP.Reply_OK;
   end Transport_Bulk_Out;

   procedure Transport_Bulk_In (Data : out PIV.Bytes; Len : out PIV.Index; OK : out Boolean) is
      Req, Rep : Message;
      Answered : Boolean;
      Max_Len  : constant Natural := Natural'Min (Data'Length, CP.Max_Frame_Bytes);
      Actual   : Natural;
   begin
      Data := [others => 0];
      Len := 0;
      if Mock_Attached then
         Mock_Bulk_In (Data, Len, OK);
         return;
      end if;
      OK := False;
      if Active_Ctrl = 0 or else not ML.Ready (CCID_Loan) or else Max_Len = 0 then
         return;
      end if;
      Req :=
        (tag => (label => CP.Op_CCID_Bulk_In, length => 1,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => Unsigned_64 (Max_Len), others => 0],
         senderDomain => <>);
      ML.Call_Lending
        (Target   => Controllers (Active_Ctrl),
         Item     => CCID_Loan,
         Writable => True,
         Request  => Req,
         Reply    => Rep,
         OK       => Answered,
         Deadline => Deadline_After (IPC_Timeout_Ms));
      if not Answered or else Rep.tag.label /= CP.Reply_OK then
         return;
      end if;
      Actual := Natural (Unsigned_64'Min (Rep.words (0), Unsigned_64 (Max_Len)));
      declare
         Buf : array (0 .. CP.Max_Frame_Bytes - 1) of Unsigned_8
           with Import, Address => CCID_Loan.Base;
      begin
         for I in 0 .. Actual - 1 loop
            Data (Data'First + PIV.Index (I)) := PIV.Byte (Buf (I));
         end loop;
      end;
      Len := PIV.Index (Actual);
      OK := True;
   end Transport_Bulk_In;

   Reader : PIV.CCID.Reader :=
     (Bulk_Out => Transport_Bulk_Out'Unrestricted_Access,
      Bulk_In  => Transport_Bulk_In'Unrestricted_Access,
      Seq      => 0,
      Slot     => 0);

   procedure Reader_Transmit
     (Command  : PIV.Bytes;
      Response : out PIV.Bytes;
      Resp_Len : out PIV.Index;
      OK       : out Boolean)
   is
   begin
      PIV.CCID.Transfer (Reader, Command, Response, Resp_Len, OK);
   end Reader_Transmit;

   ---------------------------------------------------------------------------
   --  Enrolled PIV keys, TOTP secrets, and BYOD watch bindings
   ---------------------------------------------------------------------------
   Max_Keys : constant := 8;
   type Key_Binding is record
      Key          : HP.Enrolled_Key := (others => <>);
      Watch_Domain : DI.Domain_Identity := DI.No_Domain;
      Watch_Policy : HP.Zone_Auth_Policy := HP.Vault_Zone_Policy;
   end record;
   Enrolled_Keys : array (1 .. Max_Keys) of Key_Binding;

   type TOTP_Credential is record
      Used               : Boolean := False;
      Principal          : DP.Principal_Id_Value := DP.No_Principal;
      Secret             : Auth_TOTP.Secret_Buffer := [others => 0];
      Secret_Len         : Auth_TOTP.Secret_Length := 0;
      Algorithm          : Auth_TOTP.Hash_Algorithm := Auth_TOTP.TOTP_SHA1;
      Last_Accepted_Step : Auth_TOTP.TOTP_Step := Auth_TOTP.No_Step;
   end record;
   TOTP_Cred : TOTP_Credential;

   Last_Auth_Level   : Unsigned_8 := 0;
   Last_Status_Code  : Unsigned_8 := 0;
   Removal_Events    : Unsigned_64 := 0;
   PIV_Applet_Ready  : Boolean := False;

   function Key_Present return Boolean is (Mock_Attached or else USB_CCID_Present);

   ---------------------------------------------------------------------------
   --  procmgr integration (Op_Domain_Update_Claims & Op_Domain_Freeze)
   ---------------------------------------------------------------------------
   function To_Wire_Auth (A : DP.Auth_Strength) return DCA.Wire_Auth_Level is
     (case A is
         when DP.Unauthenticated => DCA.Auth_Unauthenticated,
         when DP.Password_Or_PIN => DCA.Auth_Password_Or_PIN,
         when DP.Hardware_Key    => DCA.Auth_Hardware_Key,
         when DP.Federated_MFA   => DCA.Auth_Federated_MFA);

   function To_Wire_Presence (P : DP.Presence_Kind) return DCA.Wire_Presence is
     (case P is
         when DP.Unattended     => DCA.Presence_Unattended,
         when DP.Remote         => DCA.Presence_Remote,
         when DP.Local_Keyboard => DCA.Presence_Local_Keyboard,
         when DP.Local_Touch    => DCA.Presence_Local_Touch);

   function To_Wire_Issuer (I : DP.Claim_Issuer) return DCA.Wire_Issuer is
     (case I is
         when DP.Issuer_None           => DCA.Issuer_None,
         when DP.Issuer_Local_Owner    => DCA.Issuer_Local_Owner,
         when DP.Issuer_Local_Password => DCA.Issuer_Local_Password,
         when DP.Issuer_Hardware_Key   => DCA.Issuer_Hardware_Key,
         when DP.Issuer_Federated_IdP  => DCA.Issuer_Federated_IdP);

   function Push_Claims_To_Procmgr
     (Target_Domain : DI.Domain_Identity;
      Claims        : DP.Principal_Claims) return Boolean
   is
      Msg : Message;
      Tag : MessageTag;
   begin
      if not Startup.Procmgr.Present then
         return True; --  No procmgr bound in minimal unit harness
      end if;
      Msg := DCI.To_Message
        (DCA.Encode_Update_Claims
           ((Principal_Id       =>
               (if Claims.Authenticated then Claims.Principal_Id else DCA.No_Principal),
             Auth               => To_Wire_Auth (Claims.Auth),
             Presence           => To_Wire_Presence (Claims.Presence),
             Confirmed_Recently => Claims.Confirmed_Recently,
             Issuer             => To_Wire_Issuer (Claims.Issuer),
             Seat_Switch        => False,
             Has_Target         => Target_Domain /= DI.No_Domain,
             Target_Domain      => Target_Domain)));
      Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value),
         Msg, Deadline_After (IPC_Timeout_Ms));
      return Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK;
   end Push_Claims_To_Procmgr;

   function Freeze_Domain_In_Procmgr (Target_Domain : DI.Domain_Identity) return Boolean is
      Msg : Message;
      Tag : MessageTag;
   begin
      if not Startup.Procmgr.Present or else Target_Domain = DI.No_Domain then
         return True;
      end if;
      Msg := DCI.To_Message (DCA.Encode_Domain_Target (DCA.Op_Domain_Freeze, Target_Domain));
      Tag := capCall
        (CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value),
         Msg, Deadline_After (IPC_Timeout_Ms));
      return Tag /= NULL_TAG and then Tag.label = DCA.Reply_Broker_OK;
   end Freeze_Domain_In_Procmgr;

   procedure On_Key_Removed is
      OK : Boolean;
      pragma Unreferenced (OK);
   begin
      PIV_Applet_Ready := False;
      Mock_PIN_OK := False;
      Removal_Events := Removal_Events + 1;
      Last_Auth_Level := 0;
      CuBit.Log.Info ("hwkey: security key removed — evaluating watch policies");
      for I in Enrolled_Keys'Range loop
         if Enrolled_Keys (I).Key.Used and then not Enrolled_Keys (I).Key.Revoked then
            declare
               Act : constant HP.Removal_Action :=
                 HP.Evaluate_Key_Removal (Enrolled_Keys (I).Watch_Policy);
            begin
               if Act.Downgrade_Claims then
                  OK := Push_Claims_To_Procmgr (Enrolled_Keys (I).Watch_Domain, Act.Claims);
               end if;
               if Act.Freeze_Zone and then Enrolled_Keys (I).Watch_Domain /= DI.No_Domain then
                  OK := Freeze_Domain_In_Procmgr (Enrolled_Keys (I).Watch_Domain);
                  CuBit.Log.Info ("hwkey: froze BYOD zone on hardware key removal");
               end if;
            end;
         end if;
      end loop;
   end On_Key_Removed;

   ---------------------------------------------------------------------------
   --  devmgr xHCI CCID discovery + live presence polling
   ---------------------------------------------------------------------------
   procedure Discover_XHCI_Controllers is
      Req      : Message;
      Tag      : MessageTag;
      Received : HIPC.Carried;
   begin
      if not Startup.Devmgr.Present or else Controller_Count > 0 then
         return;
      end if;
      for Ordinal in 0 .. Max_Controllers - 1 loop
         Req :=
           (tag => (label => CP.Op_Devmgr_Get_CCID, length => 1,
                    protocol => 0, ipc => <>, reserved => 0),
            authorityTag => 0,
            words => [0 => Unsigned_64 (Ordinal), others => 0],
            senderDomain => <>);
         Tag := HIPC.Call_Accepting
           (Target   => Startup.Devmgr.Value,
            Msg      => Req,
            Deadline => Deadline_After (IPC_Timeout_Ms),
            Received => Received);
         exit when Tag = NULL_TAG or else Tag.label /= CP.Reply_OK;
         if Req.words (1) = 1 then
            declare
               Acc : constant HIPC.Accepted_Endpoint := HIPC.Accept_Endpoint (Received);
            begin
               if Acc.OK then
                  Controller_Count := Controller_Count + 1;
                  Controllers (Controller_Count) := Acc.Value;
               end if;
            end;
         end if;
         exit when Unsigned_64 (Ordinal + 1) >= Req.words (0);
      end loop;
      if Controller_Count > 0 then
         CuBit.Log.Info ("hwkey: discovered" & Natural'Image (Controller_Count) &
                         " xHCI CCID controller endpoint(s)");
      end if;
   end Discover_XHCI_Controllers;

   procedure Refresh_Presence is
      Now_Present : Boolean := Mock_Attached;
   begin
      if Controller_Count = 0 then
         Discover_XHCI_Controllers;
      end if;
      USB_CCID_Present := False;
      Active_Ctrl := 0;
      for I in 1 .. Controller_Count loop
         declare
            Msg : Message :=
              (tag => (label => CP.Op_CCID_Status, length => 0,
                       protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0, words => [others => 0], senderDomain => <>);
            Tag : constant MessageTag :=
              capCall (Controllers (I), Msg, Deadline_After (500));
         begin
            if Tag /= NULL_TAG and then Tag.label = CP.Reply_OK and then Msg.words (0) = 1 then
               USB_CCID_Present := True;
               USB_CCID_Gen := Msg.words (1);
               Active_Ctrl := I;
               Now_Present := True;
               exit;
            end if;
         end;
      end loop;

      if Last_Known_Pres and then not Now_Present then
         On_Key_Removed;
      end if;
      Last_Known_Pres := Now_Present;
   end Refresh_Presence;

   ---------------------------------------------------------------------------
   --  PIV certificate read & SHA-256 fingerprint helper
   ---------------------------------------------------------------------------
   procedure Read_PIV_Fingerprint
     (Slot : PIV.Slot;
      FP   : out HP.Fingerprint_32;
      OK   : out Boolean)
   is
      ATR      : PIV.Bytes (0 .. 63);
      ATR_Len  : PIV.Index;
      Cert     : PIV.Bytes (0 .. PIV.Max_Object - 1);
      Cert_Len : PIV.Index;
      St       : PIV.Status;
      Power_OK : Boolean;
   begin
      FP := HP.Zero_Fingerprint;
      OK := False;
      if not Key_Present then
         return;
      end if;
      PIV.CCID.Power_On (Reader, ATR, ATR_Len, Power_OK);
      if not Power_OK then
         return;
      end if;
      PIV.Select_Applet (Reader_Transmit'Unrestricted_Access, St);
      if St /= PIV.Success then
         return;
      end if;
      PIV_Applet_Ready := True;
      PIV.Read_Certificate (Reader_Transmit'Unrestricted_Access, Slot, Cert, Cert_Len, St);
      if St /= PIV.Success or else Cert_Len = 0 or else Natural (Cert_Len) > 4096 then
         return;
      end if;
      declare
         Raw    : Auth_TOTP.Byte_Array (1 .. Natural (Cert_Len));
         Digest : Auth_TOTP.SHA256_Digest_Bytes;
      begin
         for I in Raw'Range loop
            Raw (I) := Unsigned_8 (Cert (PIV.Index (I - 1)));
         end loop;
         Auth_TOTP.SHA256_Digest (Raw, Digest);
         for I in FP'Range loop
            FP (I) := Digest (I);
         end loop;
      end;
      OK := True;
   end Read_PIV_Fingerprint;

   function Decode_Slot (Raw : Unsigned_64) return PIV.Slot is
   begin
      case Raw is
         when 16#9C# => return PIV.Slot_9C_Signature;
         when 16#9D# => return PIV.Slot_9D_Key_Management;
         when 16#9E# => return PIV.Slot_9E_Card_Authentication;
         when others => return PIV.Slot_9A_Authentication;
      end case;
   end Decode_Slot;

   function Decode_Slot_Kind (Raw : Unsigned_64) return HP.PIV_Slot_Kind is
   begin
      case Raw is
         when 16#9C# => return HP.Slot_9C;
         when 16#9D# => return HP.Slot_9D;
         when 16#9E# => return HP.Slot_9E;
         when others => return HP.Slot_9A;
      end case;
   end Decode_Slot_Kind;

   function Enrolled_Key_Count return Natural is
      Count : Natural := 0;
   begin
      for I in Enrolled_Keys'Range loop
         if Enrolled_Keys (I).Key.Used and then not Enrolled_Keys (I).Key.Revoked then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Enrolled_Key_Count;

   procedure Reply_Msg
     (To : Process_ID; Label : Unsigned_32; Len : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64 := 0)
   is
      Ignore : Unsigned_64;
   begin
      Ignore := reply
        (To,
         (tag => (label => Label, length => Len, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0, words => [W0, W1, W2, W3], senderDomain => <>));
   end Reply_Msg;

   ---------------------------------------------------------------------------
   --  IPC Request Dispatch
   ---------------------------------------------------------------------------
   procedure Handle_Request (From : Process_ID; Req : Message) is
   begin
      --  All hwkey.svc operations are System_Domain only (Desktop Greeter,
      --  procmgr, tls.svc, authorized System tools). Untrusted apps NEVER
      --  talk to security keys or TOTP secrets directly!
      if Req.senderDomain /= DI.System_Domain then
         Reply_Msg (From, P.Reply_Error, 1, P.Err_Unauthorized);
         return;
      end if;

      case Req.tag.label is
         when P.Op_Status =>
            Refresh_Presence;
            declare
               Flags : Unsigned_64 := 0;
            begin
               if Key_Present then
                  Flags := Flags or P.Flag_CCID_Present;
               end if;
               if PIV_Applet_Ready then
                  Flags := Flags or P.Flag_PIV_Ready;
               end if;
               if TOTP_Cred.Used then
                  Flags := Flags or P.Flag_TOTP_Ready;
               end if;
               if Mock_Attached then
                  Flags := Flags or P.Flag_Mock_Active;
               end if;
               Flags := Flags
                 or Shift_Left (Unsigned_64 (Enrolled_Key_Count), 8)
                 or Shift_Left (Unsigned_64 (Controller_Count), 16);
               Reply_Msg
                 (From, P.Reply_OK, 4,
                  W0 => Flags,
                  W1 => (if Mock_Attached then Mock_Gen else USB_CCID_Gen),
                  W2 => Unsigned_64 (Last_Auth_Level)
                        or Shift_Left (Unsigned_64 (Last_Status_Code), 8),
                  W3 => Removal_Events);
            end;

         when P.Op_Test_Control =>
            if Req.words (0) = P.Test_Attach_Mock_PIV then
               Mock_Attached := True;
               Mock_PIN_OK := False;
               Mock_Gen := Mock_Gen + 1;
               Last_Known_Pres := True;
               CuBit.Log.Info ("hwkey: simulated PIV CCID token attached");
               Reply_Msg (From, P.Reply_OK, 1, Mock_Gen);
            elsif Req.words (0) = P.Test_Detach_Mock_PIV then
               if Mock_Attached then
                  Mock_Attached := False;
                  Mock_Gen := Mock_Gen + 1;
                  Last_Known_Pres := USB_CCID_Present;
                  On_Key_Removed;
               end if;
               Reply_Msg (From, P.Reply_OK, 1, Removal_Events);
            else
               Reply_Msg (From, P.Reply_Error, 1, P.Err_Bad_Request);
            end if;

         when P.Op_Enroll_PIV =>
            declare
               Watch_Dom    : constant DI.Domain_Identity := DI.From_Word (Req.words (0));
               Principal    : constant DP.Principal_Id_Value := DP.Principal_Id_Value (Req.words (1));
               Slot_Raw     : constant Unsigned_64 := Req.words (2);
               Flags        : constant Unsigned_64 := Req.words (3);
               Fresh_Touch  : constant Boolean := (Flags and 1) /= 0;
               BYOD_Freeze  : constant Boolean := (Flags and 2) /= 0;
               Caller_Raw   : constant Unsigned_64 := Shift_Right (Flags, 8) and 16#07#;
               Target_Raw   : constant Unsigned_64 := Shift_Right (Flags, 16) and 16#07#;
               Caller_Kind  : constant DP.Principal_Kind :=
                 (if Caller_Raw <= DP.Principal_Kind'Pos (DP.Principal_Kind'Last)
                  then DP.Principal_Kind'Val (Natural (Caller_Raw)) else DP.Standard_User);
               Target_Kind  : constant DP.Principal_Kind :=
                 (if Target_Raw <= DP.Principal_Kind'Pos (DP.Principal_Kind'Last)
                  then DP.Principal_Kind'Val (Natural (Target_Raw)) else DP.Standard_User);
               FP           : HP.Fingerprint_32;
               Read_OK      : Boolean;
               Slot_Index   : Natural := 0;
            begin
               if Principal = DP.No_Principal
                 or else not HP.Can_Enroll_Credential (Caller_Kind, Target_Kind, Fresh_Touch)
               then
                  Reply_Msg (From, P.Reply_Error, 1, P.Err_Denied);
                  return;
               end if;
               Refresh_Presence;
               Read_PIV_Fingerprint (Decode_Slot (Slot_Raw), FP, Read_OK);
               if not Read_OK then
                  Reply_Msg (From, P.Reply_Error, 1, P.Err_No_Key);
                  return;
               end if;
               for I in Enrolled_Keys'Range loop
                  if not Enrolled_Keys (I).Key.Used then
                     Slot_Index := I;
                     exit;
                  end if;
               end loop;
               if Slot_Index = 0 then
                  Reply_Msg (From, P.Reply_Error, 1, P.Err_Denied);
                  return;
               end if;
               Enrolled_Keys (Slot_Index) :=
                 (Key =>
                    (Used        => True,
                     Revoked     => False,
                     Principal   => Principal,
                     Slot        => Decode_Slot_Kind (Slot_Raw),
                     Require_PIN => True,
                     Fingerprint => FP),
                  Watch_Domain => Watch_Dom,
                  Watch_Policy =>
                    (if BYOD_Freeze then HP.BYOD_Work_Zone_Policy
                     else HP.Vault_Zone_Policy));
               CuBit.Log.Info ("hwkey: enrolled PIV key for principal" &
                               DP.Principal_Id_Value'Image (Principal));
               Reply_Msg (From, P.Reply_OK, 1, Unsigned_64 (Slot_Index));
            end;

         when P.Op_Unlock_PIV =>
            declare
               Target_Dom : constant DI.Domain_Identity := DI.From_Word (Req.words (0));
               Slot_Raw   : constant Unsigned_64 := Req.words (1);
               PIN_Len    : constant Natural :=
                 Natural (Unsigned_64'Min (Req.words (2), 8));
               PIN_Packed : Unsigned_64 := Req.words (3);
               PIN_Bytes  : PIV.Bytes (0 .. 7) := [others => 0];
               FP         : HP.Fingerprint_32;
               Read_OK    : Boolean;
               PIN_OK     : Boolean := False;
               Sig_OK     : Boolean := False;
               St         : PIV.Status;
               Retries    : Natural;
               Challenge  : PIV.Bytes (0 .. 31) := [others => 0];
               Challenge_Raw : CuBit.Hardware_Random.Byte_Array (1 .. 32) := [others => 0];
               Rand_OK    : Boolean := False;
               Sig        : PIV.Bytes (0 .. Max_PIV_Signature - 1);
               Sig_Len    : PIV.Index;
               Matched    : Natural := 0;
               Dec        : HP.Unlock_Decision;
            begin
               Refresh_Presence;
               Read_PIV_Fingerprint (Decode_Slot (Slot_Raw), FP, Read_OK);
               if not Read_OK then
                  PIN_Packed := 0;
                  pragma Inspection_Point (PIN_Packed);
                  Reply_Msg (From, P.Reply_Error, 1, P.Err_No_Key);
                  return;
               end if;
               for I in Enrolled_Keys'Range loop
                  if Enrolled_Keys (I).Key.Used
                    and then Enrolled_Keys (I).Key.Fingerprint = FP
                  then
                     Matched := I;
                     exit;
                  end if;
               end loop;
               if Matched = 0 then
                  PIN_Packed := 0;
                  pragma Inspection_Point (PIN_Packed);
                  Last_Status_Code := Unsigned_8 (HP.Unlock_Status'Pos (HP.Denied_Unknown_Key));
                  Reply_Msg (From, P.Reply_OK, 3,
                             Unsigned_64 (HP.Unlock_Status'Pos (HP.Denied_Unknown_Key)), 0, 0);
                  return;
               end if;

               if PIN_Len in 6 .. 8 then
                  for I in 0 .. PIN_Len - 1 loop
                     PIN_Bytes (PIV.Index (I)) :=
                       PIV.Byte (Shift_Right (PIN_Packed, I * 8) and 16#FF#);
                  end loop;
                  PIV.Verify_PIN
                    (Reader_Transmit'Unrestricted_Access,
                     PIN_Bytes (0 .. PIV.Index (PIN_Len - 1)),
                     Result       => St,
                     Retries_Left => Retries);
                  PIN_OK := (St = PIV.Success);
               end if;
               --  Immediately wipe PIN bytes from stack/registers.
               PIN_Bytes := [others => 0];
               PIN_Packed := 0;
               pragma Inspection_Point (PIN_Bytes);
               pragma Inspection_Point (PIN_Packed);

               if PIN_OK then
                  CuBit.Hardware_Random.Fill (Challenge_Raw, Rand_OK);
                  if Rand_OK then
                     for I in 0 .. 31 loop
                        Challenge (PIV.Index (I)) := PIV.Byte (Challenge_Raw (I + 1));
                     end loop;
                     PIV.Sign
                       (Reader_Transmit'Unrestricted_Access,
                        Decode_Slot (Slot_Raw),
                        PIV.ECC_P256,
                        Challenge, Sig, Sig_Len, St);
                     Sig_OK := (St = PIV.Success and then Sig_Len > 0);
                  end if;
               end if;

               Dec := HP.Evaluate_PIV_Unlock
                 (Key                => Enrolled_Keys (Matched).Key,
                  Presented_FP       => FP,
                  PIN_Verified       => PIN_OK,
                  Signature_Verified => Sig_OK);
               Last_Status_Code := Unsigned_8 (HP.Unlock_Status'Pos (Dec.Status));
               if Dec.Status = HP.Granted then
                  if not Push_Claims_To_Procmgr (Target_Dom, Dec.Claims) then
                     Reply_Msg (From, P.Reply_Error, 1, P.Err_Procmgr);
                     return;
                  end if;
                  Last_Auth_Level := Unsigned_8 (DP.Auth_Strength'Pos (Dec.Claims.Auth));
                  CuBit.Log.Info ("hwkey: PIV hardware key unlock GRANTED");
               end if;
               Reply_Msg
                 (From, P.Reply_OK, 3,
                  W0 => Unsigned_64 (HP.Unlock_Status'Pos (Dec.Status)),
                  W1 => Unsigned_64 (DP.Auth_Strength'Pos (Dec.Claims.Auth)),
                  W2 => Unsigned_64 (DP.Presence_Kind'Pos (Dec.Claims.Presence)));
            end;

         when P.Op_Enroll_TOTP =>
            declare
               Principal   : constant DP.Principal_Id_Value := DP.Principal_Id_Value (Req.words (0));
               Secret_Len  : constant Unsigned_64 := Req.words (1);
               Is_Base32   : constant Boolean := (Req.words (2) and 1) /= 0;
               Flags       : constant Unsigned_64 := Req.words (3);
               Fresh_Touch : constant Boolean := (Flags and 1) /= 0;
               Caller_Raw  : constant Unsigned_64 := Shift_Right (Flags, 8) and 16#07#;
               Target_Raw  : constant Unsigned_64 := Shift_Right (Flags, 16) and 16#07#;
               Algo_Raw    : constant Unsigned_64 := Shift_Right (Flags, 24) and 16#01#;
               Caller_Kind : constant DP.Principal_Kind :=
                 (if Caller_Raw <= DP.Principal_Kind'Pos (DP.Principal_Kind'Last)
                  then DP.Principal_Kind'Val (Natural (Caller_Raw)) else DP.Standard_User);
               Target_Kind : constant DP.Principal_Kind :=
                 (if Target_Raw <= DP.Principal_Kind'Pos (DP.Principal_Kind'Last)
                  then DP.Principal_Kind'Val (Natural (Target_Raw)) else DP.Standard_User);
               Loan_Mem    : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
               Loan_Base   : System.Address := System.Null_Address;
               Loan_Bytes  : Unsigned_64 := 0;
               Acquired    : Boolean := False;
               Decoded     : Auth_TOTP.Secret_Buffer := [others => 0];
               Dec_Len     : Auth_TOTP.Secret_Length := 0;
               Valid       : Boolean := False;
            begin
               if Principal = DP.No_Principal
                 or else Secret_Len = 0 or else Secret_Len > 128
                 or else not HP.Can_Enroll_Credential (Caller_Kind, Target_Kind, Fresh_Touch)
               then
                  Reply_Msg (From, P.Reply_Error, 1, P.Err_Denied);
                  return;
               end if;
               ML.Map_Offered (From, Secret_Len, Writable => False,
                               Mem => Loan_Mem, Base => Loan_Base,
                               Mapped_Bytes => Loan_Bytes, OK => Acquired);
               if not Acquired then
                  Reply_Msg (From, P.Reply_Error, 1, P.Err_Bad_Request);
                  return;
               end if;
               if Is_Base32 then
                  declare
                     Txt : String (1 .. Natural (Secret_Len))
                       with Import, Address => Loan_Base;
                  begin
                     Auth_TOTP.Decode_Base32 (Txt, Decoded, Dec_Len, Valid);
                  end;
               elsif Secret_Len <= Auth_TOTP.Max_Secret_Bytes then
                  declare
                     Raw : Auth_TOTP.Byte_Array (1 .. Natural (Secret_Len))
                       with Import, Address => Loan_Base;
                  begin
                     for I in Raw'Range loop
                        Decoded (I) := Raw (I);
                     end loop;
                     Dec_Len := Natural (Secret_Len);
                     Valid := True;
                  end;
               end if;
               ML.Close_Mapped (Loan_Mem);
               if not Valid or else Dec_Len = 0 then
                  Decoded := [others => 0];
                  pragma Inspection_Point (Decoded);
                  Reply_Msg (From, P.Reply_Error, 1, P.Err_Bad_Request);
                  return;
               end if;
               TOTP_Cred :=
                 (Used               => True,
                  Principal          => Principal,
                  Secret             => Decoded,
                  Secret_Len         => Dec_Len,
                  Algorithm          => (if Algo_Raw = 1 then Auth_TOTP.TOTP_SHA256
                                         else Auth_TOTP.TOTP_SHA1),
                  Last_Accepted_Step => Auth_TOTP.No_Step);
               Decoded := [others => 0];
               pragma Inspection_Point (Decoded);
               CuBit.Log.Info ("hwkey: enrolled RFC 6238 TOTP 2FA credential");
               Reply_Msg (From, P.Reply_OK, 1, Unsigned_64 (Dec_Len));
            end;

         when P.Op_Unlock_TOTP =>
            declare
               Target_Dom   : constant DI.Domain_Identity := DI.From_Word (Req.words (0));
               Code         : constant Auth_TOTP.TOTP_Code :=
                 Auth_TOTP.TOTP_Code (Req.words (1) and 16#FFFF_FFFF#);
               Unix_Time    : Auth_TOTP.Unix_Timestamp :=
                 Auth_TOTP.Unix_Timestamp (Req.words (2));
               Clock_Stamp  : CuBit.Clocks.Snapshot;
               Clock_OK     : Boolean := False;
               Flags        : constant Unsigned_64 := Req.words (3);
               Password_OK  : constant Boolean := (Flags and P.TOTP_Flag_Password_OK) /= 0;
               Policy       : constant HP.Zone_Auth_Policy :=
                 (if (Flags and P.TOTP_Flag_BYOD_Policy) /= 0
                  then HP.BYOD_Work_Zone_Policy
                  else HP.Personal_Zone_Policy);
               Accepted     : Boolean := False;
               Matched_Step : Auth_TOTP.TOTP_Step := Auth_TOTP.No_Step;
               Dec          : HP.Unlock_Decision;
               use type Auth_TOTP.Unix_Timestamp;
            begin
               if not TOTP_Cred.Used or else TOTP_Cred.Secret_Len = 0 then
                  Reply_Msg (From, P.Reply_Error, 1, P.Err_No_Key);
                  return;
               end if;
               if Unix_Time = 0 then
                  if Startup.Clock.Present then
                     CuBit.Clocks.Read (Startup.Clock.Value, Clock_Stamp, Clock_OK);
                  end if;
                  if Clock_OK and then CuBit.Clocks.Is_Valid_Wall_Time (Clock_Stamp.Quality) then
                     Unix_Time := Auth_TOTP.Unix_Timestamp (Clock_Stamp.UTC_Seconds);
                  else
                     Reply_Msg (From, P.Reply_Error, 1, P.Err_Denied);
                     return;
                  end if;
               end if;
               Auth_TOTP.Verify_TOTP
                 (Secret             => TOTP_Cred.Secret (1 .. TOTP_Cred.Secret_Len),
                  Unix_Seconds       => Unix_Time,
                  Candidate_Code     => Code,
                  Last_Accepted_Step => TOTP_Cred.Last_Accepted_Step,
                  Algorithm          => TOTP_Cred.Algorithm,
                  Digits_Out         => Auth_TOTP.Six_Digits,
                  Period             => Auth_TOTP.Default_Period_Seconds,
                  Window             => 1,
                  Accepted           => Accepted,
                  Matched_Step       => Matched_Step);
               Dec := HP.Evaluate_TOTP_Unlock
                 (Policy             => Policy,
                  Principal          => TOTP_Cred.Principal,
                  Password_Verified  => Password_OK,
                  TOTP_Verified      => Accepted,
                  Matched_Step       => Matched_Step,
                  Last_Accepted_Step => TOTP_Cred.Last_Accepted_Step);
               Last_Status_Code := Unsigned_8 (HP.Unlock_Status'Pos (Dec.Status));
               if Dec.Status = HP.Granted then
                  TOTP_Cred.Last_Accepted_Step := Matched_Step;
                  if not Push_Claims_To_Procmgr (Target_Dom, Dec.Claims) then
                     Reply_Msg (From, P.Reply_Error, 1, P.Err_Procmgr);
                     return;
                  end if;
                  Last_Auth_Level := Unsigned_8 (DP.Auth_Strength'Pos (Dec.Claims.Auth));
                  CuBit.Log.Info ("hwkey: RFC 6238 TOTP 2FA unlock GRANTED");
               end if;
               Reply_Msg
                 (From, P.Reply_OK, 3,
                  W0 => Unsigned_64 (HP.Unlock_Status'Pos (Dec.Status)),
                  W1 => Unsigned_64 (Matched_Step),
                  W2 => Unsigned_64 (DP.Auth_Strength'Pos (Dec.Claims.Auth)));
            end;

         when P.Op_Sign =>
            declare
               Slot_Raw   : constant Unsigned_64 := Req.words (0);
               Algo_Raw   : constant Unsigned_64 := Req.words (1);
               Digest_Len : constant Unsigned_64 := Req.words (2);
               Algo       : constant PIV.Algorithm :=
                 (case Algo_Raw is
                    when 16#14# => PIV.ECC_P384,
                    when 16#07# => PIV.RSA_2048,
                    when others => PIV.ECC_P256);
               Loan_Mem   : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
               Loan_Base  : System.Address := System.Null_Address;
               Loan_Bytes : Unsigned_64 := 0;
               Acquired   : Boolean := False;
               Sig        : PIV.Bytes (0 .. Max_PIV_Signature - 1);
               Sig_Len    : PIV.Index := 0;
               St         : PIV.Status;
            begin
               if not Key_Present or else Digest_Len = 0 or else Digest_Len > 256 then
                  Reply_Msg (From, P.Reply_Error, 1, P.Err_Bad_Request);
                  return;
               end if;
               if not PIV_Applet_Ready then
                  declare
                     ATR      : PIV.Bytes (0 .. 63);
                     ATR_Len  : PIV.Index;
                     Power_OK : Boolean := False;
                  begin
                     PIV.CCID.Power_On (Reader, ATR, ATR_Len, Power_OK);
                     if Power_OK then
                        PIV.Select_Applet (Reader_Transmit'Unrestricted_Access, St);
                        PIV_Applet_Ready := (St = PIV.Success);
                     end if;
                  end;
                  if not PIV_Applet_Ready then
                     Reply_Msg (From, P.Reply_Error, 1, P.Err_No_Key);
                     return;
                  end if;
               end if;
               ML.Map_Offered (From, Unsigned_64 (Max_PIV_Signature), Writable => True,
                               Mem => Loan_Mem, Base => Loan_Base,
                               Mapped_Bytes => Loan_Bytes, OK => Acquired);
               if not Acquired then
                  Reply_Msg (From, P.Reply_Error, 1, P.Err_Bad_Request);
                  return;
               end if;
               declare
                  In_Buf : array (0 .. 255) of Unsigned_8
                    with Import, Address => Loan_Base;
                  Digest : PIV.Bytes (0 .. PIV.Index (Digest_Len - 1));
               begin
                  for I in Digest'Range loop
                     Digest (I) := PIV.Byte (In_Buf (Natural (I)));
                  end loop;
                  PIV.Sign
                    (Reader_Transmit'Unrestricted_Access,
                     Decode_Slot (Slot_Raw), Algo, Digest, Sig, Sig_Len, St);
               end;
               if St = PIV.Success and then Sig_Len > 0 then
                  declare
                     Out_Buf : array (0 .. Max_PIV_Signature - 1) of Unsigned_8
                       with Import, Address => Loan_Base;
                  begin
                     for I in 0 .. Natural (Sig_Len) - 1 loop
                        Out_Buf (I) := Unsigned_8 (Sig (PIV.Index (I)));
                     end loop;
                  end;
                  ML.Close_Mapped (Loan_Mem);
                  Reply_Msg (From, P.Reply_OK, 1, Unsigned_64 (Sig_Len));
               else
                  ML.Close_Mapped (Loan_Mem);
                  Reply_Msg (From, P.Reply_Error, 1, P.Err_Denied);
               end if;
            end;

         when others =>
            Reply_Msg (From, P.Reply_Error, 1, P.Err_Bad_Request);
      end case;
   end Handle_Request;

   From      : Process_ID;
   Request   : Message;
   Found     : Boolean;
   Loan_OK   : Boolean;
   Reg_Res   : Unsigned_64;
   Activity  : Activity_Result;
   Ignore    : Unsigned_64;
   Next_Poll : Unsigned_64 := 0;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Messages.Exit_On_Stop;
   CuBit.Log.Info ("hwkey: starting (PIV/CCID + RFC 6238 TOTP 2FA broker)");

   ML.Create_Mapped (1, CCID_Loan, Loan_OK);
   if not Loan_OK then
      CuBit.Log.Warning ("hwkey: could not allocate CCID transfer loan page");
   end if;

   Reg_Res := registerDriver (Unsigned_64 (P.Service_Role), Startup.Registration);
   if Reg_Res = Unsigned_64'Last then
      CuBit.Log.Warning ("hwkey: service role registration failed");
      return;
   end if;
   HIPC.Accept_Handles (4);
   Discover_XHCI_Controllers;
   Refresh_Presence;
   CuBit.Log.Info ("hwkey: ready (role 54)");

   loop
      Poll_Service_Request (From, Request, Found);
      if Found then
         Handle_Request (From, Request);
      else
         declare
            Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
         begin
            if Now >= Next_Poll then
               Refresh_Presence;
               Next_Poll := Now + Poll_Interval_Ms;
            end if;
            Activity := Wait_For_Activity_Until (Next_Poll);
            if Activity = Unavailable then
               Ignore := CuBit.Waits.Sleep_For (10);
            end if;
         end;
      end if;
   end loop;
end HWKey_Main;
