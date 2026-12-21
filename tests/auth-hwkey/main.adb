pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Auth_QR;
with Auth_TOTP; use Auth_TOTP;
with Domain_Identities;
with Domain_Policy;
with HWKey_Policy;
with Agent_Consent_Policy;
with PIV;
with PIV.CCID;
with USB_Configurations;
with USB_Device_Roles;

procedure Main is
   package DI  renames Domain_Identities;
   package DP  renames Domain_Policy;
   package HP  renames HWKey_Policy;
   package ACP renames Agent_Consent_Policy;
   package UC  renames USB_Configurations;
   package UR  renames USB_Device_Roles;

   use type ACP.Consent_State;
   use type ACP.Monotonic_Ms;
   use type ACP.Scope_Mask;
   use type DI.Domain_Identity;

   use type DP.Auth_Strength;
   use type DP.Presence_Kind;
   use type HP.Unlock_Status;
   use type PIV.Byte;
   use type PIV.Index;
   use type PIV.Status;
   use type UC.Decode_Result;
   use type UR.Role;

   Checks : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   ---------------------------------------------------------------------------
   --  Mock CCID Bulk Out/In pipe for PIV.CCID + PIV end-to-end tests
   ---------------------------------------------------------------------------
   Mock_Resp     : PIV.Bytes (0 .. 255) := [others => 0];
   Mock_Resp_Len : PIV.Index := 0;
   Mock_PIN_OK   : Boolean := False;

   procedure Mock_Bulk_Out (Data : in PIV.Bytes; OK : out Boolean) is
      Msg_Type : constant PIV.Byte := Data (Data'First);
      Seq      : constant PIV.Byte := Data (Data'First + 6);
      Payload_Len : constant PIV.Index :=
        PIV.Index (Data (Data'First + 1))
        + 256 * PIV.Index (Data (Data'First + 2));

      procedure Set_Data_Block (Body_Bytes : PIV.Bytes) is
      begin
         Mock_Resp := [others => 0];
         Mock_Resp (0) := 16#80#; --  RDR_to_PC_DataBlock
         Mock_Resp (1) := PIV.Byte (Body_Bytes'Length mod 256);
         Mock_Resp (2) := PIV.Byte ((Body_Bytes'Length / 256) mod 256);
         Mock_Resp (6) := Seq;
         Mock_Resp (7) := 0; --  bStatus = OK, ICC present & active
         Mock_Resp (8) := 0;
         if Body_Bytes'Length > 0 then
            for I in PIV.Index range 0 .. PIV.Index (Body_Bytes'Length) - 1 loop
               Mock_Resp (10 + I) := Body_Bytes (Body_Bytes'First + I);
            end loop;
         end if;
         Mock_Resp_Len := 10 + PIV.Index (Body_Bytes'Length);
      end Set_Data_Block;
   begin
      OK := True;
      if Msg_Type = 16#62# then
         --  PC_to_RDR_IccPowerOn -> return YubiKey-like ATR
         Set_Data_Block ([16#3B#, 16#FD#, 16#13#, 16#00#, 16#00#, 16#81#, 16#31#]);
      elsif Msg_Type = 16#6F# and then Payload_Len >= 4 then
         declare
            INS : constant PIV.Byte := Data (Data'First + 11);
         begin
            if INS = 16#A4# then
               --  SELECT PIV applet -> 90 00
               Set_Data_Block ([16#90#, 16#00#]);
            elsif INS = 16#20# and then Payload_Len >= 13 then
               --  VERIFY PIN: expect "123456\xFF\xFF"
               if Data (Data'First + 15) = Character'Pos ('1')
                 and then Data (Data'First + 16) = Character'Pos ('2')
                 and then Data (Data'First + 17) = Character'Pos ('3')
                 and then Data (Data'First + 18) = Character'Pos ('4')
                 and then Data (Data'First + 19) = Character'Pos ('5')
                 and then Data (Data'First + 20) = Character'Pos ('6')
               then
                  Mock_PIN_OK := True;
                  Set_Data_Block ([16#90#, 16#00#]);
               else
                  Set_Data_Block ([16#63#, 16#C2#]); --  Wrong PIN, 2 retries left
               end if;
            elsif INS = 16#CB# then
               --  GET DATA cert object: 53 0A { 70 04 DE AD BE EF, 71 01 00, FE 00 } 90 00
               Set_Data_Block
                 ([16#53#, 16#0B#,
                   16#70#, 16#04#, 16#DE#, 16#AD#, 16#BE#, 16#EF#,
                   16#71#, 16#01#, 16#00#,
                   16#FE#, 16#00#,
                   16#90#, 16#00#]);
            elsif INS = 16#87# then
               --  GENERAL AUTHENTICATE (Sign): require PIN for 9A
               if not Mock_PIN_OK then
                  Set_Data_Block ([16#69#, 16#82#]); --  Security status not satisfied
               else
                  Set_Data_Block
                    ([16#7C#, 16#06#, 16#82#, 16#04#,
                      16#AA#, 16#BB#, 16#CC#, 16#DD#,
                      16#90#, 16#00#]);
               end if;
            else
               Set_Data_Block ([16#6D#, 16#00#]);
            end if;
         end;
      else
         OK := False;
      end if;
   end Mock_Bulk_Out;

   procedure Mock_Bulk_In (Data : out PIV.Bytes; Len : out PIV.Index; OK : out Boolean) is
   begin
      Data := [others => 0];
      if Mock_Resp_Len > Data'Length then
         Len := 0;
         OK := False;
         return;
      end if;
      for I in 0 .. Mock_Resp_Len - 1 loop
         Data (Data'First + I) := Mock_Resp (I);
      end loop;
      Len := Mock_Resp_Len;
      OK := True;
   end Mock_Bulk_In;

   CCID_Reader : PIV.CCID.Reader :=
     (Bulk_Out => Mock_Bulk_Out'Unrestricted_Access,
      Bulk_In  => Mock_Bulk_In'Unrestricted_Access,
      Seq      => 0,
      Slot     => 0);

   procedure CCID_Transmit
     (Cmd      : in     PIV.Bytes;
      Resp     :    out PIV.Bytes;
      Resp_Len :    out PIV.Index;
      OK       :    out Boolean)
   is
   begin
      PIV.CCID.Transfer (CCID_Reader, Cmd, Resp, Resp_Len, OK);
   end CCID_Transmit;

begin
   ---------------------------------------------------------------------------
   --  1. RFC 6238 Appendix B Official TOTP Test Vectors (SHA-1 & SHA-256)
   ---------------------------------------------------------------------------
   declare
      --  "12345678901234567890" (20 bytes, RFC 6238 SHA-1 seed)
      Seed_SHA1 : constant Byte_Array (1 .. 20) :=
        [16#31#, 16#32#, 16#33#, 16#34#, 16#35#, 16#36#, 16#37#, 16#38#, 16#39#, 16#30#,
         16#31#, 16#32#, 16#33#, 16#34#, 16#35#, 16#36#, 16#37#, 16#38#, 16#39#, 16#30#];
      --  "12345678901234567890123456789012" (32 bytes, RFC 6238 SHA-256 seed)
      Seed_SHA256 : constant Byte_Array (1 .. 32) :=
        [16#31#, 16#32#, 16#33#, 16#34#, 16#35#, 16#36#, 16#37#, 16#38#, 16#39#, 16#30#,
         16#31#, 16#32#, 16#33#, 16#34#, 16#35#, 16#36#, 16#37#, 16#38#, 16#39#, 16#30#,
         16#31#, 16#32#, 16#33#, 16#34#, 16#35#, 16#36#, 16#37#, 16#38#, 16#39#, 16#30#,
         16#31#, 16#32#];
      Decoded_Buf : Secret_Buffer;
      Decoded_Len : Secret_Length;
      B32_OK      : Boolean;
      Acc         : Boolean;
      Step_Out    : TOTP_Step;
   begin
      --  RFC 6238 SHA-1 8-digit vectors:
      Check (Compute_Code (Seed_SHA1, 59 / 30, TOTP_SHA1, Eight_Digits) = 94287082,
             "RFC 6238 SHA-1 T=59 -> 94287082");
      Check (Compute_Code (Seed_SHA1, 1111111109 / 30, TOTP_SHA1, Eight_Digits) = 07081804,
             "RFC 6238 SHA-1 T=1111111109 -> 07081804");
      Check (Compute_Code (Seed_SHA1, 1111111111 / 30, TOTP_SHA1, Eight_Digits) = 14050471,
             "RFC 6238 SHA-1 T=1111111111 -> 14050471");
      Check (Compute_Code (Seed_SHA1, 1234567890 / 30, TOTP_SHA1, Eight_Digits) = 89005924,
             "RFC 6238 SHA-1 T=1234567890 -> 89005924");
      Check (Compute_Code (Seed_SHA1, 2000000000 / 30, TOTP_SHA1, Eight_Digits) = 69279037,
             "RFC 6238 SHA-1 T=2000000000 -> 69279037");
      Check (Compute_Code (Seed_SHA1, 20000000000 / 30, TOTP_SHA1, Eight_Digits) = 65353130,
             "RFC 6238 SHA-1 T=20000000000 -> 65353130");

      --  RFC 6238 SHA-256 8-digit vectors:
      Check (Compute_Code (Seed_SHA256, 59 / 30, TOTP_SHA256, Eight_Digits) = 46119246,
             "RFC 6238 SHA-256 T=59 -> 46119246");
      Check (Compute_Code (Seed_SHA256, 1111111109 / 30, TOTP_SHA256, Eight_Digits) = 68084774,
             "RFC 6238 SHA-256 T=1111111109 -> 68084774");
      Check (Compute_Code (Seed_SHA256, 1111111111 / 30, TOTP_SHA256, Eight_Digits) = 67062674,
             "RFC 6238 SHA-256 T=1111111111 -> 67062674");
      Check (Compute_Code (Seed_SHA256, 1234567890 / 30, TOTP_SHA256, Eight_Digits) = 91819424,
             "RFC 6238 SHA-256 T=1234567890 -> 91819424");

      --  RFC 4648 Base32 decoding of "12345678901234567890" with spaces/lowercase
      Decode_Base32 ("gezdgnbv gy3tqojq-GEZDGNBVGY3TQOJQ", Decoded_Buf, Decoded_Len, B32_OK);
      Check (B32_OK and then Decoded_Len = 20 and then Decoded_Buf (1 .. 20) = Seed_SHA1,
             "Base32 decodes otpauth seed with spaces/dashes/lowercase");
      Decode_Base32 ("INVALID!BASE32", Decoded_Buf, Decoded_Len, B32_OK);
      Check (not B32_OK and then Decoded_Len = 0,
             "Base32 rejects invalid characters");

      --  Verify_TOTP: accept valid 6-digit code with +/-1 skew, reject replay!
      Verify_TOTP
        (Secret => Seed_SHA1, Unix_Seconds => 1234567890 + 30, --  skew +1 step
         Candidate_Code => 005924, Last_Accepted_Step => 0,
         Algorithm => TOTP_SHA1, Digits_Out => Six_Digits,
         Accepted => Acc, Matched_Step => Step_Out);
      Check (Acc and then Step_Out = 1234567890 / 30,
             "Verify_TOTP accepts 6-digit code within +/-1 skew window");

      Verify_TOTP
        (Secret => Seed_SHA1, Unix_Seconds => 1234567890 + 30,
         Candidate_Code => 005924, Last_Accepted_Step => Step_Out,
         Algorithm => TOTP_SHA1, Digits_Out => Six_Digits,
         Accepted => Acc, Matched_Step => Step_Out);
      Check (not Acc,
             "Verify_TOTP rejects replay of already-consumed step");
   end;

   ---------------------------------------------------------------------------
   --  2. SPARKPIV + PIV.CCID over mocked USB CCID Bulk Out / Bulk In
   ---------------------------------------------------------------------------
   declare
      ATR      : PIV.Bytes (0 .. 63);
      ATR_Len  : PIV.Index;
      OK       : Boolean;
      St       : PIV.Status;
      Retries  : Natural;
      Cert     : PIV.Bytes (0 .. 127);
      Cert_Len : PIV.Index;
      Digest   : constant PIV.Bytes (0 .. 31) := [others => 16#5A#];
      Sig      : PIV.Bytes (0 .. 127);
      Sig_Len  : PIV.Index;
      Bad_PIN  : constant PIV.Bytes (0 .. 5) :=
        [Character'Pos ('0'), Character'Pos ('0'), Character'Pos ('0'),
         Character'Pos ('0'), Character'Pos ('0'), Character'Pos ('0')];
      Good_PIN : constant PIV.Bytes (0 .. 5) :=
        [Character'Pos ('1'), Character'Pos ('2'), Character'Pos ('3'),
         Character'Pos ('4'), Character'Pos ('5'), Character'Pos ('6')];
   begin
      PIV.CCID.Power_On (CCID_Reader, ATR, ATR_Len, OK);
      Check (OK and then ATR_Len = 7 and then ATR (0) = 16#3B#,
             "PIV.CCID Power_On returns ATR");
      PIV.Select_Applet (CCID_Transmit'Unrestricted_Access, St);
      Check (St = PIV.Success, "PIV Select_Applet succeeds over CCID");
      PIV.Read_Certificate
        (CCID_Transmit'Unrestricted_Access, PIV.Slot_9A_Authentication, Cert, Cert_Len, St);
      Check (St = PIV.Success and then Cert_Len = 4
             and then Cert (0) = 16#DE# and then Cert (3) = 16#EF#,
             "PIV Read_Certificate extracts DER cert from 53/70 TLV");
      PIV.Sign (CCID_Transmit'Unrestricted_Access, PIV.Slot_9A_Authentication,
                PIV.ECC_P256, Digest, Sig, Sig_Len, St);
      Check (St = PIV.Security_Status and then Sig_Len = 0,
             "PIV Sign refuses before Verify_PIN (69 82)");
      PIV.Verify_PIN (CCID_Transmit'Unrestricted_Access, Bad_PIN, St, Retries);
      Check (St = PIV.Wrong_PIN and then Retries = 2,
             "PIV Verify_PIN reports Wrong_PIN + retries left");
      PIV.Verify_PIN (CCID_Transmit'Unrestricted_Access, Good_PIN, St, Retries);
      Check (St = PIV.Success, "PIV Verify_PIN succeeds with valid PIN");
      PIV.Sign (CCID_Transmit'Unrestricted_Access, PIV.Slot_9A_Authentication,
                PIV.ECC_P256, Digest, Sig, Sig_Len, St);
      Check (St = PIV.Success and then Sig_Len = 4
             and then Sig (0) = 16#AA# and then Sig (3) = 16#DD#,
             "PIV Sign returns DER signature after PIN verification");
   end;

   ---------------------------------------------------------------------------
   --  3. HWKey_Policy (PIV + TOTP + BYOD Freeze_On_Key_Remove + Owner/Admin)
   ---------------------------------------------------------------------------
   declare
      FP_Alice : constant HP.Fingerprint_32 := [1 => 16#A1#, 32 => 16#CE#, others => 16#11#];
      FP_Other : constant HP.Fingerprint_32 := [others => 16#22#];
      Key_A    : HP.Enrolled_Key :=
        (Used => True, Revoked => False, Principal => 1001,
         Slot => HP.Slot_9A, Require_PIN => True, Fingerprint => FP_Alice);
      Dec      : HP.Unlock_Decision;
      Removal  : HP.Removal_Action;
   begin
      Dec := HP.Evaluate_PIV_Unlock (Key_A, FP_Alice, PIN_Verified => True, Signature_Verified => True);
      Check (Dec.Status = HP.Granted and then Dec.Claims.Auth = DP.Hardware_Key
             and then Dec.Claims.Presence = DP.Local_Touch,
             "HWKey_Policy grants Hardware_Key + Local_Touch on valid PIV challenge");
      Dec := HP.Evaluate_PIV_Unlock (Key_A, FP_Other, PIN_Verified => True, Signature_Verified => True);
      Check (Dec.Status = HP.Denied_Unknown_Key and then not Dec.Claims.Authenticated,
             "HWKey_Policy denies mismatched X.509 fingerprint");
      Dec := HP.Evaluate_PIV_Unlock (Key_A, FP_Alice, PIN_Verified => False, Signature_Verified => True);
      Check (Dec.Status = HP.Denied_PIN_Required,
             "HWKey_Policy requires PIN when Require_PIN=True");
      Key_A.Revoked := True;
      Dec := HP.Evaluate_PIV_Unlock (Key_A, FP_Alice, PIN_Verified => True, Signature_Verified => True);
      Check (Dec.Status = HP.Denied_Revoked_Key,
             "HWKey_Policy denies revoked key");

      --  SEC-027.5: Verified_Hardware_Assertion strong private witness.
      declare
         A_Good, A_Bad : HP.Verified_Hardware_Assertion;
         Live_Key : constant HP.Enrolled_Key :=
           (Used => True, Revoked => False, Principal => 1001,
            Slot => HP.Slot_9A, Require_PIN => True, Fingerprint => FP_Alice);
      begin
         HP.Verify_PIV_Assertion (Live_Key, FP_Alice, True, False, A_Bad);
         Check (not HP.Is_Valid (A_Bad)
                and then HP.Issue_Hardware_Claims (A_Bad).Status = HP.Denied_Signature_Invalid
                and then not HP.Issue_Hardware_Claims (A_Bad).Claims.Authenticated,
                "SEC-027.5: Unverified signature cannot produce Valid Hardware_Assertion");
         HP.Verify_PIV_Assertion (Live_Key, FP_Alice, True, True, A_Good);
         Check (HP.Is_Valid (A_Good)
                and then HP.Issue_Hardware_Claims (A_Good).Status = HP.Granted
                and then HP.Issue_Hardware_Claims (A_Good).Claims.Auth = DP.Hardware_Key,
                "SEC-027.5: Verified_Hardware_Assertion issues Hardware_Key claims");
      end;

      --  TOTP 2FA unlocks Personal Zone, NEVER unlocks Vault / BYOD Work!
      Dec := HP.Evaluate_TOTP_Unlock
        (HP.Personal_Zone_Policy, Principal => 1001,
         Password_Verified => True, TOTP_Verified => True,
         Matched_Step => 100, Last_Accepted_Step => 99);
      Check (Dec.Status = HP.Granted and then Dec.Claims.Auth = DP.Password_Or_PIN
             and then Dec.Claims.Presence = DP.Local_Keyboard,
             "HWKey_Policy grants Password_Or_PIN + Local_Keyboard on valid TOTP 2FA");
      Dec := HP.Evaluate_TOTP_Unlock
        (HP.BYOD_Work_Zone_Policy, Principal => 1001,
         Password_Verified => True, TOTP_Verified => True,
         Matched_Step => 101, Last_Accepted_Step => 100);
      Check (Dec.Status = HP.Denied_Hardware_Key_Required,
             "HWKey_Policy refuses TOTP on Hardware_Key-only BYOD Work Zone");

      Removal := HP.Evaluate_Key_Removal (HP.BYOD_Work_Zone_Policy);
      Check (Removal.Downgrade_Claims and then Removal.Freeze_Zone and then not Removal.Claims.Authenticated,
             "BYOD Work Zone downgrades claims AND requests Freeze on key unplug");
      Check (HP.Can_Enroll_Credential (DP.Machine_Owner, DP.Machine_Owner, Fresh_Touch => True)
             and then not HP.Can_Enroll_Credential (DP.Admin_User, DP.Machine_Owner, Fresh_Touch => True)
             and then not HP.Can_Enroll_Credential (DP.Machine_Owner, DP.Standard_User, Fresh_Touch => False),
             "Enrollment enforces Machine_Owner separation and fresh touch");
   end;

   ---------------------------------------------------------------------------
   --  4. xHCI USB_Configurations & USB_Device_Roles: Composite YubiKey 5 CCID
   ---------------------------------------------------------------------------
   declare
      --  Composite USB descriptor: Interface 0 = HID Boot Keyboard,
      --  Interface 1 = USB Class 0x0B CCID (Bulk OUT 0x02, Bulk IN 0x82, Int IN 0x83).
      YubiKey_Desc : constant UC.Bytes :=
        [--  Configuration descriptor (9 bytes, total length = 9 + 9+7 + 9+7+7+7 = 55)
         9, 2, 55, 0, 2, 1, 0, 16#80#, 50,
         --  Interface 0: HID Boot Keyboard (class 3, sub 1, proto 1, 1 ep)
         9, 4, 0, 0, 1, 3, 1, 1, 0,
         --  Endpoint 0x81 Interrupt IN, max packet 8, interval 10
         7, 5, 16#81#, 3, 8, 0, 10,
         --  Interface 1: CCID Smart Card (class 0x0B, sub 0, proto 0, 3 eps)
         9, 4, 1, 0, 3, 16#0B#, 0, 0, 0,
         --  Endpoint 0x02 Bulk OUT, max packet 64
         7, 5, 16#02#, 2, 64, 0, 0,
         --  Endpoint 0x82 Bulk IN, max packet 64
         7, 5, 16#82#, 2, 64, 0, 0,
         --  Endpoint 0x83 Interrupt IN, max packet 8, interval 16
         7, 5, 16#83#, 3, 8, 0, 16];
      Cfg     : UC.Configuration;
      Dec_Res : UC.Decode_Result;
      Sel     : UR.Selection;
   begin
      UC.Decode (YubiKey_Desc, Cfg, Dec_Res);
      Check (Dec_Res = UC.Decoded
             and then Cfg.Keyboard.Present
             and then Cfg.CCID.Present
             and then Cfg.CCID.Number = 1
             and then Cfg.CCID.Output.Address = 16#02#
             and then Cfg.CCID.Input.Address = 16#82#
             and then Cfg.CCID.Notify.Address = 16#83#,
             "USB_Configurations decodes composite YubiKey HID + CCID (0x0B)");
      Sel := UR.Select_Roles
        (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True, CCID_Free => True);
      Check (Sel.Kind = UR.CCID_Role,
             "USB_Device_Roles selects CCID_Role for composite YubiKey when CCID_Free");
      Sel := UR.Select_Roles
        (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True, CCID_Free => False);
      Check (Sel.Kind = UR.HID_Role and then Sel.Keyboard,
             "USB_Device_Roles falls back to HID_Role when CCID_Free=False");
   end;

   ---------------------------------------------------------------------------
   --  4b. Composite YubiKey 5 (OTP + FIDO2 0xF1D0 + CCID) & FIDO-only key
   ---------------------------------------------------------------------------
   declare
      --  3 interfaces: IF0 Boot Keyboard, IF1 FIDO HID (64B Int IN/OUT), IF2 CCID (Bulk IN/OUT)
      YK5_Full : constant UC.Bytes :=
        [9, 2, 71, 0, 3, 1, 0, 16#80#, 50,
         --  IF0: HID Boot Keyboard
         9, 4, 0, 0, 1, 3, 1, 1, 0,
         7, 5, 16#81#, 3, 8, 0, 10,
         --  IF1: FIDO2 CTAPHID (class 3, sub 0, proto 0, 64B Int IN 0x84 + OUT 0x04)
         9, 4, 1, 0, 2, 3, 0, 0, 0,
         7, 5, 16#84#, 3, 64, 0, 5,
         7, 5, 16#04#, 3, 64, 0, 5,
         --  IF2: CCID Smart Card (Bulk OUT 0x02, Bulk IN 0x82)
         9, 4, 2, 0, 2, 16#0B#, 0, 0, 0,
         7, 5, 16#02#, 2, 64, 0, 0,
         7, 5, 16#82#, 2, 64, 0, 0];
      FIDO_Report : constant UC.Bytes :=
        [16#06#, 16#D0#, 16#F1#, 16#09#, 16#01#, 16#A1#, 16#01#];
      Vendor_Report : constant UC.Bytes :=
        [16#06#, 16#00#, 16#FF#, 16#09#, 16#01#, 16#A1#, 16#01#];
      Cfg     : UC.Configuration;
      Dec_Res : UC.Decode_Result;
      Sel     : UR.Selection;
   begin
      UC.Decode (YK5_Full, Cfg, Dec_Res);
      Check (Dec_Res = UC.Decoded
             and then Cfg.Keyboard.Present
             and then Cfg.FIDO.Present
             and then Cfg.FIDO.Number = 1
             and then Cfg.FIDO.Input.Address = 16#84#
             and then Cfg.FIDO.Output.Address = 16#04#
             and then Cfg.CCID.Present
             and then Cfg.CCID.Number = 2,
             "USB_Configurations decodes composite YubiKey 5 (OTP + FIDO2 + CCID)");
      Sel := UR.Select_Roles
        (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True,
         CCID_Free => True, FIDO_Free => True);
      Check (Sel.Kind = UR.CCID_Role and then Sel.CCID and then Sel.FIDO,
             "USB_Device_Roles claims both CCID and FIDO on composite YubiKey 5");
      Sel := UR.Select_Roles
        (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True,
         CCID_Free => False, FIDO_Free => True);
      Check (Sel.Kind = UR.CCID_Role and then not Sel.CCID and then Sel.FIDO,
             "USB_Device_Roles claims standalone FIDO when only FIDO_Free");
      Check (UC.Is_FIDO_Report_Descriptor (FIDO_Report),
             "Is_FIDO_Report_Descriptor accepts Usage Page 0xF1D0");
      Check (not UC.Is_FIDO_Report_Descriptor (Vendor_Report),
             "Is_FIDO_Report_Descriptor rejects non-FIDO vendor Usage Page 0xFF00");
   end;

   ---------------------------------------------------------------------------
   --  5. Agent_Consent_Policy (mTLS Remote Agent Consent Card & Trust Domain)
   ---------------------------------------------------------------------------
   declare
      FP_Agent    : constant HP.Fingerprint_32 := [1 => 16#AA#, 32 => 16#55#, others => 16#33#];
      FP_Impostor : constant HP.Fingerprint_32 := [1 => 16#BB#, others => 16#44#];
      Agent_Dom   : constant DI.Domain_Identity := DI.From_Word (16#0001_0007#);
      Sess        : ACP.Agent_Session;
      Eff         : ACP.Scope_Mask;
   begin
      Sess := ACP.Request_Consent
        (Session_Id       => 1,
         Name             => "claude-dev.agent.cubit.local",
         Client_Cert_FP   => FP_Agent,
         Requested_Scopes => ACP.Default_Checkbox_Mask or ACP.Scope_Read_Personal,
         Lifetime         => ACP.TTL_15_Min,
         Now_Ms           => 10_000);
      Check (Sess.State = ACP.Pending_Consent
             and then ACP.Effective_Scopes (Sess, FP_Agent, 10_000) = ACP.Scope_None,
             "Agent_Consent_Policy grants ZERO scopes before local human consent");

      Sess := ACP.Approve_Consent
        (Sess,
         Checked_Scopes  => ACP.Default_Checkbox_Mask,
         Chosen_Lifetime => ACP.TTL_15_Min,
         Minted_Domain   => Agent_Dom,
         Now_Ms          => 12_000);
      Eff := ACP.Effective_Scopes (Sess, FP_Agent, 12_500);
      Check (Sess.State = ACP.Active
             and then (Eff and ACP.Scope_Build_Test) /= 0
             and then (Eff and ACP.Scope_Upgrade_Apps) /= 0
             and then (Eff and ACP.Scope_Capture_Screen) /= 0
             and then not ACP.Personal_Documents_Allowed (Sess, FP_Agent, 12_500),
             "Approved Agent gets checked scopes only; Personal documents DENIED");

      Check (ACP.Effective_Scopes (Sess, FP_Impostor, 12_500) = ACP.Scope_None,
             "Impostor mTLS certificate gets ZERO scopes on approved Agent session");

      Sess := ACP.Pause_Session (Sess);
      Check (Sess.State = ACP.Paused_Frozen
             and then ACP.Effective_Scopes (Sess, FP_Agent, 13_000) = ACP.Scope_None,
             "Paused (Frozen) Agent session drops effective grants to zero");
      Sess := ACP.Resume_Session (Sess, Now_Ms => 14_000);
      Check (Sess.State = ACP.Active
             and then ACP.Has_Scope (Sess, FP_Agent, 14_000, ACP.Scope_Build_Test),
             "Resumed Agent session restores checked scopes before TTL expiry");
      Check (ACP.Effective_Scopes (Sess, FP_Agent, 12_000 + 15 * 60 * 1_000) = ACP.Scope_None,
             "Expired Agent session drops effective grants to zero");

      Sess := ACP.Wipe_Session (Sess);
      Check (Sess.State = ACP.Revoked_Wiped
             and then Sess.Domain = DI.No_Domain
             and then ACP.Effective_Scopes (Sess, FP_Agent, 14_500) = ACP.Scope_None,
             "Wiped Agent session revokes domain and clears mTLS binding");
   end;

   ---------------------------------------------------------------------------
   --  6. Reverse-TOTP Base32 Encoding & Pure SPARK Version 5-L QR Generator
   ---------------------------------------------------------------------------
   declare
      Seed_20  : constant Auth_TOTP.Byte_Array (1 .. 20) :=
        [16#31#, 16#32#, 16#33#, 16#34#, 16#35#, 16#36#, 16#37#, 16#38#,
         16#39#, 16#30#, 16#31#, 16#32#, 16#33#, 16#34#, 16#35#, 16#36#,
         16#37#, 16#38#, 16#39#, 16#30#];
      B32      : Auth_TOTP.Base32_String;
      B32_Len  : Auth_TOTP.Base32_Length;
      RT_Buf   : Auth_TOTP.Secret_Buffer;
      RT_Len   : Auth_TOTP.Secret_Length;
      RT_OK    : Boolean;
      QR_Mat   : Auth_QR.Module_Matrix;
      QR_OK    : Boolean;
      Too_Long : constant String (1 .. 140) := [others => 'A'];
   begin
      Auth_TOTP.Encode_Base32 (Seed_20, B32, B32_Len);
      Check (B32_Len = 32 and then B32 (1 .. 32) = "GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ",
             "Encode_Base32 matches RFC 4648 20-byte vector");
      Auth_TOTP.Decode_Base32 (B32 (1 .. B32_Len), RT_Buf, RT_Len, RT_OK);
      Check (RT_OK and then RT_Len = 20 and then RT_Buf (1 .. 20) = Seed_20,
             "Encode_Base32 round-trips cleanly through Decode_Base32");

      declare
         URI : constant String :=
           "otpauth://totp/CuBit:OS?secret=" & B32 (1 .. B32_Len)
           & "&issuer=CuBit&algorithm=SHA256&digits=6&period=30";
      begin
         Auth_QR.Encode (URI, QR_Mat, QR_OK);
         Check (QR_OK
                and then QR_Mat (0, 0) and then QR_Mat (0, 6) and then QR_Mat (6, 0)
                and then not QR_Mat (1, 1) and then QR_Mat (3, 3)
                and then QR_Mat (33, 8)
                and then QR_Mat (34, 34) and then not QR_Mat (33, 33) and then QR_Mat (32, 32),
                "Auth_QR encodes otpauth URI into valid Version 6-L QR matrix");
      end;

      Auth_QR.Encode (Too_Long, QR_Mat, QR_OK);
      Check (not QR_OK, "Auth_QR rejects payloads exceeding Version 6-L capacity (134 bytes)");
   end;

   ---------------------------------------------------------------------------
   --  7. SEC-029.4: PIV Slot 9D ECDH Key Agreement (P-256 & P-384 + Negative)
   ---------------------------------------------------------------------------
   declare
      use type PIV.Status, PIV.Index, PIV.Byte;
      Mock_Mode : Natural := 0;

      procedure Mock_ECDH_Transmit
        (Cmd      : in     PIV.Bytes;
         Resp     :    out PIV.Bytes;
         Resp_Len :    out PIV.Index;
         OK       :    out Boolean)
      is
      begin
         Resp := [others => 0];
         Resp_Len := 0;
         OK := True;
         --  Verify GENERAL AUTHENTICATE (00 87 <alg> 9D) with tag 7C { 82 00, 85 <pub> }
         if Cmd'Length < 11
           or else Cmd (Cmd'First) /= 16#00# or else Cmd (Cmd'First + 1) /= 16#87#
           or else Cmd (Cmd'First + 3) /= 16#9D#
           or else Cmd (Cmd'First + 5) /= 16#7C#
           or else Cmd (Cmd'First + 9) /= 16#85#
         then
            Resp (Resp'First) := 16#6A#;
            Resp (Resp'First + 1) := 16#80#;
            Resp_Len := 2;
            return;
         end if;
         if Mock_Mode = 1 and then Cmd (Cmd'First + 2) = 16#11# then
            --  P-256 valid 32B shared secret: 7C 22 82 20 <32 bytes> 90 00
            Resp (Resp'First + 0) := 16#7C#;
            Resp (Resp'First + 1) := 34;
            Resp (Resp'First + 2) := 16#82#;
            Resp (Resp'First + 3) := 32;
            for I in PIV.Index range 0 .. 31 loop
               Resp (Resp'First + 4 + I) := PIV.Byte (16#A0# + Natural (I));
            end loop;
            Resp (Resp'First + 36) := 16#90#;
            Resp (Resp'First + 37) := 16#00#;
            Resp_Len := 38;
         elsif Mock_Mode = 2 and then Cmd (Cmd'First + 2) = 16#14# then
            --  P-384 valid 48B shared secret: 7C 32 82 30 <48 bytes> 90 00
            Resp (Resp'First + 0) := 16#7C#;
            Resp (Resp'First + 1) := 50;
            Resp (Resp'First + 2) := 16#82#;
            Resp (Resp'First + 3) := 48;
            for I in PIV.Index range 0 .. 47 loop
               Resp (Resp'First + 4 + I) := PIV.Byte (16#B0# + Natural (I));
            end loop;
            Resp (Resp'First + 52) := 16#90#;
            Resp (Resp'First + 53) := 16#00#;
            Resp_Len := 54;
         else
            --  Truncated (16B) shared secret -> must be rejected as Malformed_Response
            Resp (Resp'First + 0) := 16#7C#;
            Resp (Resp'First + 1) := 18;
            Resp (Resp'First + 2) := 16#82#;
            Resp (Resp'First + 3) := 16;
            Resp (Resp'First + 20) := 16#90#;
            Resp (Resp'First + 21) := 16#00#;
            Resp_Len := 22;
         end if;
      end Mock_ECDH_Transmit;

      Pub256  : PIV.Bytes (0 .. 64) := [0 => 16#04#, others => 16#55#];
      Pub384  : PIV.Bytes (0 .. 96) := [0 => 16#04#, others => 16#77#];
      Sec_Out : PIV.Bytes (0 .. 47) := [others => 0];
      Sec_Len : PIV.Index := 0;
      St      : PIV.Status;
   begin
      Mock_Mode := 1;
      PIV.Key_Agreement_ECDH
        (Mock_ECDH_Transmit'Unrestricted_Access, PIV.Slot_9D_Key_Management,
         PIV.ECC_P256, Pub256, Sec_Out, Sec_Len, St);
      Check (St = PIV.Success and then Sec_Len = 32
             and then Sec_Out (0) = 16#A0# and then Sec_Out (31) = 16#BF#,
             "SEC-029.4: PIV Slot 9D ECDH P-256 parses exact 32-byte shared secret");

      Mock_Mode := 2;
      PIV.Key_Agreement_ECDH
        (Mock_ECDH_Transmit'Unrestricted_Access, PIV.Slot_9D_Key_Management,
         PIV.ECC_P384, Pub384, Sec_Out, Sec_Len, St);
      Check (St = PIV.Success and then Sec_Len = 48
             and then Sec_Out (0) = 16#B0# and then Sec_Out (47) = 16#DF#,
             "SEC-029.4: PIV Slot 9D ECDH P-384 parses exact 48-byte shared secret");

      Mock_Mode := 3;
      PIV.Key_Agreement_ECDH
        (Mock_ECDH_Transmit'Unrestricted_Access, PIV.Slot_9D_Key_Management,
         PIV.ECC_P256, Pub256, Sec_Out, Sec_Len, St);
      Check (St = PIV.Malformed_Response and then Sec_Len = 0
             and then (for all B of Sec_Out => B = 0),
             "SEC-029.4: PIV Slot 9D ECDH rejects wrong-length response and zeroes output");
   end;

   Put_Line ("auth-hwkey:" & Checks'Image & " checks," & Failed'Image & " failed");
   if Failed /= 0 then
      raise Program_Error with "auth-hwkey test failed";
   end if;
end Main;
