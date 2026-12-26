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
with CuBit.Domain_Control_IPC;
with CuBit.Foundation;
with CuBit.Foundation.Service;
with CuBit.Hardware_Random;
with CuBit.Log;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Secure_Zero;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Services;
with CuBit.Memory_Loans;
with Domain_Control_ABI;
with Domain_Identities;
with Domain_Policy;
with Auth_TOTP;
with FIDO2;
with HWKey_FIDO2;
with HWKey_Policy;
with HWKey_Protocol;
with HWKey_Test_Config;
with Secrets_Vault;
with SPARKNaCl;
with SPARKTLS.RBG;
with SPARKTLSCrypto.P256.ECDSA;
with SPARKTLSCrypto.P256.Point;
with SPARKTLSCrypto.P384.ECDSA;
with X509;
with USB_CCID_Protocol;
with PIV;
with PIV.CCID;
with PIV.Mgmt_Crypto;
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

   CCID_Loan         : ML.Buffer := ML.Empty_Buffer;
   USB_CCID_Present  : Boolean := False;
   USB_CCID_Gen      : Unsigned_64 := 0;
   USB_FIDO2_Present : Boolean := False;
   USB_FIDO2_Gen     : Unsigned_64 := 0;
   FIDO_Ctrl         : Natural := 0;
   FIDO_Crypto_OK    : Boolean := False;
   Last_Known_Pres   : Boolean := False;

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
      use type PIV.Bytes;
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
               Mock_Set_Data_Block
                 (Seq,
                  [16#53#, 16#17#, 16#70#, 16#10#] & Mock_Cert_Bytes &
                  [16#71#, 16#01#, 16#00#, 16#FE#, 16#00#, 16#90#, 16#00#]);
            elsif INS = 16#87# then
               if not Mock_PIN_OK then
                  Mock_Set_Data_Block (Seq, [16#69#, 16#82#]);
               elsif Payload_Len >= 76
                 and then Data (Data'First + 12) = 16#11#
                 and then Data (Data'First + 13) = 16#9D#
                 and then Data (Data'First + 15) = 16#7C#
                 and then Data (Data'First + 19) = 16#85#
                 and then Data (Data'First + 20) = 65
               then
                  --  SEC-029.4: Real NIST P-256 ECDH on simulated PIV Slot 9D
                  --  (Z = d_slot9d * Q_peer) using SPARKTLSCrypto.P256.Point!
                  declare
                     Mock_9D_Priv : constant SPARKNaCl.Byte_Seq (0 .. 31) :=
                       [0 => 16#2A#, 1 => 16#71#, 31 => 16#4F#, others => 16#5C#];
                     Peer_Pt  : SPARKNaCl.Byte_Seq (0 .. 64);
                     Jac      : SPARKTLSCrypto.P256.Point.P256_Jacobian;
                     Out_Pt   : SPARKNaCl.Byte_Seq (0 .. 64);
                     Valid_Pt : SPARKNaCl.U32 := 0;
                     Resp_Buf : PIV.Bytes (0 .. 37) := [others => 0];
                  begin
                     for I in 0 .. 64 loop
                        Peer_Pt (SPARKNaCl.N32 (I)) :=
                          SPARKNaCl.Byte (Data (Data'First + 21 + PIV.Index (I)));
                     end loop;
                     SPARKTLSCrypto.P256.Point.P256_Decode (Jac, Peer_Pt, Valid_Pt);
                     if Valid_Pt = 1 then
                        SPARKTLSCrypto.P256.Point.P256_Mul (Jac, Mock_9D_Priv, 32);
                        SPARKTLSCrypto.P256.Point.P256_To_Affine (Jac);
                        SPARKTLSCrypto.P256.Point.P256_Encode (Out_Pt, Jac);
                        Resp_Buf (0) := 16#7C#;
                        Resp_Buf (1) := 34;
                        Resp_Buf (2) := 16#82#;
                        Resp_Buf (3) := 32;
                        for I in 0 .. 31 loop
                           Resp_Buf (4 + PIV.Index (I)) := PIV.Byte (Out_Pt (SPARKNaCl.N32 (1 + I)));
                        end loop;
                        Resp_Buf (36) := 16#90#;
                        Resp_Buf (37) := 16#00#;
                        Secrets_Vault.Zeroize (Out_Pt);
                        Mock_Set_Data_Block (Seq, Resp_Buf);
                     else
                        Mock_Set_Data_Block (Seq, [16#6A#, 16#80#]);
                     end if;
                  end;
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

   procedure Scrub_CCID_Loan (Count : Natural) is
   begin
      if Count > 0 and then ML.Ready (CCID_Loan) then
         declare
            Buf : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Count) - 1)
              with Import, Address => CCID_Loan.Base;
         begin
            Secrets_Vault.Zeroize (Buf);
         end;
      end if;
   end Scrub_CCID_Loan;

   procedure USB_Loan_Call
     (Ctrl_Idx : Natural;
      Op       : Unsigned_32;
      Byte_Len : Natural;
      Writable : Boolean;
      Rep      : out Message;
      OK       : out Boolean)
   is
      Req      : constant Message :=
        (tag => (label => Op, length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [0 => Unsigned_64 (Byte_Len), others => 0], senderDomain => <>);
      Answered : Boolean;
   begin
      Rep := NULL_MESSAGE;
      OK := False;
      if Ctrl_Idx = 0 or else not ML.Ready (CCID_Loan) or else Byte_Len = 0 then
         return;
      end if;
      ML.Call_Lending (Controllers (Ctrl_Idx), CCID_Loan, Writable, Req, Rep, Answered, Deadline_After (IPC_Timeout_Ms));
      OK := Answered and then Rep.tag.label = CP.Reply_OK;
   end USB_Loan_Call;

   procedure Transport_Bulk_Out (Data : PIV.Bytes; OK : out Boolean) is
      Rep : Message;
   begin
      if Mock_Attached then
         Mock_Bulk_Out (Data, OK);
         return;
      end if;
      OK := False;
      if Data'Length = 0 or else Data'Length > CP.Max_Frame_Bytes or else not ML.Ready (CCID_Loan) then
         return;
      end if;
      declare
         Buf : array (0 .. Data'Length - 1) of Unsigned_8 with Import, Address => CCID_Loan.Base;
      begin
         for I in 0 .. Data'Length - 1 loop
            Buf (I) := Unsigned_8 (Data (Data'First + PIV.Index (I)));
         end loop;
      end;
      USB_Loan_Call (Active_Ctrl, CP.Op_CCID_Bulk_Out, Data'Length, Writable => False, Rep => Rep, OK => OK);
      Scrub_CCID_Loan (Data'Length);
   end Transport_Bulk_Out;

   procedure Transport_Bulk_In (Data : out PIV.Bytes; Len : out PIV.Index; OK : out Boolean) is
      Rep     : Message;
      Max_Len : constant Natural := Natural'Min (Data'Length, CP.Max_Frame_Bytes);
      Actual  : Natural;
   begin
      Data := [others => 0];
      Len := 0;
      if Mock_Attached then
         Mock_Bulk_In (Data, Len, OK);
         return;
      end if;
      USB_Loan_Call (Active_Ctrl, CP.Op_CCID_Bulk_In, Max_Len, Writable => True, Rep => Rep, OK => OK);
      if not OK then
         return;
      end if;
      Actual := Natural (Unsigned_64'Min (Rep.words (0), Unsigned_64 (Max_Len)));
      if Actual > 0 then
         declare
            Buf : array (0 .. Actual - 1) of Unsigned_8 with Import, Address => CCID_Loan.Base;
         begin
            for I in 0 .. Actual - 1 loop
               Data (Data'First + PIV.Index (I)) := PIV.Byte (Buf (I));
            end loop;
         end;
         Scrub_CCID_Loan (Actual);
      end if;
      Len := PIV.Index (Actual);
   end Transport_Bulk_In;

   procedure Transport_FIDO_Send (Report : FIDO2.HID_Report; OK : out Boolean) is
      Rep : Message;
   begin
      OK := False;
      if not ML.Ready (CCID_Loan) then
         return;
      end if;
      declare
         Buf : array (0 .. CP.FIDO_Report_Bytes - 1) of Unsigned_8 with Import, Address => CCID_Loan.Base;
      begin
         for I in 0 .. CP.FIDO_Report_Bytes - 1 loop
            Buf (I) := Unsigned_8 (Report (FIDO2.Index (I)));
         end loop;
      end;
      USB_Loan_Call (FIDO_Ctrl, CP.Op_FIDO_Out, CP.FIDO_Report_Bytes, Writable => False, Rep => Rep, OK => OK);
      Scrub_CCID_Loan (CP.FIDO_Report_Bytes);
   end Transport_FIDO_Send;

   procedure Transport_FIDO_Recv (Report : out FIDO2.HID_Report; OK : out Boolean) is
      Rep    : Message;
      Actual : Natural;
   begin
      Report := [others => 0];
      USB_Loan_Call (FIDO_Ctrl, CP.Op_FIDO_In, CP.FIDO_Report_Bytes, Writable => True, Rep => Rep, OK => OK);
      if not OK then
         return;
      end if;
      Actual := Natural (Unsigned_64'Min (Rep.words (0), Unsigned_64 (CP.FIDO_Report_Bytes)));
      if Actual = 0 then
         OK := False;
         return;
      end if;
      declare
         Buf : array (0 .. Actual - 1) of Unsigned_8 with Import, Address => CCID_Loan.Base;
      begin
         for I in 0 .. Actual - 1 loop
            Report (FIDO2.Index (I)) := FIDO2.Byte (Buf (I));
         end loop;
      end;
      Scrub_CCID_Loan (CP.FIDO_Report_Bytes);
   end Transport_FIDO_Recv;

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
   type PIV_Key_Curve is (Curve_None, Curve_P256, Curve_P384);
   subtype P384_Point_Bytes is SPARKNaCl.Byte_Seq (0 .. 96);

   Max_Keys : constant := 8;
   type Key_Binding is record
      Key          : HP.Enrolled_Key := (others => <>);
      Watch_Domain : DI.Domain_Identity := DI.No_Domain;
      Watch_Policy : HP.Zone_Auth_Policy := HP.Vault_Zone_Policy;
      Pub_Curve    : PIV_Key_Curve := Curve_None;
      Pub_Len      : Natural range 0 .. 97 := 0;
      Pub_Point    : P384_Point_Bytes := [others => 0];
   end record;
   Enrolled_Keys : array (1 .. Max_Keys) of Key_Binding;

   --  FIDO2 unlock credentials: enrolled credential ID, public key, monotonic
   --  signature counter, and the single Watch Domain the claims may unlock.
   Max_FIDO2_Bindings : constant := 8;
   type FIDO2_Binding is record
      Used         : Boolean := False;
      Key          : HP.Enrolled_Key := (others => <>);
      Watch_Domain : DI.Domain_Identity := DI.No_Domain;
      Credential   : HWKey_FIDO2.Unlock_Credential;
   end record;
   FIDO2_Bindings : array (1 .. Max_FIDO2_Bindings) of FIDO2_Binding;
   TOTP_Throttle : Secrets_Vault.Unlock_Throttle := (others => <>);

   procedure Zeroize_String (S : in out String) is
   begin
      if S'Length > 0 then
         declare
            Overlay : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (S'Length) - 1)
              with Import, Address => S'Address;
         begin
            Secrets_Vault.Zeroize (Overlay);
         end;
      end if;
   end Zeroize_String;

   --  Extract uncompressed EC public point (P-256 or P-384) from an X.509 DER
   --  certificate read from a real hardware PIV token (SEC-027.5).
   procedure Extract_PIV_SPKI
     (Cert_DER  : PIV.Bytes;
      Cert_Len  : PIV.Index;
      Curve     : out PIV_Key_Curve;
      Pub_Len   : out Natural;
      Pub_Point : out P384_Point_Bytes;
      OK        : out Boolean)
   is
      use type X509.Algorithm_ID;
      C      : X509.Certificate;
      Parsed : Boolean := False;
   begin
      Curve := Curve_None;
      Pub_Len := 0;
      Pub_Point := [others => 0];
      OK := False;
      if Cert_Len = 0 or else Natural (Cert_Len) > 4096 then
         return;
      end if;
      declare
         DER : X509.Byte_Seq (0 .. X509.N32 (Cert_Len) - 1);
      begin
         for I in 0 .. Natural (Cert_Len) - 1 loop
            DER (X509.N32 (I)) := SPARKNaCl.Byte (Cert_DER (Cert_DER'First + PIV.Index (I)));
         end loop;
         X509.Parse (DER, C, Parsed);
      end;
      if not Parsed or else not X509.Is_Valid (C) or else X509.Has_Bad_PubKey (C) then
         return;
      end if;
      declare
         Alg  : constant X509.Algorithm_ID := X509.PK_Algorithm (C);
         Data : constant X509.Byte_Seq := X509.PK_Data (C);
         Len  : constant Natural := Natural (X509.PK_Length (C));
      begin
         if Data (0) = 16#04#
           and then ((Alg = X509.Algo_EC_P256 and then Len = 65)
                     or else (Alg = X509.Algo_EC_P384 and then Len = 97))
         then
            Curve := (if Alg = X509.Algo_EC_P256 then Curve_P256 else Curve_P384);
            Pub_Len := Len;
            for I in 0 .. Len - 1 loop
               Pub_Point (SPARKNaCl.N32 (I)) := Data (X509.N32 (I));
            end loop;
            OK := True;
         end if;
      end;
   end Extract_PIV_SPKI;

   --  Verify a PIV ASN.1 DER ECDSA-Sig-Value over Digest against a pinned
   --  P-256 or P-384 SPKI using SPARKTLSCrypto (SEC-027.5).
   function Verify_PIV_DER_Signature
     (Curve     : PIV_Key_Curve;
      Pub_Point : P384_Point_Bytes;
      Digest    : SPARKNaCl.Byte_Seq;
      Sig_DER   : PIV.Bytes;
      Sig_Len   : PIV.Index) return Boolean
   is
      Coord : constant Natural := (case Curve is
                                      when Curve_P256 => 32,
                                      when Curve_P384 => 48,
                                      when Curve_None => 0);
      Pos   : Natural := 0;
      Seq_L : Natural;

      procedure Decode_Int
        (Out_Buf : out SPARKNaCl.Byte_Seq;
         Valid   : out Boolean)
      is
         Len : Natural;
      begin
         Out_Buf := [others => 0];
         Valid := False;
         if Pos + 2 > Natural (Sig_Len)
           or else Sig_DER (Sig_DER'First + PIV.Index (Pos)) /= 16#02#
         then
            return;
         end if;
         Len := Natural (Sig_DER (Sig_DER'First + PIV.Index (Pos + 1)));
         if Len = 0 or else Len >= 128 or else Pos + 2 + Len > Natural (Sig_Len) then
            return;
         end if;
         Pos := Pos + 2;
         if Sig_DER (Sig_DER'First + PIV.Index (Pos)) = 0 then
            if Len = 1 then
               Pos := Pos + 1;
               Valid := True;
               return;
            elsif Sig_DER (Sig_DER'First + PIV.Index (Pos + 1)) < 16#80# then
               return;
            end if;
            Pos := Pos + 1;
            Len := Len - 1;
         elsif Sig_DER (Sig_DER'First + PIV.Index (Pos)) >= 16#80# then
            return;
         end if;
         if Len > Out_Buf'Length then
            return;
         end if;
         for I in 0 .. Len - 1 loop
            Out_Buf (Out_Buf'First + SPARKNaCl.N32 (Out_Buf'Length - Len + I)) :=
              SPARKNaCl.Byte (Sig_DER (Sig_DER'First + PIV.Index (Pos + I)));
         end loop;
         Pos := Pos + Len;
         Valid := True;
      end Decode_Int;
   begin
      if Coord = 0 or else Digest'Length /= Coord or else Natural (Sig_Len) < 8 then
         return False;
      end if;
      if Sig_DER (Sig_DER'First) /= 16#30# then
         return False;
      end if;
      Seq_L := Natural (Sig_DER (Sig_DER'First + 1));
      if Seq_L >= 128 then
         if Seq_L = 16#81# and then Natural (Sig_Len) >= 10 then
            Seq_L := Natural (Sig_DER (Sig_DER'First + 2));
            Pos := 3;
         else
            return False;
         end if;
      else
         Pos := 2;
      end if;
      if Pos + Seq_L /= Natural (Sig_Len) then
         return False;
      end if;
      declare
         C_N32          : constant SPARKNaCl.N32 := SPARKNaCl.N32 (Coord);
         Qx, Qy, Rv, Sv : SPARKNaCl.Byte_Seq (0 .. C_N32 - 1) := [others => 0];
         ROK, SOK       : Boolean;
      begin
         Decode_Int (Rv, ROK);
         Decode_Int (Sv, SOK);
         if not ROK or else not SOK or else Pos /= Natural (Sig_Len) then
            return False;
         end if;
         for I in 0 .. C_N32 - 1 loop
            Qx (I) := Pub_Point (1 + I);
            Qy (I) := Pub_Point (1 + C_N32 + I);
         end loop;
         if Curve = Curve_P256 then
            return SPARKTLSCrypto.P256.ECDSA.Verify (Digest, Qx, Qy, Rv, Sv);
         else
            return SPARKTLSCrypto.P384.ECDSA.Verify (Digest, Qx, Qy, Rv, Sv);
         end if;
      end;
   end Verify_PIV_DER_Signature;

   type TOTP_Credential is record
      Used               : Boolean := False;
      Principal          : DP.Principal_Id_Value := DP.No_Principal;
      Secret             : Auth_TOTP.Secret_Buffer := [others => 0];
      Secret_Len         : Auth_TOTP.Secret_Length := 0;
      Algorithm          : Auth_TOTP.Hash_Algorithm := Auth_TOTP.TOTP_SHA1;
      Last_Accepted_Step : Auth_TOTP.TOTP_Step := Auth_TOTP.No_Step;
   end record;
   TOTP_Cred : TOTP_Credential;

   --  Reverse-TOTP (OS -> User) anti-phishing secret held strictly inside
   --  hwkey.svc (System_Domain). Boots with a fresh hardware-RNG secret until
   --  the Machine Owner pairs a persisted secret via Op_OS_Verify_Provision.
   type OS_Verify_State is record
      Ready      : Boolean := False;
      Paired     : Boolean := False;
      Secret     : Auth_TOTP.Secret_Buffer := [others => 0];
      Secret_Len : Auth_TOTP.Secret_Length := 0;
      Algorithm  : Auth_TOTP.Hash_Algorithm := Auth_TOTP.TOTP_SHA256;
   end record;
   OS_Verify         : OS_Verify_State;
   OS_Verify_Pending : OS_Verify_State;

   procedure Wipe_OS_Verify_State (S : in out OS_Verify_State) is
   begin
      S.Ready := False;
      S.Paired := False;
      S.Secret := [others => 0];
      S.Secret_Len := 0;
      pragma Inspection_Point (S);
   end Wipe_OS_Verify_State;

   procedure Compute_OS_Code_For
     (S         : OS_Verify_State;
      Req_Time  : Unsigned_64;
      Valid     : out Boolean;
      Code_Out  : out Unsigned_64;
      Rem_Secs  : out Unsigned_64;
      Step_Out  : out Unsigned_64)
   is
      Unix_Time   : Auth_TOTP.Unix_Timestamp := Auth_TOTP.Unix_Timestamp (Req_Time);
      Clock_Stamp : CuBit.Clocks.Snapshot;
      Clock_OK    : Boolean := False;
      Step        : Auth_TOTP.TOTP_Step;
      Code        : Auth_TOTP.TOTP_Code;
      use type Auth_TOTP.Unix_Timestamp;
   begin
      Valid := False;
      Code_Out := 0;
      Rem_Secs := 0;
      Step_Out := 0;
      if not S.Ready or else S.Secret_Len = 0 then
         return;
      end if;
      if Unix_Time = 0 then
         if Startup.Clock.Present then
            CuBit.Clocks.Read (Startup.Clock.Value, Clock_Stamp, Clock_OK);
         end if;
         if Clock_OK and then CuBit.Clocks.Is_Valid_Wall_Time (Clock_Stamp.Quality) then
            Unix_Time := Auth_TOTP.Unix_Timestamp (Clock_Stamp.UTC_Seconds);
         else
            return;
         end if;
      end if;
      Step := Auth_TOTP.Step_Of (Unix_Time, Auth_TOTP.Default_Period_Seconds);
      Code := Auth_TOTP.Compute_Code
        (Secret     => S.Secret (1 .. S.Secret_Len),
         Counter    => Step,
         Algorithm  => S.Algorithm,
         Digits_Out => Auth_TOTP.Six_Digits);
      Rem_Secs :=
        Unsigned_64 (Auth_TOTP.Default_Period_Seconds)
        - (Unsigned_64 (Unix_Time) mod Unsigned_64 (Auth_TOTP.Default_Period_Seconds));
      Code_Out := Unsigned_64 (Code);
      Step_Out := Unsigned_64 (Step);
      Valid := True;
   end Compute_OS_Code_For;

   procedure Init_OS_Verify_Seal is
      Raw : CuBit.Hardware_Random.Byte_Array (1 .. 32) := [others => 0];
      OK  : Boolean := False;
   begin
      CuBit.Hardware_Random.Fill (Raw, OK);
      if OK then
         OS_Verify.Secret := [others => 0];
         for I in 1 .. 32 loop
            OS_Verify.Secret (I) := Raw (I);
         end loop;
         OS_Verify.Secret_Len := 32;
         OS_Verify.Algorithm := Auth_TOTP.TOTP_SHA256;
         OS_Verify.Paired := False;
         OS_Verify.Ready := True;
      end if;
      Raw := [others => 0];
      pragma Inspection_Point (Raw);
   end Init_OS_Verify_Seal;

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
             Has_Target         =>
               Target_Domain /= DI.No_Domain and then Target_Domain /= DI.System_Domain,
             Target_Domain      =>
               (if Target_Domain = DI.System_Domain then DI.No_Domain else Target_Domain))));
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

      procedure Probe
        (Ctrl_I : Natural; Op : Unsigned_32;
         Found  : in out Boolean; Gen : in out Unsigned_64; Chosen : in out Natural)
      is
         Msg : Message :=
           (tag => (label => Op, length => 0, protocol => 0, ipc => <>, reserved => 0),
            authorityTag => 0, words => [others => 0], senderDomain => <>);
         Tag : MessageTag;
      begin
         if Found then return; end if;
         Tag := capCall (Controllers (Ctrl_I), Msg, Deadline_After (500));
         if Tag /= NULL_TAG and then Tag.label = CP.Reply_OK and then Msg.words (0) = 1 then
            Found := True; Gen := Msg.words (1); Chosen := Ctrl_I; Now_Present := True;
         end if;
      end Probe;
   begin
      if Controller_Count = 0 then
         Discover_XHCI_Controllers;
      end if;
      USB_CCID_Present := False; USB_FIDO2_Present := False;
      Active_Ctrl := 0; FIDO_Ctrl := 0;
      for I in 1 .. Controller_Count loop
         Probe (I, CP.Op_CCID_Status, USB_CCID_Present, USB_CCID_Gen, Active_Ctrl);
         Probe (I, CP.Op_FIDO_Status, USB_FIDO2_Present, USB_FIDO2_Gen, FIDO_Ctrl);
         exit when USB_CCID_Present and then USB_FIDO2_Present;
      end loop;
      if Last_Known_Pres and then not Now_Present then
         On_Key_Removed;
      end if;
      Last_Known_Pres := Now_Present;
   end Refresh_Presence;

   function Ensure_PIV_Selected return Boolean is
      ATR      : PIV.Bytes (0 .. 63);
      ATR_Len  : PIV.Index;
      Power_OK : Boolean := False;
      St       : PIV.Status;
   begin
      if not Key_Present then return False; end if;
      PIV.CCID.Power_On (Reader, ATR, ATR_Len, Power_OK);
      if not Power_OK then return False; end if;
      PIV.Select_Applet (Reader_Transmit'Unrestricted_Access, St);
      PIV_Applet_Ready := (St = PIV.Success);
      return PIV_Applet_Ready;
   end Ensure_PIV_Selected;

   procedure Read_PIV_Cert_And_FP
     (Slot         : PIV.Slot;
      FP           : out HP.Fingerprint_32;
      Curve        : out PIV_Key_Curve;
      Pub_Len      : out Natural;
      Pub_Point    : out P384_Point_Bytes;
      OK           : out Boolean;
      Require_SPKI : Boolean := True)
   is
      St       : PIV.Status;
      Cert     : PIV.Bytes (0 .. 4095);
      Cert_Len : PIV.Index;
      SPKI_OK  : Boolean := False;
   begin
      FP := HP.Zero_Fingerprint; Curve := Curve_None; Pub_Len := 0;
      Pub_Point := [others => 0]; OK := False;
      if not Ensure_PIV_Selected then return; end if;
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
      if Require_SPKI and then not (HWKey_Test_Config.Allow_Test_Mock and then Mock_Attached) then
         Extract_PIV_SPKI (Cert, Cert_Len, Curve, Pub_Len, Pub_Point, SPKI_OK);
         if not SPKI_OK then return; end if;
      end if;
      OK := True;
   end Read_PIV_Cert_And_FP;

   procedure Read_PIV_Fingerprint (Slot : PIV.Slot; FP : out HP.Fingerprint_32; OK : out Boolean) is
      Ignore_Curve : PIV_Key_Curve;
      Ignore_Len   : Natural;
      Ignore_Pt    : P384_Point_Bytes;
   begin
      Read_PIV_Cert_And_FP (Slot, FP, Ignore_Curve, Ignore_Len, Ignore_Pt, OK, Require_SPKI => False);
   end Read_PIV_Fingerprint;

   function Decode_Slot (Raw : Unsigned_64) return PIV.Slot is
     (case Raw is
         when 16#9C# => PIV.Slot_9C_Signature,
         when 16#9D# => PIV.Slot_9D_Key_Management,
         when 16#9E# => PIV.Slot_9E_Card_Authentication,
         when others => PIV.Slot_9A_Authentication);

   function Decode_Slot_Kind (Raw : Unsigned_64) return HP.PIV_Slot_Kind is
     (case Raw is
         when 16#9C# => HP.Slot_9C,
         when 16#9D# => HP.Slot_9D,
         when 16#9E# => HP.Slot_9E,
         when others => HP.Slot_9A);

   procedure Zeroize_Secret_Buf (S : in out Auth_TOTP.Secret_Buffer) is
      O : SPARKNaCl.Byte_Seq (0 .. Auth_TOTP.Max_Secret_Bytes - 1) with Import, Address => S'Address;
   begin
      Secrets_Vault.Zeroize (O);
   end Zeroize_Secret_Buf;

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

   function Decode_Principal_Kind (Raw : Unsigned_64) return DP.Principal_Kind is
     (if Raw <= DP.Principal_Kind'Pos (DP.Principal_Kind'Last)
      then DP.Principal_Kind'Val (Natural (Raw))
      else DP.Standard_User);

   procedure Read_TOTP_Secret_Loan
     (From       : Process_ID;
      Secret_Len : Unsigned_64;
      Is_Base32  : Boolean;
      Decoded    : out Auth_TOTP.Secret_Buffer;
      Dec_Len    : out Auth_TOTP.Secret_Length;
      OK         : out Boolean)
   is
      Loan_Mem   : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      Loan_Base  : System.Address := System.Null_Address;
      Loan_Bytes : Unsigned_64 := 0;
      Acquired   : Boolean := False;
   begin
      Decoded := [others => 0];
      Dec_Len := 0;
      OK := False;
      if Secret_Len = 0 or else Secret_Len > 128 then
         return;
      end if;
      ML.Map_Offered (From, Secret_Len, Writable => False,
                      Mem => Loan_Mem, Base => Loan_Base,
                      Mapped_Bytes => Loan_Bytes, OK => Acquired);
      if not Acquired then
         return;
      end if;
      if Is_Base32 then
         declare
            Txt : String (1 .. Natural (Secret_Len)) with Import, Address => Loan_Base;
         begin
            Auth_TOTP.Decode_Base32 (Txt, Decoded, Dec_Len, OK);
         end;
      elsif Secret_Len <= Auth_TOTP.Max_Secret_Bytes then
         declare
            Raw : Auth_TOTP.Byte_Array (1 .. Natural (Secret_Len)) with Import, Address => Loan_Base;
         begin
            Decoded (1 .. Natural (Secret_Len)) := Raw;
            Dec_Len := Natural (Secret_Len);
            OK := True;
         end;
      end if;
      ML.Close_Mapped (Loan_Mem);
      if not OK or else Dec_Len = 0 then
         declare
            Overlay : SPARKNaCl.Byte_Seq (0 .. Auth_TOTP.Max_Secret_Bytes - 1)
              with Import, Address => Decoded'Address;
         begin
            Secrets_Vault.Zeroize (Overlay);
         end;
         OK := False;
      end if;
   end Read_TOTP_Secret_Loan;

   ---------------------------------------------------------------------------
   --  IPC Request Dispatch
   ---------------------------------------------------------------------------
   procedure Handle_Request (From : Process_ID; Req : Message) is
      Is_System : constant Boolean := Req.senderDomain = DI.System_Domain;

      procedure Reply_Err (Code : Unsigned_64) is
      begin
         Reply_Msg (From, P.Reply_Error, 1, Code);
      end Reply_Err;

      function Enroll_Allowed (Principal : DP.Principal_Id_Value; Flags : Unsigned_64) return Boolean is
        (Principal /= DP.No_Principal
         and then HP.Can_Enroll_Credential
           (Decode_Principal_Kind (Shift_Right (Flags, 8) and 16#07#),
            Decode_Principal_Kind (Shift_Right (Flags, 16) and 16#07#),
            (Flags and 1) /= 0));

      procedure Map_Loan
        (Span : Unsigned_64; Writable : Boolean;
         Mem  : out CuBit.Handles.Memory_Objects.Memory;
         Base : out System.Address; OK : out Boolean)
      is
         Mapped : Unsigned_64;
      begin
         Mem := CuBit.Handles.Memory_Objects.No_Memory; Base := System.Null_Address;
         ML.Map_Offered (From, Span, Writable => Writable, Mem => Mem, Base => Base, Mapped_Bytes => Mapped, OK => OK);
         if not OK then Reply_Err (P.Err_Bad_Request); end if;
      end Map_Loan;
   begin
      if not Is_System
        and then Req.tag.label not in P.Op_Status | P.Op_FIDO2_List_Keys | P.Op_FIDO2_Sign_SSH
      then
         Reply_Err (P.Err_Unauthorized);
         return;
      end if;

      case Req.tag.label is
         when P.Op_Status =>
            Refresh_Presence;
            declare
               Flags : Unsigned_64 :=
                 (if USB_FIDO2_Present then P.Flag_FIDO2_Present else 0)
                 or (if USB_FIDO2_Present and then FIDO_Crypto_OK then P.Flag_FIDO2_Ready else 0)
                 or (if Key_Present then P.Flag_CCID_Present else 0)
                 or (if PIV_Applet_Ready then P.Flag_PIV_Ready else 0);
            begin
               if not Is_System then
                  Reply_Msg (From, P.Reply_OK, 2, Flags,
                             (if Key_Present then USB_CCID_Gen
                              elsif USB_FIDO2_Present then USB_FIDO2_Gen else 0));
                  return;
               end if;
               Flags := Flags
                 or (if TOTP_Cred.Used then P.Flag_TOTP_Ready else 0)
                 or (if OS_Verify.Ready and then OS_Verify.Paired then P.Flag_OS_Verify_Paired else 0)
                 or (if Mock_Attached then P.Flag_Mock_Active else 0)
                 or Shift_Left (Unsigned_64 (Enrolled_Key_Count), 8)
                 or Shift_Left (Unsigned_64 (Controller_Count), 16);
               Reply_Msg
                 (From, P.Reply_OK, 4,
                  W0 => Flags,
                  W1 => (if Mock_Attached then Mock_Gen
                         elsif USB_FIDO2_Present then USB_FIDO2_Gen else USB_CCID_Gen),
                  W2 => Unsigned_64 (Last_Auth_Level) or Shift_Left (Unsigned_64 (Last_Status_Code), 8),
                  W3 => Removal_Events);
            end;

         when P.Op_Test_Control =>
            if not HWKey_Test_Config.Allow_Test_Mock then
               Reply_Err (P.Err_Denied); return;
            end if;
            if Req.words (0) = P.Test_Attach_Mock_PIV then
               Mock_Attached := True; Mock_PIN_OK := False; Mock_Gen := Mock_Gen + 1;
               Last_Known_Pres := True;
               Reply_Msg (From, P.Reply_OK, 1, Mock_Gen);
            elsif Req.words (0) = P.Test_Detach_Mock_PIV then
               if Mock_Attached then
                  Mock_Attached := False; Mock_Gen := Mock_Gen + 1;
                  Last_Known_Pres := USB_CCID_Present;
                  On_Key_Removed;
               end if;
               Reply_Msg (From, P.Reply_OK, 1, Removal_Events);
            else
               Reply_Err (P.Err_Bad_Request);
            end if;

         when P.Op_Enroll_PIV =>
            declare
               Principal  : constant DP.Principal_Id_Value := DP.Principal_Id_Value (Req.words (1));
               Slot_Raw   : constant Unsigned_64 := Req.words (2);
               Flags      : constant Unsigned_64 := Req.words (3);
               FP         : HP.Fingerprint_32;
               Curve      : PIV_Key_Curve := Curve_None;
               Pub_Len    : Natural := 0;
               Pub_Point  : P384_Point_Bytes := [others => 0];
               Read_OK    : Boolean;
               Slot_Index : Natural := 0;
            begin
               if not Enroll_Allowed (Principal, Flags) then Reply_Err (P.Err_Denied); return; end if;
               Refresh_Presence;
               Read_PIV_Cert_And_FP (Decode_Slot (Slot_Raw), FP, Curve, Pub_Len, Pub_Point, Read_OK);
               if not Read_OK then Reply_Err (P.Err_No_Key); return; end if;
               for I in Enrolled_Keys'Range loop
                  if not Enrolled_Keys (I).Key.Used then Slot_Index := I; exit; end if;
               end loop;
               if Slot_Index = 0 then Reply_Err (P.Err_Denied); return; end if;
               Enrolled_Keys (Slot_Index) :=
                 (Key          => (Used => True, Revoked => False, Principal => Principal,
                                   Slot => Decode_Slot_Kind (Slot_Raw), Require_PIN => True, Fingerprint => FP),
                  Watch_Domain => DI.From_Word (Req.words (0)),
                  Watch_Policy => (if (Flags and 2) /= 0 then HP.BYOD_Work_Zone_Policy else HP.Vault_Zone_Policy),
                  Pub_Curve    => Curve, Pub_Len => Pub_Len, Pub_Point => Pub_Point);
               Reply_Msg (From, P.Reply_OK, 1, Unsigned_64 (Slot_Index));
            end;

         when P.Op_Unlock_PIV =>
            declare
               use type SPARKTLS.RBG.RBG_Status;
               Target_Dom : constant DI.Domain_Identity := DI.From_Word (Req.words (0));
               Slot_Raw   : constant Unsigned_64 := Req.words (1);
               PIN_Len    : constant Natural := Natural (Unsigned_64'Min (Req.words (2), 8));
               PIN_Packed : Unsigned_64 := Req.words (3);
               PIN_Bytes  : PIV.Bytes (0 .. 7) := [others => 0];
               FP         : HP.Fingerprint_32;
               Read_OK    : Boolean;
               PIN_OK, Sig_OK : Boolean := False;
               St         : PIV.Status;
               Retries    : Natural;
               Sig        : PIV.Bytes (0 .. Max_PIV_Signature - 1);
               Sig_Len    : PIV.Index;
               Matched    : Natural := 0;
               Assertion  : HP.Verified_Hardware_Assertion;
               Dec        : HP.Unlock_Decision;
            begin
               Refresh_Presence;
               Read_PIV_Fingerprint (Decode_Slot (Slot_Raw), FP, Read_OK);
               if not Read_OK then
                  PIN_Packed := 0; pragma Inspection_Point (PIN_Packed);
                  Reply_Err (P.Err_No_Key); return;
               end if;
               for I in Enrolled_Keys'Range loop
                  if Enrolled_Keys (I).Key.Used and then Enrolled_Keys (I).Key.Fingerprint = FP then
                     Matched := I; exit;
                  end if;
               end loop;
               if Matched = 0 then
                  PIN_Packed := 0; pragma Inspection_Point (PIN_Packed);
                  Last_Status_Code := Unsigned_8 (HP.Unlock_Status'Pos (HP.Denied_Unknown_Key));
                  Reply_Msg (From, P.Reply_OK, 3, Unsigned_64 (Last_Status_Code), 0, 0);
                  return;
               end if;
               if PIN_Len in 6 .. 8 then
                  for I in 0 .. PIN_Len - 1 loop
                     PIN_Bytes (PIV.Index (I)) := PIV.Byte (Shift_Right (PIN_Packed, I * 8) and 16#FF#);
                  end loop;
                  PIV.Verify_PIN
                    (Reader_Transmit'Unrestricted_Access, PIN_Bytes (0 .. PIV.Index (PIN_Len - 1)),
                     Result => St, Retries_Left => Retries);
                  PIN_OK := (St = PIV.Success);
               end if;
               declare
                  PIN_Overlay : SPARKNaCl.Byte_Seq (0 .. 7) with Import, Address => PIN_Bytes'Address;
               begin
                  Secrets_Vault.Zeroize (PIN_Overlay);
               end;
               PIN_Packed := 0; pragma Inspection_Point (PIN_Packed);

               if PIN_OK and then FIDO_Crypto_OK then
                  declare
                     K_Curve : constant PIV_Key_Curve := Enrolled_Keys (Matched).Pub_Curve;
                     D_Len   : constant Natural := (if K_Curve = Curve_P384 then 48 else 32);
                     PIV_Alg : constant PIV.Algorithm := (if K_Curve = Curve_P384 then PIV.ECC_P384 else PIV.ECC_P256);
                     Ch_Seq  : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (D_Len) - 1) := [others => 0];
                     Ch_PIV  : PIV.Bytes (0 .. PIV.Index (D_Len - 1)) := [others => 0];
                     RBG_OK  : Boolean := False;
                  begin
                     SPARKTLS.RBG.Random (Ch_Seq, RBG_OK);
                     if RBG_OK and then SPARKTLS.RBG.Status = SPARKTLS.RBG.Ready then
                        for I in 0 .. D_Len - 1 loop
                           Ch_PIV (PIV.Index (I)) := PIV.Byte (Ch_Seq (SPARKNaCl.N32 (I)));
                        end loop;
                        PIV.Sign (Reader_Transmit'Unrestricted_Access, Decode_Slot (Slot_Raw),
                                  PIV_Alg, Ch_PIV, Sig, Sig_Len, St);
                        if St = PIV.Success and then Sig_Len > 0 then
                           Sig_OK := (HWKey_Test_Config.Allow_Test_Mock and then Mock_Attached)
                             or else Verify_PIV_DER_Signature
                               (K_Curve, Enrolled_Keys (Matched).Pub_Point, Ch_Seq, Sig, Sig_Len);
                        end if;
                     end if;
                     Secrets_Vault.Zeroize (Ch_Seq);
                  end;
               end if;
               HP.Verify_PIV_Assertion (Enrolled_Keys (Matched).Key, FP, PIN_OK, Sig_OK, Assertion);
               Dec := HP.Issue_Hardware_Claims (Assertion);
               Last_Status_Code := Unsigned_8 (HP.Unlock_Status'Pos (Dec.Status));
               if Dec.Status = HP.Granted then
                  if not Push_Claims_To_Procmgr (Target_Dom, Dec.Claims) then
                     Reply_Err (P.Err_Procmgr); return;
                  end if;
                  Last_Auth_Level := Unsigned_8 (DP.Auth_Strength'Pos (Dec.Claims.Auth));
               end if;
               Reply_Msg
                 (From, P.Reply_OK, 3,
                  Unsigned_64 (Last_Status_Code),
                  Unsigned_64 (DP.Auth_Strength'Pos (Dec.Claims.Auth)),
                  Unsigned_64 (DP.Presence_Kind'Pos (Dec.Claims.Presence)));
            end;

         when P.Op_Enroll_TOTP =>
            declare
               Principal : constant DP.Principal_Id_Value := DP.Principal_Id_Value (Req.words (0));
               Flags     : constant Unsigned_64 := Req.words (3);
               Decoded   : Auth_TOTP.Secret_Buffer;
               Dec_Len   : Auth_TOTP.Secret_Length;
               Valid     : Boolean;
            begin
               if not Enroll_Allowed (Principal, Flags) then Reply_Err (P.Err_Denied); return; end if;
               Read_TOTP_Secret_Loan (From, Req.words (1), (Req.words (2) and 1) /= 0, Decoded, Dec_Len, Valid);
               if not Valid then Reply_Err (P.Err_Bad_Request); return; end if;
               TOTP_Cred :=
                 (Used => True, Principal => Principal, Secret => Decoded, Secret_Len => Dec_Len,
                  Algorithm => (if (Shift_Right (Flags, 24) and 1) = 1 then Auth_TOTP.TOTP_SHA256 else Auth_TOTP.TOTP_SHA1),
                  Last_Accepted_Step => Auth_TOTP.No_Step);
               Zeroize_Secret_Buf (Decoded);
               Reply_Msg (From, P.Reply_OK, 1, Unsigned_64 (Dec_Len));
            end;

         when P.Op_Unlock_TOTP =>
            declare
               use type Auth_TOTP.Unix_Timestamp;
               Target_Dom   : constant DI.Domain_Identity := DI.From_Word (Req.words (0));
               Code         : constant Auth_TOTP.TOTP_Code := Auth_TOTP.TOTP_Code (Req.words (1) and 16#FFFF_FFFF#);
               Unix_Time    : Auth_TOTP.Unix_Timestamp :=
                 (if HWKey_Test_Config.Allow_Test_Mock then Auth_TOTP.Unix_Timestamp (Req.words (2)) else 0);
               Now_Ms       : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
               Clock_Stamp  : CuBit.Clocks.Snapshot;
               Clock_OK     : Boolean := False;
               Flags        : constant Unsigned_64 := Req.words (3);
               Policy       : constant HP.Zone_Auth_Policy :=
                 (if (Flags and P.TOTP_Flag_BYOD_Policy) /= 0 then HP.BYOD_Work_Zone_Policy else HP.Personal_Zone_Policy);
               Accepted     : Boolean := False;
               Matched_Step : Auth_TOTP.TOTP_Step := Auth_TOTP.No_Step;
               Dec          : HP.Unlock_Decision;
            begin
               if Secrets_Vault.Is_Rate_Limited (TOTP_Throttle, Now_Ms) then
                  Reply_Err (P.Err_Denied); return;
               elsif not TOTP_Cred.Used or else TOTP_Cred.Secret_Len = 0 then
                  Reply_Err (P.Err_No_Key); return;
               end if;
               if Unix_Time = 0 then
                  if Startup.Clock.Present then
                     CuBit.Clocks.Read (Startup.Clock.Value, Clock_Stamp, Clock_OK);
                  end if;
                  if Clock_OK and then CuBit.Clocks.Is_Valid_Wall_Time (Clock_Stamp.Quality) then
                     Unix_Time := Auth_TOTP.Unix_Timestamp (Clock_Stamp.UTC_Seconds);
                  else
                     Reply_Err (P.Err_Denied); return;
                  end if;
               end if;
               Auth_TOTP.Verify_TOTP
                 (TOTP_Cred.Secret (1 .. TOTP_Cred.Secret_Len), Unix_Time, Code,
                  TOTP_Cred.Last_Accepted_Step, TOTP_Cred.Algorithm,
                  Auth_TOTP.Six_Digits, Auth_TOTP.Default_Period_Seconds, 1, Accepted, Matched_Step);
               Dec := HP.Evaluate_TOTP_Unlock
                 (Policy, TOTP_Cred.Principal, (Flags and P.TOTP_Flag_Password_OK) /= 0,
                  Accepted, Matched_Step, TOTP_Cred.Last_Accepted_Step);
               Last_Status_Code := Unsigned_8 (HP.Unlock_Status'Pos (Dec.Status));
               if Dec.Status = HP.Granted then
                  Secrets_Vault.Record_Unlock_Success (TOTP_Throttle);
                  TOTP_Cred.Last_Accepted_Step := Matched_Step;
                  if not Push_Claims_To_Procmgr (Target_Dom, Dec.Claims) then
                     Reply_Err (P.Err_Procmgr); return;
                  end if;
                  Last_Auth_Level := Unsigned_8 (DP.Auth_Strength'Pos (Dec.Claims.Auth));
               else
                  Secrets_Vault.Record_Unlock_Failure (TOTP_Throttle, Now_Ms);
               end if;
               Reply_Msg
                 (From, P.Reply_OK, 3, Unsigned_64 (Last_Status_Code),
                  Unsigned_64 (Matched_Step), Unsigned_64 (DP.Auth_Strength'Pos (Dec.Claims.Auth)));
            end;

         when P.Op_Sign =>
            declare
               Algo       : constant PIV.Algorithm :=
                 (case Req.words (1) is when 16#14# => PIV.ECC_P384, when 16#07# => PIV.RSA_2048, when others => PIV.ECC_P256);
               Digest_Len : constant Unsigned_64 := Req.words (2);
               Loan_Mem   : CuBit.Handles.Memory_Objects.Memory;
               Loan_Base  : System.Address;
               Acquired   : Boolean;
               Sig        : PIV.Bytes (0 .. Max_PIV_Signature - 1);
               Sig_Len    : PIV.Index := 0;
               St         : PIV.Status;
            begin
               if not Key_Present or else Digest_Len = 0 or else Digest_Len > 256 then Reply_Err (P.Err_Bad_Request); return; end if;
               if not PIV_Applet_Ready and then not Ensure_PIV_Selected then Reply_Err (P.Err_No_Key); return; end if;
               Map_Loan (Unsigned_64 (Max_PIV_Signature), True, Loan_Mem, Loan_Base, Acquired);
               if not Acquired then return; end if;
               declare
                  Buf    : array (0 .. Max_PIV_Signature - 1) of Unsigned_8 with Import, Address => Loan_Base;
                  Digest : PIV.Bytes (0 .. PIV.Index (Digest_Len - 1));
               begin
                  for I in Digest'Range loop Digest (I) := PIV.Byte (Buf (Natural (I))); end loop;
                  PIV.Sign (Reader_Transmit'Unrestricted_Access, Decode_Slot (Req.words (0)), Algo, Digest, Sig, Sig_Len, St);
                  if St = PIV.Success and then Sig_Len > 0 then
                     for I in 0 .. Natural (Sig_Len) - 1 loop Buf (I) := Unsigned_8 (Sig (PIV.Index (I))); end loop;
                  end if;
               end;
               ML.Close_Mapped (Loan_Mem);
               if St = PIV.Success and then Sig_Len > 0 then Reply_Msg (From, P.Reply_OK, 1, Unsigned_64 (Sig_Len));
               else Reply_Err (P.Err_Denied); end if;
            end;

         when P.Op_Enroll_FIDO2 =>
            declare
               Principal  : constant DP.Principal_Id_Value := DP.Principal_Id_Value (Req.words (1));
               Flags      : constant Unsigned_64 := Req.words (2);
               PIN_Len_U  : constant Unsigned_64 := Req.words (3);
               Loan_Mem   : CuBit.Handles.Memory_Objects.Memory;
               Loan_Base  : System.Address;
               Acquired   : Boolean;
               PIN_Local  : String (1 .. P.Max_FIDO2_PIN_Len) := [others => ' '];
               Credential : HWKey_FIDO2.Unlock_Credential;
               FP_Raw     : P.Byte_32 := [others => 0];
               FP         : HP.Fingerprint_32 := [others => 0];
               Retries    : Unsigned_64 := 0;
               FIDO_St    : Unsigned_64 := P.FIDO2_Transport_Err;
               Slot_Index : Natural := 0;
            begin
               if not Enroll_Allowed (Principal, Flags)
                 or else DI.From_Word (Req.words (0)) = DI.No_Domain
                 or else PIN_Len_U < 4 or else PIN_Len_U > P.Max_FIDO2_PIN_Len
               then
                  Reply_Err (P.Err_Bad_Request); return;
               end if;
               Map_Loan (PIN_Len_U, False, Loan_Mem, Loan_Base, Acquired);
               if not Acquired then return; end if;
               declare
                  In_PIN : String (1 .. Natural (PIN_Len_U)) with Import, Address => Loan_Base;
               begin
                  PIN_Local (1 .. Natural (PIN_Len_U)) := In_PIN;
               end;
               ML.Close_Mapped (Loan_Mem);
               Refresh_Presence;
               if not USB_FIDO2_Present or else not FIDO_Crypto_OK then
                  Zeroize_String (PIN_Local);
                  Reply_Msg (From, P.Reply_OK, 2, P.FIDO2_No_Key, 0);
                  return;
               end if;
               HWKey_FIDO2.Enroll_Unlock_Credential
                 (Transport_FIDO_Send'Unrestricted_Access, Transport_FIDO_Recv'Unrestricted_Access,
                  PIN_Local (1 .. Natural (PIN_Len_U)), Credential, FP_Raw, Retries, FIDO_St);
               Zeroize_String (PIN_Local);
               if FIDO_St = P.FIDO2_OK then
                  for I in 1 .. 8 loop
                     if not FIDO2_Bindings (I).Used then Slot_Index := I; exit; end if;
                  end loop;
                  if Slot_Index = 0 then
                     FIDO_St := P.FIDO2_Denied;
                  else
                     for I in 0 .. 31 loop
                        FP (I + 1) := FP_Raw (I);
                     end loop;
                     FIDO2_Bindings (Slot_Index) :=
                       (Used => True,
                        Key => (Used => True, Revoked => False, Principal => Principal,
                                Slot => HP.Slot_9A, Require_PIN => True, Fingerprint => FP),
                        Watch_Domain => DI.From_Word (Req.words (0)),
                        Credential => Credential);
                  end if;
               end if;
               Reply_Msg (From, P.Reply_OK, 2, FIDO_St, Retries);
            end;

         when P.Op_FIDO2_Unlock | P.Op_FIDO2_List_Keys | P.Op_FIDO2_Sign_SSH =>
            declare
               Is_Unlock  : constant Boolean := Req.tag.label = P.Op_FIDO2_Unlock;
               Is_List    : constant Boolean := Req.tag.label = P.Op_FIDO2_List_Keys;
               PIN_Len_U  : constant Unsigned_64 := (if Is_Unlock then Req.words (1) else Req.words (0));
               Cred_Len_U : constant Unsigned_64 := Req.words (1);
               Map_Bytes  : constant Unsigned_64 :=
                 (if Is_Unlock then PIN_Len_U
                  elsif Is_List then Unsigned_64 (P.SSH_Key_Wire_List'Size / 8)
                  else Unsigned_64 (P.SSH_Sign_Wire_Buffer'Size / 8));
               Reply_Len  : constant Unsigned_8 := (if Is_Unlock then 2 else 3);
               Loan_Mem   : CuBit.Handles.Memory_Objects.Memory;
               Loan_Base  : System.Address;
               Acquired   : Boolean;
               PIN_Local  : String (1 .. P.Max_FIDO2_PIN_Len) := [others => ' '];
               RP_Local   : String (1 .. P.Max_FIDO2_RP_Len) := [others => ' '];
               RP_Len     : Natural := 0;
               Challenge  : P.Byte_32 := [others => 0];
               Cred_ID    : P.Byte_256 := [others => 0];
               Retries    : Unsigned_64 := 0;
               FIDO_St    : Unsigned_64 := P.FIDO2_Transport_Err;
            begin
               if PIN_Len_U < 4 or else PIN_Len_U > P.Max_FIDO2_PIN_Len then
                  if not Is_Unlock and then not Is_List then Reply_Err (P.Err_Bad_Request);
                  else Reply_Msg (From, P.Reply_OK, Reply_Len, P.FIDO2_Bad_PIN, 0, 0); end if;
                  return;
               end if;
               if not Is_Unlock and then not Is_List
                 and then (Cred_Len_U = 0 or else Cred_Len_U > P.Max_FIDO2_Cred_ID)
               then Reply_Err (P.Err_Bad_Request); return; end if;
               Map_Loan (Map_Bytes, not Is_Unlock, Loan_Mem, Loan_Base, Acquired);
               if not Acquired then return; end if;

               if Is_Unlock or else Is_List then
                  declare
                     In_PIN : String (1 .. Natural (PIN_Len_U)) with Import, Address => Loan_Base;
                  begin
                     PIN_Local (1 .. Natural (PIN_Len_U)) := In_PIN;
                     if Is_List then Zeroize_String (In_PIN); end if;
                  end;
                  if Is_Unlock then ML.Close_Mapped (Loan_Mem); end if;
               else
                  declare
                     Wire : P.SSH_Sign_Wire_Buffer with Import, Address => Loan_Base;
                  begin
                     PIN_Local (1 .. Natural (PIN_Len_U)) := Wire.PIN (1 .. Natural (PIN_Len_U));
                     RP_Len := Natural'Min (Natural (Wire.RP_Len), P.Max_FIDO2_RP_Len);
                     if RP_Len > 0 then RP_Local (1 .. RP_Len) := Wire.RP_ID (1 .. RP_Len);
                     else RP_Local (1 .. 4) := "ssh:"; RP_Len := 4; end if;
                     Challenge := Wire.Challenge; Cred_ID := Wire.Cred_ID;
                     Zeroize_String (Wire.PIN);
                  end;
               end if;

               Refresh_Presence;
               if not USB_FIDO2_Present or else not FIDO_Crypto_OK then
                  Zeroize_String (PIN_Local);
                  if not Is_Unlock then ML.Close_Mapped (Loan_Mem); end if;
                  Reply_Msg (From, P.Reply_OK, Reply_Len, P.FIDO2_No_Key, 0, 0); return;
               end if;

               if Is_Unlock then
                  declare
                     Target_Dom : constant DI.Domain_Identity := DI.From_Word (Req.words (0));
                     Found      : Natural := 0;
                     New_Count  : Unsigned_32 := 0;
                  begin
                     for I in FIDO2_Bindings'Range loop
                        if FIDO2_Bindings (I).Used
                          and then not FIDO2_Bindings (I).Key.Revoked
                          and then FIDO2_Bindings (I).Watch_Domain = Target_Dom
                        then
                           Found := I; exit;
                        end if;
                     end loop;
                     if Found = 0 then
                        Zeroize_String (PIN_Local);
                        FIDO_St := P.FIDO2_No_Credentials;
                     else
                        HWKey_FIDO2.Verify_PIN_Unlock
                          (Transport_FIDO_Send'Unrestricted_Access, Transport_FIDO_Recv'Unrestricted_Access,
                           PIN_Local (1 .. Natural (PIN_Len_U)),
                           FIDO2_Bindings (Found).Credential, New_Count, Retries, FIDO_St);
                        Zeroize_String (PIN_Local);
                        if FIDO_St = P.FIDO2_OK then
                           FIDO2_Bindings (Found).Credential.Sign_Count := New_Count;
                           declare
                              Assertion : HP.Verified_Hardware_Assertion;
                              Dec       : HP.Unlock_Decision;
                           begin
                              HP.Verify_PIV_Assertion
                                (FIDO2_Bindings (Found).Key,
                                 FIDO2_Bindings (Found).Key.Fingerprint,
                                 True, True, Assertion);
                              Dec := HP.Issue_Hardware_Claims (Assertion);
                              Last_Status_Code := Unsigned_8 (HP.Unlock_Status'Pos (Dec.Status));
                              if Dec.Status = HP.Granted then
                                 if not Push_Claims_To_Procmgr
                                   (FIDO2_Bindings (Found).Watch_Domain, Dec.Claims)
                                 then
                                    Reply_Err (P.Err_Procmgr); return;
                                 end if;
                                 Last_Auth_Level := Unsigned_8 (DP.Auth_Strength'Pos (Dec.Claims.Auth));
                              else
                                 FIDO_St := P.FIDO2_Denied;
                              end if;
                           end;
                        end if;
                     end if;
                     Reply_Msg (From, P.Reply_OK, 2, FIDO_St, Retries);
                  end;
               elsif Is_List then
                  declare
                     Keys_Out  : P.SSH_Key_Wire_List;
                     Key_Count : Natural := 0;
                  begin
                     HWKey_FIDO2.List_SSH_Keys
                       (Transport_FIDO_Send'Unrestricted_Access, Transport_FIDO_Recv'Unrestricted_Access,
                        PIN_Local (1 .. Natural (PIN_Len_U)), Keys_Out, Key_Count, Retries, FIDO_St);
                     Zeroize_String (PIN_Local);
                     if FIDO_St = P.FIDO2_OK and then Key_Count > 0 then
                        declare
                           Out_List : P.SSH_Key_Wire_List with Import, Address => Loan_Base;
                        begin
                           Out_List := Keys_Out;
                        end;
                     end if;
                     ML.Close_Mapped (Loan_Mem);
                     Reply_Msg (From, P.Reply_OK, 3, FIDO_St, Unsigned_64 (Key_Count), Retries);
                  end;
               else
                  declare
                     Sig_Out     : P.Byte_64 := [others => 0];
                     Flags_Out   : Unsigned_8 := 0;
                     Counter_Out : Unsigned_32 := 0;
                  begin
                     HWKey_FIDO2.Sign_SSH
                       (Transport_FIDO_Send'Unrestricted_Access, Transport_FIDO_Recv'Unrestricted_Access,
                        PIN_Local (1 .. Natural (PIN_Len_U)), RP_Local (1 .. RP_Len),
                        Challenge, Cred_ID, Natural (Cred_Len_U), Sig_Out, Flags_Out, Counter_Out, Retries, FIDO_St);
                     Zeroize_String (PIN_Local);
                     if FIDO_St = P.FIDO2_OK then
                        declare
                           Wire : P.SSH_Sign_Wire_Buffer with Import, Address => Loan_Base;
                        begin
                           Wire.Signature := Sig_Out;
                        end;
                        ML.Close_Mapped (Loan_Mem);
                        Reply_Msg (From, P.Reply_OK, 3, P.FIDO2_OK, Unsigned_64 (Flags_Out), Unsigned_64 (Counter_Out));
                     else
                        ML.Close_Mapped (Loan_Mem);
                        Reply_Msg (From, P.Reply_OK, 3, FIDO_St, Retries, 0);
                     end if;
                  end;
               end if;
            end;

         when P.Op_FIDO2_Make_Vault_Cred | P.Op_FIDO2_HMAC_Secret =>
            declare
               Is_Make    : constant Boolean := (Req.tag.label = P.Op_FIDO2_Make_Vault_Cred);
               Loan_Mem   : CuBit.Handles.Memory_Objects.Memory;
               Loan_Base  : System.Address;
               Acquired   : Boolean;
               PIN_Len    : Natural := 0;
               PIN_Local  : String (1 .. P.Max_FIDO2_PIN_Len) := [others => ' '];
               Salt       : P.Byte_32 := [others => 0];
               Cred_ID    : P.Byte_256 := [others => 0];
               Cred_Len   : Natural := 0;
               HMAC_Out   : P.Byte_32 := [others => 0];
               Retries    : Unsigned_64 := 0;
               FIDO_St    : Unsigned_64 := P.FIDO2_No_Key;
            begin
               if Req.authorityTag /= P.HWKey_Vault_Tag then
                  Reply_Err (P.Err_Unauthorized); return;
               end if;
               Map_Loan (4_096, True, Loan_Mem, Loan_Base, Acquired);
               if not Acquired then return; end if;
               declare
                  Wire : P.Vault_FIDO2_Wire with Import, Address => Loan_Base;
               begin
                  PIN_Len := Natural'Min (Natural (Wire.PIN_Len), P.Max_FIDO2_PIN_Len);
                  if PIN_Len > 0 then
                     PIN_Local (1 .. PIN_Len) := Wire.PIN (1 .. PIN_Len);
                  end if;
                  Salt := Wire.Salt;
                  if not Is_Make then
                     Cred_Len := Natural'Min (Natural (Wire.Cred_ID_Len), P.Max_FIDO2_Cred_ID);
                     Cred_ID := Wire.Cred_ID;
                  end if;
                  CuBit.Secure_Zero.Wipe_String (Wire.PIN);
               end;

               Refresh_Presence;
               if not USB_FIDO2_Present or else not FIDO_Crypto_OK or else PIN_Len = 0 then
                  CuBit.Secure_Zero.Wipe_String (PIN_Local);
                  ML.Close_Mapped (Loan_Mem);
                  Reply_Msg (From, P.Reply_OK, 3,
                             (if PIN_Len = 0 then P.FIDO2_Bad_PIN else P.FIDO2_No_Key), 0, 0);
                  return;
               end if;

               if Is_Make then
                  HWKey_FIDO2.Make_Vault_HMAC_Credential
                    (Transport_FIDO_Send'Unrestricted_Access,
                     Transport_FIDO_Recv'Unrestricted_Access,
                     PIN_Local (1 .. PIN_Len), Salt, Cred_ID, Cred_Len, HMAC_Out, Retries, FIDO_St);
               else
                  HWKey_FIDO2.Derive_HMAC_Secret
                    (Transport_FIDO_Send'Unrestricted_Access,
                     Transport_FIDO_Recv'Unrestricted_Access,
                     PIN_Local (1 .. PIN_Len), Cred_ID, Cred_Len, Salt, HMAC_Out, Retries, FIDO_St);
               end if;
               CuBit.Secure_Zero.Wipe_String (PIN_Local);

               if FIDO_St = P.FIDO2_OK then
                  declare
                     Wire : P.Vault_FIDO2_Wire with Import, Address => Loan_Base;
                  begin
                     Wire.Cred_ID_Len := Unsigned_16 (Cred_Len);
                     Wire.Cred_ID     := Cred_ID;
                     Wire.HMAC_Out    := HMAC_Out;
                  end;
                  CuBit.Secure_Zero.Wipe_Span (HMAC_Out'Address, HMAC_Out'Length);
                  ML.Close_Mapped (Loan_Mem);
                  Reply_Msg (From, P.Reply_OK, 3, P.FIDO2_OK, Unsigned_64 (Cred_Len), 32);
               else
                  CuBit.Secure_Zero.Wipe_Span (HMAC_Out'Address, HMAC_Out'Length);
                  ML.Close_Mapped (Loan_Mem);
                  Reply_Msg (From, P.Reply_OK, 3, FIDO_St, Retries, 0);
               end if;
            end;

         when P.Op_PIV_ECDH_Derive =>
            declare
               Loan_Mem   : CuBit.Handles.Memory_Objects.Memory;
               Loan_Base  : System.Address;
               Acquired   : Boolean;
               PIN_Len    : Natural := 0;
               PIN_Bytes  : PIV.Bytes (0 .. 7) := [others => 0];
               Alg_Code   : Unsigned_8 := 16#11#;
               Peer_Len   : Natural := 0;
               Allow_Prov : Boolean := False;
               Peer_Pub   : PIV.Bytes (0 .. 96) := [others => 0];
               Shared_Out : PIV.Bytes (0 .. 47) := [others => 0];
               Shared_Len : PIV.Index := 0;
               Retries    : Natural := 0;
               St         : PIV.Status := PIV.Transport_Failure;
               Algo       : PIV.Algorithm := PIV.ECC_P256;

               procedure Cipher_AES192
                 (Block : in PIV.Bytes; Output : out PIV.Bytes; Encrypt : in Boolean; OK : out Boolean)
               is
               begin
                  if Block'First = 0 and then Block'Length = 16
                    and then Output'First = 0 and then Output'Length = 16
                  then
                     PIV.Mgmt_Crypto.AES192_ECB_Block
                       (PIV.Mgmt_Crypto.Default_Management_Key, Block, Output, Encrypt);
                     OK := True;
                  else
                     Output := [others => 0];
                     OK := False;
                  end if;
               end Cipher_AES192;

               procedure Cipher_3DES
                 (Block : in PIV.Bytes; Output : out PIV.Bytes; Encrypt : in Boolean; OK : out Boolean)
               is
               begin
                  if Block'First = 0 and then Block'Length = 8
                    and then Output'First = 0 and then Output'Length = 8
                  then
                     PIV.Mgmt_Crypto.Triple_DES_ECB_Block
                       (PIV.Mgmt_Crypto.Default_Management_Key, Block, Output, Encrypt);
                     OK := True;
                  else
                     Output := [others => 0];
                     OK := False;
                  end if;
               end Cipher_3DES;

               procedure Try_Auto_Provision_Slot_9D (Provisioned : out Boolean) is
                  Cert_Buf : PIV.Bytes (0 .. 127) := [others => 0];
                  Cert_Len : PIV.Index := 0;
                  Cert_St  : PIV.Status := PIV.Card_Error;
                  Raw_Rnd  : SPARKNaCl.Byte_Seq (0 .. 15) := [others => 0];
                  Rnd_OK   : Boolean := False;
                  Chal     : PIV.Bytes (0 .. 15) := [others => 0];
                  Mgmt_St  : PIV.Status := PIV.Card_Error;
                  Gen_Pub  : PIV.Bytes (0 .. 96) := [others => 0];
                  Gen_Len  : PIV.Index := 0;
                  Gen_St   : PIV.Status := PIV.Card_Error;
               begin
                  Provisioned := False;
                  --  Safety invariant: NEVER overwrite a Slot 9D that already
                  --  holds an enrolled X.509 certificate!
                  PIV.Read_Certificate
                    (Reader_Transmit'Unrestricted_Access,
                     PIV.Slot_9D_Key_Management, Cert_Buf, Cert_Len, Cert_St);
                  if Cert_St /= PIV.Not_Found then
                     CuBit.Log.Warning
                       ("hwkey: refusing auto-provision of PIV Slot 9D (existing cert status=" &
                        PIV.Status'Image (Cert_St) & ")");
                     return;
                  end if;

                  SPARKTLS.RBG.Random (Raw_Rnd, Rnd_OK);
                  if not Rnd_OK then
                     return;
                  end if;
                  for I in 0 .. 15 loop
                     Chal (PIV.Index (I)) := PIV.Byte (Raw_Rnd (SPARKNaCl.N32 (I)));
                  end loop;
                  Secrets_Vault.Zeroize (Raw_Rnd);

                  --  1. Prefer FIPS 197 AES-192 (YubiKey 5.4.2+ default).
                  PIV.Authenticate_Management_Key
                    (Reader_Transmit'Unrestricted_Access,
                     PIV.Mgmt_AES192, Cipher_AES192'Unrestricted_Access,
                     Chal (0 .. 15), Mgmt_St);
                  --  2. Fallback to legacy 3DES strictly for factory YubiKey NEO / 4.
                  if Mgmt_St /= PIV.Success then
                     PIV.Authenticate_Management_Key
                       (Reader_Transmit'Unrestricted_Access,
                        PIV.Mgmt_3DES, Cipher_3DES'Unrestricted_Access,
                        Chal (0 .. 7), Mgmt_St);
                  end if;
                  CuBit.Secure_Zero.Wipe_Span (Chal'Address, Chal'Length);
                  if Mgmt_St /= PIV.Success then
                     CuBit.Log.Warning
                       ("hwkey: PIV Slot 9B management-key auth failed (" &
                        PIV.Status'Image (Mgmt_St) & "); cannot auto-provision Slot 9D");
                     return;
                  end if;

                  PIV.Generate_Key
                    (Reader_Transmit'Unrestricted_Access,
                     PIV.Slot_9D_Key_Management, Algo, Gen_Pub, Gen_Len, Gen_St);
                  if Gen_St = PIV.Success then
                     Provisioned := True;
                     CuBit.Log.Info
                       ("hwkey: provisioned fresh on-card PIV Slot 9D key (alg=" &
                        PIV.Algorithm'Image (Algo) & ", pub_len=" &
                        PIV.Index'Image (Gen_Len) & ")");
                  else
                     CuBit.Log.Warning
                       ("hwkey: PIV Slot 9D on-card Generate_Key failed (" &
                        PIV.Status'Image (Gen_St) & ")");
                  end if;
               end Try_Auto_Provision_Slot_9D;
            begin
               if Req.authorityTag /= P.HWKey_Vault_Tag then
                  Reply_Err (P.Err_Unauthorized); return;
               end if;
               Refresh_Presence;
               if not Key_Present then
                  Reply_Err (P.Err_No_Key); return;
               end if;
               if not PIV_Applet_Ready and then not Ensure_PIV_Selected then
                  Reply_Err (P.Err_No_Key); return;
               end if;
               Map_Loan (4_096, True, Loan_Mem, Loan_Base, Acquired);
               if not Acquired then return; end if;
               declare
                  Wire : P.Vault_PIV_ECDH_Wire with Import, Address => Loan_Base;
               begin
                  PIN_Len    := Natural (Wire.PIN_Len);
                  Alg_Code   := Wire.Alg_Code;
                  Peer_Len   := Natural (Wire.Peer_Len);
                  Allow_Prov := (Wire.Allow_Provision /= 0);
                  if PIN_Len in 6 .. 8 then
                     for I in 0 .. PIN_Len - 1 loop
                        PIN_Bytes (PIV.Index (I)) := PIV.Byte (Character'Pos (Wire.PIN (I + 1)));
                     end loop;
                  end if;
                  if Peer_Len in 65 | 97 then
                     for I in 0 .. Peer_Len - 1 loop
                        Peer_Pub (PIV.Index (I)) := PIV.Byte (Wire.Peer_Pub (I));
                     end loop;
                  end if;
                  CuBit.Secure_Zero.Wipe_String (Wire.PIN);
               end;

               if PIN_Len not in 6 .. 8
                 or else not ((Alg_Code = 16#11# and then Peer_Len = 65)
                              or else (Alg_Code = 16#14# and then Peer_Len = 97))
                 or else Peer_Pub (0) /= 16#04#
               then
                  CuBit.Secure_Zero.Wipe_Span (PIN_Bytes'Address, PIN_Bytes'Length);
                  ML.Close_Mapped (Loan_Mem);
                  Reply_Err (P.Err_Bad_Request); return;
               end if;

               Algo := (if Alg_Code = 16#14# then PIV.ECC_P384 else PIV.ECC_P256);
               PIV.Verify_PIN
                 (Reader_Transmit'Unrestricted_Access,
                  PIN_Bytes (0 .. PIV.Index (PIN_Len - 1)), St, Retries);
               if St /= PIV.Success then
                  CuBit.Secure_Zero.Wipe_Span (PIN_Bytes'Address, PIN_Bytes'Length);
                  ML.Close_Mapped (Loan_Mem);
                  Reply_Msg (From, P.Reply_OK, 2, P.Unlock_PIN_Required, Unsigned_64 (Retries));
                  return;
               end if;

               PIV.Key_Agreement_ECDH
                 (Reader_Transmit'Unrestricted_Access,
                  PIV.Slot_9D_Key_Management,
                  Algo,
                  Peer_Pub (0 .. PIV.Index (Peer_Len - 1)),
                  Shared_Out, Shared_Len, St);

               --  First-class CuBit hardware key onboarding: if Slot 9D is empty
               --  during vault creation / key pairing, generate a fresh on-card
               --  ECC key directly on the YubiKey and complete ECDH automatically!
               if St /= PIV.Success and then Allow_Prov and then not Mock_Attached then
                  declare
                     Provisioned : Boolean := False;
                     Re_St       : PIV.Status := PIV.Transport_Failure;
                  begin
                     Try_Auto_Provision_Slot_9D (Provisioned);
                     if Provisioned then
                        PIV.Verify_PIN
                          (Reader_Transmit'Unrestricted_Access,
                           PIN_Bytes (0 .. PIV.Index (PIN_Len - 1)), Re_St, Retries);
                        if Re_St = PIV.Success then
                           PIV.Key_Agreement_ECDH
                             (Reader_Transmit'Unrestricted_Access,
                              PIV.Slot_9D_Key_Management,
                              Algo,
                              Peer_Pub (0 .. PIV.Index (Peer_Len - 1)),
                              Shared_Out, Shared_Len, St);
                        end if;
                     end if;
                  end;
               end if;
               CuBit.Secure_Zero.Wipe_Span (PIN_Bytes'Address, PIN_Bytes'Length);

               if St = PIV.Success and then Shared_Len in 32 | 48 then
                  declare
                     Wire : P.Vault_PIV_ECDH_Wire with Import, Address => Loan_Base;
                  begin
                     Wire.Shared_Out := [others => 0];
                     for I in 0 .. Natural (Shared_Len) - 1 loop
                        Wire.Shared_Out (I) := Unsigned_8 (Shared_Out (PIV.Index (I)));
                     end loop;
                  end;
                  CuBit.Secure_Zero.Wipe_Span (Shared_Out'Address, Shared_Out'Length);
                  ML.Close_Mapped (Loan_Mem);
                  Reply_Msg (From, P.Reply_OK, 2, P.Unlock_Granted, Unsigned_64 (Shared_Len));
               else
                  CuBit.Secure_Zero.Wipe_Span (Shared_Out'Address, Shared_Out'Length);
                  ML.Close_Mapped (Loan_Mem);
                  Reply_Err (P.Err_Denied);
               end if;
            end;

         when P.Op_OS_Verify_Code | P.Op_OS_Verify_Pending_Code =>
            declare
               Valid : Boolean := False;
               Code_Out, Rem_Secs, Step_Out : Unsigned_64 := 0;
               Is_Live : constant Boolean := Req.tag.label = P.Op_OS_Verify_Code;
               Flags   : Unsigned_64 := 0;
            begin
               Compute_OS_Code_For
                 ((if Is_Live then OS_Verify else OS_Verify_Pending), Req.words (0),
                  Valid, Code_Out, Rem_Secs, Step_Out);
               Flags := (if Valid then P.OS_Verify_Flag_Valid else 0)
                 or (if Is_Live and then OS_Verify.Ready and then OS_Verify.Paired then P.OS_Verify_Flag_Paired else 0);
               Reply_Msg (From, P.Reply_OK, 4, Flags, Code_Out, Rem_Secs, Step_Out);
            end;

         when P.Op_OS_Verify_Begin_Pair =>
            declare
               use type SPARKTLS.RBG.RBG_Status;
               Loan_Mem   : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
               Loan_Base  : System.Address := System.Null_Address;
               Loan_Bytes : Unsigned_64 := 0;
               Acquired, Valid : Boolean := False;
               Raw        : SPARKNaCl.Byte_Seq (0 .. 19) := [others => 0];
               B32        : Auth_TOTP.Base32_String := [others => ' '];
               B32_Len    : Auth_TOTP.Base32_Length := 0;
               Code_Out, Rem_Secs, Step_Out : Unsigned_64 := 0;
               pragma Warnings (Off, Step_Out);
            begin
               ML.Map_Offered (From, 64, Writable => True,
                               Mem => Loan_Mem, Base => Loan_Base, Mapped_Bytes => Loan_Bytes, OK => Acquired);
               if not Acquired then
                  Reply_Err (P.Err_Bad_Request); return;
               end if;
               if not FIDO_Crypto_OK then
                  ML.Close_Mapped (Loan_Mem); Reply_Err (P.Err_Denied); return;
               end if;
               declare
                  RBG_OK : Boolean := False;
               begin
                  SPARKTLS.RBG.Random (Raw, RBG_OK);
                  if not RBG_OK or else SPARKTLS.RBG.Status /= SPARKTLS.RBG.Ready then
                     Secrets_Vault.Zeroize (Raw); ML.Close_Mapped (Loan_Mem);
                     Reply_Err (P.Err_Denied); return;
                  end if;
               end;
               Wipe_OS_Verify_State (OS_Verify_Pending);
               for I in 1 .. 20 loop
                  OS_Verify_Pending.Secret (I) := Unsigned_8 (Raw (SPARKNaCl.N32 (I - 1)));
               end loop;
               Secrets_Vault.Zeroize (Raw);
               OS_Verify_Pending.Secret_Len := 20;
               OS_Verify_Pending.Algorithm :=
                 (if (Req.words (0) and 1) = 1 then Auth_TOTP.TOTP_SHA1 else Auth_TOTP.TOTP_SHA256);
               OS_Verify_Pending.Paired := False;
               OS_Verify_Pending.Ready := True;
               Auth_TOTP.Encode_Base32 (OS_Verify_Pending.Secret (1 .. 20), B32, B32_Len);
               declare
                  Out_Buf : String (1 .. 64) with Import, Address => Loan_Base;
               begin
                  Out_Buf := [others => ' '];
                  Out_Buf (1 .. B32_Len) := B32 (1 .. B32_Len);
               end;
               Zeroize_String (B32);
               ML.Close_Mapped (Loan_Mem);
               Compute_OS_Code_For (OS_Verify_Pending, 0, Valid, Code_Out, Rem_Secs, Step_Out);
               Reply_Msg (From, P.Reply_OK, 4, Unsigned_64 (B32_Len), Code_Out, Rem_Secs, (if Valid then 1 else 0));
            end;

         when P.Op_OS_Verify_Confirm_Pair =>
            if not OS_Verify_Pending.Ready or else OS_Verify_Pending.Secret_Len = 0 then
               Reply_Err (P.Err_Bad_Request);
            else
               OS_Verify := OS_Verify_Pending;
               OS_Verify.Paired := True;
               Wipe_OS_Verify_State (OS_Verify_Pending);
               Reply_Msg (From, P.Reply_OK, 1, 1);
            end if;

         when P.Op_OS_Verify_Cancel_Pair =>
            Wipe_OS_Verify_State (OS_Verify_Pending);
            Reply_Msg (From, P.Reply_OK, 1, 1);

         when P.Op_OS_Verify_Provision =>
            declare
               Decoded : Auth_TOTP.Secret_Buffer;
               Dec_Len : Auth_TOTP.Secret_Length;
               Valid   : Boolean;
            begin
               Read_TOTP_Secret_Loan (From, Req.words (0), (Req.words (1) and 1) /= 0, Decoded, Dec_Len, Valid);
               if not Valid then
                  Reply_Err (P.Err_Bad_Request); return;
               end if;
               OS_Verify :=
                 (Ready => True, Paired => True, Secret => Decoded, Secret_Len => Dec_Len,
                  Algorithm => (if (Shift_Right (Req.words (1), 1) and 1) = 1
                                then Auth_TOTP.TOTP_SHA1 else Auth_TOTP.TOTP_SHA256));
               Zeroize_Secret_Buf (Decoded);
               Reply_Msg (From, P.Reply_OK, 1, Unsigned_64 (Dec_Len));
            end;

         when others =>
            Reply_Err (P.Err_Bad_Request);
      end case;
   end Handle_Request;

   Next_Poll : CuBit.Foundation.Milliseconds := 0;

   procedure Init_HWKey (OK : out Boolean) is
      Loan_OK : Boolean;
   begin
      CuBit.Log.Info ("hwkey: starting (SPARKFIDO2 + PIV/CCID + RFC 6238 TOTP broker)");

      HWKey_FIDO2.Init_Crypto (FIDO_Crypto_OK);
      if FIDO_Crypto_OK then
         CuBit.Log.Info ("hwkey: SPARKTLSCrypto FIPS 140-3 RBG initialized for FIDO2");
      else
         CuBit.Log.Warning ("hwkey: SPARKTLSCrypto RBG init failed; FIDO2 ops disabled");
      end if;

      ML.Create_Mapped (1, CCID_Loan, Loan_OK);
      if not Loan_OK then
         CuBit.Log.Warning ("hwkey: could not allocate CCID transfer loan page");
      end if;
      Init_OS_Verify_Seal;
      Discover_XHCI_Controllers;
      Refresh_Presence;
      CuBit.Log.Info ("hwkey: ready (role 54)");
      OK := True;
   end Init_HWKey;

   procedure Dispatch_HWKey
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Handle_Request (From, Request);
   end Dispatch_HWKey;

   procedure Tick_HWKey
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
      use type CuBit.Foundation.Milliseconds;
   begin
      if Now >= Next_Poll then
         Refresh_Presence;
         Next_Poll := Now + CuBit.Foundation.Milliseconds (Poll_Interval_Ms);
      end if;
   end Tick_HWKey;

   function HWKey_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      pragma Unreferenced (Now);
   begin
      return Next_Poll;
   end HWKey_Deadline;

   procedure Quiesce_HWKey is
   begin
      Wipe_OS_Verify_State (OS_Verify);
      Wipe_OS_Verify_State (OS_Verify_Pending);
   end Quiesce_HWKey;

   package HWKey_Service is new CuBit.Foundation.Service
     (Service_Role        => CuBit.Foundation.Role_ID (P.Service_Role),
      Max_Carried_Handles => 4,
      Init                => Init_HWKey,
      Handle_Request      => Dispatch_HWKey,
      Tick                => Tick_HWKey,
      Next_Deadline       => HWKey_Deadline,
      Quiesce             => Quiesce_HWKey);
begin
   HWKey_Service.Run (Startup.Registration);
end HWKey_Main;
