------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  SPARKFIDO2 + FIPS 140-3 SPARKTLSCrypto bridge implementation for hwkey.svc.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Log;
with FIDO2.CTAP2;
with Secrets_Vault;
with SPARKNaCl; use SPARKNaCl;
with SPARKNaCl.AES;
with SPARKTLS.RBG;
with SPARKTLSCrypto.AES_Dispatch;
with SPARKTLSCrypto.Hashing.SHA256;
with SPARKTLSCrypto.HKDF;
with SPARKTLSCrypto.MAC;
with SPARKTLSCrypto.P256.Point;
with SPARKTLSCrypto.P256.ECDSA;
with SPARKTLSCrypto.Ed25519;

package body HWKey_FIDO2 with SPARK_Mode => Off is
   RP_Name : constant String := "cubit-os";
   use type FIDO2.Index;
   use type FIDO2.Status;
   use type FIDO2.CTAP2.Option_State;

   Crypto_Inited : Boolean := False;

   procedure Init_Crypto (OK : out Boolean) is
   begin
      SPARKTLS.RBG.Init (Crypto_Inited);
      OK := Crypto_Inited;
   end Init_Crypto;

   ---------------------------------------------------------------------------
   --  SPARKTLSCrypto callbacks for FIDO2.CTAP2.Crypto_Ops (FIPS 140-3)
   ---------------------------------------------------------------------------
   procedure CB_Random_Bytes (Buf : out FIDO2.Bytes; OK : out Boolean) is
      use type SPARKTLS.RBG.RBG_Status;
   begin
      Buf := [others => 0];
      if Buf'Length = 0 then
         OK := True;
         return;
      end if;
      if not Crypto_Inited or else SPARKTLS.RBG.Status /= SPARKTLS.RBG.Ready then
         OK := False;
         return;
      end if;
      declare
         Raw    : Byte_Seq (0 .. N32 (Buf'Length) - 1) := [others => 0];
         RBG_OK : Boolean := False;
      begin
         SPARKTLS.RBG.Random (Raw, RBG_OK);
         OK := RBG_OK and then (SPARKTLS.RBG.Status = SPARKTLS.RBG.Ready);
         if OK then
            for I in 0 .. Buf'Length - 1 loop
               Buf (Buf'First + FIDO2.Index (I)) := FIDO2.Byte (Raw (N32 (I)));
            end loop;
         end if;
         Secrets_Vault.Zeroize (Raw);
      end;
   end CB_Random_Bytes;

   function To_Seq (B : FIDO2.Bytes) return Byte_Seq is
      Res : Byte_Seq (0 .. N32 (B'Length) - 1);
   begin
      for I in 0 .. B'Length - 1 loop
         Res (N32 (I)) := Byte (B (B'First + FIDO2.Index (I)));
      end loop;
      return Res;
   end To_Seq;

   function To_FIDO32 (S : Byte_Seq) return FIDO2.Bytes_32 is
      Res : FIDO2.Bytes_32 := [others => 0];
   begin
      for I in 0 .. 31 loop
         Res (FIDO2.Index (I)) := FIDO2.Byte (S (S'First + N32 (I)));
      end loop;
      return Res;
   end To_FIDO32;

   Empty_Seq : constant Byte_Seq (1 .. 0) := [others => 0];

   procedure CB_SHA256
     (Data   : in  FIDO2.Bytes;
      Digest : out FIDO2.Bytes_32;
      OK     : out Boolean)
   is
      D : SPARKTLSCrypto.Hashing.SHA256.Digest;
   begin
      if Data'Length = 0 then
         SPARKTLSCrypto.Hashing.SHA256.Hash (D, Empty_Seq);
      else
         declare
            M : Byte_Seq := To_Seq (Data);
         begin
            SPARKTLSCrypto.Hashing.SHA256.Hash (D, M);
            Secrets_Vault.Zeroize (M);
         end;
      end if;
      Digest := To_FIDO32 (D);
      Secrets_Vault.Zeroize (D);
      OK := True;
   end CB_SHA256;

   procedure CB_HMAC_SHA256
     (Key  : in  FIDO2.Bytes;
      Data : in  FIDO2.Bytes;
      Tag  : out FIDO2.Bytes_32;
      OK   : out Boolean)
   is
      D : SPARKTLSCrypto.Hashing.SHA256.Digest;
   begin
      Tag := [others => 0];
      if Key'Length = 0 then
         OK := False; return;
      end if;
      declare
         K : Byte_Seq := To_Seq (Key);
      begin
         if Data'Length = 0 then
            SPARKTLSCrypto.MAC.HMAC_SHA_256 (D, Empty_Seq, K);
         else
            declare
               M : Byte_Seq := To_Seq (Data);
            begin
               SPARKTLSCrypto.MAC.HMAC_SHA_256 (D, M, K);
               Secrets_Vault.Zeroize (M);
            end;
         end if;
         Secrets_Vault.Zeroize (K);
      end;
      Tag := To_FIDO32 (D);
      Secrets_Vault.Zeroize (D);
      OK := True;
   end CB_HMAC_SHA256;

   procedure CB_HKDF_SHA256
     (Salt    : in  FIDO2.Bytes;
      IKM     : in  FIDO2.Bytes;
      Info    : in  FIDO2.Bytes;
      Out_Key : out FIDO2.Bytes_32;
      OK      : out Boolean)
   is
      Zero_Salt : constant Byte_Seq (0 .. 31) := [others => 0];
      PRK       : SPARKTLSCrypto.Hashing.SHA256.Digest;
      OKM       : SPARKTLSCrypto.HKDF.OKM_Seq (0 .. 31);
   begin
      Out_Key := [others => 0];
      if IKM'Length = 0 then
         OK := False; return;
      end if;
      declare
         I_Seq : Byte_Seq := To_Seq (IKM);
      begin
         if Salt'Length = 0 then
            SPARKTLSCrypto.HKDF.Extract (PRK, I_Seq, Zero_Salt);
         else
            declare
               S_Seq : Byte_Seq := To_Seq (Salt);
            begin
               SPARKTLSCrypto.HKDF.Extract (PRK, I_Seq, S_Seq);
               Secrets_Vault.Zeroize (S_Seq);
            end;
         end if;
         if Info'Length = 0 then
            SPARKTLSCrypto.HKDF.Expand (OKM, PRK, Empty_Seq);
         else
            declare
               Inf_Seq : constant Byte_Seq := To_Seq (Info);
            begin
               SPARKTLSCrypto.HKDF.Expand (OKM, PRK, Inf_Seq);
            end;
         end if;
         Secrets_Vault.Zeroize (I_Seq);
      end;
      for I in 0 .. 31 loop
         Out_Key (FIDO2.Index (I)) := FIDO2.Byte (OKM (N32 (I)));
      end loop;
      Secrets_Vault.Zeroize (PRK);
      declare
         OKM_View : Byte_Seq (0 .. OKM'Length - 1) with Import, Address => OKM'Address;
      begin
         Secrets_Vault.Zeroize (OKM_View);
      end;
      OK := True;
   end CB_HKDF_SHA256;

   procedure AES_256_CBC_Run
     (Encrypt : Boolean;
      Key     : FIDO2.Bytes_32;
      IV      : FIDO2.Bytes_16;
      Src     : FIDO2.Bytes;
      Dst     : out FIDO2.Bytes;
      OK      : out Boolean)
   is
      Raw_K : Bytes_32 := To_Seq (Key);
      AK    : SPARKNaCl.AES.AES256_Key;
      Prev  : Bytes_16 := To_Seq (IV);
      Blk   : Bytes_16 := [others => 0];
      Out_B : Bytes_16 := [others => 0];
   begin
      Dst := [others => 0];
      if Src'Length = 0 or else Src'Length /= Dst'Length or else (Src'Length mod 16) /= 0 then
         Secrets_Vault.Zeroize (Raw_K); Secrets_Vault.Zeroize (Prev);
         OK := False; return;
      end if;
      SPARKNaCl.AES.Construct (AK, Raw_K);
      declare
         RK : SPARKNaCl.AES.AES256_Round_Keys := SPARKNaCl.AES.Key_Expansion (AK);
      begin
         for B in 0 .. (Src'Length / 16) - 1 loop
            for J in 0 .. 15 loop
               Blk (N32 (J)) := Byte (Src (Src'First + FIDO2.Index (B * 16 + J)));
            end loop;
            if Encrypt then
               for J in 0 .. 15 loop
                  Blk (N32 (J)) := Blk (N32 (J)) xor Prev (N32 (J));
               end loop;
               SPARKTLSCrypto.AES_Dispatch.Cipher (Out_B, Blk, RK);
               Prev := Out_B;
            else
               SPARKNaCl.AES.Inv_Cipher (Out_B, Blk, RK);
               for J in 0 .. 15 loop
                  Out_B (N32 (J)) := Out_B (N32 (J)) xor Prev (N32 (J));
               end loop;
               Prev := Blk;
            end if;
            for J in 0 .. 15 loop
               Dst (Dst'First + FIDO2.Index (B * 16 + J)) := FIDO2.Byte (Out_B (N32 (J)));
            end loop;
         end loop;
         SPARKNaCl.AES.Sanitize (RK);
      end;
      SPARKNaCl.AES.Sanitize (AK);
      Secrets_Vault.Zeroize (Raw_K); Secrets_Vault.Zeroize (Prev);
      Secrets_Vault.Zeroize (Blk);   Secrets_Vault.Zeroize (Out_B);
      OK := True;
   end AES_256_CBC_Run;

   procedure CB_AES_256_CBC_Encrypt
     (Key : in FIDO2.Bytes_32; IV : in FIDO2.Bytes_16;
      Plaintext : in FIDO2.Bytes; Ciphertext : out FIDO2.Bytes; OK : out Boolean) is
   begin
      AES_256_CBC_Run (True, Key, IV, Plaintext, Ciphertext, OK);
   end CB_AES_256_CBC_Encrypt;

   procedure CB_AES_256_CBC_Decrypt
     (Key : in FIDO2.Bytes_32; IV : in FIDO2.Bytes_16;
      Ciphertext : in FIDO2.Bytes; Plaintext : out FIDO2.Bytes; OK : out Boolean) is
   begin
      AES_256_CBC_Run (False, Key, IV, Ciphertext, Plaintext, OK);
   end CB_AES_256_CBC_Decrypt;

   function Scalar_In_Range (K : Bytes_32) return Boolean is
      All_Zero : Boolean := True;
   begin
      for I in K'Range loop
         if K (I) /= 0 then
            All_Zero := False;
         end if;
      end loop;
      if All_Zero then
         return False;
      end if;
      for I in 0 .. 31 loop
         if K (N32 (I)) < SPARKTLSCrypto.P256.Point.P256_N (N32 (I)) then
            return True;
         elsif K (N32 (I)) > SPARKTLSCrypto.P256.Point.P256_N (N32 (I)) then
            return False;
         end if;
      end loop;
      return False;
   end Scalar_In_Range;

   procedure CB_P256_Keygen
     (Priv  : out FIDO2.Bytes_32;
      Pub_X : out FIDO2.Bytes_32;
      Pub_Y : out FIDO2.Bytes_32;
      OK    : out Boolean)
   is
      use type SPARKTLS.RBG.RBG_Status;
      K       : Bytes_32 := [others => 0];
      Blind   : Byte_Seq (0 .. 39) := [others => 0];
      Pt      : SPARKTLSCrypto.P256.Point.P256_Jacobian;
      Encoded : Byte_Seq (0 .. 64) := [others => 0];
      RBG_OK  : Boolean := False;
   begin
      Priv := [others => 0];
      Pub_X := [others => 0];
      Pub_Y := [others => 0];
      OK := False;

      if not Crypto_Inited or else SPARKTLS.RBG.Status /= SPARKTLS.RBG.Ready then
         return;
      end if;

      for Attempt in 1 .. 16 loop
         SPARKTLS.RBG.Random (K, RBG_OK);
         exit when not RBG_OK or else SPARKTLS.RBG.Status /= SPARKTLS.RBG.Ready;
         if Scalar_In_Range (K) then
            SPARKTLS.RBG.Random (Blind, RBG_OK);
            exit when not RBG_OK or else SPARKTLS.RBG.Status /= SPARKTLS.RBG.Ready;
            SPARKTLSCrypto.P256.Point.P256_Mulgen_Blinded (Pt, K, Blind);
            SPARKTLSCrypto.P256.Point.P256_To_Affine (Pt);
            SPARKTLSCrypto.P256.Point.P256_Encode (Encoded, Pt);
            if Encoded (0) = 16#04# then
               for I in 0 .. 31 loop
                  Priv (FIDO2.Index (I)) := FIDO2.Byte (K (N32 (I)));
                  Pub_X (FIDO2.Index (I)) := FIDO2.Byte (Encoded (N32 (1 + I)));
                  Pub_Y (FIDO2.Index (I)) := FIDO2.Byte (Encoded (N32 (33 + I)));
               end loop;
               OK := True;
            end if;
            exit;
         end if;
      end loop;

      Secrets_Vault.Zeroize (K);
      Secrets_Vault.Zeroize (Blind);
      Secrets_Vault.Zeroize (Encoded);
   end CB_P256_Keygen;

   procedure CB_P256_ECDH
     (Priv     : in  FIDO2.Bytes_32;
      Peer_X   : in  FIDO2.Bytes_32;
      Peer_Y   : in  FIDO2.Bytes_32;
      Shared_X : out FIDO2.Bytes_32;
      OK       : out Boolean)
   is
      use type SPARKTLS.RBG.RBG_Status;
      Peer_Buf : Byte_Seq (0 .. 64) := [0 => 16#04#, others => 0];
      K        : Bytes_32 := [others => 0];
      Blind    : Byte_Seq (0 .. 39) := [others => 0];
      Pt       : SPARKTLSCrypto.P256.Point.P256_Jacobian;
      Valid    : U32 := 0;
      Out_Buf  : Byte_Seq (0 .. 64) := [others => 0];
      RBG_OK   : Boolean := False;
   begin
      Shared_X := [others => 0];
      OK := False;

      if not Crypto_Inited or else SPARKTLS.RBG.Status /= SPARKTLS.RBG.Ready then
         return;
      end if;

      for I in 0 .. 31 loop
         K (N32 (I)) := Byte (Priv (FIDO2.Index (I)));
         Peer_Buf (N32 (1 + I)) := Byte (Peer_X (FIDO2.Index (I)));
         Peer_Buf (N32 (33 + I)) := Byte (Peer_Y (FIDO2.Index (I)));
      end loop;

      if not Scalar_In_Range (K) then
         Secrets_Vault.Zeroize (K);
         return;
      end if;

      SPARKTLSCrypto.P256.Point.P256_Decode (Pt, Peer_Buf, Valid);
      if Valid /= 1 then
         Secrets_Vault.Zeroize (K);
         return;
      end if;

      SPARKTLS.RBG.Random (Blind, RBG_OK);
      if RBG_OK and then SPARKTLS.RBG.Status = SPARKTLS.RBG.Ready then
         SPARKTLSCrypto.P256.Point.P256_Mul_Blinded (Pt, K, Blind);
         SPARKTLSCrypto.P256.Point.P256_To_Affine (Pt);
         SPARKTLSCrypto.P256.Point.P256_Encode (Out_Buf, Pt);
         if Out_Buf (0) = 16#04# then
            for I in 0 .. 31 loop
               Shared_X (FIDO2.Index (I)) := FIDO2.Byte (Out_Buf (N32 (1 + I)));
            end loop;
            OK := True;
         end if;
      end if;

      Secrets_Vault.Zeroize (K);
      Secrets_Vault.Zeroize (Blind);
      Secrets_Vault.Zeroize (Out_Buf);
   end CB_P256_ECDH;

   function Make_Crypto_Ops return FIDO2.CTAP2.Crypto_Ops is
     ((SHA256              => CB_SHA256'Access,
       HMAC_SHA256         => CB_HMAC_SHA256'Access,
       HKDF_SHA256         => CB_HKDF_SHA256'Access,
       AES_256_CBC_Encrypt => CB_AES_256_CBC_Encrypt'Access,
       AES_256_CBC_Decrypt => CB_AES_256_CBC_Decrypt'Access,
       P256_Keygen         => CB_P256_Keygen'Access,
       P256_ECDH           => CB_P256_ECDH'Access,
       Random_Bytes        => CB_Random_Bytes'Access));

   use type FIDO2.CTAPHID.Keepalive_Status;

   procedure On_Keepalive_Log (State : in FIDO2.CTAPHID.Keepalive_Status) is
   begin
      if State = FIDO2.CTAPHID.UP_Needed then
         CuBit.Log.Info ("hwkey/fido2: waiting for physical touch on security key...");
      end if;
   end On_Keepalive_Log;

   function Map_Status (St : FIDO2.Status) return Unsigned_64 is
     (case St is
         when FIDO2.Success => P.FIDO2_OK,
         when FIDO2.CTAP2_PIN_Invalid | FIDO2.CTAP2_PIN_Auth_Invalid => P.FIDO2_Bad_PIN,
         when FIDO2.CTAP2_PIN_Blocked | FIDO2.CTAP2_PIN_Auth_Blocked => P.FIDO2_PIN_Blocked,
         when FIDO2.CTAP2_PIN_Not_Set => P.FIDO2_PIN_Not_Set,
         when FIDO2.CTAP2_No_Credentials => P.FIDO2_No_Credentials,
         when FIDO2.CTAP2_User_Action_Timeout | FIDO2.Timeout | FIDO2.Keepalive_Limit_Exceeded => P.FIDO2_Touch_Timeout,
         when FIDO2.Transport_Failure | FIDO2.Channel_Not_Allocated => P.FIDO2_Transport_Err,
         when others => P.FIDO2_Denied);

   procedure Copy_Str_To_FIDO (Src : String; Dst : out FIDO2.Bytes) is
   begin
      Dst := [others => 0];
      for I in 0 .. Src'Length - 1 loop
         Dst (Dst'First + FIDO2.Index (I)) := FIDO2.Byte (Character'Pos (Src (Src'First + I)));
      end loop;
   end Copy_Str_To_FIDO;

   procedure Open_And_Auth
     (Send          : FIDO2.CTAPHID.Send_Report_Fn;
      Recv          : FIDO2.CTAPHID.Recv_Report_Fn;
      Ops           : FIDO2.CTAP2.Crypto_Ops;
      PIN           : String;
      Permissions   : FIDO2.Byte;
      RP_ID         : String;
      Require_PIN   : Boolean;
      Require_CM    : Boolean;
      Ch            : out FIDO2.CTAPHID.Channel;
      Info          : out FIDO2.CTAP2.Authenticator_Info;
      Token         : out FIDO2.CTAP2.PIN_Token;
      Retries_Left  : out Unsigned_64;
      Status_Code   : out Unsigned_64)
   is
      Nonce     : FIDO2.Bytes_8 := [others => 0];
      R_OK      : Boolean := False;
      St, R_St  : FIDO2.Status := FIDO2.Success;
      Retries   : FIDO2.U32 := 0;
      Pwr_Cycle : Boolean := False;
   begin
      Ch := (Send_Report => Send, Recv_Report => Recv, On_Keepalive => On_Keepalive_Log'Access, others => <>);
      Info := FIDO2.CTAP2.Default_Authenticator_Info;
      Token := FIDO2.CTAP2.Empty_PIN_Token;
      Retries_Left := 0;
      Status_Code := P.FIDO2_OK;

      if PIN'Length < 4 or else PIN'Length > 63 then Status_Code := P.FIDO2_Bad_PIN; return; end if;
      CB_Random_Bytes (Nonce, R_OK);
      if not R_OK then Status_Code := P.FIDO2_Denied; return; end if;
      FIDO2.CTAPHID.Init (Ch, Nonce, St);
      if St = FIDO2.Success then FIDO2.CTAP2.Get_Info (Ch, Info, St); end if;
      if St /= FIDO2.Success then
         CuBit.Log.Warning ("hwkey/fido2: channel/info failed: " & FIDO2.Status'Image (St));
         Status_Code := Map_Status (St); return;
      end if;
      if Require_PIN and then Info.Opt_Client_PIN /= FIDO2.CTAP2.Opt_True then
         Status_Code := P.FIDO2_PIN_Not_Set; return;
      elsif Require_CM and then not FIDO2.CTAP2.Supports_Cred_Mgmt (Info) then
         Status_Code := P.FIDO2_Denied; return;
      end if;

      declare
         Proto     : constant FIDO2.CTAP2.PIN_Protocol := FIDO2.CTAP2.Preferred_PIN_Protocol (Info);
         PIN_Bytes : FIDO2.Bytes (0 .. FIDO2.Index (PIN'Length - 1));
         RP_Bytes  : FIDO2.Bytes (0 .. FIDO2.Index (Natural'Max (1, RP_ID'Length) - 1));
         Empty_RP  : FIDO2.Bytes (1 .. 0);
      begin
         Copy_Str_To_FIDO (PIN, PIN_Bytes);
         if RP_ID'Length > 0 then Copy_Str_To_FIDO (RP_ID, RP_Bytes); end if;
         if Info.Opt_PIN_UV_Auth_Token = FIDO2.CTAP2.Opt_True then
            if RP_ID'Length > 0 then
               FIDO2.CTAP2.Get_PIN_Token_With_Permissions
                 (Ch, Ops, Proto, PIN_Bytes, Permissions, RP_Bytes (0 .. FIDO2.Index (RP_ID'Length - 1)), Token, St);
            else
               FIDO2.CTAP2.Get_PIN_Token_With_Permissions (Ch, Ops, Proto, PIN_Bytes, Permissions, Empty_RP, Token, St);
            end if;
         else
            FIDO2.CTAP2.Get_PIN_Token (Ch, Ops, Proto, PIN_Bytes, Token, St);
         end if;
         FIDO2.Scrub (PIN_Bytes);
         if St = FIDO2.CTAP2_PIN_Invalid then
            FIDO2.CTAP2.Get_PIN_Retries (Ch, Proto, Retries, Pwr_Cycle, R_St);
            if R_St = FIDO2.Success then Retries_Left := Unsigned_64 (Retries); end if;
         end if;
      end;
      if St /= FIDO2.Success then
         CuBit.Log.Warning ("hwkey/fido2: PIN auth failed: " & FIDO2.Status'Image (St));
         FIDO2.CTAP2.Wipe_PIN_Token (Token);
         Status_Code := Map_Status (St);
      end if;
   end Open_And_Auth;

   --  SEC-027.5: Restrict SSH FIDO2 signing strictly to OpenSSH "ssh:*" RPs.
   function Is_SSH_RP (RP : String) return Boolean is
     (RP'Length >= 4 and then RP (RP'First .. RP'First + 3) = "ssh:");

   function Bytes_Equal (A, B : FIDO2.Bytes) return Boolean is
   begin
      if A'Length /= B'Length then
         return False;
      end if;
      for I in 0 .. A'Length - 1 loop
         if A (A'First + FIDO2.Index (I)) /= B (B'First + FIDO2.Index (I)) then
            return False;
         end if;
      end loop;
      return True;
   end Bytes_Equal;

   procedure Decode_DER_ECDSA
     (Sig : FIDO2.Bytes; Sig_Len : Natural;
      R, S : out SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half; OK : out Boolean)
   is
      Pos : Natural := 0;
      Len : Natural;
      R_Start, R_Len, S_Start, S_Len : Natural;
      Total : Natural;
      First : Natural;
   begin
      R := [others => 0]; S := [others => 0]; OK := False;
      if Sig_Len < 8 or else Sig_Len > Natural (Sig'Length) or else Sig (0) /= 16#30# then
         return;
      end if;
      Len := Natural (Sig (1));
      if Len + 2 /= Sig_Len or else Sig (2) /= 16#02# then
         return;
      end if;
      R_Len := Natural (Sig (3));
      if R_Len = 0 or else 4 + R_Len + 2 > Sig_Len then
         return;
      end if;
      R_Start := 4;
      Pos := 4 + R_Len;
      if Sig (FIDO2.Index (Pos)) /= 16#02# then
         return;
      end if;
      S_Len := Natural (Sig (FIDO2.Index (Pos + 1)));
      S_Start := Pos + 2;
      if S_Len = 0 or else S_Start + S_Len /= Sig_Len then
         return;
      end if;
      --  DER positive integer: reject negative (MSB set on first byte) and
      --  non-minimal leading zero padding, then strip at most one 0x00 sign pad.
      if Sig (FIDO2.Index (R_Start)) >= 16#80# then
         return;
      end if;
      First := R_Start;
      if Sig (FIDO2.Index (First)) = 0 and then R_Len > 1 then
         if Sig (FIDO2.Index (First + 1)) < 16#80# then
            return;
         end if;
         First := First + 1;
      end if;
      Total := R_Start + R_Len - First;
      if Total = 0 or else Total > 32 then
         return;
      end if;
      for I in 0 .. Total - 1 loop
         R (N32 (32 - Total + I)) := Byte (Sig (FIDO2.Index (First + I)));
      end loop;
      if Sig (FIDO2.Index (S_Start)) >= 16#80# then
         return;
      end if;
      First := S_Start;
      if Sig (FIDO2.Index (First)) = 0 and then S_Len > 1 then
         if Sig (FIDO2.Index (First + 1)) < 16#80# then
            return;
         end if;
         First := First + 1;
      end if;
      Total := S_Start + S_Len - First;
      if Total = 0 or else Total > 32 then
         return;
      end if;
      for I in 0 .. Total - 1 loop
         S (N32 (32 - Total + I)) := Byte (Sig (FIDO2.Index (First + I)));
      end loop;
      OK := True;
   end Decode_DER_ECDSA;

   procedure Verify_Assertion_Signature
     (Key : FIDO2.COSE_Key; Signed : FIDO2.Bytes;
      Sig : FIDO2.Bytes; Sig_Len : Natural; Verified : out Boolean)
   is
   begin
      Verified := False;
      if Sig_Len = 0 or else Sig_Len > Natural (Sig'Length) then
         return;
      end if;
      if FIDO2.Valid_Ed25519_Key (Key) then
         if Sig_Len /= 64 then
            return;
         end if;
         declare
            SM : Byte_Seq (0 .. N32 (64 + Signed'Length) - 1) := [others => 0];
            M  : Byte_Seq (0 .. N32 (Signed'Length) - 1) := [others => 0];
            PK : SPARKNaCl.Bytes_32 := [others => 0];
            Valid : Boolean := False;
            Msg_Len : SPARKNaCl.I32 := 0;
         begin
            for I in 0 .. 63 loop
               SM (N32 (I)) := Byte (Sig (Sig'First + FIDO2.Index (I)));
            end loop;
            for I in 0 .. Signed'Length - 1 loop
               SM (N32 (64 + I)) := Byte (Signed (Signed'First + FIDO2.Index (I)));
            end loop;
            for I in 0 .. 31 loop
               PK (PK'First + SPARKNaCl.N32 (I)) := Byte (Key.X (FIDO2.Index (I)));
            end loop;
            SPARKTLSCrypto.Ed25519.Open (M, Valid, Msg_Len, SM, PK);
            Verified := Valid and then Msg_Len = SPARKNaCl.I32 (Signed'Length);
         end;
      elsif FIDO2.Valid_P256_Key (Key) then
         if Sig_Len < 8 then
            return;
         end if;
         declare
            R, S : SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half := [others => 0];
            Qx, Qy : SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half := [others => 0];
            Digest : FIDO2.Bytes_32 := [others => 0];
            Hash : SPARKNaCl.Bytes_32 := [others => 0];
            OK, Hash_OK : Boolean := False;
         begin
            Decode_DER_ECDSA (Sig, Sig_Len, R, S, OK);
            if not OK then
               return;
            end if;
            CB_SHA256 (Signed, Digest, Hash_OK);
            if not Hash_OK then
               return;
            end if;
            for I in 0 .. 31 loop
               Hash (Hash'First + SPARKNaCl.N32 (I)) := Byte (Digest (FIDO2.Index (I)));
               Qx (Qx'First + SPARKNaCl.N32 (I)) := Byte (Key.X (FIDO2.Index (I)));
               Qy (Qy'First + SPARKNaCl.N32 (I)) := Byte (Key.Y (FIDO2.Index (I)));
            end loop;
            Verified := SPARKTLSCrypto.P256.ECDSA.Verify (Hash, Qx, Qy, R, S);
         end;
      end if;
   end Verify_Assertion_Signature;

   procedure Enroll_Unlock_Credential
     (Send         : FIDO2.CTAPHID.Send_Report_Fn;
      Recv         : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN          : String;
      Credential   : out Unlock_Credential;
      Fingerprint  : out P.Byte_32;
      Retries_Left : out Unsigned_64;
      Status_Code  : out Unsigned_64)
   is
      Ops         : constant FIDO2.CTAP2.Crypto_Ops := Make_Crypto_Ops;
      Ch          : FIDO2.CTAPHID.Channel;
      Info        : FIDO2.CTAP2.Authenticator_Info;
      Token       : FIDO2.CTAP2.PIN_Token;
      St          : FIDO2.Status;
      Use_Preview : Boolean;
      RP          : FIDO2.CTAP2.RP_Entry;
      Cred        : FIDO2.CTAP2.Credential_Entry;
      Found_RP    : Boolean := False;
      RP_Hash     : FIDO2.Bytes_32 := [others => 0];
      Digest      : FIDO2.Bytes_32 := [others => 0];
      OK          : Boolean := False;
   begin
      Credential := (others => <>);
      Fingerprint := [others => 0];
      Open_And_Auth
        (Send, Recv, Ops, PIN, FIDO2.CTAP2.Perm_CM, "",
         Require_PIN => True, Require_CM => True,
         Ch => Ch, Info => Info, Token => Token,
         Retries_Left => Retries_Left, Status_Code => Status_Code);
      if Status_Code /= P.FIDO2_OK then
         return;
      end if;
      Use_Preview := FIDO2.CTAP2.Use_Cred_Mgmt_Preview (Info);
      FIDO2.CTAP2.Enumerate_RPs_Begin (Ch, Ops, Token, Use_Preview, RP, St);
      if St = FIDO2.Success then
         for RP_Idx in 1 .. Natural'Min (Natural (RP.Total_RPs), 64) loop
            if RP_Idx > 1 then
               FIDO2.CTAP2.Enumerate_RPs_Next (Ch, Use_Preview, RP, St);
               exit when St /= FIDO2.Success;
            end if;
            if RP.RP_ID_Len = 8 then
               declare
                  Match : Boolean := True;
               begin
                  for I in 0 .. 7 loop
                     if RP.RP_ID (FIDO2.Index (I)) /=
                       FIDO2.Byte (Character'Pos (RP_Name (I + 1)))
                     then
                        Match := False;
                     end if;
                  end loop;
                  if Match then
                     Found_RP := True;
                     RP_Hash := RP.RP_ID_Hash;
                     exit;
                  end if;
               end;
            end if;
         end loop;
      end if;
      if Found_RP then
         FIDO2.CTAP2.Enumerate_Credentials_Begin
           (Ch, Ops, Token, Use_Preview, RP_Hash, Cred, St);
         if St = FIDO2.Success then
            for C_Idx in 1 .. Natural'Min (Natural (Cred.Total_Credentials), 32) loop
               if C_Idx > 1 then
                  FIDO2.CTAP2.Enumerate_Credentials_Next (Ch, Use_Preview, Cred, St);
                  exit when St /= FIDO2.Success;
               end if;
               if (FIDO2.Valid_Ed25519_Key (Cred.Public_Key)
                   or else FIDO2.Valid_P256_Key (Cred.Public_Key))
                 and then Cred.Cred_ID_Len in 1 .. P.Max_FIDO2_Cred_ID
               then
                  Credential.Cred_ID_Len := Natural (Cred.Cred_ID_Len);
                  for I in 0 .. Credential.Cred_ID_Len - 1 loop
                     Credential.Cred_ID (I) := Unsigned_8 (Cred.Cred_ID (FIDO2.Index (I)));
                  end loop;
                  Credential.Public_Key := Cred.Public_Key;
                  Credential.Sign_Count := 0;
                  exit;
               end if;
            end loop;
         end if;
      end if;
      FIDO2.CTAP2.Wipe_PIN_Token (Token);
      if Credential.Cred_ID_Len = 0 then
         Status_Code := P.FIDO2_No_Credentials;
         return;
      end if;
      declare
         Data : FIDO2.Bytes (0 .. FIDO2.Index (Credential.Cred_ID_Len - 1));
      begin
         for I in 0 .. Credential.Cred_ID_Len - 1 loop
            Data (FIDO2.Index (I)) := FIDO2.Byte (Credential.Cred_ID (I));
         end loop;
         CB_SHA256 (Data, Digest, OK);
      end;
      if OK then
         for I in 0 .. 31 loop
            Fingerprint (I) := Unsigned_8 (Digest (FIDO2.Index (I)));
         end loop;
      end if;
      Status_Code := P.FIDO2_OK;
   end Enroll_Unlock_Credential;

   procedure Verify_PIN_Unlock
     (Send           : FIDO2.CTAPHID.Send_Report_Fn;
      Recv           : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN            : String;
      Credential     : Unlock_Credential;
      New_Sign_Count : out Unsigned_32;
      Retries_Left   : out Unsigned_64;
      Status_Code    : out Unsigned_64)
   is
      Ops      : constant FIDO2.CTAP2.Crypto_Ops := Make_Crypto_Ops;
      Ch       : FIDO2.CTAPHID.Channel;
      Info     : FIDO2.CTAP2.Authenticator_Info;
      Token    : FIDO2.CTAP2.PIN_Token;
      Params   : FIDO2.CTAP2.Get_Assertion_Params;
      Resp     : FIDO2.CTAP2.Get_Assertion_Response;
      St       : FIDO2.Status;
      Challenge : FIDO2.Bytes_32 := [others => 0];
      RP_Data  : FIDO2.Bytes (0 .. 7) := [others => 0];
      RP_Hash  : FIDO2.Bytes_32 := [others => 0];
      Signed   : FIDO2.Bytes (0 .. 68) := [others => 0];
      Rand_OK  : Boolean := False;
      RP_OK    : Boolean := False;
      Sig_OK   : Boolean := False;
   begin
      New_Sign_Count := 0;
      Retries_Left := 0;
      Status_Code := P.FIDO2_Denied;
      if Credential.Cred_ID_Len not in 1 .. P.Max_FIDO2_Cred_ID then
         Status_Code := P.FIDO2_No_Credentials;
         return;
      end if;
      Open_And_Auth
        (Send, Recv, Ops, PIN, FIDO2.CTAP2.Perm_GA, "cubit-os",
         Require_PIN => True, Require_CM => False,
         Ch => Ch, Info => Info, Token => Token,
         Retries_Left => Retries_Left, Status_Code => Status_Code);
      if Status_Code /= P.FIDO2_OK then
         return;
      end if;
      CB_Random_Bytes (Challenge, Rand_OK);
      if not Rand_OK then
         FIDO2.CTAP2.Wipe_PIN_Token (Token);
         Status_Code := P.FIDO2_Denied;
         return;
      end if;
      for I in 0 .. 7 loop
         RP_Data (FIDO2.Index (I)) := FIDO2.Byte (Character'Pos (RP_Name (I + 1)));
      end loop;
      CB_SHA256 (RP_Data, RP_Hash, RP_OK);
      if not RP_OK then
         FIDO2.CTAP2.Wipe_PIN_Token (Token);
         Status_Code := P.FIDO2_Denied;
         return;
      end if;
      Copy_Str_To_FIDO ("cubit-os", Params.RP_ID);
      Params.RP_ID_Len := 8;
      Params.Client_Data_Hash := Challenge;
      Params.Has_Allow_Cred := True;
      Params.Allow_Cred_ID_Len := FIDO2.Index (Credential.Cred_ID_Len);
      for I in 0 .. Credential.Cred_ID_Len - 1 loop
         Params.Allow_Cred_ID (FIDO2.Index (I)) := FIDO2.Byte (Credential.Cred_ID (I));
      end loop;
      Params.User_Presence := True;
      Params.User_Verification := False;
      FIDO2.CTAP2.Get_Assertion (Ch, Ops, Params, Token, Resp, St);
      FIDO2.CTAP2.Wipe_PIN_Token (Token);
      if St /= FIDO2.Success then
         FIDO2.CTAP2.Wipe_Assertion_Secrets (Resp);
         Status_Code := Map_Status (St);
         return;
      end if;
      if Resp.Signature_Len = 0
        or else (Unsigned_8 (Resp.Auth.Flags.Raw) and 16#05#) /= 16#05#
        or else Resp.Auth.Has_Attested or else Resp.Auth.Has_Ext
        or else ((Resp.Auth.Sign_Count > 0 or else Credential.Sign_Count > 0)
                 and then Resp.Auth.Sign_Count <= Credential.Sign_Count)
        or else not Bytes_Equal (Resp.Auth.RP_ID_Hash, RP_Hash)
      then
         FIDO2.CTAP2.Wipe_Assertion_Secrets (Resp);
         Status_Code := P.FIDO2_Denied;
         return;
      end if;
      if Resp.Has_Cred_ID then
         if Resp.Cred_ID_Len /= FIDO2.Index (Credential.Cred_ID_Len) then
            FIDO2.CTAP2.Wipe_Assertion_Secrets (Resp);
            Status_Code := P.FIDO2_Denied;
            return;
         end if;
         for I in 0 .. Credential.Cred_ID_Len - 1 loop
            if Resp.Cred_ID (FIDO2.Index (I)) /= FIDO2.Byte (Credential.Cred_ID (I)) then
               FIDO2.CTAP2.Wipe_Assertion_Secrets (Resp);
               Status_Code := P.FIDO2_Denied;
               return;
            end if;
         end loop;
      end if;
      for I in 0 .. 31 loop
         Signed (FIDO2.Index (I)) := Resp.Auth.RP_ID_Hash (FIDO2.Index (I));
      end loop;
      Signed (32) := Resp.Auth.Flags.Raw;
      Signed (33) := FIDO2.Byte (Shift_Right (Resp.Auth.Sign_Count, 24) and 16#FF#);
      Signed (34) := FIDO2.Byte (Shift_Right (Resp.Auth.Sign_Count, 16) and 16#FF#);
      Signed (35) := FIDO2.Byte (Shift_Right (Resp.Auth.Sign_Count, 8) and 16#FF#);
      Signed (36) := FIDO2.Byte (Resp.Auth.Sign_Count and 16#FF#);
      for I in 0 .. 31 loop
         Signed (FIDO2.Index (37 + I)) := Challenge (FIDO2.Index (I));
      end loop;
      Verify_Assertion_Signature
        (Credential.Public_Key, Signed, Resp.Signature,
         Natural (Resp.Signature_Len), Sig_OK);
      FIDO2.CTAP2.Wipe_Assertion_Secrets (Resp);
      if not Sig_OK then
         Status_Code := P.FIDO2_Denied;
         return;
      end if;
      New_Sign_Count := Unsigned_32 (Resp.Auth.Sign_Count);
      Status_Code := P.FIDO2_OK;
   end Verify_PIN_Unlock;

   procedure List_SSH_Keys
     (Send         : FIDO2.CTAPHID.Send_Report_Fn;
      Recv         : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN          : String;
      Keys_Out     : out P.SSH_Key_Wire_List;
      Key_Count    : out Natural;
      Retries_Left : out Unsigned_64;
      Status_Code  : out Unsigned_64)
   is
      type Matched_RP is record
         RP_ID      : String (1 .. P.Max_FIDO2_RP_Len) := [others => ' '];
         RP_Len     : Natural range 0 .. P.Max_FIDO2_RP_Len := 0;
         RP_ID_Hash : FIDO2.Bytes_32 := [others => 0];
      end record;
      Max_Matched : constant := 8;
      Matched     : array (1 .. Max_Matched) of Matched_RP;
      Match_Count : Natural range 0 .. Max_Matched := 0;
      Ops         : constant FIDO2.CTAP2.Crypto_Ops := Make_Crypto_Ops;
      Ch          : FIDO2.CTAPHID.Channel;
      Info        : FIDO2.CTAP2.Authenticator_Info;
      Token       : FIDO2.CTAP2.PIN_Token;
      St          : FIDO2.Status;
      Use_Preview : Boolean;
      RP          : FIDO2.CTAP2.RP_Entry;
   begin
      Keys_Out := [others => <>]; Key_Count := 0;
      Open_And_Auth
        (Send, Recv, Ops, PIN, FIDO2.CTAP2.Perm_CM, "",
         Require_PIN => False, Require_CM => True,
         Ch => Ch, Info => Info, Token => Token,
         Retries_Left => Retries_Left, Status_Code => Status_Code);
      if Status_Code /= P.FIDO2_OK then return; end if;

      Use_Preview := FIDO2.CTAP2.Use_Cred_Mgmt_Preview (Info);
      FIDO2.CTAP2.Enumerate_RPs_Begin (Ch, Ops, Token, Use_Preview, RP, St);
      if St /= FIDO2.Success then
         FIDO2.CTAP2.Wipe_PIN_Token (Token); Status_Code := Map_Status (St); return;
      end if;

      for RP_Idx in 1 .. Natural'Min (Natural (RP.Total_RPs), 64) loop
         if RP_Idx > 1 then
            FIDO2.CTAP2.Enumerate_RPs_Next (Ch, Use_Preview, RP, St);
            exit when St /= FIDO2.Success;
         end if;
         declare
            L   : constant Natural := Natural'Min (Natural (RP.RP_ID_Len), P.Max_FIDO2_RP_Len);
            Txt : String (1 .. L);
         begin
            for I in 1 .. L loop Txt (I) := Character'Val (Natural (RP.RP_ID (FIDO2.Index (I - 1)))); end loop;
            if Is_SSH_RP (Txt) and then Match_Count < Max_Matched then
               Match_Count := Match_Count + 1;
               Matched (Match_Count).RP_ID := [others => ' '];
               Matched (Match_Count).RP_ID (1 .. L) := Txt;
               Matched (Match_Count).RP_Len := L;
               Matched (Match_Count).RP_ID_Hash := RP.RP_ID_Hash;
            end if;
         end;
      end loop;

      for M_Idx in 1 .. Match_Count loop
         declare
            Cred    : FIDO2.CTAP2.Credential_Entry;
            RL      : constant Natural := Matched (M_Idx).RP_Len;
            RP_Name : constant String := Matched (M_Idx).RP_ID (1 .. RL);
         begin
            FIDO2.CTAP2.Enumerate_Credentials_Begin
              (Ch, Ops, Token, Use_Preview, Matched (M_Idx).RP_ID_Hash, Cred, St);
            if St = FIDO2.Success then
               for C_Idx in 1 .. Natural'Min (Natural (Cred.Total_Credentials), 32) loop
                  if C_Idx > 1 then
                     FIDO2.CTAP2.Enumerate_Credentials_Next (Ch, Use_Preview, Cred, St);
                     exit when St /= FIDO2.Success;
                  end if;
                  if FIDO2.Valid_Ed25519_Key (Cred.Public_Key) and then Key_Count < P.Max_FIDO2_SSH_Keys then
                     Key_Count := Key_Count + 1;
                     declare
                        E     : P.SSH_Key_Wire_Entry renames Keys_Out (Key_Count);
                        U_Len : constant Natural := Natural'Min (Natural (Cred.User.Name_Len), P.Max_FIDO2_User_Len);
                        C_Len : constant Natural := Natural'Min (Natural (Cred.Cred_ID_Len), P.Max_FIDO2_Cred_ID);
                     begin
                        E.User_Len := Unsigned_16 (U_Len); E.User_Name := [others => ' '];
                        for I in 0 .. U_Len - 1 loop E.User_Name (I + 1) := Character'Val (Natural (Cred.User.Name (FIDO2.Index (I)))); end loop;
                        E.RP_Len := Unsigned_16 (RL); E.RP_ID := [others => ' ']; E.RP_ID (1 .. RL) := RP_Name;
                        E.Cred_ID_Len := Unsigned_16 (C_Len);
                        for I in 0 .. C_Len - 1 loop E.Cred_ID (I) := Unsigned_8 (Cred.Cred_ID (FIDO2.Index (I))); end loop;
                        for I in 0 .. 31 loop E.Pub_Key (I) := Unsigned_8 (Cred.Public_Key.X (FIDO2.Index (I))); end loop;
                     end;
                  end if;
               end loop;
            end if;
         end;
      end loop;

      FIDO2.CTAP2.Wipe_PIN_Token (Token);
      Status_Code := (if Key_Count > 0 then P.FIDO2_OK else P.FIDO2_No_Credentials);
   end List_SSH_Keys;

   procedure Sign_SSH
     (Send         : FIDO2.CTAPHID.Send_Report_Fn;
      Recv         : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN          : String;
      RP_ID        : String;
      Challenge    : P.Byte_32;
      Cred_ID      : P.Byte_256;
      Cred_ID_Len  : Natural;
      Sig_Out      : out P.Byte_64;
      Flags_Out    : out Unsigned_8;
      Counter_Out  : out Unsigned_32;
      Retries_Left : out Unsigned_64;
      Status_Code  : out Unsigned_64)
   is
      Ops    : constant FIDO2.CTAP2.Crypto_Ops := Make_Crypto_Ops;
      Ch     : FIDO2.CTAPHID.Channel;
      Info   : FIDO2.CTAP2.Authenticator_Info;
      Token  : FIDO2.CTAP2.PIN_Token;
      Params : FIDO2.CTAP2.Get_Assertion_Params;
      Resp   : FIDO2.CTAP2.Get_Assertion_Response;
      St     : FIDO2.Status;
   begin
      Sig_Out := [others => 0]; Flags_Out := 0; Counter_Out := 0; Retries_Left := 0;
      if not Is_SSH_RP (RP_ID) or else RP_ID'Length > P.Max_FIDO2_RP_Len then
         Status_Code := P.FIDO2_Denied; return;
      end if;
      Open_And_Auth
        (Send, Recv, Ops, PIN, FIDO2.CTAP2.Perm_GA, RP_ID,
         Require_PIN => False, Require_CM => False,
         Ch => Ch, Info => Info, Token => Token,
         Retries_Left => Retries_Left, Status_Code => Status_Code);
      if Status_Code /= P.FIDO2_OK then return; end if;

      Copy_Str_To_FIDO (RP_ID, Params.RP_ID);
      Params.RP_ID_Len := FIDO2.Index (RP_ID'Length);
      for I in 0 .. 31 loop Params.Client_Data_Hash (FIDO2.Index (I)) := FIDO2.Byte (Challenge (I)); end loop;
      Params.Has_Allow_Cred := Cred_ID_Len in 1 .. P.Max_FIDO2_Cred_ID;
      if Params.Has_Allow_Cred then
         Params.Allow_Cred_ID_Len := FIDO2.Index (Cred_ID_Len);
         for I in 0 .. Cred_ID_Len - 1 loop Params.Allow_Cred_ID (FIDO2.Index (I)) := FIDO2.Byte (Cred_ID (I)); end loop;
      end if;
      Params.User_Presence := True;
      Params.User_Verification := False; --  Already verified via PIN_Token

      FIDO2.CTAP2.Get_Assertion (Ch, Ops, Params, Token, Resp, St);
      FIDO2.CTAP2.Wipe_PIN_Token (Token);
      FIDO2.CTAP2.Wipe_Assertion_Secrets (Resp);

      if St /= FIDO2.Success then
         CuBit.Log.Warning ("hwkey/fido2: Sign_SSH Get_Assertion failed: " & FIDO2.Status'Image (St));
         Status_Code := Map_Status (St); return;
      elsif Resp.Signature_Len /= 64 or else (Unsigned_8 (Resp.Auth.Flags.Raw) and 16#05#) /= 16#05# then
         --  SEC-027.5: Require BOTH User Presence (bit 0) and User Verification (bit 2).
         Status_Code := P.FIDO2_Denied; return;
      end if;
      for I in 0 .. 63 loop Sig_Out (I) := Unsigned_8 (Resp.Signature (FIDO2.Index (I))); end loop;
      Flags_Out := Unsigned_8 (Resp.Auth.Flags.Raw);
      Counter_Out := Unsigned_32 (Resp.Auth.Sign_Count);
      Status_Code := P.FIDO2_OK;
   end Sign_SSH;

   Vault_RP_ID : constant String := "cubit-vault";

   procedure Make_Vault_HMAC_Credential
     (Send         : FIDO2.CTAPHID.Send_Report_Fn;
      Recv         : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN          : String;
      Salt         : P.Byte_32;
      Cred_ID      : out P.Byte_256;
      Cred_ID_Len  : out Natural;
      HMAC_Out     : out P.Byte_32;
      Retries_Left : out Unsigned_64;
      Status_Code  : out Unsigned_64)
   is
      Ops       : constant FIDO2.CTAP2.Crypto_Ops := Make_Crypto_Ops;
      Ch        : FIDO2.CTAPHID.Channel;
      Info      : FIDO2.CTAP2.Authenticator_Info;
      Token     : FIDO2.CTAP2.PIN_Token;
      MC_Params : FIDO2.CTAP2.Make_Credential_Params;
      MC_Resp   : FIDO2.CTAP2.Make_Credential_Response;
      St        : FIDO2.Status;
      Rnd_OK    : Boolean := False;
      Rand_32   : Byte_Seq (0 .. 31) := [others => 0];
   begin
      Cred_ID     := [others => 0];
      Cred_ID_Len := 0;
      HMAC_Out    := [others => 0];
      Retries_Left := 0;

      Open_And_Auth
        (Send, Recv, Ops, PIN,
         FIDO2.CTAP2.Perm_MC or FIDO2.CTAP2.Perm_GA, Vault_RP_ID,
         Require_PIN => True, Require_CM => False,
         Ch => Ch, Info => Info, Token => Token,
         Retries_Left => Retries_Left, Status_Code => Status_Code);
      if Status_Code /= P.FIDO2_OK then
         return;
      end if;
      if not Info.Ext_HMAC_Secret then
         FIDO2.CTAP2.Wipe_PIN_Token (Token);
         Status_Code := P.FIDO2_Denied;
         return;
      end if;

      SPARKTLS.RBG.Random (Rand_32, Rnd_OK);
      if not Rnd_OK then
         FIDO2.CTAP2.Wipe_PIN_Token (Token);
         Status_Code := P.FIDO2_Transport_Err;
         return;
      end if;

      for I in 0 .. 31 loop
         MC_Params.Client_Data_Hash (FIDO2.Index (I)) := FIDO2.Byte (Rand_32 (N32 (I)));
         MC_Params.User_ID (FIDO2.Index (I)) := FIDO2.Byte (Rand_32 (N32 (31 - I)));
      end loop;
      Copy_Str_To_FIDO (Vault_RP_ID, MC_Params.RP_ID);
      MC_Params.RP_ID_Len := FIDO2.Index (Vault_RP_ID'Length);
      Copy_Str_To_FIDO ("CuBit Vault", MC_Params.RP_Name);
      MC_Params.RP_Name_Len := 11;
      MC_Params.User_ID_Len := 32;
      Copy_Str_To_FIDO ("vault", MC_Params.User_Name);
      MC_Params.User_Name_Len := 5;
      Copy_Str_To_FIDO ("CuBit Safe Deposit Box", MC_Params.User_Display_Name);
      MC_Params.User_Display_Len := 22;
      MC_Params.Resident_Key := False;
      MC_Params.User_Verification := False;
      MC_Params.Enable_HMAC_Secret := True;

      FIDO2.CTAP2.Make_Credential (Ch, Ops, MC_Params, Token, MC_Resp, St);
      FIDO2.CTAP2.Wipe_PIN_Token (Token);
      if St /= FIDO2.Success or else not MC_Resp.Valid or else not MC_Resp.HMAC_Secret_Enabled
        or else MC_Resp.Auth.Cred_ID_Len not in 1 .. FIDO2.Index (P.Max_FIDO2_Cred_ID)
      then
         Status_Code := (if St /= FIDO2.Success then Map_Status (St) else P.FIDO2_Denied);
         return;
      end if;

      Cred_ID_Len := Natural (MC_Resp.Auth.Cred_ID_Len);
      for I in 0 .. Cred_ID_Len - 1 loop
         Cred_ID (I) := Unsigned_8 (MC_Resp.Auth.Cred_ID (FIDO2.Index (I)));
      end loop;

      --  Derive the initial 32-byte hmac-secret KEK material for Salt immediately.
      Derive_HMAC_Secret
        (Send, Recv, PIN, Cred_ID, Cred_ID_Len, Salt, HMAC_Out, Retries_Left, Status_Code);
      if Status_Code /= P.FIDO2_OK then
         Cred_ID := [others => 0];
         Cred_ID_Len := 0;
         HMAC_Out := [others => 0];
      end if;
   end Make_Vault_HMAC_Credential;

   procedure Derive_HMAC_Secret
     (Send         : FIDO2.CTAPHID.Send_Report_Fn;
      Recv         : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN          : String;
      Cred_ID      : P.Byte_256;
      Cred_ID_Len  : Natural;
      Salt         : P.Byte_32;
      HMAC_Out     : out P.Byte_32;
      Retries_Left : out Unsigned_64;
      Status_Code  : out Unsigned_64)
   is
      Ops    : constant FIDO2.CTAP2.Crypto_Ops := Make_Crypto_Ops;
      Ch     : FIDO2.CTAPHID.Channel;
      Info   : FIDO2.CTAP2.Authenticator_Info;
      Token  : FIDO2.CTAP2.PIN_Token;
      Params : FIDO2.CTAP2.Get_Assertion_Params;
      Resp   : FIDO2.CTAP2.Get_Assertion_Response;
      St     : FIDO2.Status;
      Rnd_OK : Boolean := False;
      Rand_32 : Byte_Seq (0 .. 31) := [others => 0];
   begin
      HMAC_Out := [others => 0];
      Retries_Left := 0;
      if Cred_ID_Len not in 1 .. P.Max_FIDO2_Cred_ID then
         Status_Code := P.FIDO2_Denied;
         return;
      end if;

      Open_And_Auth
        (Send, Recv, Ops, PIN, FIDO2.CTAP2.Perm_GA, Vault_RP_ID,
         Require_PIN => True, Require_CM => False,
         Ch => Ch, Info => Info, Token => Token,
         Retries_Left => Retries_Left, Status_Code => Status_Code);
      if Status_Code /= P.FIDO2_OK then
         return;
      end if;
      if not Info.Ext_HMAC_Secret then
         FIDO2.CTAP2.Wipe_PIN_Token (Token);
         Status_Code := P.FIDO2_Denied;
         return;
      end if;

      SPARKTLS.RBG.Random (Rand_32, Rnd_OK);
      if not Rnd_OK then
         FIDO2.CTAP2.Wipe_PIN_Token (Token);
         Status_Code := P.FIDO2_Transport_Err;
         return;
      end if;

      Copy_Str_To_FIDO (Vault_RP_ID, Params.RP_ID);
      Params.RP_ID_Len := FIDO2.Index (Vault_RP_ID'Length);
      for I in 0 .. 31 loop
         Params.Client_Data_Hash (FIDO2.Index (I)) := FIDO2.Byte (Rand_32 (N32 (I)));
         Params.HMAC_Secret.Salt1 (FIDO2.Index (I)) := FIDO2.Byte (Salt (I));
      end loop;
      Params.Has_Allow_Cred := True;
      Params.Allow_Cred_ID_Len := FIDO2.Index (Cred_ID_Len);
      for I in 0 .. Cred_ID_Len - 1 loop
         Params.Allow_Cred_ID (FIDO2.Index (I)) := FIDO2.Byte (Cred_ID (I));
      end loop;
      Params.User_Presence := True;
      Params.User_Verification := False;
      Params.HMAC_Secret.Enabled := True;
      Params.HMAC_Secret.Proto := Token.Protocol;
      Params.HMAC_Secret.Has_Salt2 := False;

      FIDO2.CTAP2.Get_Assertion (Ch, Ops, Params, Token, Resp, St);
      FIDO2.CTAP2.Wipe_PIN_Token (Token);
      if St = FIDO2.Success and then Resp.Valid and then Resp.Has_HMAC_Secret
        and then (Unsigned_8 (Resp.Auth.Flags.Raw) and 16#05#) = 16#05#
      then
         for I in 0 .. 31 loop
            HMAC_Out (I) := Unsigned_8 (Resp.HMAC_Output1 (FIDO2.Index (I)));
         end loop;
         Status_Code := P.FIDO2_OK;
      else
         Status_Code := (if St /= FIDO2.Success then Map_Status (St) else P.FIDO2_Denied);
      end if;
      FIDO2.CTAP2.Wipe_Assertion_Secrets (Resp);
   end Derive_HMAC_Secret;

end HWKey_FIDO2;
