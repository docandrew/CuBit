------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKTLS.RBG;
with SPARKTLSCrypto.Hashing.SHA256;
with SPARKTLSCrypto.Hashing.SHA384;
with SPARKTLSCrypto.P256.Point;
with SPARKTLSCrypto.P256.ECDSA;
with SPARKTLSCrypto.P384.Point;
with SPARKTLSCrypto.P384.ECDSA;
with SPARKTLSCrypto.Ed25519;

package body SSH_KEX is

   package SHA256 renames SPARKTLSCrypto.Hashing.SHA256;
   package SHA384 renames SPARKTLSCrypto.Hashing.SHA384;
   use type SPARKTLS.RBG.RBG_Status;

   function Slice_Equals (Buf : Byte_Seq; First, Len : N32; Text : String) return Boolean is
   begin
      if Len /= N32 (Text'Length) or else First + Len > Buf'Length then
         return False;
      end if;
      for K in N32 range 0 .. Len - 1 loop
         if Buf (First + K) /= Byte (Character'Pos (Text (Text'First + Natural (K)))) then
            return False;
         end if;
      end loop;
      return True;
   end Slice_Equals;

   --  Decode an SSH mpint slice into a fixed-width big-endian unsigned array
   --  (stripping optional leading 0x00 sign pad, left-zero-padding to Target'Length).
   function Decode_Fixed_MPInt (Src : Byte_Seq; Target : out Byte_Seq) return Boolean is
      First : N32 := Src'First;
      Len   : N32 := Src'Length;
   begin
      Target := [others => 0];
      while Len > 0 and then Src (First) = 0 loop
         First := First + 1;
         Len := Len - 1;
      end loop;
      if Len = 0 or else Len > Target'Length then
         return False;
      end if;
      declare
         Pad : constant N32 := Target'Length - Len;
      begin
         for I in N32 range 0 .. Len - 1 loop
            Target (Target'First + Pad + I) := Src (First + I);
         end loop;
      end;
      return True;
   end Decode_Fixed_MPInt;

   procedure Sanitize (State : in out Ephemeral_State) is
   begin
      State.P384_SK := [others => 0];
      State.P256_SK := [others => 0];
      State.MLKEM_Pair.DK := [others => 0];
      State.MLKEM_Pair.EK := [others => 0];
      State.Client_Pub := [others => 0];
      State.Client_Len := 0;
      State.Algo := KEX_None;
   end Sanitize;

   procedure Sanitize (Keys : in out Session_Keys) is
   begin
      Keys.Exchange_Hash := [others => 0];
      Keys.Key_C2S := [others => 0];
      Keys.Key_S2C := [others => 0];
      Keys.IV_C2S := [others => 0];
      Keys.IV_S2C := [others => 0];
   end Sanitize;

   procedure Host_Key_Fingerprint (Host_Key_Blob : Byte_Seq; Digest : out Bytes_32) is
   begin
      SHA256.Hash (Digest, Host_Key_Blob);
   end Host_Key_Fingerprint;

   procedure Start_KEX
     (Algo        : in  KEX_Algo;
      State       : out Ephemeral_State;
      Init_Out    : out Byte_Seq;
      Init_Len    : out N32;
      OK          : out Boolean)
   is
      W : Writer;
      RBG_OK : Boolean := False;
   begin
      State := (others => <>);
      Init_Out := [others => 0];
      Init_Len := 0;
      OK := False;

      if SPARKTLS.RBG.Status /= SPARKTLS.RBG.Ready then
         return;
      end if;

      State.Algo := Algo;
      case Algo is
         when KEX_None =>
            return;

         when KEX_ECDH_P384_SHA384 =>
            SPARKTLS.RBG.Random (State.P384_SK, RBG_OK);
            if not RBG_OK then return; end if;
            --  Ensure scalar < group order (clear top byte's high bit conservatively)
            State.P384_SK (0) := State.P384_SK (0) and 16#7F#;
            if (for all B of State.P384_SK => B = 0) then
               State.P384_SK (47) := 1;
            end if;
            declare
               PK : Byte_Seq (0 .. 96);
            begin
               SPARKTLSCrypto.P384.Point.P384_Mulgen (PK, State.P384_SK);
               State.Client_Pub (0 .. 96) := PK;
               State.Client_Len := 97;
            end;

         when KEX_ECDH_P256_SHA256 =>
            declare
               Blind : Byte_Seq (0 .. 39);
               Jac   : SPARKTLSCrypto.P256.Point.P256_Jacobian;
               PK    : Byte_Seq (0 .. 64);
            begin
               SPARKTLS.RBG.Random (State.P256_SK, RBG_OK);
               if not RBG_OK then return; end if;
               State.P256_SK (0) := State.P256_SK (0) and 16#7F#;
               if (for all B of State.P256_SK => B = 0) then
                  State.P256_SK (31) := 1;
               end if;
               SPARKTLS.RBG.Random (Blind, RBG_OK);
               if not RBG_OK then return; end if;
               SPARKTLSCrypto.P256.Point.P256_Mulgen_Blinded (Jac, State.P256_SK, Blind);
               SPARKTLSCrypto.P256.Point.P256_To_Affine (Jac);
               SPARKTLSCrypto.P256.Point.P256_Encode (PK, Jac);
               State.Client_Pub (0 .. 64) := PK;
               State.Client_Len := 65;
               Blind := [others => 0];
            end;

         when KEX_MLKEM768_P256_SHA256 =>
            declare
               Rand_D, Rand_Z : Bytes_32;
               ML_D, ML_Z     : MLKEM.Bytes_32;
               Blind          : Byte_Seq (0 .. 39);
               Jac            : SPARKTLSCrypto.P256.Point.P256_Jacobian;
               PK             : Byte_Seq (0 .. 64);
            begin
               SPARKTLS.RBG.Random (Rand_D, RBG_OK);
               if not RBG_OK then return; end if;
               SPARKTLS.RBG.Random (Rand_Z, RBG_OK);
               if not RBG_OK then Rand_D := [others => 0]; return; end if;
               for I in ML_D'Range loop
                  ML_D (I) := MLKEM.Byte (Rand_D (N32 (I)));
                  ML_Z (I) := MLKEM.Byte (Rand_Z (N32 (I)));
               end loop;
               MLKEM.ML_KEM_768.MLKEM_KeyGen (ML_D, ML_Z, State.MLKEM_Pair);
               Rand_D := [others => 0];
               Rand_Z := [others => 0];
               ML_D := [others => 0];
               ML_Z := [others => 0];

               SPARKTLS.RBG.Random (State.P256_SK, RBG_OK);
               if not RBG_OK then return; end if;
               State.P256_SK (0) := State.P256_SK (0) and 16#7F#;
               if (for all B of State.P256_SK => B = 0) then
                  State.P256_SK (31) := 1;
               end if;
               SPARKTLS.RBG.Random (Blind, RBG_OK);
               if not RBG_OK then return; end if;
               SPARKTLSCrypto.P256.Point.P256_Mulgen_Blinded (Jac, State.P256_SK, Blind);
               SPARKTLSCrypto.P256.Point.P256_To_Affine (Jac);
               SPARKTLSCrypto.P256.Point.P256_Encode (PK, Jac);
               Blind := [others => 0];

               --  Hybrid client init = ML-KEM-768 EK (1184) || P-256 Q_C (65)
               for I in State.MLKEM_Pair.EK'Range loop
                  State.Client_Pub (N32 (I)) := Byte (State.MLKEM_Pair.EK (I));
               end loop;
               State.Client_Pub (1184 .. 1248) := PK;
               State.Client_Len := 1249;
            end;
      end case;

      Put_Byte (Init_Out, W, MSG_KEX_ECDH_INIT);
      Put_Bytes (Init_Out, W, State.Client_Pub (0 .. State.Client_Len - 1));
      if not W.Overflow then
         Init_Len := W.Pos;
         OK := True;
      end if;
   end Start_KEX;

   function Verify_Host_Signature
     (Algo          : Host_Key_Algo;
      Host_Key_Blob : Byte_Seq;
      Sig_Blob      : Byte_Seq;
      Exchange_Hash : Byte_Seq) return Boolean
   is
      HK_R  : Reader := (Pos => 0, Limit => Host_Key_Blob'Length, Error => False);
      Sig_R : Reader := (Pos => 0, Limit => Sig_Blob'Length, Error => False);
      A_Off, A_Len : N32;
      S_Off, S_Len : N32;
   begin
      --  Parse host key algorithm name
      Get_Slice (Host_Key_Blob, HK_R, A_Off, A_Len);
      if HK_R.Error then return False; end if;

      --  Parse signature algorithm name & inner signature payload
      Get_Slice (Sig_Blob, Sig_R, S_Off, S_Len);
      if Sig_R.Error then return False; end if;
      declare
         Sig_Data_Off, Sig_Data_Len : N32;
      begin
         Get_Slice (Sig_Blob, Sig_R, Sig_Data_Off, Sig_Data_Len);
         if Sig_R.Error then return False; end if;

         case Algo is
            when HK_None =>
               return False;

            when HK_ED25519 =>
               if not Slice_Equals (Host_Key_Blob, A_Off, A_Len, "ssh-ed25519")
                 or else not Slice_Equals (Sig_Blob, S_Off, S_Len, "ssh-ed25519")
               then
                  return False;
               end if;
               declare
                  PK_Off, PK_Len : N32;
                  PK             : Bytes_32;
                  SM             : Byte_Seq (0 .. 64 + Exchange_Hash'Length - 1);
                  M_Out          : Byte_Seq (0 .. 64 + Exchange_Hash'Length - 1);
                  Valid          : Boolean;
                  Msg_Len        : I32;
               begin
                  Get_Slice (Host_Key_Blob, HK_R, PK_Off, PK_Len);
                  if HK_R.Error or else PK_Len /= 32 or else Sig_Data_Len /= 64 then
                     return False;
                  end if;
                  for I in N32 range 0 .. 31 loop
                     PK (I) := Host_Key_Blob (PK_Off + I);
                  end loop;
                  for I in N32 range 0 .. 63 loop
                     SM (I) := Sig_Blob (Sig_Data_Off + I);
                  end loop;
                  for I in N32 range 0 .. Exchange_Hash'Length - 1 loop
                     SM (64 + I) := Exchange_Hash (Exchange_Hash'First + I);
                  end loop;
                  SPARKTLSCrypto.Ed25519.Open (M_Out, Valid, Msg_Len, SM, PK);
                  return Valid and then Msg_Len = I32 (Exchange_Hash'Length);
               end;

            when HK_ECDSA_P384 =>
               if not Slice_Equals (Host_Key_Blob, A_Off, A_Len, "ecdsa-sha2-nistp384")
                 or else not Slice_Equals (Sig_Blob, S_Off, S_Len, "ecdsa-sha2-nistp384")
               then
                  return False;
               end if;
               declare
                  Curve_Off, Curve_Len : N32;
                  Q_Off, Q_Len         : N32;
                  Inner_R              : Reader := (Pos => Sig_Data_Off,
                                                    Limit => Sig_Data_Off + Sig_Data_Len,
                                                    Error => False);
                  R_Off, R_Len         : N32;
                  Sv_Off, Sv_Len       : N32;
                  Qx, Qy, Rv, Sv       : Bytes_48;
                  Digest               : Bytes_48;
               begin
                  Get_Slice (Host_Key_Blob, HK_R, Curve_Off, Curve_Len);
                  Get_Slice (Host_Key_Blob, HK_R, Q_Off, Q_Len);
                  if HK_R.Error
                    or else not Slice_Equals (Host_Key_Blob, Curve_Off, Curve_Len, "nistp384")
                    or else Q_Len /= 97
                    or else Host_Key_Blob (Q_Off) /= 16#04#
                  then
                     return False;
                  end if;
                  for I in N32 range 0 .. 47 loop
                     Qx (I) := Host_Key_Blob (Q_Off + 1 + I);
                     Qy (I) := Host_Key_Blob (Q_Off + 49 + I);
                  end loop;
                  Get_Slice (Sig_Blob, Inner_R, R_Off, R_Len);
                  Get_Slice (Sig_Blob, Inner_R, Sv_Off, Sv_Len);
                  if Inner_R.Error then return False; end if;
                  if not Decode_Fixed_MPInt (Sig_Blob (R_Off .. R_Off + R_Len - 1), Rv)
                    or else not Decode_Fixed_MPInt (Sig_Blob (Sv_Off .. Sv_Off + Sv_Len - 1), Sv)
                  then
                     return False;
                  end if;
                  SHA384.Hash (Digest, Exchange_Hash);
                  return SPARKTLSCrypto.P384.ECDSA.Verify (Digest, Qx, Qy, Rv, Sv);
               end;

            when HK_ECDSA_P256 =>
               if not Slice_Equals (Host_Key_Blob, A_Off, A_Len, "ecdsa-sha2-nistp256")
                 or else not Slice_Equals (Sig_Blob, S_Off, S_Len, "ecdsa-sha2-nistp256")
               then
                  return False;
               end if;
               declare
                  Curve_Off, Curve_Len : N32;
                  Q_Off, Q_Len         : N32;
                  Inner_R              : Reader := (Pos => Sig_Data_Off,
                                                    Limit => Sig_Data_Off + Sig_Data_Len,
                                                    Error => False);
                  R_Off, R_Len         : N32;
                  Sv_Off, Sv_Len       : N32;
                  Qx, Qy, Rv, Sv       : SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half;
                  Digest               : Bytes_32;
               begin
                  Get_Slice (Host_Key_Blob, HK_R, Curve_Off, Curve_Len);
                  Get_Slice (Host_Key_Blob, HK_R, Q_Off, Q_Len);
                  if HK_R.Error
                    or else not Slice_Equals (Host_Key_Blob, Curve_Off, Curve_Len, "nistp256")
                    or else Q_Len /= 65
                    or else Host_Key_Blob (Q_Off) /= 16#04#
                  then
                     return False;
                  end if;
                  for I in N32 range 0 .. 31 loop
                     Qx (I) := Host_Key_Blob (Q_Off + 1 + I);
                     Qy (I) := Host_Key_Blob (Q_Off + 33 + I);
                  end loop;
                  Get_Slice (Sig_Blob, Inner_R, R_Off, R_Len);
                  Get_Slice (Sig_Blob, Inner_R, Sv_Off, Sv_Len);
                  if Inner_R.Error then return False; end if;
                  if not Decode_Fixed_MPInt (Sig_Blob (R_Off .. R_Off + R_Len - 1), Rv)
                    or else not Decode_Fixed_MPInt (Sig_Blob (Sv_Off .. Sv_Off + Sv_Len - 1), Sv)
                  then
                     return False;
                  end if;
                  SHA256.Hash (Digest, Exchange_Hash);
                  return SPARKTLSCrypto.P256.ECDSA.Verify (Digest, Qx, Qy, Rv, Sv);
               end;
         end case;
      end;
   end Verify_Host_Signature;

   --  RFC 4253 Section 7.2 key derivation:
   --    K1 = HASH(K_encoded || H || X || session_id)
   --    K2 = HASH(K_encoded || H || K1)  (if Needed > Hash_Len)
   procedure Derive_Key_Material
     (Use_SHA384 : Boolean;
      K_Encoded  : Byte_Seq;
      H          : Byte_Seq;
      Letter     : Character;
      Session_ID : Byte_Seq;
      Out_Buf    : out Byte_Seq)
   is
      L_Byte : constant Byte_Seq (0 .. 0) := [0 => Byte (Character'Pos (Letter))];
   begin
      Out_Buf := [others => 0];
      if Use_SHA384 then
         declare
            Ctx : SHA384.Context;
            K1  : Bytes_48;
         begin
            SHA384.Init (Ctx);
            SHA384.Update (Ctx, K_Encoded);
            SHA384.Update (Ctx, H);
            SHA384.Update (Ctx, L_Byte);
            SHA384.Update (Ctx, Session_ID);
            SHA384.Final (Ctx, K1);
            for I in Out_Buf'Range loop
               Out_Buf (I) := K1 (I - Out_Buf'First);
            end loop;
            K1 := [others => 0];
         end;
      else
         declare
            Ctx : SHA256.Context;
            K1  : Bytes_32;
         begin
            SHA256.Init (Ctx);
            SHA256.Update (Ctx, K_Encoded);
            SHA256.Update (Ctx, H);
            SHA256.Update (Ctx, L_Byte);
            SHA256.Update (Ctx, Session_ID);
            SHA256.Final (Ctx, K1);
            for I in Out_Buf'Range loop
               Out_Buf (I) := K1 (I - Out_Buf'First);
            end loop;
            K1 := [others => 0];
         end;
      end if;
   end Derive_Key_Material;

   procedure Complete_KEX
     (State          : in out Ephemeral_State;
      Negotiated     : in     Negotiated_Algorithms;
      Client_Banner  : in     String;
      Server_Banner  : in     String;
      Client_KEXINIT : in     Byte_Seq;
      Server_KEXINIT : in     Byte_Seq;
      Reply_Payload  : in     Byte_Seq;
      Reply_Len      : in     N32;
      Session_ID     : in     Byte_Seq;
      Session_ID_Len : in     N32;
      Keys           : out    Session_Keys;
      OK             : out    Boolean)
   is
      R        : Reader := (Pos => 0, Limit => Reply_Len, Error => False);
      Msg_Type : Byte;
      HK_Off, HK_Len   : N32;
      QS_Off, QS_Len   : N32;
      Sig_Off, Sig_Len : N32;

      K_Encoded : Byte_Seq (0 .. 127) := [others => 0];
      K_Enc_Len : N32 := 0;
      KW        : Writer;
      Use_384   : constant Boolean := (State.Algo = KEX_ECDH_P384_SHA384);
   begin
      Keys := (others => <>);
      OK := False;

      Get_Byte (Reply_Payload, R, Msg_Type);
      if R.Error or else Msg_Type /= MSG_KEX_ECDH_REPLY then
         return;
      end if;
      Get_Slice (Reply_Payload, R, HK_Off, HK_Len);
      Get_Slice (Reply_Payload, R, QS_Off, QS_Len);
      Get_Slice (Reply_Payload, R, Sig_Off, Sig_Len);
      if R.Error or else HK_Len = 0 or else QS_Len = 0 or else Sig_Len = 0 then
         return;
      end if;

      --  1. Compute shared secret K and wire-encode it (mpint for ECDH, string for ML-KEM hybrid).
      case State.Algo is
         when KEX_None =>
            return;

         when KEX_ECDH_P384_SHA384 =>
            if QS_Len /= 97 then return; end if;
            declare
               Peer_PK : Byte_Seq (0 .. 96);
               Secret  : Bytes_48;
               EC_OK   : Boolean;
            begin
               for I in N32 range 0 .. 96 loop
                  Peer_PK (I) := Reply_Payload (QS_Off + I);
               end loop;
               SPARKTLSCrypto.P384.Point.P384_ECDHE (Secret, EC_OK, State.P384_SK, Peer_PK);
               if not EC_OK then return; end if;
               Put_MPInt (K_Encoded, KW, Secret);
               Secret := [others => 0];
               if KW.Overflow then return; end if;
               K_Enc_Len := KW.Pos;
            end;

         when KEX_ECDH_P256_SHA256 =>
            if QS_Len /= 65 then return; end if;
            declare
               Peer_PK  : Byte_Seq (0 .. 64);
               Peer_Jac : SPARKTLSCrypto.P256.Point.P256_Jacobian;
               Valid    : U32;
               Blind    : Byte_Seq (0 .. 39);
               RBG_OK   : Boolean := False;
               Shared_P : Byte_Seq (0 .. 64);
               Secret_X : Bytes_32;
            begin
               for I in N32 range 0 .. 64 loop
                  Peer_PK (I) := Reply_Payload (QS_Off + I);
               end loop;
               SPARKTLSCrypto.P256.Point.P256_Decode (Peer_Jac, Peer_PK, Valid);
               if Valid = 0 then return; end if;
               SPARKTLS.RBG.Random (Blind, RBG_OK);
               if not RBG_OK then return; end if;
               SPARKTLSCrypto.P256.Point.P256_Mul_Blinded (Peer_Jac, State.P256_SK, Blind);
               Blind := [others => 0];
               SPARKTLSCrypto.P256.Point.P256_To_Affine (Peer_Jac);
               SPARKTLSCrypto.P256.Point.P256_Encode (Shared_P, Peer_Jac);
               if Shared_P (0) /= 16#04# then return; end if;
               Secret_X := Shared_P (1 .. 32);
               Put_MPInt (K_Encoded, KW, Secret_X);
               Secret_X := [others => 0];
               Shared_P := [others => 0];
               if KW.Overflow then return; end if;
               K_Enc_Len := KW.Pos;
            end;

         when KEX_MLKEM768_P256_SHA256 =>
            --  Server reply = ML-KEM-768 CT (1088) || P-256 Q_S (65) = 1153 bytes
            if QS_Len /= 1153 then return; end if;
            if not MLKEM.ML_KEM_768.DK_Valid_For_Decaps (State.MLKEM_Pair.DK) then
               return;
            end if;
            declare
               CT       : MLKEM.ML_KEM_768.Ciphertext;
               ML_SS    : MLKEM.Bytes_32;
               Peer_PK  : Byte_Seq (0 .. 64);
               Peer_Jac : SPARKTLSCrypto.P256.Point.P256_Jacobian;
               Valid    : U32;
               Blind    : Byte_Seq (0 .. 39);
               RBG_OK   : Boolean := False;
               Shared_P : Byte_Seq (0 .. 64);
               Combined : Byte_Seq (0 .. 63);
               Hybrid_K : Bytes_32;
            begin
               for I in CT'Range loop
                  CT (I) := MLKEM.Byte (Reply_Payload (QS_Off + N32 (I)));
               end loop;
               MLKEM.ML_KEM_768.MLKEM_Decaps (CT, State.MLKEM_Pair.DK, ML_SS);

               for I in N32 range 0 .. 64 loop
                  Peer_PK (I) := Reply_Payload (QS_Off + 1088 + I);
               end loop;
               SPARKTLSCrypto.P256.Point.P256_Decode (Peer_Jac, Peer_PK, Valid);
               if Valid = 0 then return; end if;
               SPARKTLS.RBG.Random (Blind, RBG_OK);
               if not RBG_OK then ML_SS := [others => 0]; return; end if;
               SPARKTLSCrypto.P256.Point.P256_Mul_Blinded (Peer_Jac, State.P256_SK, Blind);
               Blind := [others => 0];
               SPARKTLSCrypto.P256.Point.P256_To_Affine (Peer_Jac);
               SPARKTLSCrypto.P256.Point.P256_Encode (Shared_P, Peer_Jac);
               if Shared_P (0) /= 16#04# then return; end if;

               --  draft-ietf-sshm-mlkem-hybrid-kex: K = SHA256(K_PQ || K_CL), encoded as SSH string
               for I in ML_SS'Range loop
                  Combined (N32 (I)) := Byte (ML_SS (I));
               end loop;
               Combined (32 .. 63) := Shared_P (1 .. 32);
               SHA256.Hash (Hybrid_K, Combined);
               Put_Bytes (K_Encoded, KW, Hybrid_K);
               ML_SS := [others => 0];
               Shared_P := [others => 0];
               Combined := [others => 0];
               Hybrid_K := [others => 0];
               if KW.Overflow then return; end if;
               K_Enc_Len := KW.Pos;
            end;
      end case;

      --  2. Compute Exchange Hash H = HASH(V_C || V_S || I_C || I_S || K_S || Q_C || Q_S || K)
      declare
         Len_Buf : Byte_Seq (0 .. 3);
         procedure Put_Len_BE (Val : Unsigned_32) is
         begin
            Len_Buf (0) := Byte (Shift_Right (Val, 24) and 16#FF#);
            Len_Buf (1) := Byte (Shift_Right (Val, 16) and 16#FF#);
            Len_Buf (2) := Byte (Shift_Right (Val, 8) and 16#FF#);
            Len_Buf (3) := Byte (Val and 16#FF#);
         end Put_Len_BE;

         V_C_Bytes : Byte_Seq (0 .. N32 (Client_Banner'Length) - 1);
         V_S_Bytes : Byte_Seq (0 .. N32 (Server_Banner'Length) - 1);
         HK_Slice  : Byte_Seq (0 .. HK_Len - 1);
         QS_Slice  : Byte_Seq (0 .. QS_Len - 1);
         Sig_Slice : Byte_Seq (0 .. Sig_Len - 1);
      begin
         for I in Client_Banner'Range loop
            V_C_Bytes (N32 (I - Client_Banner'First)) := Byte (Character'Pos (Client_Banner (I)));
         end loop;
         for I in Server_Banner'Range loop
            V_S_Bytes (N32 (I - Server_Banner'First)) := Byte (Character'Pos (Server_Banner (I)));
         end loop;
         for I in N32 range 0 .. HK_Len - 1 loop
            HK_Slice (I) := Reply_Payload (HK_Off + I);
         end loop;
         for I in N32 range 0 .. QS_Len - 1 loop
            QS_Slice (I) := Reply_Payload (QS_Off + I);
         end loop;
         for I in N32 range 0 .. Sig_Len - 1 loop
            Sig_Slice (I) := Reply_Payload (Sig_Off + I);
         end loop;

         Host_Key_Fingerprint (HK_Slice, Keys.Host_Key_SHA256);

         if Use_384 then
            declare
               Ctx : SHA384.Context;
               H48 : Bytes_48;
            begin
               SHA384.Init (Ctx);
               Put_Len_BE (Unsigned_32 (V_C_Bytes'Length)); SHA384.Update (Ctx, Len_Buf); SHA384.Update (Ctx, V_C_Bytes);
               Put_Len_BE (Unsigned_32 (V_S_Bytes'Length)); SHA384.Update (Ctx, Len_Buf); SHA384.Update (Ctx, V_S_Bytes);
               Put_Len_BE (Unsigned_32 (Client_KEXINIT'Length)); SHA384.Update (Ctx, Len_Buf); SHA384.Update (Ctx, Client_KEXINIT);
               Put_Len_BE (Unsigned_32 (Server_KEXINIT'Length)); SHA384.Update (Ctx, Len_Buf); SHA384.Update (Ctx, Server_KEXINIT);
               Put_Len_BE (Unsigned_32 (HK_Slice'Length)); SHA384.Update (Ctx, Len_Buf); SHA384.Update (Ctx, HK_Slice);
               Put_Len_BE (Unsigned_32 (State.Client_Len)); SHA384.Update (Ctx, Len_Buf); SHA384.Update (Ctx, State.Client_Pub (0 .. State.Client_Len - 1));
               Put_Len_BE (Unsigned_32 (QS_Slice'Length)); SHA384.Update (Ctx, Len_Buf); SHA384.Update (Ctx, QS_Slice);
               SHA384.Update (Ctx, K_Encoded (0 .. K_Enc_Len - 1));
               SHA384.Final (Ctx, H48);
               Keys.Exchange_Hash (0 .. 47) := H48;
               Keys.Hash_Len := 48;
            end;
         else
            declare
               Ctx : SHA256.Context;
               H32 : Bytes_32;
            begin
               SHA256.Init (Ctx);
               Put_Len_BE (Unsigned_32 (V_C_Bytes'Length)); SHA256.Update (Ctx, Len_Buf); SHA256.Update (Ctx, V_C_Bytes);
               Put_Len_BE (Unsigned_32 (V_S_Bytes'Length)); SHA256.Update (Ctx, Len_Buf); SHA256.Update (Ctx, V_S_Bytes);
               Put_Len_BE (Unsigned_32 (Client_KEXINIT'Length)); SHA256.Update (Ctx, Len_Buf); SHA256.Update (Ctx, Client_KEXINIT);
               Put_Len_BE (Unsigned_32 (Server_KEXINIT'Length)); SHA256.Update (Ctx, Len_Buf); SHA256.Update (Ctx, Server_KEXINIT);
               Put_Len_BE (Unsigned_32 (HK_Slice'Length)); SHA256.Update (Ctx, Len_Buf); SHA256.Update (Ctx, HK_Slice);
               Put_Len_BE (Unsigned_32 (State.Client_Len)); SHA256.Update (Ctx, Len_Buf); SHA256.Update (Ctx, State.Client_Pub (0 .. State.Client_Len - 1));
               Put_Len_BE (Unsigned_32 (QS_Slice'Length)); SHA256.Update (Ctx, Len_Buf); SHA256.Update (Ctx, QS_Slice);
               SHA256.Update (Ctx, K_Encoded (0 .. K_Enc_Len - 1));
               SHA256.Final (Ctx, H32);
               Keys.Exchange_Hash (0 .. 31) := H32;
               Keys.Hash_Len := 32;
            end;
         end if;

         --  3. Verify server host key signature over Exchange Hash H!
         if not Verify_Host_Signature
           (Negotiated.Host_Key, HK_Slice, Sig_Slice,
            Keys.Exchange_Hash (0 .. Keys.Hash_Len - 1))
         then
            K_Encoded := [others => 0];
            Sanitize (Keys);
            Sanitize (State);
            return;
         end if;

         --  4. Derive directional IVs ('A', 'B') and encryption keys ('C', 'D').
         declare
            SID : constant Byte_Seq :=
              (if Session_ID_Len > 0
               then Session_ID (Session_ID'First .. Session_ID'First + Session_ID_Len - 1)
               else Keys.Exchange_Hash (0 .. Keys.Hash_Len - 1));
            H_Cur : constant Byte_Seq := Keys.Exchange_Hash (0 .. Keys.Hash_Len - 1);
         begin
            Derive_Key_Material (Use_384, K_Encoded (0 .. K_Enc_Len - 1), H_Cur, 'A', SID, Keys.IV_C2S);
            Derive_Key_Material (Use_384, K_Encoded (0 .. K_Enc_Len - 1), H_Cur, 'B', SID, Keys.IV_S2C);
            Derive_Key_Material (Use_384, K_Encoded (0 .. K_Enc_Len - 1), H_Cur, 'C', SID, Keys.Key_C2S);
            Derive_Key_Material (Use_384, K_Encoded (0 .. K_Enc_Len - 1), H_Cur, 'D', SID, Keys.Key_S2C);
         end;
      end;

      K_Encoded := [others => 0];
      Sanitize (State);
      OK := True;
   end Complete_KEX;

   procedure Ed25519_Keypair_From_Seed
     (Seed : in  Bytes_32;
      PK   : out Bytes_32;
      SK   : out Bytes_64)
   is
   begin
      SPARKTLSCrypto.Ed25519.Keypair (Seed, PK, SK);
   end Ed25519_Keypair_From_Seed;

   procedure Build_Ed25519_Signature
     (Message  : in  Byte_Seq;
      SK       : in  Bytes_64;
      Sig_Blob : out Byte_Seq;
      Sig_Len  : out N32)
   is
      SM : Byte_Seq (0 .. 64 + Message'Length - 1);
      W  : Writer;
   begin
      Sig_Blob := [others => 0];
      Sig_Len := 0;
      SPARKTLSCrypto.Ed25519.Sign (SM, Message, SK);
      Put_String (Sig_Blob, W, "ssh-ed25519");
      Put_Bytes (Sig_Blob, W, SM (0 .. 63));
      SM := [others => 0];
      if not W.Overflow then
         Sig_Len := W.Pos;
      end if;
   end Build_Ed25519_Signature;

end SSH_KEX;
