------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKTLSCrypto.Ed25519;

package body TPM2_Policy_Authorize with SPARK_Mode => On is

   procedure Put_LE16 (Buf : in out TPM2_Protocol.Byte_Array; Off : Natural; V : Unsigned_16)
   with Pre => Buf'First = 0 and then Buf'Length >= 2 and then Off <= Buf'Length - 2
   is
   begin
      Buf (Off)     := Unsigned_8 (V and 16#FF#);
      Buf (Off + 1) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
   end Put_LE16;

   procedure Put_LE32 (Buf : in out TPM2_Protocol.Byte_Array; Off : Natural; V : Unsigned_32)
   with Pre => Buf'First = 0 and then Buf'Length >= 4 and then Off <= Buf'Length - 4
   is
   begin
      for I in 0 .. 3 loop
         Buf (Off + I) := Unsigned_8 (Shift_Right (V, I * 8) and 16#FF#);
      end loop;
   end Put_LE32;

   procedure Put_LE64 (Buf : in out TPM2_Protocol.Byte_Array; Off : Natural; V : Unsigned_64)
   with Pre => Buf'First = 0 and then Buf'Length >= 8 and then Off <= Buf'Length - 8
   is
   begin
      for I in 0 .. 7 loop
         Buf (Off + I) := Unsigned_8 (Shift_Right (V, I * 8) and 16#FF#);
      end loop;
   end Put_LE64;

   function Get_LE16 (Buf : TPM2_Protocol.Byte_Array; Off : Natural) return Unsigned_16 is
     (Unsigned_16 (Buf (Off)) or Shift_Left (Unsigned_16 (Buf (Off + 1)), 8))
   with Pre => Buf'First = 0 and then Buf'Length >= 2 and then Off <= Buf'Length - 2;

   function Get_LE32 (Buf : TPM2_Protocol.Byte_Array; Off : Natural) return Unsigned_32
   with Pre => Buf'First = 0 and then Buf'Length >= 4 and then Off <= Buf'Length - 4
   is
      V : Unsigned_32 := 0;
   begin
      for I in 0 .. 3 loop
         V := V or Shift_Left (Unsigned_32 (Buf (Off + I)), I * 8);
      end loop;
      return V;
   end Get_LE32;

   function Get_LE64 (Buf : TPM2_Protocol.Byte_Array; Off : Natural) return Unsigned_64
   with Pre => Buf'First = 0 and then Buf'Length >= 8 and then Off <= Buf'Length - 8
   is
      V : Unsigned_64 := 0;
   begin
      for I in 0 .. 7 loop
         V := V or Shift_Left (Unsigned_64 (Buf (Off + I)), I * 8);
      end loop;
      return V;
   end Get_LE64;

   function Digests_Equal (A, B : TPM2_Protocol.Bytes_32) return Boolean is
      Diff : Unsigned_8 := 0;
   begin
      for I in 0 .. 31 loop
         Diff := Diff or (A (I) xor B (I));
         pragma Loop_Invariant
           ((Diff = 0) = (for all J in 0 .. I => A (J) = B (J)));
      end loop;
      return Diff = 0;
   end Digests_Equal;

   procedure Encode_Approval
     (Rec : Policy_Approval_Record;
      Buf : out Record_Buffer)
   is
      Alg_W : constant Unsigned_16 :=
        (if Rec.Algorithm = Alg_ECDSA_P256 then Alg_ECDSA_P256 else Alg_Ed25519);
   begin
      Buf := [others => 0];
      Put_LE64 (Buf, 0, Approval_Magic);
      Put_LE16 (Buf, 8, Approval_Version);
      Put_LE16 (Buf, 10, Alg_W);
      Put_LE32 (Buf, 12, Unsigned_32 (Rec.PCR));
      Put_LE32 (Buf, 16, Rec.Min_SVN);
      Put_LE32 (Buf, 20, 0);
      Put_LE64 (Buf, 24, Rec.Authority_Key_ID);
      for I in 0 .. 31 loop
         Buf (32 + I) := Rec.Approved_PCR11_SHA256 (I);
      end loop;
      for I in 0 .. 63 loop
         Buf (64 + I) := Rec.Signature (SPARKNaCl.Index_64 (I));
      end loop;
   end Encode_Approval;

   procedure Decode_Approval
     (Buf : Record_Buffer;
      Rec : out Policy_Approval_Record)
   is
      Magic : constant Unsigned_64 := Get_LE64 (Buf, 0);
      Ver   : constant Unsigned_16 := Get_LE16 (Buf, 8);
      Alg   : constant Unsigned_16 := Get_LE16 (Buf, 10);
      PCR_W : constant Unsigned_32 := Get_LE32 (Buf, 12);
      SVN_W : constant Unsigned_32 := Get_LE32 (Buf, 16);
      Res_W : constant Unsigned_32 := Get_LE32 (Buf, 20);
      KID   : constant Unsigned_64 := Get_LE64 (Buf, 24);
   begin
      Rec := (others => <>);
      if Magic /= Approval_Magic
        or else Ver /= Approval_Version
        or else Alg not in Alg_Ed25519 | Alg_ECDSA_P256
        or else PCR_W > Unsigned_32 (TPM2_Protocol.Max_PCR_Index)
        or else Res_W /= 0
        or else KID = 0
      then
         return;
      end if;

      Rec.Valid            := True;
      Rec.Algorithm        := Alg;
      Rec.PCR              := TPM2_Protocol.PCR_Index (PCR_W);
      Rec.Min_SVN          := SVN_W;
      Rec.Authority_Key_ID := KID;
      for I in 0 .. 31 loop
         Rec.Approved_PCR11_SHA256 (I) := Buf (32 + I);
      end loop;
      for I in 0 .. 63 loop
         Rec.Signature (SPARKNaCl.Index_64 (I)) := Buf (64 + I);
      end loop;
   end Decode_Approval;

   procedure Encode_Approval_P384
     (Rec : Policy_Approval_Record;
      Buf : out Record_V2_Buffer)
   is
   begin
      Buf := [others => 0];
      Put_LE64 (Buf, 0, Approval_Magic);
      Put_LE16 (Buf, 8, Approval_Version);
      Put_LE16 (Buf, 10, Alg_ECDSA_P384);
      Put_LE32 (Buf, 12, Unsigned_32 (Rec.PCR));
      Put_LE32 (Buf, 16, Rec.Min_SVN);
      Put_LE32 (Buf, 20, 0);
      Put_LE64 (Buf, 24, Rec.Authority_Key_ID);
      for I in 0 .. 31 loop
         Buf (32 + I) := Rec.Approved_PCR11_SHA256 (I);
      end loop;
      for I in 0 .. 95 loop
         Buf (64 + I) := Rec.Signature_P384 (SPARKNaCl.N32 (I));
      end loop;
   end Encode_Approval_P384;

   procedure Decode_Approval_P384
     (Buf : Record_V2_Buffer;
      Rec : out Policy_Approval_Record)
   is
      Magic : constant Unsigned_64 := Get_LE64 (Buf, 0);
      Ver   : constant Unsigned_16 := Get_LE16 (Buf, 8);
      Alg   : constant Unsigned_16 := Get_LE16 (Buf, 10);
      PCR_W : constant Unsigned_32 := Get_LE32 (Buf, 12);
      SVN_W : constant Unsigned_32 := Get_LE32 (Buf, 16);
      Res_W : constant Unsigned_32 := Get_LE32 (Buf, 20);
      KID   : constant Unsigned_64 := Get_LE64 (Buf, 24);
   begin
      Rec := (others => <>);
      if Magic /= Approval_Magic
        or else Ver /= Approval_Version
        or else Alg /= Alg_ECDSA_P384
        or else PCR_W > Unsigned_32 (TPM2_Protocol.Max_PCR_Index)
        or else Res_W /= 0
        or else KID = 0
      then
         return;
      end if;

      Rec.Valid            := True;
      Rec.Algorithm        := Alg_ECDSA_P384;
      Rec.PCR              := TPM2_Protocol.PCR_Index (PCR_W);
      Rec.Min_SVN          := SVN_W;
      Rec.Authority_Key_ID := KID;
      for I in 0 .. 31 loop
         Rec.Approved_PCR11_SHA256 (I) := Buf (32 + I);
      end loop;
      for I in 0 .. 95 loop
         Rec.Signature_P384 (SPARKNaCl.N32 (I)) := Buf (64 + I);
      end loop;
   end Decode_Approval_P384;

   procedure Build_Signing_Message
     (PCR                   : TPM2_Protocol.PCR_Index;
      Min_SVN               : Unsigned_32;
      Approved_PCR11_SHA256 : TPM2_Protocol.Bytes_32;
      Msg                   : out Signed_Message_Bytes)
   is
      PCR_W : constant Unsigned_32 := Unsigned_32 (PCR);
   begin
      Msg := [others => 0];
      for I in Domain_Prefix'Range loop
         Msg (SPARKNaCl.N32 (I - Domain_Prefix'First)) :=
           Unsigned_8 (Character'Pos (Domain_Prefix (I)));
      end loop;
      for I in 0 .. 3 loop
         Msg (SPARKNaCl.N32 (30 + I)) := Unsigned_8 (Shift_Right (PCR_W, I * 8) and 16#FF#);
         Msg (SPARKNaCl.N32 (34 + I)) := Unsigned_8 (Shift_Right (Min_SVN, I * 8) and 16#FF#);
      end loop;
      for I in 0 .. 31 loop
         Msg (SPARKNaCl.N32 (38 + I)) := Approved_PCR11_SHA256 (I);
      end loop;
   end Build_Signing_Message;

   function Verify_Approval_Ed25519
     (Rec              : Policy_Approval_Record;
      Authority_PK     : SPARKNaCl.Bytes_32;
      Authority_Key_ID : Unsigned_64) return Boolean
   is
      Msg     : Signed_Message_Bytes;
      SM      : SPARKNaCl.Byte_Seq (0 .. 64 + 70 - 1) := [others => 0];
      Plain   : SPARKNaCl.Byte_Seq (0 .. 64 + 70 - 1) := [others => 0];
      OK      : Boolean := False;
      Msg_Len : SPARKNaCl.I32 := 0;
   begin
      if not Rec.Valid or else Authority_Key_ID = 0
        or else Rec.Authority_Key_ID /= Authority_Key_ID
      then
         return False;
      end if;

      Build_Signing_Message (Rec.PCR, Rec.Min_SVN, Rec.Approved_PCR11_SHA256, Msg);
      for I in 0 .. 63 loop
         SM (SPARKNaCl.N32 (I)) := Rec.Signature (SPARKNaCl.Index_64 (I));
      end loop;
      for I in 0 .. 69 loop
         SM (SPARKNaCl.N32 (64 + I)) := Msg (SPARKNaCl.N32 (I));
      end loop;

      SPARKTLSCrypto.Ed25519.Open
        (M       => Plain,
         Valid   => OK,
         Msg_Len => Msg_Len,
         SM      => SM,
         PK      => Authority_PK);

      return OK and then Msg_Len = 70;
   end Verify_Approval_Ed25519;

   function Evaluate_Policy_Unseal
     (TPM_Present    : Boolean;
      Approval_Valid : Boolean;
      Live_PCR11     : TPM2_Protocol.Bytes_32;
      Approved_PCR11 : TPM2_Protocol.Bytes_32;
      Live_Min_SVN   : Unsigned_32;
      Approved_SVN   : Unsigned_32) return Unseal_Verdict
   is
   begin
      if not TPM_Present then
         return Refuse_No_TPM;
      elsif not Approval_Valid then
         return Refuse_Invalid_Approval;
      elsif not Digests_Equal (Live_PCR11, Approved_PCR11) then
         return Refuse_PCR_Mismatch;
      elsif Approved_SVN < Live_Min_SVN then
         return Refuse_SVN_Rollback;
      else
         return Allow_Unseal;
      end if;
   end Evaluate_Policy_Unseal;

end TPM2_Policy_Authorize;
