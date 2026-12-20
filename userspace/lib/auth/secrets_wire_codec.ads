------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK IPC wire-frame decoders & hardware metadata codec for secrets.svc
--  (SEC-029.6: minimizes SPARK_Mode => Off leaves to bare IPC/loan mapping).
--
--  @description
--  Proves at GNATprove level >= 2 with zero pragma Assume:
--    1. Decode_Delegate_Request: validates fixed 536-byte layout, zero reserved
--       bytes, non-zero port, valid framing mode, Valid_Name, Valid_Peer,
--       CR/LF/NUL-free prefix/inner_prefix, and CR/LF-only suffix.
--    2. Decode_Target_List: validates secret name + 0..4 pinned Egress_Targets
--       (non-zero role/port, zero reserved byte, lowercase Valid_Peer).
--    3. Decode_Process_Identity: validates procmgr-attested Pkg_ID + 0..16
--       Scope.Secrets entries (valid rights bitmask, valid glob pattern).
--    4. Decode_Store_For_App: validates Holder_ID, secret name, secret value,
--       and 0..4 pinned Egress_Targets (zeroing Value on any failure).
--    5. Encode_HW_Meta / Decode_HW_Meta: lossless 1428-byte CBHM v1 codec for
--       non-secret FIDO2/PIV/TPM2 binding metadata with strict length guards.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with CuBit.Secrets_Protocol;
with CuBit.Secret_Egress_Protocol;
with CuBit.TPM_Protocol;
with HWKey_Protocol;
with Secrets_Identity_Policy;
with Secret_Egress_Splice;

package Secrets_Wire_Codec with
   SPARK_Mode => On
is
   package S_P renames CuBit.Secrets_Protocol;
   package SEP renames CuBit.Secret_Egress_Protocol;
   package TP  renames CuBit.TPM_Protocol;
   package HWP renames HWKey_Protocol;
   package SIP renames Secrets_Identity_Policy;
   package SES renames Secret_Egress_Splice;

   use type SEP.Framing_Mode;

   ---------------------------------------------------------------------------
   --  1. Delegate_Egress_Operation (536-byte fixed wire request)
   ---------------------------------------------------------------------------
   type Decoded_Delegate_Request is record
      Port             : Unsigned_16                 := 0;
      Mode             : SEP.Framing_Mode            := SEP.Template_IMAP_Login;
      Name_Len         : Natural range 0 .. S_P.Maximum_Name_Bytes := 0;
      Name             : String (1 .. S_P.Maximum_Name_Bytes) := [others => ' '];
      Peer_Len         : Natural range 0 .. S_P.Maximum_Peer_Bytes := 0;
      Peer             : String (1 .. S_P.Maximum_Peer_Bytes) := [others => ' '];
      Prefix_Len       : SES.Prefix_Len_Type         := 0;
      Prefix           : SES.Prefix_Buffer           := [others => 0];
      Inner_Prefix_Len : SES.Inner_Prefix_Len_Type   := 0;
      Inner_Prefix     : SES.Inner_Prefix_Buffer     := [others => 0];
      Suffix_Len       : SES.Suffix_Len_Type         := 0;
      Suffix           : SES.Suffix_Buffer           := [others => 0];
   end record;

   Empty_Delegate_Request : constant Decoded_Delegate_Request := (others => <>);

   procedure Decode_Delegate_Request
     (Raw : in  Byte_Seq;
      Req : out Decoded_Delegate_Request;
      OK  : out Boolean)
   with Global => null,
        Always_Terminates,
        Pre    => Raw'First = 0 and then Raw'Length = S_P.Delegate_Request_Bytes,
        Post   => (if OK then
                     Req.Port /= 0
                     and then Req.Name_Len in 1 .. S_P.Maximum_Name_Bytes
                     and then S_P.Valid_Name (Req.Name (1 .. Req.Name_Len))
                     and then Req.Peer_Len in 1 .. S_P.Maximum_Peer_Bytes
                     and then S_P.Valid_Peer (Req.Peer (1 .. Req.Peer_Len))
                     and then SES.Valid_Prefix (Req.Mode, Req.Prefix, Req.Prefix_Len)
                     and then SES.Valid_Inner_Prefix (Req.Mode, Req.Inner_Prefix, Req.Inner_Prefix_Len)
                     and then SES.Valid_Suffix (Req.Suffix, Req.Suffix_Len));

   ---------------------------------------------------------------------------
   --  2. Set_Egress_Targets_Operation (64 + count*72 bytes)
   ---------------------------------------------------------------------------
   procedure Decode_Target_List
     (Raw          : in  Byte_Seq;
      Name_Len_In  : in  Natural;
      Target_Count : in  Natural;
      Name         : out String;
      Targets      : out SIP.Target_List;
      OK           : out Boolean)
   with Global => null,
        Always_Terminates,
        Pre    => Raw'First = 0
                  and then Name'First = 1
                  and then Name'Length = S_P.Maximum_Name_Bytes
                  and then Name_Len_In in 1 .. S_P.Maximum_Name_Bytes
                  and then Target_Count <= S_P.Maximum_Targets_Per_Secret
                  and then Raw'Last >= N32 (S_P.Target_List_Name_Bytes
                                            + Target_Count * S_P.Target_Wire_Entry_Bytes - 1),
        Post   => (if OK then
                     S_P.Valid_Name (Name (1 .. Name_Len_In))
                     and then (for all K in 1 .. Target_Count =>
                                 SIP.Is_Valid_Target (Targets (K))));

   ---------------------------------------------------------------------------
   --  3. Set_Process_Identity_Operation (64 + scope_count*72 bytes)
   ---------------------------------------------------------------------------
   procedure Decode_Process_Identity
     (Raw         : in  Byte_Seq;
      Id_Len_In   : in  Natural;
      Scope_Count : in  Natural;
      Pkg_ID      : out SIP.Identity_String;
      Scopes      : out SIP.Scope_Array;
      OK          : out Boolean)
   with Global => null,
        Always_Terminates,
        Pre    => Raw'First = 0
                  and then Id_Len_In in 1 .. S_P.Maximum_Identity_Bytes
                  and then Scope_Count <= S_P.Maximum_Scopes_Per_Process
                  and then Raw'Last >= N32 (S_P.Policy_Identity_Bytes
                                            + Scope_Count * S_P.Policy_Scope_Entry_Bytes - 1),
        Post   => (if OK then
                     SIP.Is_Valid_Identity (Pkg_ID)
                     and then Pkg_ID.Len = Id_Len_In
                     and then (for all S in 1 .. Scope_Count =>
                                 SIP.Is_Valid_Rule (Scopes (S))));

   ---------------------------------------------------------------------------
   --  4. Store_For_App_Operation (392 + target_count*72 bytes)
   ---------------------------------------------------------------------------
   procedure Decode_Store_For_App
     (Raw          : in  Byte_Seq;
      Name_Len_In  : in  Natural;
      Val_Len_In   : in  Natural;
      Target_Count : in  Natural;
      Holder_ID    : out SIP.Identity_String;
      Name         : out String;
      Value        : out String;
      Targets      : out SIP.Target_List;
      OK           : out Boolean)
   with Global => null,
        Always_Terminates,
        Pre    => Raw'First = 0
                  and then Name'First = 1
                  and then Name'Length = S_P.Maximum_Name_Bytes
                  and then Value'First = 1
                  and then Value'Length = S_P.Maximum_Value_Bytes
                  and then Name_Len_In in 1 .. S_P.Maximum_Name_Bytes
                  and then Val_Len_In in 1 .. S_P.Maximum_Value_Bytes
                  and then Target_Count <= S_P.Maximum_Targets_Per_Secret
                  and then Raw'Last >= N32 (S_P.Store_App_Off_Targets
                                            + Target_Count * S_P.Target_Wire_Entry_Bytes - 1),
        Post   => (if OK then
                     SIP.Is_Valid_Identity (Holder_ID)
                     and then S_P.Valid_Name (Name (1 .. Name_Len_In))
                     and then S_P.Valid_Value (Value (1 .. Val_Len_In))
                     and then (for all K in 1 .. Target_Count =>
                                 SIP.Is_Valid_Target (Targets (K)))
                   else
                     (for all I in Value'Range => Value (I) = Character'Val (0)));

   ---------------------------------------------------------------------------
   --  5. Non-secret Hardware Binding Metadata Codec (.hwmeta, "CBHM" v1)
   ---------------------------------------------------------------------------
   HWMeta_Blob_Bytes : constant N32 := 1_428;
   subtype HWMeta_Buffer is Byte_Seq (0 .. HWMeta_Blob_Bytes - 1);
   type TPM_Blob_Buf is array (0 .. TP.Max_Sealed_Blob_Bytes - 1) of Unsigned_8;

   type HW_Binding_Meta is record
      FIDO2_Active   : Boolean                                      := False;
      FIDO2_Cred_Len : Natural range 0 .. HWP.Max_FIDO2_Cred_ID     := 0;
      FIDO2_Cred_ID  : HWP.Byte_256                                 := [others => 0];
      FIDO2_Salt     : HWP.Byte_32                                  := [others => 0];
      PIV_Active     : Boolean                                      := False;
      PIV_Alg_Code   : Unsigned_8                                   := 16#11#;
      PIV_Peer_Len   : Natural range 0 .. 97                        := 0;
      PIV_Peer_Pub   : HWP.Byte_97                                  := [others => 0];
      TPM_Active     : Boolean                                      := False;
      TPM_Use_PCR11  : Boolean                                      := False;
      TPM_Priv_Len   : Natural range 0 .. TP.Max_Sealed_Blob_Bytes  := 0;
      TPM_Pub_Len    : Natural range 0 .. TP.Max_Sealed_Blob_Bytes  := 0;
      TPM_Priv       : TPM_Blob_Buf                                 := [others => 0];
      TPM_Pub        : TPM_Blob_Buf                                 := [others => 0];
   end record;

   Empty_HW_Meta : constant HW_Binding_Meta := (others => <>);

   procedure Encode_HW_Meta
     (Meta : in  HW_Binding_Meta;
      Buf  : out HWMeta_Buffer)
   with Global => null,
        Always_Terminates,
        Post   => Buf (0) = Byte (Character'Pos ('C'))
                  and then Buf (1) = Byte (Character'Pos ('B'))
                  and then Buf (2) = Byte (Character'Pos ('H'))
                  and then Buf (3) = Byte (Character'Pos ('M'))
                  and then Buf (4) = 1;

   procedure Decode_HW_Meta
     (Buf  : in  Byte_Seq;
      Meta : out HW_Binding_Meta;
      OK   : out Boolean)
   with Global => null,
        Always_Terminates,
        Pre    => Buf'First = 0,
        Post   => (if OK then Buf'Last = HWMeta_Blob_Bytes - 1
                     and then Buf (0) = Byte (Character'Pos ('C'))
                     and then Buf (1) = Byte (Character'Pos ('B'))
                     and then Buf (2) = Byte (Character'Pos ('H'))
                     and then Buf (3) = Byte (Character'Pos ('M'))
                     and then Buf (4) = 1);

end Secrets_Wire_Codec;
