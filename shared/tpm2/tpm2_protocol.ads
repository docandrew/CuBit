------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK TPM 2.0 wire command/response marshaler (BOOT-001.10).
--
--  @description
--  Zero-heap, bounded-buffer TCG TPM 2.0 Library Specification Part 3
--  big-endian command builders and response parsers shared by the native
--  kernel TPM2 CRB/TIS driver, post-hot-swap PCR 11 extension, and userspace
--  PolicyAuthorize FDE sealing & attestation tools.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package TPM2_Protocol with SPARK_Mode, Pure is

   Max_Command_Bytes  : constant := 2048;
   Max_Response_Bytes : constant := 2048;
   Max_Blob_Bytes     : constant := 512;
   Header_Bytes       : constant := 10;
   Max_PCR_Index      : constant := 23;

   subtype PCR_Index is Natural range 0 .. Max_PCR_Index;
   subtype Command_Index is Natural range 0 .. Max_Command_Bytes - 1;
   subtype Command_Length is Natural range 0 .. Max_Command_Bytes;
   subtype Byte_Index is Natural range 0 .. Max_Command_Bytes;
   type Byte_Array is array (Byte_Index range <>) of Unsigned_8;

   subtype Bytes_32 is Byte_Array (0 .. 31);
   subtype Bytes_48 is Byte_Array (0 .. 47);

   --  TPM 2.0 Structure Tags (ST)
   TPM_ST_NO_SESSIONS : constant Unsigned_16 := 16#8001#;
   TPM_ST_SESSIONS    : constant Unsigned_16 := 16#8002#;

   --  TPM 2.0 Algorithm IDs (FIPS 180-4 / FIPS 186-5 / FIPS 197 approved)
   TPM_ALG_AES       : constant Unsigned_16 := 16#0006#;
   TPM_ALG_KEYEDHASH : constant Unsigned_16 := 16#0008#;
   TPM_ALG_SHA256    : constant Unsigned_16 := 16#000B#;
   TPM_ALG_SHA384    : constant Unsigned_16 := 16#000C#;
   TPM_ALG_NULL      : constant Unsigned_16 := 16#0010#;
   TPM_ALG_ECDSA     : constant Unsigned_16 := 16#0018#;
   TPM_ALG_ECC       : constant Unsigned_16 := 16#0023#;
   TPM_ALG_CFB       : constant Unsigned_16 := 16#0043#;

   --  TPM 2.0 NIST ECC Curves
   TPM_ECC_NIST_P256 : constant Unsigned_16 := 16#0003#;
   TPM_ECC_NIST_P384 : constant Unsigned_16 := 16#0004#;

   --  TPM 2.0 Command Codes (CC)
   TPM_CC_NV_Increment     : constant Unsigned_32 := 16#0000_0107#;
   TPM_CC_NV_DefineSpace   : constant Unsigned_32 := 16#0000_012A#;
   TPM_CC_CreatePrimary    : constant Unsigned_32 := 16#0000_0131#;
   TPM_CC_NV_Read          : constant Unsigned_32 := 16#0000_014E#;
   TPM_CC_Create           : constant Unsigned_32 := 16#0000_0153#;
   TPM_CC_Load             : constant Unsigned_32 := 16#0000_0157#;
   TPM_CC_Quote            : constant Unsigned_32 := 16#0000_0158#;
   TPM_CC_Unseal           : constant Unsigned_32 := 16#0000_015E#;
   TPM_CC_FlushContext     : constant Unsigned_32 := 16#0000_0165#;
   TPM_CC_LoadExternal     : constant Unsigned_32 := 16#0000_0167#;
   TPM_CC_PolicyAuthorize  : constant Unsigned_32 := 16#0000_016A#;
   TPM_CC_PolicyAuthValue  : constant Unsigned_32 := 16#0000_016B#;
   TPM_CC_StartAuthSession : constant Unsigned_32 := 16#0000_0176#;
   TPM_CC_VerifySignature  : constant Unsigned_32 := 16#0000_0177#;
   TPM_CC_GetCapability    : constant Unsigned_32 := 16#0000_017A#;
   TPM_CC_GetRandom        : constant Unsigned_32 := 16#0000_017B#;
   TPM_CC_PCR_Read         : constant Unsigned_32 := 16#0000_017E#;
   TPM_CC_PolicyPCR        : constant Unsigned_32 := 16#0000_017F#;
   TPM_CC_PCR_Extend       : constant Unsigned_32 := 16#0000_0182#;
   TPM_CC_PolicyGetDigest  : constant Unsigned_32 := 16#0000_0189#;

   --  TPM 2.0 Reserved Handles & Capabilities
   TPM_RH_OWNER           : constant Unsigned_32 := 16#4000_0001#;
   TPM_RH_NULL            : constant Unsigned_32 := 16#4000_0007#;
   TPM_RS_PW              : constant Unsigned_32 := 16#4000_0009#;
   TPM_SE_HMAC            : constant Unsigned_8  := 16#00#;
   TPM_SE_POLICY          : constant Unsigned_8  := 16#01#;
   TPM_SE_TRIAL           : constant Unsigned_8  := 16#03#;
   TPMA_SESSION_CONTINUE  : constant Unsigned_8  := 16#01#;
   TPMA_SESSION_DECRYPT   : constant Unsigned_8  := 16#20#;
   TPMA_SESSION_ENCRYPT   : constant Unsigned_8  := 16#40#;
   TPM_ST_VERIFIED        : constant Unsigned_16 := 16#8021#;
   TPM_CAP_TPM_PROPERTIES : constant Unsigned_32 := 16#0000_0006#;
   TPM_PT_MANUFACTURER    : constant Unsigned_32 := 16#0000_0105#;
   TPM_PT_FIRMWARE_VER_1  : constant Unsigned_32 := 16#0000_010B#;

   --  TPMA_OBJECT bitflags
   TPMA_FixedTPM            : constant Unsigned_32 := 16#0000_0002#;
   TPMA_FixedParent         : constant Unsigned_32 := 16#0000_0010#;
   TPMA_SensitiveDataOrigin : constant Unsigned_32 := 16#0000_0020#;
   TPMA_UserWithAuth        : constant Unsigned_32 := 16#0000_0040#;
   TPMA_NoDA                : constant Unsigned_32 := 16#0000_0400#;
   TPMA_Restricted          : constant Unsigned_32 := 16#0001_0000#;
   TPMA_Decrypt             : constant Unsigned_32 := 16#0002_0000#;
   TPMA_Sign                : constant Unsigned_32 := 16#0004_0000#;

   --  TPMA_NV bitflags (NT=Counter=1 in bits 7..4, OWNERWRITE/POLICYWRITE/OWNERREAD/NO_DA)
   TPMA_NV_OWNERWRITE  : constant Unsigned_32 := 16#0000_0002#;
   TPMA_NV_POLICYWRITE : constant Unsigned_32 := 16#0000_0008#;
   TPMA_NV_COUNTER     : constant Unsigned_32 := 16#0000_0010#;
   TPMA_NV_OWNERREAD   : constant Unsigned_32 := 16#0002_0000#;
   TPMA_NV_NO_DA       : constant Unsigned_32 := 16#0200_0000#;

   --  Measured-boot PCR mask for vault KEK & NV anti-rollback policy binding:
   --  PCR 0 (UEFI/SRTM) | PCR 2 (Option ROM) | PCR 4 (Bootloader/Kernel)
   --  | PCR 7 (Secure Boot) | PCR 11 (CuBit post-boot / hot-swap measurement).
   Boot_PCR_Mask       : constant Unsigned_32 := 16#0000_0895#;

   --  TPM 2.0 Response Codes
   TPM_RC_SUCCESS : constant Unsigned_32 := 16#0000_0000#;

   type Response_Header is record
      Valid         : Boolean     := False;
      Tag           : Unsigned_16 := 0;
      Response_Size : Unsigned_32 := 0;
      Response_Code : Unsigned_32 := 0;
   end record;

   --  Parse and bounds-check a 10-byte TPM2 response header.
   function Parse_Response_Header (Resp : Byte_Array) return Response_Header
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes,
        Post => (if Parse_Response_Header'Result.Valid then
                   Parse_Response_Header'Result.Response_Size >= Header_Bytes
                   and then Parse_Response_Header'Result.Response_Size <= Unsigned_32 (Resp'Length));

   --  Build TPM2_GetCapability (TPM_CAP_TPM_PROPERTIES, Property, count=1).
   procedure Build_Get_Capability
     (Property : Unsigned_32;
      Out_Buf  : out Byte_Array;
      Out_Len  : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 22 .. Max_Command_Bytes,
        Post => Out_Len = 22 and then Out_Len <= Out_Buf'Length;

   procedure Parse_Get_Capability_Property
     (Resp     : Byte_Array;
      Property : out Unsigned_32;
      Value    : out Unsigned_32;
      OK       : out Boolean)
   with Pre => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes;

   --  Build TPM2_GetRandom (1 .. 48 bytes).
   procedure Build_Get_Random
     (Num_Bytes : Positive;
      Out_Buf   : out Byte_Array;
      Out_Len   : out Natural)
   with Pre  => Num_Bytes <= 48 and then Out_Buf'First = 0 and then Out_Buf'Length in 12 .. Max_Command_Bytes,
        Post => Out_Len = 12 and then Out_Len <= Out_Buf'Length;

   procedure Parse_Get_Random
     (Resp    : Byte_Array;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      OK      : out Boolean)
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes
                and then Out_Buf'First = 0 and then Out_Buf'Length in 48 .. Max_Command_Bytes,
        Post => Out_Len <= 48 and then Out_Len <= Out_Buf'Length;

   --  Build TPM2_PCR_Read for a single PCR in either SHA-256 or SHA-384 bank.
   procedure Build_PCR_Read
     (PCR      : PCR_Index;
      Hash_Alg : Unsigned_16;
      Out_Buf  : out Byte_Array;
      Out_Len  : out Natural)
   with Pre  => Hash_Alg in TPM_ALG_SHA256 | TPM_ALG_SHA384
                and then Out_Buf'First = 0 and then Out_Buf'Length in 20 .. Max_Command_Bytes,
        Post => Out_Len = 20 and then Out_Len <= Out_Buf'Length;

   procedure Parse_PCR_Read_SHA256
     (Resp           : Byte_Array;
      Update_Counter : out Unsigned_32;
      Digest         : out Bytes_32;
      OK             : out Boolean)
   with Pre => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes;

   procedure Parse_PCR_Read_SHA384
     (Resp           : Byte_Array;
      Update_Counter : out Unsigned_32;
      Digest         : out Bytes_48;
      OK             : out Boolean)
   with Pre => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes;

   --  Build TPM2_PCR_Extend for a single PCR (SHA-256 only = 65 bytes).
   procedure Build_PCR_Extend_SHA256
     (PCR     : PCR_Index;
      Digest  : Bytes_32;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 65 .. Max_Command_Bytes,
        Post => Out_Len = 65 and then Out_Len <= Out_Buf'Length;

   --  Build TPM2_PCR_Extend updating BOTH SHA-256 and SHA-384 banks (115 bytes).
   procedure Build_PCR_Extend_Dual
     (PCR      : PCR_Index;
      Dig_256  : Bytes_32;
      Dig_384  : Bytes_48;
      Out_Buf  : out Byte_Array;
      Out_Len  : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 115 .. Max_Command_Bytes,
        Post => Out_Len = 115 and then Out_Len <= Out_Buf'Length;

   function Parse_Simple_Success (Resp : Byte_Array) return Boolean
   with Pre => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes;

   --  Build TPM2_PolicyPCR (for PolicyAuthorize signed PCR-11 FDE sealing).
   procedure Build_Policy_PCR_SHA256
     (Policy_Session : Unsigned_32;
      PCR            : PCR_Index;
      Expected_Hash  : Bytes_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 58 .. Max_Command_Bytes,
        Post => Out_Len = 58 and then Out_Len <= Out_Buf'Length;

   --  Build TPM2_PolicyAuthorize (binds a signed approvedPolicy digest to an
   --  authority keySign name + TPMT_TK_VERIFIED ticket for upgrade-safe FDE).
   procedure Build_Policy_Authorize_SHA256
     (Policy_Session  : Unsigned_32;
      Approved_Policy : Bytes_32;
      Key_Sign_Name   : Byte_Array;
      Ticket_Digest   : Bytes_32;
      Hierarchy       : Unsigned_32;
      Out_Buf         : out Byte_Array;
      Out_Len         : out Natural)
   with Pre  => Key_Sign_Name'First = 0
                and then Key_Sign_Name'Length in 1 .. 68
                and then Out_Buf'First = 0
                and then Out_Buf'Length in 160 .. Max_Command_Bytes,
        Post => Out_Len >= 92 and then Out_Len <= Out_Buf'Length;

   --  Build TPM2_PolicyPCR with empty pcrDigest (live hardware PCR snapshot)
   --  over an arbitrary 24-bit SHA-256 PCR_Mask (e.g., Boot_PCR_Mask).
   procedure Build_Policy_PCR_Mask_SHA256
     (Policy_Session : Unsigned_32;
      PCR_Mask       : Unsigned_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   with Pre  => (PCR_Mask and 16#FF00_0000#) = 0
                and then PCR_Mask /= 0
                and then Out_Buf'First = 0 and then Out_Buf'Length in 26 .. Max_Command_Bytes,
        Post => Out_Len = 26 and then Out_Len <= Out_Buf'Length;

   --  Build TPM2_StartAuthSession (unbound, unsalted policy or trial session, SHA-256).
   procedure Build_Start_Auth_Session
     (Nonce_Caller : Bytes_32;
      Session_Type : Unsigned_8;
      Out_Buf      : out Byte_Array;
      Out_Len      : out Natural)
   with Pre  => Session_Type in TPM_SE_POLICY | TPM_SE_TRIAL
                and then Out_Buf'First = 0 and then Out_Buf'Length in 60 .. Max_Command_Bytes,
        Post => Out_Len = 59 and then Out_Len <= Out_Buf'Length;

   procedure Build_Start_Policy_Session
     (Nonce_Caller : Bytes_32;
      Out_Buf      : out Byte_Array;
      Out_Len      : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 60 .. Max_Command_Bytes,
        Post => Out_Len = 59 and then Out_Len <= Out_Buf'Length;

   procedure Parse_Start_Session_Handle
     (Resp   : Byte_Array;
      Handle : out Unsigned_32;
      OK     : out Boolean)
   with Pre => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes;

   procedure Build_Flush_Context
     (Handle  : Unsigned_32;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 16 .. Max_Command_Bytes,
        Post => Out_Len = 14 and then Out_Len <= Out_Buf'Length;

   --  Build TPM2_Quote (signs PCR 11 SHA-256 selection + nonce with AK handle).
   procedure Build_Quote_SHA256
     (Sign_Handle : Unsigned_32;
      PCR         : PCR_Index;
      Nonce       : Bytes_32;
      Out_Buf     : out Byte_Array;
      Out_Len     : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 75 .. Max_Command_Bytes,
        Post => Out_Len = 73 and then Out_Len <= Out_Buf'Length;

   ---------------------------------------------------------------------------
   --  SEC-029.4: Hardware Vault Sealing, Policy & Anti-Rollback NV Counters
   ---------------------------------------------------------------------------

   --  Build TPM2_CreatePrimary for standard ECC P-256 SRK under TPM_RH_OWNER.
   procedure Build_Create_Primary_SRK
     (Out_Buf : out Byte_Array;
      Out_Len : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 67 .. Max_Command_Bytes,
        Post => Out_Len = 67 and then Out_Len <= Out_Buf'Length;

   procedure Parse_Create_Primary_Handle
     (Resp   : Byte_Array;
      Handle : out Unsigned_32;
      OK     : out Boolean)
   with Pre => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes;

   --  SEC-029.6 Wave 3: Extract SRK handle + ECC NIST P-256 (X, Y) public point
   --  from TPM2_CreatePrimary for salted ECDH AES-128-CFB parameter encryption.
   procedure Parse_Create_Primary_SRK_Pub
     (Resp   : Byte_Array;
      Handle : out Unsigned_32;
      SRK_X  : out Bytes_32;
      SRK_Y  : out Bytes_32;
      OK     : out Boolean)
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes,
        Post => (if not OK then Handle = 0
                   and then (for all I in SRK_X'Range => SRK_X (I) = 0)
                   and then (for all I in SRK_Y'Range => SRK_Y (I) = 0));

   --  Build salted TPM2_StartAuthSession (tpmKey=SRK, encryptedSalt=P256 Q_e,
   --  symmetric=AES-128-CFB, authHash=SHA-256, sessionType=TPM_SE_HMAC).
   procedure Build_Start_Salted_AES_Session
     (SRK_Handle   : Unsigned_32;
      Nonce_Caller : Bytes_32;
      Ephem_X      : Bytes_32;
      Ephem_Y      : Bytes_32;
      Out_Buf      : out Byte_Array;
      Out_Len      : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 131 .. Max_Command_Bytes,
        Post => Out_Len = 131 and then Out_Len <= Out_Buf'Length;

   procedure Parse_Start_Session_With_Nonce
     (Resp      : Byte_Array;
      Handle    : out Unsigned_32;
      Nonce_TPM : out Bytes_32;
      OK        : out Boolean)
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes,
        Post => (if not OK then Handle = 0
                   and then (for all I in Nonce_TPM'Range => Nonce_TPM (I) = 0));

   --  Build TPM2_Create with 2-session auth (SRK PW + TPMA_SESSION_DECRYPT)
   --  carrying AES-128-CFB encrypted 36-byte inSensitive (zero plaintext on bus!).
   procedure Build_Create_Sealed_Encrypted
     (Parent_Handle : Unsigned_32;
      Enc_Sens_36   : Byte_Array;
      Policy_Digest : Bytes_32;
      Param_Session : Unsigned_32;
      Nonce_Caller  : Bytes_32;
      Out_Buf       : out Byte_Array;
      Out_Len       : out Natural)
   with Pre  => Enc_Sens_36'First = 0 and then Enc_Sens_36'Length = 36
                and then Out_Buf'First = 0 and then Out_Buf'Length in 160 .. Max_Command_Bytes,
        Post => Out_Len = 160 and then Out_Len <= Out_Buf'Length;

   --  Build TPM2_Unseal with 2-session auth (Policy_Session + TPMA_SESSION_ENCRYPT).
   procedure Build_Unseal_Encrypted
     (Item_Handle    : Unsigned_32;
      Policy_Session : Unsigned_32;
      Param_Session  : Unsigned_32;
      Nonce_Caller   : Bytes_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 68 .. Max_Command_Bytes,
        Post => Out_Len = 68 and then Out_Len <= Out_Buf'Length;

   --  Parse TPM2_Unseal encrypted response (32B ciphertext + Nonce_TPM_Resp).
   procedure Parse_Unseal_Encrypted_32
     (Resp           : Byte_Array;
      Enc_Secret     : out Bytes_32;
      Nonce_TPM_Resp : out Bytes_32;
      OK             : out Boolean)
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes,
        Post => (if not OK then
                   (for all I in Enc_Secret'Range => Enc_Secret (I) = 0)
                   and then (for all I in Nonce_TPM_Resp'Range => Nonce_TPM_Resp (I) = 0));

   --  Build TPM2_Create for a sealed 32-byte keyedhash object under SRK.
   --  If Use_Policy is True, sets authPolicy = Policy_Digest and clears
   --  TPMA_UserWithAuth so unsealing requires satisfying the policy session.
   procedure Build_Create_Sealed
     (Parent_Handle : Unsigned_32;
      Secret        : Bytes_32;
      Use_Policy    : Boolean;
      Policy_Digest : Bytes_32;
      Out_Buf       : out Byte_Array;
      Out_Len       : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 119 .. Max_Command_Bytes,
        Post => Out_Len in 87 .. 119 and then Out_Len <= Out_Buf'Length;

   --  Parse TPM2_Create response into opaque TPM2B_PRIVATE and TPM2B_PUBLIC
   --  blobs (without the outer 2-byte length prefix).
   procedure Parse_Create_Blobs
     (Resp     : Byte_Array;
      Priv_Buf : out Byte_Array;
      Priv_Len : out Natural;
      Pub_Buf  : out Byte_Array;
      Pub_Len  : out Natural;
      OK       : out Boolean)
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes
                and then Priv_Buf'First = 0 and then Priv_Buf'Length in Max_Blob_Bytes .. Max_Response_Bytes
                and then Pub_Buf'First = 0 and then Pub_Buf'Length in Max_Blob_Bytes .. Max_Response_Bytes,
        Post => (if OK then Priv_Len in 1 .. Max_Blob_Bytes and then Pub_Len in 1 .. Max_Blob_Bytes
                 else Priv_Len = 0 and then Pub_Len = 0);

   --  Build TPM2_Load for a sealed (Priv_Blob, Pub_Blob) pair under Parent_Handle.
   procedure Build_Load
     (Parent_Handle : Unsigned_32;
      Priv_Blob     : Byte_Array;
      Pub_Blob      : Byte_Array;
      Out_Buf       : out Byte_Array;
      Out_Len       : out Natural)
   with Pre  => Priv_Blob'First = 0 and then Priv_Blob'Length in 1 .. Max_Blob_Bytes
                and then Pub_Blob'First = 0 and then Pub_Blob'Length in 1 .. Max_Blob_Bytes
                and then Out_Buf'First = 0
                and then Out_Buf'Length in (31 + Priv_Blob'Length + Pub_Blob'Length) .. Max_Command_Bytes,
        Post => Out_Len = 31 + Priv_Blob'Length + Pub_Blob'Length
                and then Out_Len <= Out_Buf'Length;

   procedure Parse_Load_Handle
     (Resp   : Byte_Array;
      Handle : out Unsigned_32;
      OK     : out Boolean)
   with Pre => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes;

   --  Build TPM2_Unseal for Item_Handle using Session_Handle (TPM_RS_PW or a
   --  satisfied policy session handle).
   procedure Build_Unseal
     (Item_Handle    : Unsigned_32;
      Session_Handle : Unsigned_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 32 .. Max_Command_Bytes,
        Post => Out_Len = 27 and then Out_Len <= Out_Buf'Length;

   --  Parse TPM2_Unseal response for a 32-byte sealed vault secret.
   procedure Parse_Unseal_32
     (Resp   : Byte_Array;
      Secret : out Bytes_32;
      OK     : out Boolean)
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes,
        Post => (if not OK then (for all I in Secret'Range => Secret (I) = 0));

   --  Build TPM2_PolicyGetDigest & TPM2_PolicyAuthValue.
   procedure Build_Policy_Get_Digest
     (Policy_Session : Unsigned_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 16 .. Max_Command_Bytes,
        Post => Out_Len = 14 and then Out_Len <= Out_Buf'Length;

   procedure Parse_Policy_Get_Digest_SHA256
     (Resp   : Byte_Array;
      Digest : out Bytes_32;
      OK     : out Boolean)
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes,
        Post => (if not OK then (for all I in Digest'Range => Digest (I) = 0));

   procedure Build_Policy_Auth_Value
     (Policy_Session : Unsigned_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 16 .. Max_Command_Bytes,
        Post => Out_Len = 14 and then Out_Len <= Out_Buf'Length;

   --  Build TPM2_LoadExternal for an ECC NIST P-256 ECDSA-SHA256 authority key.
   procedure Build_Load_External_ECC_P256
     (Qx      : Bytes_32;
      Qy      : Bytes_32;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 106 .. Max_Command_Bytes,
        Post => Out_Len = 106 and then Out_Len <= Out_Buf'Length;

   procedure Parse_Load_External
     (Resp     : Byte_Array;
      Handle   : out Unsigned_32;
      Name_Buf : out Byte_Array;
      Name_Len : out Natural;
      OK       : out Boolean)
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes
                and then Name_Buf'First = 0 and then Name_Buf'Length in 68 .. Max_Response_Bytes,
        Post => (if OK then Handle /= 0 and then Name_Len in 1 .. 68
                 else Handle = 0 and then Name_Len = 0);

   --  Build TPM2_VerifySignature (ECDSA P-256 / SHA-256) and parse TPMT_TK_VERIFIED.
   procedure Build_Verify_Signature_ECDSA_P256
     (Key_Handle : Unsigned_32;
      Digest     : Bytes_32;
      Sig_R      : Bytes_32;
      Sig_S      : Bytes_32;
      Out_Buf    : out Byte_Array;
      Out_Len    : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 128 .. Max_Command_Bytes,
        Post => Out_Len = 120 and then Out_Len <= Out_Buf'Length;

   procedure Parse_Verify_Signature_Ticket
     (Resp          : Byte_Array;
      Hierarchy     : out Unsigned_32;
      Ticket_Digest : out Bytes_32;
      OK            : out Boolean)
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes,
        Post => (if not OK then Hierarchy = 0
                   and then (for all I in Ticket_Digest'Range => Ticket_Digest (I) = 0));

   --  TPM 2.0 NV Monotonic 64-bit Anti-Rollback Counter commands.
   --  When Use_Policy is True, sets TPMA_NV_POLICYWRITE (clearing OWNERWRITE)
   --  and embeds 32-byte authPolicy so an Evil Maid cannot increment or tamper
   --  with the NV counter without satisfying the measured-boot PCR policy.
   procedure Build_NV_Define_Counter
     (NV_Index      : Unsigned_32;
      Out_Buf       : out Byte_Array;
      Out_Len       : out Natural;
      Use_Policy    : Boolean  := False;
      Policy_Digest : Bytes_32 := [others => 0])
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 77 .. Max_Command_Bytes,
        Post => Out_Len in 45 .. 77
                and then Out_Len = (if Use_Policy then 77 else 45)
                and then Out_Len <= Out_Buf'Length;

   procedure Build_NV_Increment
     (NV_Index       : Unsigned_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural;
      Auth_Handle    : Unsigned_32 := TPM_RH_OWNER;
      Session_Handle : Unsigned_32 := TPM_RS_PW)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 36 .. Max_Command_Bytes,
        Post => Out_Len = 31 and then Out_Len <= Out_Buf'Length;

   procedure Build_NV_Read_U64
     (NV_Index : Unsigned_32;
      Out_Buf  : out Byte_Array;
      Out_Len  : out Natural)
   with Pre  => Out_Buf'First = 0 and then Out_Buf'Length in 40 .. Max_Command_Bytes,
        Post => Out_Len = 35 and then Out_Len <= Out_Buf'Length;

   procedure Parse_NV_Read_U64
     (Resp  : Byte_Array;
      Value : out Unsigned_64;
      OK    : out Boolean)
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes,
        Post => (if not OK then Value = 0);

end TPM2_Protocol;
