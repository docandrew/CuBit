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

   Max_Command_Bytes  : constant := 1024;
   Max_Response_Bytes : constant := 1024;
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

   --  TPM 2.0 Algorithm IDs (FIPS 180-4 approved hash banks)
   TPM_ALG_SHA256 : constant Unsigned_16 := 16#000B#;
   TPM_ALG_SHA384 : constant Unsigned_16 := 16#000C#;
   TPM_ALG_NULL   : constant Unsigned_16 := 16#0010#;

   --  TPM 2.0 Command Codes (CC)
   TPM_CC_Quote            : constant Unsigned_32 := 16#0000_0158#;
   TPM_CC_FlushContext     : constant Unsigned_32 := 16#0000_0165#;
   TPM_CC_PolicyAuthorize  : constant Unsigned_32 := 16#0000_016A#;
   TPM_CC_StartAuthSession : constant Unsigned_32 := 16#0000_0176#;
   TPM_CC_GetCapability    : constant Unsigned_32 := 16#0000_017A#;
   TPM_CC_GetRandom        : constant Unsigned_32 := 16#0000_017B#;
   TPM_CC_PCR_Read         : constant Unsigned_32 := 16#0000_017E#;
   TPM_CC_PolicyPCR        : constant Unsigned_32 := 16#0000_017F#;
   TPM_CC_PCR_Extend       : constant Unsigned_32 := 16#0000_0182#;

   --  TPM 2.0 Reserved Handles & Capabilities
   TPM_RH_NULL            : constant Unsigned_32 := 16#4000_0007#;
   TPM_RS_PW              : constant Unsigned_32 := 16#4000_0009#;
   TPM_SE_POLICY          : constant Unsigned_8  := 16#01#;
   TPM_CAP_TPM_PROPERTIES : constant Unsigned_32 := 16#0000_0006#;
   TPM_PT_MANUFACTURER    : constant Unsigned_32 := 16#0000_0105#;
   TPM_PT_FIRMWARE_VER_1  : constant Unsigned_32 := 16#0000_010B#;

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

   --  Build TPM2_StartAuthSession (unbound, unsalted policy session, SHA-256).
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

end TPM2_Protocol;
