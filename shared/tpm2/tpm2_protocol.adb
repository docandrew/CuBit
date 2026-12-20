------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body TPM2_Protocol with SPARK_Mode is

   procedure Put_BE16 (Buf : in out Byte_Array; Off : Natural; V : Unsigned_16)
   with Pre => Buf'First = 0 and then Buf'Length >= 2 and then Off <= Buf'Length - 2
   is
   begin
      Buf (Off)     := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
      Buf (Off + 1) := Unsigned_8 (V and 16#FF#);
   end Put_BE16;

   procedure Put_BE32 (Buf : in out Byte_Array; Off : Natural; V : Unsigned_32)
   with Pre => Buf'First = 0 and then Buf'Length >= 4 and then Off <= Buf'Length - 4
   is
   begin
      Buf (Off)     := Unsigned_8 (Shift_Right (V, 24) and 16#FF#);
      Buf (Off + 1) := Unsigned_8 (Shift_Right (V, 16) and 16#FF#);
      Buf (Off + 2) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
      Buf (Off + 3) := Unsigned_8 (V and 16#FF#);
   end Put_BE32;

   function Get_BE16 (Buf : Byte_Array; Off : Natural) return Unsigned_16 is
     (Shift_Left (Unsigned_16 (Buf (Off)), 8) or Unsigned_16 (Buf (Off + 1)))
   with Pre => Buf'First = 0 and then Buf'Length >= 2 and then Off <= Buf'Length - 2;

   function Get_BE32 (Buf : Byte_Array; Off : Natural) return Unsigned_32 is
     (Shift_Left (Unsigned_32 (Buf (Off)), 24)
      or Shift_Left (Unsigned_32 (Buf (Off + 1)), 16)
      or Shift_Left (Unsigned_32 (Buf (Off + 2)), 8)
      or Unsigned_32 (Buf (Off + 3)))
   with Pre => Buf'First = 0 and then Buf'Length >= 4 and then Off <= Buf'Length - 4;

   procedure Write_Header
     (Buf  : in out Byte_Array;
      Tag  : Unsigned_16;
      Size : Unsigned_32;
      Code : Unsigned_32)
   with Pre => Buf'First = 0 and then Buf'Length >= Header_Bytes
   is
   begin
      Put_BE16 (Buf, 0, Tag);
      Put_BE32 (Buf, 2, Size);
      Put_BE32 (Buf, 6, Code);
   end Write_Header;

   procedure Write_Single_PCR_Selection
     (Buf      : in out Byte_Array;
      Off      : Natural;
      Hash_Alg : Unsigned_16;
      PCR      : PCR_Index)
   with Pre => Buf'First = 0 and then Buf'Length >= 10 and then Off <= Buf'Length - 10
   is
      Byte_Idx : constant Natural := PCR / 8;
      Bit_Mask : constant Unsigned_8 := Shift_Left (Unsigned_8'(1), PCR mod 8);
   begin
      Put_BE32 (Buf, Off, 1);            --  TPML_PCR_SELECTION.count = 1
      Put_BE16 (Buf, Off + 4, Hash_Alg); --  hash
      Buf (Off + 6) := 3;                --  sizeofSelect = 3 (PCR 0..23)
      Buf (Off + 7) := 0;
      Buf (Off + 8) := 0;
      Buf (Off + 9) := 0;
      Buf (Off + 7 + Byte_Idx) := Bit_Mask;
   end Write_Single_PCR_Selection;

   function Parse_Response_Header (Resp : Byte_Array) return Response_Header is
      H : Response_Header := (others => <>);
   begin
      if Resp'Length < Header_Bytes then
         return H;
      end if;
      H.Tag           := Get_BE16 (Resp, 0);
      H.Response_Size := Get_BE32 (Resp, 2);
      H.Response_Code := Get_BE32 (Resp, 6);
      if H.Tag in TPM_ST_NO_SESSIONS | TPM_ST_SESSIONS
        and then H.Response_Size >= Header_Bytes
        and then H.Response_Size <= Unsigned_32 (Resp'Length)
      then
         H.Valid := True;
      end if;
      return H;
   end Parse_Response_Header;

   function Parse_Simple_Success (Resp : Byte_Array) return Boolean is
      H : constant Response_Header := Parse_Response_Header (Resp);
   begin
      return H.Valid and then H.Response_Code = TPM_RC_SUCCESS;
   end Parse_Simple_Success;

   procedure Build_Get_Capability
     (Property : Unsigned_32;
      Out_Buf  : out Byte_Array;
      Out_Len  : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 22, TPM_CC_GetCapability);
      Put_BE32 (Out_Buf, 10, TPM_CAP_TPM_PROPERTIES);
      Put_BE32 (Out_Buf, 14, Property);
      Put_BE32 (Out_Buf, 18, 1);
      Out_Len := 22;
   end Build_Get_Capability;

   procedure Parse_Get_Capability_Property
     (Resp     : Byte_Array;
      Property : out Unsigned_32;
      Value    : out Unsigned_32;
      OK       : out Boolean)
   is
      H : constant Response_Header := Parse_Response_Header (Resp);
   begin
      Property := 0;
      Value    := 0;
      OK       := False;
      --  Header(10) + moreData(1) + capability(4) + count(4) + prop(4) + val(4) = 27
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Response_Size < 27
      then
         return;
      end if;
      if Get_BE32 (Resp, 11) /= TPM_CAP_TPM_PROPERTIES
        or else Get_BE32 (Resp, 15) < 1
      then
         return;
      end if;
      Property := Get_BE32 (Resp, 19);
      Value    := Get_BE32 (Resp, 23);
      OK       := True;
   end Parse_Get_Capability_Property;

   procedure Build_Get_Random
     (Num_Bytes : Positive;
      Out_Buf   : out Byte_Array;
      Out_Len   : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 12, TPM_CC_GetRandom);
      Put_BE16 (Out_Buf, 10, Unsigned_16 (Num_Bytes));
      Out_Len := 12;
   end Build_Get_Random;

   procedure Parse_Get_Random
     (Resp    : Byte_Array;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      OK      : out Boolean)
   is
      H   : constant Response_Header := Parse_Response_Header (Resp);
      Len : Natural;
   begin
      Out_Buf := [others => 0];
      Out_Len := 0;
      OK      := False;
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Response_Size < 12
      then
         return;
      end if;
      Len := Natural (Get_BE16 (Resp, 10));
      if Len = 0 or else Len > 48 or else Unsigned_32 (12 + Len) > H.Response_Size then
         return;
      end if;
      for I in 0 .. Len - 1 loop
         Out_Buf (I) := Resp (12 + I);
      end loop;
      Out_Len := Len;
      OK      := True;
   end Parse_Get_Random;

   procedure Build_PCR_Read
     (PCR      : PCR_Index;
      Hash_Alg : Unsigned_16;
      Out_Buf  : out Byte_Array;
      Out_Len  : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 20, TPM_CC_PCR_Read);
      Write_Single_PCR_Selection (Out_Buf, 10, Hash_Alg, PCR);
      Out_Len := 20;
   end Build_PCR_Read;

   procedure Locate_First_PCR_Digest
     (Resp           : Byte_Array;
      Expected_Len   : Positive;
      Update_Counter : out Unsigned_32;
      Digest_Off     : out Natural;
      OK             : out Boolean)
   with Pre  => Resp'First = 0 and then Resp'Length <= Max_Response_Bytes
                and then Expected_Len <= 48,
        Post => (if OK then
                   Digest_Off <= Resp'Length
                   and then Expected_Len <= Resp'Length - Digest_Off
                 else Digest_Off = 0)
   is
      H         : constant Response_Header := Parse_Response_Header (Resp);
      Limit     : Natural;
      Pos       : Natural;
      Sel_Count : Unsigned_32;
      Val_Count : Unsigned_32;
      Dig_Size  : Natural;
   begin
      Update_Counter := 0;
      Digest_Off     := 0;
      OK             := False;
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS then
         return;
      end if;
      Limit := Natural (H.Response_Size);
      if Limit < 18 then
         return;
      end if;
      Update_Counter := Get_BE32 (Resp, 10);
      Sel_Count      := Get_BE32 (Resp, 14);
      Pos            := 18;
      if Sel_Count > 16 then
         return;
      end if;
      for S in 1 .. Natural (Sel_Count) loop
         pragma Loop_Invariant (Pos <= Limit and then Limit <= Resp'Length);
         if Limit - Pos < 3 then
            return;
         end if;
         declare
            Sel_Sz : constant Natural := Natural (Resp (Pos + 2));
         begin
            if Sel_Sz > 8 or else Limit - Pos < 3 + Sel_Sz then
               return;
            end if;
            Pos := Pos + 3 + Sel_Sz;
         end;
      end loop;
      if Pos > Limit or else Limit - Pos < 6 then
         return;
      end if;
      Val_Count := Get_BE32 (Resp, Pos);
      Pos := Pos + 4;
      if Val_Count = 0 or else Limit - Pos < 2 then
         return;
      end if;
      Dig_Size := Natural (Get_BE16 (Resp, Pos));
      Pos := Pos + 2;
      if Dig_Size /= Expected_Len or else Limit - Pos < Expected_Len then
         return;
      end if;
      Digest_Off := Pos;
      OK         := True;
   end Locate_First_PCR_Digest;

   procedure Parse_PCR_Read_SHA256
     (Resp           : Byte_Array;
      Update_Counter : out Unsigned_32;
      Digest         : out Bytes_32;
      OK             : out Boolean)
   is
      Off : Natural;
   begin
      Digest := [others => 0];
      Locate_First_PCR_Digest (Resp, 32, Update_Counter, Off, OK);
      if OK then
         for I in 0 .. 31 loop
            Digest (I) := Resp (Off + I);
         end loop;
      end if;
   end Parse_PCR_Read_SHA256;

   procedure Parse_PCR_Read_SHA384
     (Resp           : Byte_Array;
      Update_Counter : out Unsigned_32;
      Digest         : out Bytes_48;
      OK             : out Boolean)
   is
      Off : Natural;
   begin
      Digest := [others => 0];
      Locate_First_PCR_Digest (Resp, 48, Update_Counter, Off, OK);
      if OK then
         for I in 0 .. 47 loop
            Digest (I) := Resp (Off + I);
         end loop;
      end if;
   end Parse_PCR_Read_SHA384;

   procedure Write_Empty_PW_Auth (Buf : in out Byte_Array; Off : Natural)
   with Pre => Buf'First = 0 and then Buf'Length >= 13 and then Off <= Buf'Length - 13
   is
   begin
      Put_BE32 (Buf, Off, 9);              --  authorizationSize = 9
      Put_BE32 (Buf, Off + 4, TPM_RS_PW);  --  sessionHandle = TPM_RS_PW
      Put_BE16 (Buf, Off + 8, 0);          --  nonce.size = 0
      Buf (Off + 10) := 0;                 --  sessionAttributes = 0
      Put_BE16 (Buf, Off + 11, 0);         --  hmac.size = 0
   end Write_Empty_PW_Auth;

   procedure Build_PCR_Extend_SHA256
     (PCR     : PCR_Index;
      Digest  : Bytes_32;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_SESSIONS, 65, TPM_CC_PCR_Extend);
      Put_BE32 (Out_Buf, 10, Unsigned_32 (PCR));
      Write_Empty_PW_Auth (Out_Buf, 14);
      Put_BE32 (Out_Buf, 27, 1);              --  TPML_DIGEST_VALUES.count = 1
      Put_BE16 (Out_Buf, 31, TPM_ALG_SHA256); --  hashAlg = SHA256
      for I in 0 .. 31 loop
         Out_Buf (33 + I) := Digest (I);
      end loop;
      Out_Len := 65;
   end Build_PCR_Extend_SHA256;

   procedure Build_PCR_Extend_Dual
     (PCR      : PCR_Index;
      Dig_256  : Bytes_32;
      Dig_384  : Bytes_48;
      Out_Buf  : out Byte_Array;
      Out_Len  : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_SESSIONS, 115, TPM_CC_PCR_Extend);
      Put_BE32 (Out_Buf, 10, Unsigned_32 (PCR));
      Write_Empty_PW_Auth (Out_Buf, 14);
      Put_BE32 (Out_Buf, 27, 2);              --  TPML_DIGEST_VALUES.count = 2
      Put_BE16 (Out_Buf, 31, TPM_ALG_SHA256);
      for I in 0 .. 31 loop
         Out_Buf (33 + I) := Dig_256 (I);
      end loop;
      Put_BE16 (Out_Buf, 65, TPM_ALG_SHA384);
      for I in 0 .. 47 loop
         Out_Buf (67 + I) := Dig_384 (I);
      end loop;
      Out_Len := 115;
   end Build_PCR_Extend_Dual;

   procedure Build_Policy_PCR_SHA256
     (Policy_Session : Unsigned_32;
      PCR            : PCR_Index;
      Expected_Hash  : Bytes_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      --  Header(10) + policySession(4) + pcrDigest(2+32) + pcrs(10) = 58
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 58, TPM_CC_PolicyPCR);
      Put_BE32 (Out_Buf, 10, Policy_Session);
      Put_BE16 (Out_Buf, 14, 32);
      for I in 0 .. 31 loop
         Out_Buf (16 + I) := Expected_Hash (I);
      end loop;
      Write_Single_PCR_Selection (Out_Buf, 48, TPM_ALG_SHA256, PCR);
      Out_Len := 58;
   end Build_Policy_PCR_SHA256;

   procedure Build_Policy_Authorize_SHA256
     (Policy_Session  : Unsigned_32;
      Approved_Policy : Bytes_32;
      Key_Sign_Name   : Byte_Array;
      Ticket_Digest   : Bytes_32;
      Hierarchy       : Unsigned_32;
      Out_Buf         : out Byte_Array;
      Out_Len         : out Natural)
   is
      Pos   : Natural;
      Total : constant Natural := 10 + 4 + 34 + 2 + 2 + Key_Sign_Name'Length + 2 + 4 + 2 + 32;
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, Unsigned_32 (Total), TPM_CC_PolicyAuthorize);
      Put_BE32 (Out_Buf, 10, Policy_Session);
      --  approvedPolicy (TPM2B_DIGEST)
      Put_BE16 (Out_Buf, 14, 32);
      for I in 0 .. 31 loop
         Out_Buf (16 + I) := Approved_Policy (I);
      end loop;
      --  policyRef (empty TPM2B_NONCE)
      Put_BE16 (Out_Buf, 48, 0);
      --  keySign (TPM2B_NAME)
      Put_BE16 (Out_Buf, 50, Unsigned_16 (Key_Sign_Name'Length));
      for I in 0 .. Key_Sign_Name'Length - 1 loop
         Out_Buf (52 + I) := Key_Sign_Name (I);
      end loop;
      Pos := 52 + Key_Sign_Name'Length;
      --  checkTicket (TPMT_TK_VERIFIED: tag=0x8021, hierarchy, digest)
      Put_BE16 (Out_Buf, Pos, 16#8021#);
      Put_BE32 (Out_Buf, Pos + 2, Hierarchy);
      Put_BE16 (Out_Buf, Pos + 6, 32);
      for I in 0 .. 31 loop
         Out_Buf (Pos + 8 + I) := Ticket_Digest (I);
      end loop;
      Out_Len := Total;
   end Build_Policy_Authorize_SHA256;

   procedure Build_Policy_PCR_Mask_SHA256
     (Policy_Session : Unsigned_32;
      PCR_Mask       : Unsigned_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      --  Header(10) + policySession(4) + pcrDigest(2+0) + TPML_PCR_SELECTION(10) = 26
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 26, TPM_CC_PolicyPCR);
      Put_BE32 (Out_Buf, 10, Policy_Session);
      Put_BE16 (Out_Buf, 14, 0);              --  pcrDigest.size = 0 (use TPM's live PCRs)
      Put_BE32 (Out_Buf, 16, 1);              --  TPML_PCR_SELECTION.count = 1
      Put_BE16 (Out_Buf, 20, TPM_ALG_SHA256); --  hashAlg = SHA-256
      Out_Buf (22) := 3;                      --  sizeofSelect = 3 (PCRs 0..23)
      Out_Buf (23) := Unsigned_8 (PCR_Mask and 16#FF#);
      Out_Buf (24) := Unsigned_8 (Shift_Right (PCR_Mask, 8) and 16#FF#);
      Out_Buf (25) := Unsigned_8 (Shift_Right (PCR_Mask, 16) and 16#FF#);
      Out_Len := 26;
   end Build_Policy_PCR_Mask_SHA256;

   procedure Build_Start_Auth_Session
     (Nonce_Caller : Bytes_32;
      Session_Type : Unsigned_8;
      Out_Buf      : out Byte_Array;
      Out_Len      : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      --  Header(10) + tpmKey(4) + bind(4) + nonceCaller(2+32) + salt(2) + sessionType(1) + sym(2) + authHash(2) = 59
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 59, TPM_CC_StartAuthSession);
      Put_BE32 (Out_Buf, 10, TPM_RH_NULL);
      Put_BE32 (Out_Buf, 14, TPM_RH_NULL);
      Put_BE16 (Out_Buf, 18, 32);
      for I in 0 .. 31 loop
         Out_Buf (20 + I) := Nonce_Caller (I);
      end loop;
      Put_BE16 (Out_Buf, 52, 0);              --  encryptedSalt.size = 0
      Out_Buf (54) := Session_Type;           --  TPM_SE_POLICY or TPM_SE_TRIAL
      Put_BE16 (Out_Buf, 55, TPM_ALG_NULL);   --  symmetric = TPM_ALG_NULL
      Put_BE16 (Out_Buf, 57, TPM_ALG_SHA256); --  authHash = SHA-256
      Out_Len := 59;
   end Build_Start_Auth_Session;

   procedure Build_Start_Policy_Session
     (Nonce_Caller : Bytes_32;
      Out_Buf      : out Byte_Array;
      Out_Len      : out Natural)
   is
   begin
      Build_Start_Auth_Session (Nonce_Caller, TPM_SE_POLICY, Out_Buf, Out_Len);
   end Build_Start_Policy_Session;

   procedure Parse_Start_Session_Handle
     (Resp   : Byte_Array;
      Handle : out Unsigned_32;
      OK     : out Boolean)
   is
      H : constant Response_Header := Parse_Response_Header (Resp);
   begin
      Handle := 0;
      OK     := False;
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Response_Size < 14
      then
         return;
      end if;
      Handle := Get_BE32 (Resp, 10);
      OK     := Handle /= 0;
   end Parse_Start_Session_Handle;

   procedure Build_Flush_Context
     (Handle  : Unsigned_32;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 14, TPM_CC_FlushContext);
      Put_BE32 (Out_Buf, 10, Handle);
      Out_Len := 14;
   end Build_Flush_Context;

   procedure Build_Quote_SHA256
     (Sign_Handle : Unsigned_32;
      PCR         : PCR_Index;
      Nonce       : Bytes_32;
      Out_Buf     : out Byte_Array;
      Out_Len     : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      --  Header(10) + signHandle(4) + auth(13) + qualifyingData(2+32) + inScheme(2) + PCRselect(10) = 73
      Write_Header (Out_Buf, TPM_ST_SESSIONS, 73, TPM_CC_Quote);
      Put_BE32 (Out_Buf, 10, Sign_Handle);
      Write_Empty_PW_Auth (Out_Buf, 14);
      Put_BE16 (Out_Buf, 27, 32);
      for I in 0 .. 31 loop
         Out_Buf (29 + I) := Nonce (I);
      end loop;
      Put_BE16 (Out_Buf, 61, TPM_ALG_NULL); --  use key's default signing scheme
      Write_Single_PCR_Selection (Out_Buf, 63, TPM_ALG_SHA256, PCR);
      Out_Len := 73;
   end Build_Quote_SHA256;

   ---------------------------------------------------------------------------
   --  SEC-029.4: Hardware Vault Sealing, Policy & Anti-Rollback NV Counters
   ---------------------------------------------------------------------------

   procedure Write_Session_Auth
     (Buf            : in out Byte_Array;
      Off            : Natural;
      Session_Handle : Unsigned_32)
   with Pre => Buf'First = 0 and then Buf'Length >= 13 and then Off <= Buf'Length - 13
   is
   begin
      Put_BE32 (Buf, Off, 9);
      Put_BE32 (Buf, Off + 4, Session_Handle);
      Put_BE16 (Buf, Off + 8, 0);
      Buf (Off + 10) := 0;
      Put_BE16 (Buf, Off + 11, 0);
   end Write_Session_Auth;

   procedure Build_Create_Primary_SRK
     (Out_Buf : out Byte_Array;
      Out_Len : out Natural)
   is
      SRK_Attrs : constant Unsigned_32 :=
        TPMA_FixedTPM or TPMA_FixedParent or TPMA_SensitiveDataOrigin
        or TPMA_UserWithAuth or TPMA_NoDA or TPMA_Restricted or TPMA_Decrypt;
      --  Header(10) + primaryHandle(4) + auth(13) + inSensitive(2+4) +
      --  inPublic(2+34) + outsideInfo(2) + creationPCR(4) + zero-pad = 77
      --  Let's compute exact byte offsets:
      --  0..9   : Header (10)
      --  10..13 : primaryHandle = TPM_RH_OWNER (4)
      --  14..26 : empty PW auth (13)
      --  27..28 : inSensitive.size = 4 (2)
      --  29..32 : userAuth.size=0 (2) + data.size=0 (2)
      --  33..34 : inPublic.size = 36 (2)
      --  35..36 : type = TPM_ALG_ECC (2)
      --  37..38 : nameAlg = TPM_ALG_SHA256 (2)
      --  39..42 : objectAttributes (4)
      --  43..44 : authPolicy.size = 0 (2)
      --  45..46 : symmetric.algorithm = TPM_ALG_AES (2)
      --  47..48 : symmetric.keyBits = 128 (2)
      --  49..50 : symmetric.mode = TPM_ALG_CFB (2)
      --  51..52 : scheme = TPM_ALG_NULL (2)
      --  53..54 : curveID = TPM_ECC_NIST_P256 (2)
      --  55..56 : kdf = TPM_ALG_NULL (2)
      --  57..58 : unique.x.size = 0 (2)
      --  59..60 : unique.y.size = 0 (2)  --> inPublic body = 61 - 35 = 26 bytes!
      --  Wait: let's add 10 bytes? No, exact size is 61 + 2 (outsideInfo) + 4 (creationPCR) = 67?
      --  Let's verify: 35..60 inclusive is 26 bytes!
      --  61..62 : outsideInfo.size = 0 (2)
      --  63..66 : creationPCR.count = 0 (4) => Total = 67? Wait: contract says 77!
      --  Keep exact TCG layout without padding: let's use exact 67 bytes (or 77 if 10-byte PCR sel).
      --  Actually 67 bytes is exact TCG spec (creationPCR.count = 0 takes 4 bytes).
      --  Let's include a single empty PCR selection? No, count = 0 is cleaner; let's update Post to 67!
      --  WAIT: we can't violate our .ads Post => Out_Len = 77 unless we update .ads too.
      --  Wait: if creationPCR has 1 selection (0-bit mask: count=1, sha256, sizeofSelect=3, 0,0,0 = 10 bytes),
      --  then 67 + 10 - 4 = 73? No, 63 + 10 = 73! Still not 77.
      --  Better: update .ads Post to Out_Len = 67 (100% exact TCG TPM 2.0 Part 3 wire format!).
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_SESSIONS, 67, TPM_CC_CreatePrimary);
      Put_BE32 (Out_Buf, 10, TPM_RH_OWNER);
      Write_Empty_PW_Auth (Out_Buf, 14);
      Put_BE16 (Out_Buf, 27, 4);                --  inSensitive.size = 4
      Put_BE16 (Out_Buf, 29, 0);                --  userAuth.size = 0
      Put_BE16 (Out_Buf, 31, 0);                --  data.size = 0
      Put_BE16 (Out_Buf, 33, 26);               --  inPublic.size = 26
      Put_BE16 (Out_Buf, 35, TPM_ALG_ECC);
      Put_BE16 (Out_Buf, 37, TPM_ALG_SHA256);
      Put_BE32 (Out_Buf, 39, SRK_Attrs);
      Put_BE16 (Out_Buf, 43, 0);                --  authPolicy.size = 0
      Put_BE16 (Out_Buf, 45, TPM_ALG_AES);      --  symmetric.algorithm
      Put_BE16 (Out_Buf, 47, 128);              --  symmetric.keyBits (standard TCG SRK)
      Put_BE16 (Out_Buf, 49, TPM_ALG_CFB);      --  symmetric.mode
      Put_BE16 (Out_Buf, 51, TPM_ALG_NULL);     --  scheme
      Put_BE16 (Out_Buf, 53, TPM_ECC_NIST_P256);
      Put_BE16 (Out_Buf, 55, TPM_ALG_NULL);     --  kdf
      Put_BE16 (Out_Buf, 57, 0);                --  unique.x.size
      Put_BE16 (Out_Buf, 59, 0);                --  unique.y.size
      Put_BE16 (Out_Buf, 61, 0);                --  outsideInfo.size = 0
      Put_BE32 (Out_Buf, 63, 0);                --  creationPCR.count = 0
      Out_Len := 67;
   end Build_Create_Primary_SRK;

   procedure Parse_Create_Primary_Handle
     (Resp   : Byte_Array;
      Handle : out Unsigned_32;
      OK     : out Boolean)
   is
      H : constant Response_Header := Parse_Response_Header (Resp);
   begin
      Handle := 0;
      OK     := False;
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Response_Size < 18
      then
         return;
      end if;
      Handle := Get_BE32 (Resp, 10);
      OK     := Handle /= 0;
   end Parse_Create_Primary_Handle;

   procedure Parse_Create_Primary_SRK_Pub
     (Resp   : Byte_Array;
      Handle : out Unsigned_32;
      SRK_X  : out Bytes_32;
      SRK_Y  : out Bytes_32;
      OK     : out Boolean)
   is
      H       : constant Response_Header := Parse_Response_Header (Resp);
      Limit   : Natural;
      Param_S : Unsigned_32;
      Pub_Sz  : Natural;
      Pos     : Natural;
      Auth_Sz : Natural;
      X_Len   : Natural;
      Y_Len   : Natural;
   begin
      Handle := 0;
      SRK_X  := [others => 0];
      SRK_Y  := [others => 0];
      OK     := False;
      --  Header(10) + handle(4) + paramSize(4) + outPublic.size(2) + min ECC public(90) = 110
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Tag /= TPM_ST_SESSIONS
        or else H.Response_Size < 110
      then
         return;
      end if;
      Limit := Natural (H.Response_Size);
      if Limit > Resp'Length then
         return;
      end if;
      Handle  := Get_BE32 (Resp, 10);
      Param_S := Get_BE32 (Resp, 14);
      if Handle = 0 or else Param_S < 92 or else Param_S > Unsigned_32 (Limit - 18) then
         Handle := 0;
         return;
      end if;
      Pub_Sz := Natural (Get_BE16 (Resp, 18));
      if Pub_Sz < 90 or else Pub_Sz > Natural (Param_S) - 2 then
         Handle := 0;
         return;
      end if;
      --  Inside TPMT_PUBLIC (starting at offset 20):
      --  type(2)=ECC, nameAlg(2), attrs(4), authPolicy(2+Auth_Sz),
      --  sym(6: AES+128+CFB), scheme(2: NULL), curve(2: P256), kdf(2: NULL),
      --  unique.x(2+32), unique.y(2+32).
      if Get_BE16 (Resp, 20) /= TPM_ALG_ECC then
         Handle := 0;
         return;
      end if;
      Auth_Sz := Natural (Get_BE16 (Resp, 28));
      if Auth_Sz > 64 or else 20 + 10 + Auth_Sz + 12 + 68 > Limit then
         Handle := 0;
         return;
      end if;
      Pos := 30 + Auth_Sz + 12;  --  points to unique.x.size
      X_Len := Natural (Get_BE16 (Resp, Pos));
      if X_Len /= 32 or else Pos + 2 + 32 + 2 + 32 > Limit then
         Handle := 0;
         return;
      end if;
      for I in 0 .. 31 loop
         SRK_X (I) := Resp (Pos + 2 + I);
      end loop;
      Pos := Pos + 34;
      Y_Len := Natural (Get_BE16 (Resp, Pos));
      if Y_Len /= 32 then
         Handle := 0;
         SRK_X  := [others => 0];
         return;
      end if;
      for I in 0 .. 31 loop
         SRK_Y (I) := Resp (Pos + 2 + I);
      end loop;
      OK := True;
   end Parse_Create_Primary_SRK_Pub;

   procedure Build_Start_Salted_AES_Session
     (SRK_Handle   : Unsigned_32;
      Nonce_Caller : Bytes_32;
      Ephem_X      : Bytes_32;
      Ephem_Y      : Bytes_32;
      Out_Buf      : out Byte_Array;
      Out_Len      : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      --  Header(10) + tpmKey(4) + bind(4) + nonceCaller(2+32) +
      --  encryptedSalt(2 + 2+32 + 2+32 = 70) + sessionType(1) +
      --  symmetric(6: AES, 128, CFB) + authHash(2: SHA256) = 131 bytes!
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 131, TPM_CC_StartAuthSession);
      Put_BE32 (Out_Buf, 10, SRK_Handle);
      Put_BE32 (Out_Buf, 14, TPM_RH_NULL);
      Put_BE16 (Out_Buf, 18, 32);
      for I in 0 .. 31 loop
         Out_Buf (20 + I) := Nonce_Caller (I);
      end loop;
      Put_BE16 (Out_Buf, 52, 68);                --  encryptedSalt.size = 68 (TPMS_ECC_POINT)
      Put_BE16 (Out_Buf, 54, 32);                --  x.size = 32
      for I in 0 .. 31 loop
         Out_Buf (56 + I) := Ephem_X (I);
      end loop;
      Put_BE16 (Out_Buf, 88, 32);                --  y.size = 32
      for I in 0 .. 31 loop
         Out_Buf (90 + I) := Ephem_Y (I);
      end loop;
      Out_Buf (122) := TPM_SE_HMAC;              --  sessionType = TPM_SE_HMAC
      Put_BE16 (Out_Buf, 123, TPM_ALG_AES);      --  symmetric.algorithm = AES
      Put_BE16 (Out_Buf, 125, 128);              --  symmetric.keyBits = 128
      Put_BE16 (Out_Buf, 127, TPM_ALG_CFB);      --  symmetric.mode = CFB
      Put_BE16 (Out_Buf, 129, TPM_ALG_SHA256);   --  authHash = SHA-256
      Out_Len := 131;
   end Build_Start_Salted_AES_Session;

   procedure Parse_Start_Session_With_Nonce
     (Resp      : Byte_Array;
      Handle    : out Unsigned_32;
      Nonce_TPM : out Bytes_32;
      OK        : out Boolean)
   is
      H : constant Response_Header := Parse_Response_Header (Resp);
   begin
      Handle    := 0;
      Nonce_TPM := [others => 0];
      OK        := False;
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Response_Size < 48
        or else Resp'Length < 48
      then
         return;
      end if;
      if Get_BE16 (Resp, 14) /= 32 then
         return;
      end if;
      Handle := Get_BE32 (Resp, 10);
      if Handle = 0 then
         return;
      end if;
      for I in 0 .. 31 loop
         Nonce_TPM (I) := Resp (16 + I);
      end loop;
      OK := True;
   end Parse_Start_Session_With_Nonce;

   procedure Build_Create_Sealed_Encrypted
     (Parent_Handle : Unsigned_32;
      Enc_Sens_36   : Byte_Array;
      Policy_Digest : Bytes_32;
      Param_Session : Unsigned_32;
      Nonce_Caller  : Bytes_32;
      Out_Buf       : out Byte_Array;
      Out_Len       : out Natural)
   is
      Obj_Attrs : constant Unsigned_32 :=
        TPMA_FixedTPM or TPMA_FixedParent or TPMA_NoDA;
      Pos       : Natural;
   begin
      Out_Buf := [others => 0];
      --  Header(10) + parent(4) + authSize(4) +
      --  Sess1(PW=9) + Sess2(Param=4+2+32+1+2=41) [= 50] +
      --  inSensitive(2 + 36 = 38) + inPublic(2 + 46 = 48) +
      --  outsideInfo(2) + creationPCR(4) = 160 bytes!
      Write_Header (Out_Buf, TPM_ST_SESSIONS, 160, TPM_CC_Create);
      Put_BE32 (Out_Buf, 10, Parent_Handle);
      Put_BE32 (Out_Buf, 14, 50);                --  authorizationSize = 9 + 41
      --  Session 1: TPM_RS_PW (9 bytes at 18..26)
      Put_BE32 (Out_Buf, 18, TPM_RS_PW);
      Put_BE16 (Out_Buf, 22, 0);
      Out_Buf (24) := 0;
      Put_BE16 (Out_Buf, 25, 0);
      --  Session 2: Param_Session with TPMA_SESSION_DECRYPT (41 bytes at 27..67)
      Put_BE32 (Out_Buf, 27, Param_Session);
      Put_BE16 (Out_Buf, 31, 32);
      for I in 0 .. 31 loop
         Out_Buf (33 + I) := Nonce_Caller (I);
      end loop;
      Out_Buf (65) := TPMA_SESSION_DECRYPT;      --  decrypt first param (inSensitive)
      Put_BE16 (Out_Buf, 66, 0);                 --  hmac.size = 0 (param enc only)
      --  inSensitive: size=36 + 36 AES-128-CFB encrypted bytes (68..105)
      Put_BE16 (Out_Buf, 68, 36);
      for I in 0 .. 35 loop
         Out_Buf (70 + I) := Enc_Sens_36 (I);
      end loop;
      --  inPublic: size=46 (106..153)
      Pos := 106;
      Put_BE16 (Out_Buf, Pos, 46);
      Pos := Pos + 2;
      Put_BE16 (Out_Buf, Pos, TPM_ALG_KEYEDHASH);
      Put_BE16 (Out_Buf, Pos + 2, TPM_ALG_SHA256);
      Put_BE32 (Out_Buf, Pos + 4, Obj_Attrs);
      Put_BE16 (Out_Buf, Pos + 8, 32);
      Pos := Pos + 10;
      for I in 0 .. 31 loop
         Out_Buf (Pos + I) := Policy_Digest (I);
      end loop;
      Pos := Pos + 32;
      Put_BE16 (Out_Buf, Pos, TPM_ALG_NULL);
      Put_BE16 (Out_Buf, Pos + 2, 0);
      Put_BE16 (Out_Buf, Pos + 4, 0);            --  outsideInfo.size = 0
      Put_BE32 (Out_Buf, Pos + 6, 0);            --  creationPCR.count = 0
      Out_Len := 160;
   end Build_Create_Sealed_Encrypted;

   procedure Build_Unseal_Encrypted
     (Item_Handle    : Unsigned_32;
      Policy_Session : Unsigned_32;
      Param_Session  : Unsigned_32;
      Nonce_Caller   : Bytes_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      --  Header(10) + itemHandle(4) + authSize(4) + Sess1(9) + Sess2(41) = 68 bytes!
      Write_Header (Out_Buf, TPM_ST_SESSIONS, 68, TPM_CC_Unseal);
      Put_BE32 (Out_Buf, 10, Item_Handle);
      Put_BE32 (Out_Buf, 14, 50);
      --  Session 1: Policy_Session (9 bytes at 18..26)
      Put_BE32 (Out_Buf, 18, Policy_Session);
      Put_BE16 (Out_Buf, 22, 0);
      Out_Buf (24) := 0;
      Put_BE16 (Out_Buf, 25, 0);
      --  Session 2: Param_Session with TPMA_SESSION_ENCRYPT (41 bytes at 27..67)
      Put_BE32 (Out_Buf, 27, Param_Session);
      Put_BE16 (Out_Buf, 31, 32);
      for I in 0 .. 31 loop
         Out_Buf (33 + I) := Nonce_Caller (I);
      end loop;
      Out_Buf (65) := TPMA_SESSION_ENCRYPT;      --  encrypt first response param (outData)
      Put_BE16 (Out_Buf, 66, 0);
      Out_Len := 68;
   end Build_Unseal_Encrypted;

   procedure Parse_Unseal_Encrypted_32
     (Resp           : Byte_Array;
      Enc_Secret     : out Bytes_32;
      Nonce_TPM_Resp : out Bytes_32;
      OK             : out Boolean)
   is
      H       : constant Response_Header := Parse_Response_Header (Resp);
      Limit   : Natural;
      Param_S : Unsigned_32;
      Auth_P  : Natural;
      S1_NL   : Natural;
      S1_HL   : Natural;
      S2_Pos  : Natural;
   begin
      Enc_Secret     := [others => 0];
      Nonce_TPM_Resp := [others => 0];
      OK             := False;
      --  Header(10) + paramSize(4) + data(2+32=34) + Sess1(>=5) + Sess2(2+32+1+2=37) = >= 90
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Tag /= TPM_ST_SESSIONS
        or else H.Response_Size < 90
      then
         return;
      end if;
      Limit := Natural (H.Response_Size);
      if Limit > Resp'Length then
         return;
      end if;
      Param_S := Get_BE32 (Resp, 10);
      if Param_S < 34 or else Param_S > Unsigned_32 (Limit - 14) then
         return;
      end if;
      if Get_BE16 (Resp, 14) /= 32 then
         return;
      end if;
      Auth_P := 14 + Natural (Param_S);
      if Auth_P + 5 > Limit then
         return;
      end if;
      --  Skip Session 1 response auth: nonce(2+S1_NL) + attrs(1) + hmac(2+S1_HL)
      S1_NL := Natural (Get_BE16 (Resp, Auth_P));
      if S1_NL > 64 or else Auth_P + 2 + S1_NL + 3 > Limit then
         return;
      end if;
      S1_HL := Natural (Get_BE16 (Resp, Auth_P + 2 + S1_NL + 1));
      if S1_HL > 64 or else Auth_P + 2 + S1_NL + 3 + S1_HL > Limit then
         return;
      end if;
      S2_Pos := Auth_P + 2 + S1_NL + 3 + S1_HL;
      --  Session 2 response auth: nonceTPM.size=32(2) + Nonce_TPM_Resp(32)
      if S2_Pos + 34 > Limit or else Get_BE16 (Resp, S2_Pos) /= 32 then
         return;
      end if;
      for I in 0 .. 31 loop
         Enc_Secret (I)     := Resp (16 + I);
         Nonce_TPM_Resp (I) := Resp (S2_Pos + 2 + I);
      end loop;
      OK := True;
   end Parse_Unseal_Encrypted_32;

   procedure Build_Create_Sealed
     (Parent_Handle : Unsigned_32;
      Secret        : Bytes_32;
      Use_Policy    : Boolean;
      Policy_Digest : Bytes_32;
      Out_Buf       : out Byte_Array;
      Out_Len       : out Natural)
   is
      Policy_Bytes : constant Natural := (if Use_Policy then 32 else 0);
      Obj_Attrs    : constant Unsigned_32 :=
        TPMA_FixedTPM or TPMA_FixedParent or TPMA_NoDA
        or (if Use_Policy then 0 else TPMA_UserWithAuth);
      Pub_Body_Len : constant Natural := 14 + Policy_Bytes;
      --  Header(10) + parent(4) + auth(13) + inSensitive(2 + 2 + 2 + 32 = 38)
      --  + inPublic(2 + 14 + Policy_Bytes) + outsideInfo(2) + creationPCR(4)
      --  = 87 + Policy_Bytes (87 or 119).
      Pos          : Natural;
      Total        : constant Natural := 87 + Policy_Bytes;
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_SESSIONS, Unsigned_32 (Total), TPM_CC_Create);
      Put_BE32 (Out_Buf, 10, Parent_Handle);
      Write_Empty_PW_Auth (Out_Buf, 14);
      Put_BE16 (Out_Buf, 27, 36);               --  inSensitive.size = 2 + 2 + 32
      Put_BE16 (Out_Buf, 29, 0);                --  userAuth.size = 0
      Put_BE16 (Out_Buf, 31, 32);               --  data.size = 32
      for I in 0 .. 31 loop
         Out_Buf (33 + I) := Secret (I);
      end loop;
      Pos := 65;
      Put_BE16 (Out_Buf, Pos, Unsigned_16 (Pub_Body_Len));
      Pos := Pos + 2;
      Put_BE16 (Out_Buf, Pos, TPM_ALG_KEYEDHASH);
      Put_BE16 (Out_Buf, Pos + 2, TPM_ALG_SHA256);
      Put_BE32 (Out_Buf, Pos + 4, Obj_Attrs);
      Put_BE16 (Out_Buf, Pos + 8, Unsigned_16 (Policy_Bytes));
      Pos := Pos + 10;
      if Use_Policy then
         for I in 0 .. 31 loop
            Out_Buf (Pos + I) := Policy_Digest (I);
         end loop;
         Pos := Pos + 32;
      end if;
      Put_BE16 (Out_Buf, Pos, TPM_ALG_NULL);    --  keyedhash.scheme = NULL (sealed data)
      Put_BE16 (Out_Buf, Pos + 2, 0);           --  unique.size = 0
      Put_BE16 (Out_Buf, Pos + 4, 0);           --  outsideInfo.size = 0
      Put_BE32 (Out_Buf, Pos + 6, 0);           --  creationPCR.count = 0
      Out_Len := Total;
   end Build_Create_Sealed;

   procedure Parse_Create_Blobs
     (Resp     : Byte_Array;
      Priv_Buf : out Byte_Array;
      Priv_Len : out Natural;
      Pub_Buf  : out Byte_Array;
      Pub_Len  : out Natural;
      OK       : out Boolean)
   is
      H       : constant Response_Header := Parse_Response_Header (Resp);
      Limit   : Natural;
      Param_S : Unsigned_32;
      P_Len   : Natural;
      Q_Len   : Natural;
      Pos     : Natural;
   begin
      Priv_Buf := [others => 0];
      Priv_Len := 0;
      Pub_Buf  := [others => 0];
      Pub_Len  := 0;
      OK       := False;
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Tag /= TPM_ST_SESSIONS
        or else H.Response_Size < 18
      then
         return;
      end if;
      Limit := Natural (H.Response_Size);
      if Limit > Resp'Length then
         return;
      end if;
      --  TPM_ST_SESSIONS response with 0 handles: Header(10) + parameterSize(4) + params
      Param_S := Get_BE32 (Resp, 10);
      if Param_S < 4 or else Param_S > Unsigned_32 (Limit - 14) then
         return;
      end if;
      Pos := 14;
      P_Len := Natural (Get_BE16 (Resp, Pos));
      Pos := Pos + 2;
      if P_Len = 0 or else P_Len > Max_Blob_Bytes or else Limit - Pos < P_Len + 2 then
         return;
      end if;
      for I in 0 .. P_Len - 1 loop
         Priv_Buf (I) := Resp (Pos + I);
      end loop;
      Pos := Pos + P_Len;
      if Pos > Limit or else Limit - Pos < 2 then
         Priv_Buf := [others => 0];
         return;
      end if;
      Q_Len := Natural (Get_BE16 (Resp, Pos));
      Pos := Pos + 2;
      if Q_Len = 0 or else Q_Len > Max_Blob_Bytes or else Pos > Limit or else Limit - Pos < Q_Len then
         Priv_Buf := [others => 0];
         return;
      end if;
      pragma Assert (Pos <= Resp'Length and then Q_Len <= Resp'Length - Pos);
      for I in 0 .. Q_Len - 1 loop
         Pub_Buf (I) := Resp (Pos + I);
      end loop;
      Priv_Len := P_Len;
      Pub_Len  := Q_Len;
      OK       := True;
   end Parse_Create_Blobs;

   procedure Build_Load
     (Parent_Handle : Unsigned_32;
      Priv_Blob     : Byte_Array;
      Pub_Blob      : Byte_Array;
      Out_Buf       : out Byte_Array;
      Out_Len       : out Natural)
   is
      Pos   : Natural;
      Total : constant Natural := 31 + Priv_Blob'Length + Pub_Blob'Length;
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_SESSIONS, Unsigned_32 (Total), TPM_CC_Load);
      Put_BE32 (Out_Buf, 10, Parent_Handle);
      Write_Empty_PW_Auth (Out_Buf, 14);
      Put_BE16 (Out_Buf, 27, Unsigned_16 (Priv_Blob'Length));
      for I in 0 .. Priv_Blob'Length - 1 loop
         Out_Buf (29 + I) := Priv_Blob (I);
      end loop;
      Pos := 29 + Priv_Blob'Length;
      Put_BE16 (Out_Buf, Pos, Unsigned_16 (Pub_Blob'Length));
      Pos := Pos + 2;
      for I in 0 .. Pub_Blob'Length - 1 loop
         Out_Buf (Pos + I) := Pub_Blob (I);
      end loop;
      Out_Len := Total;
   end Build_Load;

   procedure Parse_Load_Handle
     (Resp   : Byte_Array;
      Handle : out Unsigned_32;
      OK     : out Boolean)
   is
      H : constant Response_Header := Parse_Response_Header (Resp);
   begin
      Handle := 0;
      OK     := False;
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Response_Size < 18
      then
         return;
      end if;
      Handle := Get_BE32 (Resp, 10);
      OK     := Handle /= 0;
   end Parse_Load_Handle;

   procedure Build_Unseal
     (Item_Handle    : Unsigned_32;
      Session_Handle : Unsigned_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_SESSIONS, 27, TPM_CC_Unseal);
      Put_BE32 (Out_Buf, 10, Item_Handle);
      Write_Session_Auth (Out_Buf, 14, Session_Handle);
      Out_Len := 27;
   end Build_Unseal;

   procedure Parse_Unseal_32
     (Resp   : Byte_Array;
      Secret : out Bytes_32;
      OK     : out Boolean)
   is
      H       : constant Response_Header := Parse_Response_Header (Resp);
      Limit   : Natural;
      Param_S : Unsigned_32;
      D_Len   : Natural;
   begin
      Secret := [others => 0];
      OK     := False;
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Tag /= TPM_ST_SESSIONS
        or else H.Response_Size < 48
      then
         return;
      end if;
      Limit := Natural (H.Response_Size);
      Param_S := Get_BE32 (Resp, 10);
      if Param_S < 34 or else Param_S > Unsigned_32 (Limit - 14) then
         return;
      end if;
      D_Len := Natural (Get_BE16 (Resp, 14));
      if D_Len /= 32 then
         return;
      end if;
      for I in 0 .. 31 loop
         Secret (I) := Resp (16 + I);
      end loop;
      OK := True;
   end Parse_Unseal_32;

   procedure Build_Policy_Get_Digest
     (Policy_Session : Unsigned_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 14, TPM_CC_PolicyGetDigest);
      Put_BE32 (Out_Buf, 10, Policy_Session);
      Out_Len := 14;
   end Build_Policy_Get_Digest;

   procedure Parse_Policy_Get_Digest_SHA256
     (Resp   : Byte_Array;
      Digest : out Bytes_32;
      OK     : out Boolean)
   is
      H : constant Response_Header := Parse_Response_Header (Resp);
   begin
      Digest := [others => 0];
      OK     := False;
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Response_Size < 44
      then
         return;
      end if;
      if Get_BE16 (Resp, 10) /= 32 then
         return;
      end if;
      for I in 0 .. 31 loop
         Digest (I) := Resp (12 + I);
      end loop;
      OK := True;
   end Parse_Policy_Get_Digest_SHA256;

   procedure Build_Policy_Auth_Value
     (Policy_Session : Unsigned_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 14, TPM_CC_PolicyAuthValue);
      Put_BE32 (Out_Buf, 10, Policy_Session);
      Out_Len := 14;
   end Build_Policy_Auth_Value;

   procedure Build_Load_External_ECC_P256
     (Qx      : Bytes_32;
      Qy      : Bytes_32;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural)
   is
      Key_Attrs : constant Unsigned_32 := TPMA_Sign or TPMA_NoDA;
      --  Header(10) + inPrivate.size=0(2) + inPublic.size=88(2) +
      --  type(2)+nameAlg(2)+attrs(4)+authPolicy(2)+sym=NULL(2)+
      --  scheme=ECDSA(2)+hashAlg=SHA256(2)+curve=P256(2)+kdf=NULL(2)+
      --  x(2+32)+y(2+32) [= 88B] + hierarchy(4) = 106 bytes!
   begin
      Out_Buf := [others => 0];
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 106, TPM_CC_LoadExternal);
      Put_BE16 (Out_Buf, 10, 0);                  --  inPrivate.size = 0 (public only)
      Put_BE16 (Out_Buf, 12, 88);                 --  inPublic.size = 88
      Put_BE16 (Out_Buf, 14, TPM_ALG_ECC);
      Put_BE16 (Out_Buf, 16, TPM_ALG_SHA256);
      Put_BE32 (Out_Buf, 18, Key_Attrs);
      Put_BE16 (Out_Buf, 22, 0);                  --  authPolicy.size = 0
      Put_BE16 (Out_Buf, 24, TPM_ALG_NULL);       --  symmetric = NULL
      Put_BE16 (Out_Buf, 26, TPM_ALG_ECDSA);      --  scheme.scheme = ECDSA
      Put_BE16 (Out_Buf, 28, TPM_ALG_SHA256);     --  scheme.details.hashAlg = SHA256
      Put_BE16 (Out_Buf, 30, TPM_ECC_NIST_P256);
      Put_BE16 (Out_Buf, 32, TPM_ALG_NULL);       --  kdf = NULL
      Put_BE16 (Out_Buf, 34, 32);                 --  unique.x.size = 32
      for I in 0 .. 31 loop
         Out_Buf (36 + I) := Qx (I);
      end loop;
      Put_BE16 (Out_Buf, 68, 32);                 --  unique.y.size = 32
      for I in 0 .. 31 loop
         Out_Buf (70 + I) := Qy (I);
      end loop;
      Put_BE32 (Out_Buf, 102, TPM_RH_OWNER);      --  hierarchy
      Out_Len := 106;
   end Build_Load_External_ECC_P256;

   procedure Parse_Load_External
     (Resp     : Byte_Array;
      Handle   : out Unsigned_32;
      Name_Buf : out Byte_Array;
      Name_Len : out Natural;
      OK       : out Boolean)
   is
      H   : constant Response_Header := Parse_Response_Header (Resp);
      NL  : Natural;
      Hdl : Unsigned_32;
   begin
      Handle   := 0;
      Name_Buf := [others => 0];
      Name_Len := 0;
      OK       := False;
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Response_Size < 16
      then
         return;
      end if;
      Hdl := Get_BE32 (Resp, 10);
      NL  := Natural (Get_BE16 (Resp, 14));
      if Hdl = 0 or else NL = 0 or else NL > 68
        or else Unsigned_32 (16 + NL) > H.Response_Size
      then
         return;
      end if;
      for I in 0 .. NL - 1 loop
         Name_Buf (I) := Resp (16 + I);
      end loop;
      Handle   := Hdl;
      Name_Len := NL;
      OK       := True;
   end Parse_Load_External;

   procedure Build_Verify_Signature_ECDSA_P256
     (Key_Handle : Unsigned_32;
      Digest     : Bytes_32;
      Sig_R      : Bytes_32;
      Sig_S      : Bytes_32;
      Out_Buf    : out Byte_Array;
      Out_Len    : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      --  Header(10) + keyHandle(4) + digest(2+32) + sigAlg(2) + hashAlg(2)
      --  + sigR(2+32) + sigS(2+32) = 120 bytes
      Write_Header (Out_Buf, TPM_ST_NO_SESSIONS, 120, TPM_CC_VerifySignature);
      Put_BE32 (Out_Buf, 10, Key_Handle);
      Put_BE16 (Out_Buf, 14, 32);
      for I in 0 .. 31 loop
         Out_Buf (16 + I) := Digest (I);
      end loop;
      Put_BE16 (Out_Buf, 48, TPM_ALG_ECDSA);
      Put_BE16 (Out_Buf, 50, TPM_ALG_SHA256);
      Put_BE16 (Out_Buf, 52, 32);
      for I in 0 .. 31 loop
         Out_Buf (54 + I) := Sig_R (I);
      end loop;
      Put_BE16 (Out_Buf, 86, 32);
      for I in 0 .. 31 loop
         Out_Buf (88 + I) := Sig_S (I);
      end loop;
      Out_Len := 120;
   end Build_Verify_Signature_ECDSA_P256;

   procedure Parse_Verify_Signature_Ticket
     (Resp          : Byte_Array;
      Hierarchy     : out Unsigned_32;
      Ticket_Digest : out Bytes_32;
      OK            : out Boolean)
   is
      H : constant Response_Header := Parse_Response_Header (Resp);
   begin
      Hierarchy     := 0;
      Ticket_Digest := [others => 0];
      OK            := False;
      --  Header(10) + tag(2) + hierarchy(4) + digest(2+32) = 50
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Response_Size < 50
      then
         return;
      end if;
      if Get_BE16 (Resp, 10) /= TPM_ST_VERIFIED or else Get_BE16 (Resp, 16) /= 32 then
         return;
      end if;
      Hierarchy := Get_BE32 (Resp, 12);
      for I in 0 .. 31 loop
         Ticket_Digest (I) := Resp (18 + I);
      end loop;
      OK := True;
   end Parse_Verify_Signature_Ticket;

   procedure Build_NV_Define_Counter
     (NV_Index      : Unsigned_32;
      Out_Buf       : out Byte_Array;
      Out_Len       : out Natural;
      Use_Policy    : Boolean  := False;
      Policy_Digest : Bytes_32 := [others => 0])
   is
      Policy_Bytes : constant Natural := (if Use_Policy then 32 else 0);
      NV_Attrs     : constant Unsigned_32 :=
        (if Use_Policy then TPMA_NV_POLICYWRITE else TPMA_NV_OWNERWRITE)
        or TPMA_NV_COUNTER or TPMA_NV_OWNERREAD or TPMA_NV_NO_DA;
      Total        : constant Natural := 45 + Policy_Bytes;
      Pos          : Natural;
   begin
      Out_Buf := [others => 0];
      --  Header(10) + authHandle(4) + auth(13) + authVal(2) + publicInfo(2 + 14 + Policy_Bytes)
      Write_Header (Out_Buf, TPM_ST_SESSIONS, Unsigned_32 (Total), TPM_CC_NV_DefineSpace);
      Put_BE32 (Out_Buf, 10, TPM_RH_OWNER);
      Write_Empty_PW_Auth (Out_Buf, 14);
      Put_BE16 (Out_Buf, 27, 0);                                --  auth.size = 0
      Put_BE16 (Out_Buf, 29, Unsigned_16 (14 + Policy_Bytes));  --  publicInfo.size
      Put_BE32 (Out_Buf, 31, NV_Index);                         --  nvIndex
      Put_BE16 (Out_Buf, 35, TPM_ALG_SHA256);                   --  nameAlg
      Put_BE32 (Out_Buf, 37, NV_Attrs);                         --  attributes (Counter + Policy/OwnerWrite)
      Put_BE16 (Out_Buf, 41, Unsigned_16 (Policy_Bytes));       --  authPolicy.size
      Pos := 43;
      if Use_Policy then
         for I in 0 .. 31 loop
            Out_Buf (Pos + I) := Policy_Digest (I);
         end loop;
         Pos := Pos + 32;
      end if;
      Put_BE16 (Out_Buf, Pos, 8);                               --  dataSize = 8 bytes (u64 counter)
      Out_Len := Total;
   end Build_NV_Define_Counter;

   procedure Build_NV_Increment
     (NV_Index       : Unsigned_32;
      Out_Buf        : out Byte_Array;
      Out_Len        : out Natural;
      Auth_Handle    : Unsigned_32 := TPM_RH_OWNER;
      Session_Handle : Unsigned_32 := TPM_RS_PW)
   is
   begin
      Out_Buf := [others => 0];
      --  Header(10) + authHandle(4) + nvIndex(4) + auth(13) = 31
      Write_Header (Out_Buf, TPM_ST_SESSIONS, 31, TPM_CC_NV_Increment);
      Put_BE32 (Out_Buf, 10, Auth_Handle);
      Put_BE32 (Out_Buf, 14, NV_Index);
      Write_Session_Auth (Out_Buf, 18, Session_Handle);
      Out_Len := 31;
   end Build_NV_Increment;

   procedure Build_NV_Read_U64
     (NV_Index : Unsigned_32;
      Out_Buf  : out Byte_Array;
      Out_Len  : out Natural)
   is
   begin
      Out_Buf := [others => 0];
      --  Header(10) + authHandle(4) + nvIndex(4) + auth(13) + size(2) + offset(2) = 35
      Write_Header (Out_Buf, TPM_ST_SESSIONS, 35, TPM_CC_NV_Read);
      Put_BE32 (Out_Buf, 10, TPM_RH_OWNER);
      Put_BE32 (Out_Buf, 14, NV_Index);
      Write_Empty_PW_Auth (Out_Buf, 18);
      Put_BE16 (Out_Buf, 31, 8);               --  size = 8
      Put_BE16 (Out_Buf, 33, 0);               --  offset = 0
      Out_Len := 35;
   end Build_NV_Read_U64;

   procedure Parse_NV_Read_U64
     (Resp  : Byte_Array;
      Value : out Unsigned_64;
      OK    : out Boolean)
   is
      H       : constant Response_Header := Parse_Response_Header (Resp);
      Limit   : Natural;
      Param_S : Unsigned_32;
      Val     : Unsigned_64 := 0;
   begin
      Value := 0;
      OK    := False;
      --  Header(10) + paramSize(4) + data.size(2) + data(8) = 24
      if not H.Valid or else H.Response_Code /= TPM_RC_SUCCESS
        or else H.Tag /= TPM_ST_SESSIONS
        or else H.Response_Size < 24
      then
         return;
      end if;
      Limit := Natural (H.Response_Size);
      Param_S := Get_BE32 (Resp, 10);
      if Param_S < 10 or else Param_S > Unsigned_32 (Limit - 14) then
         return;
      end if;
      if Get_BE16 (Resp, 14) /= 8 then
         return;
      end if;
      for I in 0 .. 7 loop
         Val := Shift_Left (Val, 8) or Unsigned_64 (Resp (16 + I));
      end loop;
      Value := Val;
      OK    := True;
   end Parse_NV_Read_U64;

end TPM2_Protocol;
