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

   procedure Build_Start_Policy_Session
     (Nonce_Caller : Bytes_32;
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
      Out_Buf (54) := TPM_SE_POLICY;          --  sessionType = TPM_SE_POLICY
      Put_BE16 (Out_Buf, 55, TPM_ALG_NULL);   --  symmetric = TPM_ALG_NULL
      Put_BE16 (Out_Buf, 57, TPM_ALG_SHA256); --  authHash = SHA-256
      Out_Len := 59;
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

end TPM2_Protocol;
