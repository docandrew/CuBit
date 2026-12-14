------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Firmware_Tables.DMAR;

package body Boot_Policy with SPARK_Mode => On is

   Lead_Magic       : constant String (1 .. 8) := "CBANCH01";
   Trail_Magic      : constant String (1 .. 8) := "ENDANCH1";
   Next_Lead_Magic  : constant String (1 .. 8) := "CBANCH02";
   Next_Trail_Magic : constant String (1 .. 8) := "ENDANCH2";

   function Read_U16 (Raw : Embedded_Slot_Bytes_Array; Off : Natural) return Unsigned_16
   with Pre => Off <= Embedded_Slot_Bytes - 2
   is
   begin
      return Unsigned_16 (Raw (Off))
        or Shift_Left (Unsigned_16 (Raw (Off + 1)), 8);
   end Read_U16;

   function Read_U64 (Raw : Embedded_Slot_Bytes_Array; Off : Natural) return Unsigned_64
   with Pre => Off <= Embedded_Slot_Bytes - 8
   is
      V : Unsigned_64 := 0;
   begin
      for I in 0 .. 7 loop
         V := V or Shift_Left (Unsigned_64 (Raw (Off + I)), I * 8);
      end loop;
      return V;
   end Read_U64;

   function Matches_Tag
     (Raw : Embedded_Slot_Bytes_Array;
      Off : Natural;
      Tag : String) return Boolean
   with Pre => Tag'First = 1 and then Tag'Length = 8 and then Off <= Embedded_Slot_Bytes - 8
   is
   begin
      for I in 0 .. 7 loop
         if Raw (Off + I) /= Unsigned_8 (Character'Pos (Tag (1 + I))) then
            return False;
         end if;
      end loop;
      return True;
   end Matches_Tag;

   procedure Decode_Slot
     (Raw       : Embedded_Slot_Bytes_Array;
      Lead_Tag  : String;
      Trail_Tag : String;
      Anchor    : out Decoded_Embedded_Anchor)
   with Pre  => Lead_Tag'First = 1 and then Lead_Tag'Length = 8
                and then Trail_Tag'First = 1 and then Trail_Tag'Length = 8,
        Post => (if Anchor.Status = Anchor_Present then
                   Anchor.Algorithm = CuBit_Boot_Info.Trust_Alg_Ed25519
                   and then Anchor.Key_Bytes = 32
                   and then Anchor.Key_ID /= 0)
   is
      Version   : Unsigned_16;
      Algorithm : Unsigned_16;
      Key_Bytes : Unsigned_16;
      Flags     : Unsigned_16;
      Key_ID    : Unsigned_64;
      Non_Zero  : Unsigned_8 := 0;
   begin
      Anchor := (others => <>);

      if not Matches_Tag (Raw, 0, Lead_Tag)
        or else not Matches_Tag (Raw, 56, Trail_Tag)
      then
         Anchor.Status := Anchor_Malformed;
         return;
      end if;

      Version   := Read_U16 (Raw, 8);
      Algorithm := Read_U16 (Raw, 10);
      Key_Bytes := Read_U16 (Raw, 12);
      Flags     := Read_U16 (Raw, 14);
      Key_ID    := Read_U64 (Raw, 16);

      if Version /= Slot_Version_Current then
         Anchor.Status := Anchor_Malformed;
         return;
      end if;

      if Flags = 0 then
         --  Unanchored slot: all payload fields must be zero.
         for I in 0 .. 31 loop
            Non_Zero := Non_Zero or Raw (24 + I);
         end loop;
         if Algorithm = 0 and then Key_Bytes = 0
           and then Key_ID = 0 and then Non_Zero = 0
         then
            Anchor.Status := Anchor_Absent;
         else
            Anchor.Status := Anchor_Malformed;
         end if;
         return;
      end if;

      if Flags /= Slot_Flag_Enrolled
        or else Algorithm /= CuBit_Boot_Info.Trust_Alg_Ed25519
        or else Key_Bytes /= 32
        or else Key_ID = 0
      then
         Anchor.Status := Anchor_Malformed;
         return;
      end if;

      for I in 0 .. 31 loop
         Anchor.Ed25519 (SPARKNaCl.Index_32 (I)) := Raw (24 + I);
         Non_Zero := Non_Zero or Raw (24 + I);
      end loop;

      if Non_Zero = 0 then
         Anchor.Status := Anchor_Malformed;
         Anchor.Ed25519 := [others => 0];
         return;
      end if;

      Anchor.Status    := Anchor_Present;
      Anchor.Algorithm := Algorithm;
      Anchor.Key_Bytes := Key_Bytes;
      Anchor.Key_ID    := Key_ID;
   end Decode_Slot;

   procedure Decode_Embedded_Anchor
     (Raw    : Embedded_Slot_Bytes_Array;
      Anchor : out Decoded_Embedded_Anchor)
   is
   begin
      Decode_Slot (Raw, Lead_Magic, Trail_Magic, Anchor);
   end Decode_Embedded_Anchor;

   procedure Decode_Next_Embedded_Anchor
     (Raw    : Embedded_Slot_Bytes_Array;
      Anchor : out Decoded_Embedded_Anchor)
   is
   begin
      Decode_Slot (Raw, Next_Lead_Magic, Next_Trail_Magic, Anchor);
   end Decode_Next_Embedded_Anchor;

   function Keys_Equal (A, B : SPARKNaCl.Bytes_32) return Boolean is
      Diff : Unsigned_8 := 0;
   begin
      for I in SPARKNaCl.Index_32 loop
         Diff := Diff or (A (I) xor B (I));
      end loop;
      return Diff = 0;
   end Keys_Equal;

   function Evaluate
     (Secure_Boot_On       : Boolean;
      Embedded_Status      : Embedded_Decode_Status;
      Embedded_Key_ID_OK   : Boolean;
      Manifest_Present     : Boolean;
      ESP_Pub_Exists       : Boolean;
      ESP_Sig_Exists       : Boolean;
      ESP_Pub_Parsed_OK    : Boolean;
      ESP_Sig_Parsed_OK    : Boolean;
      ESP_Pub_Matches_Emb  : Boolean;
      Signature_Valid      : Boolean) return Policy_Decision
   is
      Refuse : constant Policy_Decision :=
        (Verdict               => Refuse_Invalid_Signature,
         Source                => No_Anchor,
         Force_Require_Digests => True,
         Embedded_Origin       => False,
         Manifest_Signed       => False);
   begin
      --  A corrupt embedded anchor slot is ALWAYS fatal (even with SecureBoot=off).
      if Embedded_Status = Anchor_Malformed then
         return (Refuse with delta Verdict => Refuse_Malformed_Embedded_Anchor);
      end if;

      if Embedded_Status = Anchor_Present then
         if not Embedded_Key_ID_OK then
            return (Refuse with delta Verdict => Refuse_Malformed_Embedded_Anchor);
         end if;
         if not Manifest_Present then
            return (Refuse with delta Verdict => Refuse_Missing_Manifest);
         end if;
         if not ESP_Sig_Exists then
            return (Refuse with delta Verdict => Refuse_Missing_Pub_Or_Sig);
         end if;
         if not ESP_Sig_Parsed_OK then
            return (Refuse with delta Verdict => Refuse_Malformed_Pub_Or_Sig);
         end if;
         --  If an ESP BOOT.PUB file is also present, it MUST match the
         --  Authenticode-bound embedded key (catch substitution attempts).
         if ESP_Pub_Exists then
            if not ESP_Pub_Parsed_OK then
               return (Refuse with delta Verdict => Refuse_Malformed_Pub_Or_Sig);
            end if;
            if not ESP_Pub_Matches_Emb then
               return (Refuse with delta Verdict => Refuse_Key_Substitution);
            end if;
         end if;
         if not Signature_Valid then
            return (Refuse with delta Verdict => Refuse_Invalid_Signature);
         end if;
         return
           (Verdict               => Allow_Signed_Boot,
            Source                => Embedded_Anchor,
            Force_Require_Digests => True,
            Embedded_Origin       => True,
            Manifest_Signed       => True);
      end if;

      --  Embedded_Status = Anchor_Absent from here on.
      --  Under UEFI Secure Boot ON, an unanchored BOOTX64.EFI MUST fail closed.
      if Secure_Boot_On then
         return (Refuse with delta Verdict => Refuse_Secure_Boot_Unanchored);
      end if;

      --  SecureBoot=off and no embedded anchor: preserve optional ESP signing.
      if ESP_Pub_Exists or else ESP_Sig_Exists then
         if not Manifest_Present then
            return (Refuse with delta Verdict => Refuse_Missing_Manifest);
         end if;
         if not ESP_Pub_Exists or else not ESP_Sig_Exists then
            return (Refuse with delta Verdict => Refuse_Missing_Pub_Or_Sig);
         end if;
         if not ESP_Pub_Parsed_OK or else not ESP_Sig_Parsed_OK then
            return (Refuse with delta Verdict => Refuse_Malformed_Pub_Or_Sig);
         end if;
         if not Signature_Valid then
            return (Refuse with delta Verdict => Refuse_Invalid_Signature);
         end if;
         return
           (Verdict               => Allow_Signed_Boot,
            Source                => ESP_Pub_Key,
            Force_Require_Digests => False,
            Embedded_Origin       => False,
            Manifest_Signed       => True);
      end if;

      return
        (Verdict               => Allow_Unsigned_Dev,
         Source                => No_Anchor,
         Force_Require_Digests => False,
         Embedded_Origin       => False,
         Manifest_Signed       => False);
   end Evaluate;

   function Read_U16_Any (Buf : Byte_Array; Off : Natural) return Unsigned_16
   with Pre => Buf'First = 0 and then Buf'Length in 2 .. 65536 and then Off <= Buf'Length - 2
   is
   begin
      return Unsigned_16 (Buf (Off))
        or Shift_Left (Unsigned_16 (Buf (Off + 1)), 8);
   end Read_U16_Any;

   function Read_U32_Any (Buf : Byte_Array; Off : Natural) return Unsigned_32
   with Pre => Buf'First = 0 and then Buf'Length in 4 .. 65536 and then Off <= Buf'Length - 4
   is
   begin
      return Unsigned_32 (Buf (Off))
        or Shift_Left (Unsigned_32 (Buf (Off + 1)), 8)
        or Shift_Left (Unsigned_32 (Buf (Off + 2)), 16)
        or Shift_Left (Unsigned_32 (Buf (Off + 3)), 24);
   end Read_U32_Any;

   --  EFI_CERT_X509_GUID: a5c059a1-94e4-4aa7-87b5-ab155c2bf072 (little-endian)
   X509_GUID : constant Byte_Array (0 .. 15) :=
     [16#A1#, 16#59#, 16#C0#, 16#A5#,
      16#E4#, 16#94#, 16#A7#, 16#4A#,
      16#87#, 16#B5#, 16#AB#, 16#15#,
      16#5C#, 16#2B#, 16#F0#, 16#72#];

   procedure Extract_Auth_X509
     (Auth       : Byte_Array;
      Cert_First : out Natural;
      Cert_Len   : out Natural;
      OK         : out Boolean)
   is
      DW_Len    : Unsigned_32;
      W_Rev     : Unsigned_16;
      W_Type    : Unsigned_16;
      ESL_Off   : Natural;
      List_Sz   : Unsigned_32;
      Hdr_Sz    : Unsigned_32;
      Sig_Sz    : Unsigned_32;
      Off_Cert  : Natural;
      Len_Cert  : Natural;
   begin
      Cert_First := 0;
      Cert_Len   := 0;
      OK         := False;

      --  EFI_TIME (16) + WIN_CERTIFICATE_UEFI_GUID header (24) + ESL (28) + Owner (16) + min DER (32)
      if Auth'Length < 116 then
         return;
      end if;

      DW_Len := Read_U32_Any (Auth, 16);
      W_Rev  := Read_U16_Any (Auth, 20);
      W_Type := Read_U16_Any (Auth, 22);
      if W_Rev /= 16#0200# or else W_Type /= 16#0EF1#
        or else DW_Len < 24 or else DW_Len > Unsigned_32 (Auth'Length - 16)
      then
         return;
      end if;

      ESL_Off := 16 + Natural (DW_Len);
      if Auth'Length - ESL_Off < 28 + 16 + 32 then
         return;
      end if;

      for I in 0 .. 15 loop
         if Auth (ESL_Off + I) /= X509_GUID (I) then
            return;
         end if;
      end loop;

      List_Sz := Read_U32_Any (Auth, ESL_Off + 16);
      Hdr_Sz  := Read_U32_Any (Auth, ESL_Off + 20);
      Sig_Sz  := Read_U32_Any (Auth, ESL_Off + 24);
      if List_Sz < 28 + 16 + 32
        or else List_Sz > Unsigned_32 (Auth'Length - ESL_Off)
        or else Hdr_Sz > List_Sz - 28
        or else Sig_Sz < 16 + 32
        or else Sig_Sz > List_Sz - 28 - Hdr_Sz
      then
         return;
      end if;

      Off_Cert := ESL_Off + 28 + Natural (Hdr_Sz) + 16;
      Len_Cert := Natural (Sig_Sz - 16);
      if Off_Cert > Auth'Length or else Len_Cert > Auth'Length - Off_Cert then
         return;
      end if;
      --  ASN.1 DER Certificate must begin with SEQUENCE (0x30)
      if Auth (Off_Cert) /= 16#30# then
         return;
      end if;

      Cert_First := Off_Cert;
      Cert_Len   := Len_Cert;
      OK         := True;
   end Extract_Auth_X509;

   procedure Extract_X509_CN
     (Cert   : Byte_Array;
      CN     : out String;
      CN_Len : out Natural)
   is
      Scan_Limit : constant Natural :=
        (if Cert'Length > 768 then 768 else Cert'Length);
   begin
      CN     := [others => ' '];
      CN_Len := 0;
      if Scan_Limit < 8 then
         return;
      end if;

      --  Scan for ASN.1 DER OID 2.5.4.3 (06 03 55 04 03) followed by
      --  UTF8String (0x0C), PrintableString (0x13), or IA5String (0x16).
      --  Keeping the last valid match selects Subject CN over Issuer CN.
      for I in 0 .. Scan_Limit - 8 loop
         pragma Loop_Invariant (CN_Len <= 64 and then CN_Len <= CN'Length);
         if Cert (I) = 16#06#
           and then Cert (I + 1) = 16#03#
           and then Cert (I + 2) = 16#55#
           and then Cert (I + 3) = 16#04#
           and then Cert (I + 4) = 16#03#
           and then Cert (I + 5) in 16#0C# | 16#13# | 16#16#
         then
            declare
               Str_Len : constant Natural := Natural (Cert (I + 6));
            begin
               if Str_Len in 1 .. 64 and then Str_Len <= Scan_Limit - (I + 7) then
                  CN := [others => ' '];
                  for K in 1 .. Str_Len loop
                     declare
                        B : constant Unsigned_8 := Cert (I + 6 + K);
                     begin
                        if B in 32 .. 126 then
                           CN (K) := Character'Val (B);
                        else
                           CN (K) := '?';
                        end if;
                     end;
                  end loop;
                  CN_Len := Str_Len;
               end if;
            end;
         end if;
      end loop;
   end Extract_X509_CN;

   procedure Extract_PreBoot_DRHDs
     (DMAR_Data : Firmware_Tables.Bytes;
      Plan      : out PreBoot_DRHD_Plan)
   is
      package DMAR renames Firmware_Tables.DMAR;
      use type DMAR.Record_Kind;

      Meta : constant DMAR.Table_Metadata := DMAR.Decode (DMAR_Data);

      function Is_Display_Only_Unit (Rec_Idx : Positive; Scopes : DMAR.Scope_Count) return Boolean is
      begin
         if Scopes /= 1 then
            return False;
         end if;
         declare
            Sc : constant DMAR.Scope_Result := DMAR.Read_Scope (DMAR_Data, Rec_Idx, 1);
         begin
            if not Sc.Valid or else Sc.Wire_Type /= 1
              or else Sc.Start_Bus /= 0 or else Sc.Paths /= 1
            then
               return False;
            end if;
            declare
               P : constant DMAR.Path_Result := DMAR.Read_Path (DMAR_Data, Rec_Idx, 1, 1);
            begin
               return P.Valid and then P.Device = 2 and then P.Func = 0;
            end;
         end;
      end Is_Display_Only_Unit;

      function Already_Recorded (Base : Unsigned_64; N : PreBoot_DRHD_Count) return Boolean is
      begin
         for J in 1 .. N loop
            if Plan.Units (J).Register_Base = Base then
               return True;
            end if;
         end loop;
         return False;
      end Already_Recorded;
   begin
      Plan := (others => <>);
      if not Meta.Valid then
         return;
      end if;

      Plan.Valid  := True;
      Plan.Opt_In := (Meta.Flags and 16#04#) /= 0;

      for R in 1 .. Meta.Count loop
         pragma Loop_Invariant
           (Plan.Valid
            and then Plan.Count <= Max_PreBoot_DRHDs
            and then (for all I in 1 .. Plan.Count =>
                        Plan.Units (I).Register_Base /= 0
                        and then (Plan.Units (I).Register_Base mod 4096) = 0
                        and then Plan.Units (I).Register_Base < Max_DRHD_Base));
         exit when Plan.Count = Max_PreBoot_DRHDs;

         declare
            Rec : constant DMAR.Record_Result := DMAR.Read_Record (DMAR_Data, R);
         begin
            if Rec.Valid and then Rec.Value.Kind = DMAR.Hardware_Unit then
               declare
                  Inc_All : constant Boolean := (Rec.Value.Unit_Flags and 16#01#) /= 0;
                  Base    : constant Unsigned_64 := Rec.Value.Register_Base;
               begin
                  if Rec.Value.Unit_Segment = 0
                    and then Base /= 0
                    and then (Base mod 4096) = 0
                    and then Base < Max_DRHD_Base
                    and then (Inc_All or else not Is_Display_Only_Unit (R, Rec.Value.Scopes))
                    and then not Already_Recorded (Base, Plan.Count)
                  then
                     Plan.Count := Plan.Count + 1;
                     Plan.Units (Plan.Count) :=
                       (Register_Base => Base,
                        Include_All   => Inc_All);
                  end if;
               end;
            end if;
         end;
      end loop;
   end Extract_PreBoot_DRHDs;

end Boot_Policy;
