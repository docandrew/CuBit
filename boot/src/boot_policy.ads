------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  SPARK-proved Secure Boot & embedded trust-anchor admission policy (BOOT-001).
--
--  @description
--  Closes the UEFI Secure Boot -> cubit-boot -> cubit_kernel chain of trust:
--    1. Decodes the 64-byte Authenticode-covered embedded trust-anchor slot
--       in BOOTX64.EFI (.rodata) with strict leading/trailing sentinel checks.
--    2. Enforces fail-closed policy whenever UEFI SecureBoot=on OR an
--       embedded trust anchor is present:
--         - SecureBoot=on without an embedded anchor -> REFUSE.
--         - Missing BOOT.CCL or BOOT.SIG -> REFUSE.
--         - ESP BOOT.PUB disagreeing with embedded anchor -> REFUSE.
--         - Invalid Ed25519 signature over BOOT.CCL -> REFUSE.
--         - Always forces Require_Digests = True and locks Trust_Anchor into
--           CuBit_Boot_Info for cubit_kernel + live hot-swap enforcement.
--    3. Preserves unsigned dev-mode ergonomics only when SecureBoot=off AND
--       no embedded anchor is present AND neither BOOT.PUB nor BOOT.SIG exists.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit_Boot_Info;
with Firmware_Tables;
with SPARKNaCl;

package Boot_Policy with SPARK_Mode => On, Pure is

   Embedded_Slot_Bytes : constant := 64;
   subtype Slot_Index is Natural range 0 .. Embedded_Slot_Bytes - 1;
   type Embedded_Slot_Bytes_Array is array (Slot_Index) of Unsigned_8;

   Slot_Version_Current : constant Unsigned_16 := 1;
   Slot_Flag_Enrolled   : constant Unsigned_16 := 16#0001#;

   type Embedded_Decode_Status is
     (Anchor_Absent,
      Anchor_Present,
      Anchor_Malformed);

   type Decoded_Embedded_Anchor is record
      Status    : Embedded_Decode_Status := Anchor_Malformed;
      Algorithm : Unsigned_16            := CuBit_Boot_Info.Trust_Alg_None;
      Key_Bytes : Unsigned_16            := 0;
      Key_ID    : Unsigned_64            := 0;
      Ed25519   : SPARKNaCl.Bytes_32     := [others => 0];
   end record;

   procedure Decode_Embedded_Anchor
     (Raw    : Embedded_Slot_Bytes_Array;
      Anchor : out Decoded_Embedded_Anchor)
   with Post =>
     (if Anchor.Status = Anchor_Present then
        Anchor.Algorithm = CuBit_Boot_Info.Trust_Alg_Ed25519
        and then Anchor.Key_Bytes = 32
        and then Anchor.Key_ID /= 0);

   --  BOOT-001.13: Decode the optional secondary/next rotation trust-anchor
   --  slot (CBANCH02..ENDANCH2) in BOOTX64.EFI .rodata.
   procedure Decode_Next_Embedded_Anchor
     (Raw    : Embedded_Slot_Bytes_Array;
      Anchor : out Decoded_Embedded_Anchor)
   with Post =>
     (if Anchor.Status = Anchor_Present then
        Anchor.Algorithm = CuBit_Boot_Info.Trust_Alg_Ed25519
        and then Anchor.Key_Bytes = 32
        and then Anchor.Key_ID /= 0);

   --  Constant-time comparison of two 32-byte Ed25519 public keys.
   function Keys_Equal (A, B : SPARKNaCl.Bytes_32) return Boolean;

   type Anchor_Source is (No_Anchor, Embedded_Anchor, ESP_Pub_Key);

   type Policy_Verdict is
     (Allow_Unsigned_Dev,
      Allow_Signed_Boot,
      Refuse_Malformed_Embedded_Anchor,
      Refuse_Secure_Boot_Unanchored,
      Refuse_Missing_Manifest,
      Refuse_Missing_Pub_Or_Sig,
      Refuse_Malformed_Pub_Or_Sig,
      Refuse_Key_Substitution,
      Refuse_Invalid_Signature,
      Refuse_Rollback_Violation);

   type Policy_Decision is record
      Verdict               : Policy_Verdict := Refuse_Invalid_Signature;
      Source                : Anchor_Source  := No_Anchor;
      Force_Require_Digests : Boolean        := True;
      Embedded_Origin       : Boolean        := False;
      Manifest_Signed       : Boolean        := False;
   end record;

   function Is_Allowed (V : Policy_Verdict) return Boolean is
     (V in Allow_Unsigned_Dev | Allow_Signed_Boot);

   function Verdict_Message (V : Policy_Verdict) return String is
     (case V is
        when Allow_Unsigned_Dev =>
          "unsigned dev boot permitted (SecureBoot=off, no embedded anchor)",
        when Allow_Signed_Boot =>
          "signed BOOT.CCL verified",
        when Refuse_Malformed_Embedded_Anchor =>
          "embedded BOOTX64.EFI trust anchor slot is malformed or Key_ID mismatch",
        when Refuse_Secure_Boot_Unanchored =>
          "SecureBoot=on requires an Authenticode-bound embedded trust anchor in BOOTX64.EFI",
        when Refuse_Missing_Manifest =>
          "missing /EFI/CUBIT/BOOT.CCL while boot signing is enforced",
        when Refuse_Missing_Pub_Or_Sig =>
          "missing BOOT.PUB or BOOT.SIG",
        when Refuse_Malformed_Pub_Or_Sig =>
          "malformed Ed25519 key or signature",
        when Refuse_Key_Substitution =>
          "ESP BOOT.PUB does not match embedded Authenticode-bound trust anchor",
        when Refuse_Invalid_Signature =>
          "BOOT.CCL Ed25519 signature invalid",
        when Refuse_Rollback_Violation =>
          "security-version downgrade below hardware anti-rollback floor");

   --  Pure SPARK policy evaluation proving fail-closed Secure Boot guarantees.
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
   with Post =>
     --  1. SecureBoot=on can NEVER boot unsigned.
     (if Secure_Boot_On then Evaluate'Result.Verdict /= Allow_Unsigned_Dev)
     --  2. SecureBoot=on without a valid embedded anchor ALWAYS refuses.
     and then (if Secure_Boot_On
                 and then (Embedded_Status /= Anchor_Present or else not Embedded_Key_ID_OK)
               then not Is_Allowed (Evaluate'Result.Verdict))
     --  3. Embedded anchor ALWAYS requires a valid signed manifest, refuses key
     --     substitution, forces digest pinning, and marks Embedded_Origin.
     and then (if Embedded_Status = Anchor_Present and then Embedded_Key_ID_OK
                 and then Is_Allowed (Evaluate'Result.Verdict)
               then Evaluate'Result.Verdict = Allow_Signed_Boot
                    and then Evaluate'Result.Source = Embedded_Anchor
                    and then Evaluate'Result.Force_Require_Digests
                    and then Evaluate'Result.Embedded_Origin
                    and then Evaluate'Result.Manifest_Signed
                    and then Manifest_Present
                    and then Signature_Valid
                    and then (not ESP_Pub_Exists or else ESP_Pub_Matches_Emb))
     --  4. Any Allow_Signed_Boot requires a present manifest and valid signature.
     and then (if Evaluate'Result.Verdict = Allow_Signed_Boot then
                 Manifest_Present
                 and then Signature_Valid
                 and then Evaluate'Result.Manifest_Signed
                 and then Evaluate'Result.Source /= No_Anchor);

   --  BOOT-001.9: Hardware anti-rollback Security Version Number (SVN) policy.
   --  When boot signing / Secure Boot is enforced, Candidate_SVN must meet or
   --  exceed the monotonic hardware floor Min_SVN.
   function SVN_Allowed
     (Enforced      : Boolean;
      Candidate_SVN : Unsigned_32;
      Min_SVN       : Unsigned_32) return Boolean
   is (not Enforced or else Candidate_SVN >= Min_SVN)
   with Post =>
     (if Enforced and then Candidate_SVN < Min_SVN then not SVN_Allowed'Result);

   --  Monotonic anti-rollback floor update rule:
   --    * Never decreases (Next >= Current_Min_SVN).
   --    * Never advances during an unconfirmed trial boot (Is_Pending_Trial) so
   --      a failed trial can still roll back via STATE.CCL.
   --    * Advances to Booted_SVN on confirmed/normal boots when Enforced.
   function Next_Min_SVN
     (Enforced         : Boolean;
      Is_Pending_Trial : Boolean;
      Current_Min_SVN  : Unsigned_32;
      Booted_SVN       : Unsigned_32) return Unsigned_32
   is (if Enforced and then not Is_Pending_Trial and then Booted_SVN > Current_Min_SVN
       then Booted_SVN
       else Current_Min_SVN)
   with Post =>
     Next_Min_SVN'Result >= Current_Min_SVN
     and then (if Is_Pending_Trial then Next_Min_SVN'Result = Current_Min_SVN)
     and then (if Enforced and then not Is_Pending_Trial and then Booted_SVN >= Current_Min_SVN
               then Next_Min_SVN'Result = Booted_SVN);

   --  BOOT-001.11: Under Secure Boot / embedded anchor enforcement, unsigned
   --  STATE.CCL on the ESP can never downgrade generation selection below the
   --  signed BOOT.CCL min-generation floor, and unsigned PROVISION.CCL can
   --  never hijack boot mode into Converge.
   function State_Selection_Allowed
     (Enforced     : Boolean;
      Selected_Gen : Unsigned_32;
      Min_Gen      : Unsigned_32) return Boolean
   is (not Enforced or else Min_Gen = 0 or else Selected_Gen >= Min_Gen)
   with Post =>
     (if Enforced and then Min_Gen > 0 and then Selected_Gen < Min_Gen
      then not State_Selection_Allowed'Result);

   function Provision_Override_Allowed (Enforced : Boolean) return Boolean is
     (not Enforced)
   with Post => (if Enforced then not Provision_Override_Allowed'Result);

   --  BOOT-001.12 / TRUST-001.1: Extract the raw X.509 DER certificate span
   --  directly from a UEFI 2.10 EFI_VARIABLE_AUTHENTICATION_2 bundle (DB.AUT /
   --  PK.AUT) without trusting any plain-text CA.FPR file on the ESP.
   type Byte_Array is array (Natural range <>) of Unsigned_8;

   procedure Extract_Auth_X509
     (Auth       : Byte_Array;
      Cert_First : out Natural;
      Cert_Len   : out Natural;
      OK         : out Boolean)
   with Pre  => Auth'First = 0 and then Auth'Length <= 65536,
        Post => (if OK then
                   Cert_Len >= 32
                   and then Cert_First <= Auth'Length
                   and then Cert_Len <= Auth'Length - Cert_First
                 else Cert_First = 0 and then Cert_Len = 0);

   --  Extract the X.509 Subject Common Name (OID 2.5.4.3) from a DER cert as
   --  sanitized printable ASCII (returns CN_Len = 0 if absent).
   procedure Extract_X509_CN
     (Cert   : Byte_Array;
      CN     : out String;
      CN_Len : out Natural)
   with Pre  => Cert'First = 0 and then Cert'Length <= 65536
                and then CN'First = 1 and then CN'Length >= 64,
        Post => CN_Len <= 64 and then CN_Len <= CN'Length;

   --  BOOT-001.12 Part 2: Pure SPARK ACPI DMAR extractor for pre-boot Intel
   --  VT-d DMA protection right after ExitBootServices. Validates table extent
   --  and checksum via Firmware_Tables.DMAR, skips display-only (00:02.0) DRHD
   --  units so GOP scanout stays alive, and guarantees every returned MMIO base
   --  is non-zero, 4 KiB page-aligned, and within 48-bit physical address space.
   Max_PreBoot_DRHDs : constant := 8;
   Max_DRHD_Base     : constant Unsigned_64 := 16#0001_0000_0000_0000#;

   type PreBoot_DRHD_Unit is record
      Register_Base : Unsigned_64 := 0;
      Include_All   : Boolean     := False;
   end record;

   subtype PreBoot_DRHD_Index is Positive range 1 .. Max_PreBoot_DRHDs;
   subtype PreBoot_DRHD_Count is Natural range 0 .. Max_PreBoot_DRHDs;
   type PreBoot_DRHD_Array is array (PreBoot_DRHD_Index) of PreBoot_DRHD_Unit;

   type PreBoot_DRHD_Plan is record
      Valid  : Boolean            := False;
      Opt_In : Boolean            := False;
      Count  : PreBoot_DRHD_Count := 0;
      Units  : PreBoot_DRHD_Array := [others => <>];
   end record;

   procedure Extract_PreBoot_DRHDs
     (DMAR_Data : Firmware_Tables.Bytes;
      Plan      : out PreBoot_DRHD_Plan)
   with Pre  => DMAR_Data'Length <= 65_536,
        Post =>
          (if not Plan.Valid then Plan.Count = 0
           else (for all I in 1 .. Plan.Count =>
                   Plan.Units (I).Register_Base /= 0
                   and then (Plan.Units (I).Register_Base mod 4096) = 0
                   and then Plan.Units (I).Register_Base < Max_DRHD_Base));

end Boot_Policy;
