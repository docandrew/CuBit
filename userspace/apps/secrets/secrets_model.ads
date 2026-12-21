------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK model, write-only metadata decoder, Recovery Kit formatter, and
--  Room Lock Rules presenter for secrets.app (CTX-002.3 Slice 3).
--
--  @description
--  Enforces write-only Safe Deposit Box hygiene by construction: Secret_Entry
--  holds ONLY secret names, holder role IDs, and revocation status — never
--  secret values. 100% deployment-agnostic: zero hardcoded zone names.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Secrets_Model with
   SPARK_Mode => On,
   Pure
is
   Max_Entries     : constant := 64;
   Max_Rooms       : constant := 16;
   Max_Name_Len    : constant := 64;
   Max_Holder_Len  : constant := 64;
   Max_Summary_Len : constant := 96;
   Max_Label_Len   : constant := 24;

   type Main_Tab is (Tab_Secrets, Tab_SignIn, Tab_Zones_Backup);

   subtype Entry_Count is Natural range 0 .. Max_Entries;
   subtype Entry_Index is Positive range 1 .. Max_Entries;
   subtype Room_Count  is Natural range 0 .. Max_Rooms;
   subtype Room_Index  is Positive range 1 .. Max_Rooms;

   type Byte_Page is array (Natural range 0 .. 4_095) of Unsigned_8;
   type Recovery_Bytes is array (Natural range 0 .. 31) of Unsigned_8;
   --  32 bytes = 64 hex chars + 7 dashes = 71 chars (8 groups of 8 hex digits,
   --  split cleanly into two 35-char printable lines).
   subtype Recovery_Line is String (1 .. 35);

   type Tier_Id is (Tier_Vault, Tier_Domain, Tier_System);

   type Tier_Summary is record
      Queried             : Boolean     := False;
      Denied              : Boolean     := False;
      Persistence_Enabled : Boolean     := False;
      Locked              : Boolean     := True;
      Hardware_Only       : Boolean     := False;
      TPM_Anti_Rollback    : Boolean     := False;
      TPM_Sealed           : Boolean     := False;
      PCR_Policy_Bound     : Boolean     := False;
      Vault_Missing_Tamper : Boolean     := False;
      IOMMU_Active         : Boolean     := False;
      FIDO2_Enrolled       : Boolean     := False;
      PIV_ECDH_Enrolled    : Boolean     := False;
      Slot_Mask           : Unsigned_32 := 0;
      Generation          : Unsigned_64 := 0;
      Total_Failures      : Unsigned_64 := 0;
   end record;

   type Tier_Summary_Array is array (Tier_Id) of Tier_Summary;

   --  Write-only secret metadata row (ZERO value field by design!).
   type Secret_Entry is record
      Name            : String (1 .. Max_Name_Len) := [others => ' '];
      Name_Len        : Natural range 0 .. Max_Name_Len := 0;
      Holder_ID       : String (1 .. Max_Holder_Len) := [others => ' '];
      Holder_Len      : Natural range 0 .. Max_Holder_Len := 0;
      Target_Count    : Natural range 0 .. 4 := 0;
      Targets_Summary : String (1 .. Max_Summary_Len) := [others => ' '];
      Summary_Len     : Natural range 0 .. Max_Summary_Len := 0;
      Use_Revoked     : Boolean := False;
   end record;

   type Secret_Entry_Array is array (Entry_Index) of Secret_Entry;

   --  Config-driven Room Lock Rule from `trust.zone.*` (zero hardcoded zones).
   type Room_Lock_Rule is record
      Label         : String (1 .. Max_Label_Len) := [others => ' '];
      Label_Len     : Natural range 0 .. Max_Label_Len := 0;
      Accent_RGB    : Unsigned_32 := 16#2563EB#;
      Auth_Code     : Unsigned_8  := 0;  --  0=None, 1=Password, 2=HWKey, 3=Federated_MFA
      Network_Code  : Unsigned_8  := 2;  --  0=Offline, 1=Public_Web, 2=Standard
      Shielded      : Boolean     := False;
      Ephemeral     : Boolean     := False;
      Presence      : Boolean     := False;
      Confirm       : Boolean     := False;
   end record;

   type Room_Rule_Array is array (Room_Index) of Room_Lock_Rule;

   --  Slot bit helpers matching Secrets_Vault.Slot_Mask:
   --    bit 1 (2) = Passphrase, bit 2 (4) = Hardware Key,
   --    bit 3 (8) = Recovery Key, bit 4 (16) = TPM Boot.
   Slot_Bit_Passphrase   : constant Unsigned_32 := 2;
   Slot_Bit_Hardware_Key : constant Unsigned_32 := 4;
   Slot_Bit_Recovery_Key : constant Unsigned_32 := 8;
   Slot_Bit_TPM_Boot     : constant Unsigned_32 := 16;

   function Has_Slot (Mask : Unsigned_32; Bit : Unsigned_32) return Boolean is
     ((Mask and Bit) /= 0)
   with Global => null;

   function Enrolled_Slot_Count (Mask : Unsigned_32) return Natural
   with Global => null,
        Post   => Enrolled_Slot_Count'Result <= 4;

   --  Decode List_Metadata_Operation's 4 KiB loan page into write-only rows.
   procedure Decode_Metadata_Page
     (Page    : in  Byte_Page;
      Bytes   : in  Natural;
      Entries : out Secret_Entry_Array;
      Count   : out Entry_Count;
      OK      : out Boolean)
   with Global => null,
        Pre    => Bytes <= 4_096,
        Post   => (if not OK then Count = 0);

   --  Format a 256-bit Recovery Key into two clean 35-character lines of
   --  hyphen-grouped uppercase hex ("XXXX-XXXX-XXXX-XXXX-...").
   procedure Format_Recovery_Lines
     (Key   : in  Recovery_Bytes;
      Line1 : out Recovery_Line;
      Line2 : out Recovery_Line)
   with Global => null;

   --  Parse a user-entered hex Recovery Kit string (ignoring '-' and spaces,
   --  accepting uppercase or lowercase hex) into exact 32 raw key bytes.
   --  Zeroizes Key and sets OK = False on any malformed input (SEC-027.3).
   procedure Parse_Recovery_Key
     (Text : in  String;
      Key  : out Recovery_Bytes;
      OK   : out Boolean)
   with Global => null,
        Post   => (if not OK then (for all I in Key'Range => Key (I) = 0));

   --  Format a 6-digit RFC 6238 TOTP code as "NNN NNN".
   function Format_TOTP_6 (Code : Unsigned_32) return String
   with Global => null,
        Pre    => Code < 1_000_000,
        Post   => Format_TOTP_6'Result'First = 1
                  and then Format_TOTP_6'Result'Length = 7;

   --  Masked password display string ("******") of Length <= 32.
   function Mask_Bullets (Len : Natural) return String
   with Global => null,
        Post   => Mask_Bullets'Result'First = 1
                  and then Mask_Bullets'Result'Length <= 32;

   --  Bounded decimal formatting (pure SPARK, zero heap).
   function Format_Natural (V : Natural) return String
   with Global => null,
        Post   => Format_Natural'Result'First = 1
                  and then Format_Natural'Result'Length in 1 .. 12;

   --  Friendly service holder label for a registered role ID.
   function Holder_Label (Role : Unsigned_64) return String
   with Global => null;

   --  Plain-English app label for a signed package ID (e.g. "com.cubit.mail"
   --  -> "Mail", "com.cubit.secrets" -> "Saved manually"). Full package ID is
   --  kept available for hover tooltips and audit details.
   function Friendly_App_Name (Holder_ID : String) return String
   with Global => null;

   --  True when the secret was saved manually by the user rather than enrolled
   --  by an external app (used to disable the per-app Enabled checkbox).
   function Is_Personal_Secret (Holder_ID : String) return Boolean
   with Global => null;

   --  Human-readable Room Lock Rule summary for a configured Trust Zone.
   function Lock_Rule_Summary (R : Room_Lock_Rule) return String
   with Global => null;

   --  24-bit RGB bevel scaling helper (matching zones.app).
   function Scale_RGB (RGB : Unsigned_32; Num, Den : Positive) return Unsigned_32
   with Global => null,
        Pre    => Num <= 512 and then Den <= 512,
        Post   => Scale_RGB'Result <= 16#FFFFFF#;

   --  SEC-029.6 Wave 5: Pure SPARK passphrase strength indicator for vault
   --  creation and encrypted backup export modals.
   type Passphrase_Strength is
     (Pass_Too_Short,
      Pass_Weak,
      Pass_Fair,
      Pass_Strong);

   function Evaluate_Passphrase_Strength (Pass : String) return Passphrase_Strength
   with Global => null,
        Pre    => Pass'Length <= 256,
        Post   =>
          (if Pass'Length < 8 then
             Evaluate_Passphrase_Strength'Result = Pass_Too_Short)
          and then
          (if Evaluate_Passphrase_Strength'Result = Pass_Strong then
             Pass'Length >= 12);

   function Strength_Label (S : Passphrase_Strength) return String
   with Global => null;

end Secrets_Model;
