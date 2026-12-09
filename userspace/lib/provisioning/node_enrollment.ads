------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Unified Homelab + Enterprise attested node enrollment and signed
--  Machine_Claim admission gate (BOOT-001.4 Converger). Pure SPARK.
--
--  @description
--  Implements two formally proved security boundaries:
--    1. Evaluate_Enrollment (control-plane side): decides whether a booting
--       discovery node is Auto_Approved, queued Awaiting_Operator_Approval,
--       or Refused, unifying homelab SAS pairing with enterprise TPM2 EK
--       allowlists and Secure Boot requirements.
--    2. Admit_Claim (node-side Converger gate): validates a signed
--       Machine_Claim against the node's own hardware identity, monotonic
--       provisioning epoch, Secure Boot state, and live Disk_Inventory before
--       any disk write or system installation may begin.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Disk_Policy;

package Node_Enrollment with SPARK_Mode, Pure is

   use type Disk_Policy.Disk_State;

   Max_Allowlist : constant := 64;
   subtype Allowlist_Count is Natural range 0 .. Max_Allowlist;
   subtype Allowlist_Index is Positive range 1 .. Max_Allowlist;

   subtype Hex_64 is String (1 .. 64);

   Zero_Hex_64 : constant Hex_64 := [others => '0'];

   function Is_Hex_64 (S : Hex_64) return Boolean is
     (for all I in S'Range =>
        S (I) in '0' .. '9' or else S (I) in 'a' .. 'f' or else S (I) in 'A' .. 'F');

   type Node_Identity is record
      Hardware_ID         : Hex_64  := Zero_Hex_64; --  SHA-256(SMBIOS UUID + board serial)
      Has_TPM2_EK         : Boolean := False;
      TPM2_EK_SHA256      : Hex_64  := Zero_Hex_64;
      TPM2_Quote_Verified : Boolean := False;       --  PCR 0..7 + PCR 11 quote verified
      Secure_Boot_Enabled : Boolean := False;
   end record;

   type Auth_Channel is
     (Channel_None,
      Channel_Pairing_SAS,    --  Homelab / workstation short auth string
      Channel_Fleet_CA_mTLS); --  Enterprise / cluster attested mTLS

   type Allowlist_Array is array (Allowlist_Index) of Hex_64;

   type EK_Allowlist is record
      Count   : Allowlist_Count := 0;
      Entries : Allowlist_Array := [others => Zero_Hex_64];
   end record;

   function In_Allowlist (List : EK_Allowlist; EK : Hex_64) return Boolean is
     (for some I in 1 .. List.Count => List.Entries (I) = EK);

   type Enrollment_Policy is record
      Allow_Pairing_SAS   : Boolean := True;
      Require_TPM2_Quote  : Boolean := False;
      Require_Secure_Boot : Boolean := False;
      Allow_Manual_Queue  : Boolean := True;
   end record;

   type Enrollment_Verdict is
     (Auto_Approved,
      Awaiting_Operator_Approval,
      Refused_Insecure_Boot,
      Refused_Unattested,
      Refused_Unknown_Hardware,
      Refused_Invalid_Identity);

   procedure Evaluate_Enrollment
     (Node             : Node_Identity;
      Channel          : Auth_Channel;
      Pairing_Verified : Boolean;
      Policy           : Enrollment_Policy;
      Allowlist        : EK_Allowlist;
      Verdict          : out Enrollment_Verdict)
   with Post =>
     (if Verdict = Auto_Approved then
        Is_Hex_64 (Node.Hardware_ID)
        and then Node.Hardware_ID /= Zero_Hex_64
        and then (not Policy.Require_Secure_Boot or else Node.Secure_Boot_Enabled)
        and then (not Policy.Require_TPM2_Quote
                  or else (Node.Has_TPM2_EK and then Node.TPM2_Quote_Verified))
        and then ((Channel = Channel_Pairing_SAS
                   and then Policy.Allow_Pairing_SAS
                   and then Pairing_Verified)
                  or else (Channel = Channel_Fleet_CA_mTLS
                           and then Node.Has_TPM2_EK
                           and then Node.TPM2_Quote_Verified
                           and then In_Allowlist (Allowlist, Node.TPM2_EK_SHA256))));

   ---------------------------------------------------------------------------
   --  Node-side signed Machine_Claim admission gate
   ---------------------------------------------------------------------------

   type Machine_Claim is record
      Hardware_ID           : Hex_64                       := Zero_Hex_64;
      Provision_Epoch       : Unsigned_64                  := 0;
      Signature_Verified    : Boolean                      := False;
      Require_Secure_Boot   : Boolean                      := False;
      Target_Generation     : Unsigned_32                  := 0;
      Storehouse_URL        : Disk_Policy.Bounded_Text     := (others => <>);
      Use_Explicit_Disk_Pin : Boolean                      := False;
      Pinned_System_Disk    : Disk_Policy.Inventory_Disk   := (others => <>);
      Allow_Wipe_Other_Data : Boolean                      := False;
      Policy                : Disk_Policy.Disk_Policy_Spec := (others => <>);
   end record;

   type Claim_Verdict is
     (Claim_Admitted,
      Claim_Refused_Unsigned,
      Claim_Refused_Wrong_Hardware,
      Claim_Refused_Epoch_Replay,
      Claim_Refused_Insecure_Boot,
      Claim_Refused_Invalid_Payload,
      Claim_Refused_Pinned_Disk_Mismatch,
      Claim_Refused_Other_Data_Unconfirmed,
      Claim_Refused_Disk_Policy_Failed);

   procedure Admit_Claim
     (Claim              : Machine_Claim;
      Local_Node         : Node_Identity;
      Local_Inventory    : Disk_Policy.Disk_Inventory;
      Last_Applied_Epoch : Unsigned_64;
      Next_Epoch         : out Unsigned_64;
      Plan               : out Disk_Policy.Resolved_Plan;
      Policy_Verdict     : out Disk_Policy.Resolve_Verdict;
      Verdict            : out Claim_Verdict)
   with Post =>
     (if Verdict = Claim_Admitted then
        Claim.Signature_Verified
        and then Is_Hex_64 (Local_Node.Hardware_ID)
        and then Local_Node.Hardware_ID /= Zero_Hex_64
        and then Claim.Hardware_ID = Local_Node.Hardware_ID
        and then Claim.Provision_Epoch > Last_Applied_Epoch
        and then Next_Epoch = Claim.Provision_Epoch
        and then (not Claim.Require_Secure_Boot or else Local_Node.Secure_Boot_Enabled)
        and then Claim.Target_Generation >= 1
        and then Claim.Storehouse_URL.Length > 0
        and then Plan.Has_System_Disk
        and then Plan.System_Disk <= Local_Inventory.Count
        and then (if Claim.Use_Explicit_Disk_Pin then
                    Disk_Policy.Identity_Matches
                      (Local_Inventory.Disks (Plan.System_Disk), Claim.Pinned_System_Disk)
                    and then (Local_Inventory.Disks (Plan.System_Disk).State /= Disk_Policy.State_Other_Data
                              or else Claim.Allow_Wipe_Other_Data)
                  else
                    Disk_Policy.Matches_System
                      (Claim.Policy, Local_Inventory.Disks (Plan.System_Disk))
                    and then Local_Inventory.Disks (Plan.System_Disk).State /= Disk_Policy.State_Other_Data)
      else
        Next_Epoch = Last_Applied_Epoch
        and then not Plan.Has_System_Disk);

   function Enrollment_Verdict_Image (V : Enrollment_Verdict) return String;
   function Claim_Verdict_Image (V : Claim_Verdict) return String;

end Node_Enrollment;
