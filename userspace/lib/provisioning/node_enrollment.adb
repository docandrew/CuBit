------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  SPARK-proved unified Homelab + Enterprise node enrollment and signed
--  Machine_Claim admission gate.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Node_Enrollment with SPARK_Mode is

   use type Disk_Policy.Resolve_Verdict;

   function Enrollment_Verdict_Image (V : Enrollment_Verdict) return String is
     (case V is
         when Auto_Approved              => "auto-approved",
         when Awaiting_Operator_Approval => "awaiting-operator-approval",
         when Refused_Insecure_Boot      => "refused-insecure-boot",
         when Refused_Unattested         => "refused-unattested",
         when Refused_Unknown_Hardware   => "refused-unknown-hardware",
         when Refused_Invalid_Identity   => "refused-invalid-identity");

   function Claim_Verdict_Image (V : Claim_Verdict) return String is
     (case V is
         when Claim_Admitted                       => "admitted",
         when Claim_Refused_Unsigned               => "refused-unsigned",
         when Claim_Refused_Wrong_Hardware         => "refused-wrong-hardware",
         when Claim_Refused_Epoch_Replay           => "refused-epoch-replay",
         when Claim_Refused_Insecure_Boot          => "refused-insecure-boot",
         when Claim_Refused_Invalid_Payload        => "refused-invalid-payload",
         when Claim_Refused_Pinned_Disk_Mismatch   => "refused-pinned-disk-mismatch",
         when Claim_Refused_Other_Data_Unconfirmed => "refused-other-data-unconfirmed",
         when Claim_Refused_Disk_Policy_Failed     => "refused-disk-policy-failed");

   procedure Evaluate_Enrollment
     (Node             : Node_Identity;
      Channel          : Auth_Channel;
      Pairing_Verified : Boolean;
      Policy           : Enrollment_Policy;
      Allowlist        : EK_Allowlist;
      Verdict          : out Enrollment_Verdict)
   is
   begin
      if not Is_Hex_64 (Node.Hardware_ID) or else Node.Hardware_ID = Zero_Hex_64 then
         Verdict := Refused_Invalid_Identity;
         return;
      end if;

      if Policy.Require_Secure_Boot and then not Node.Secure_Boot_Enabled then
         Verdict := Refused_Insecure_Boot;
         return;
      end if;

      if Policy.Require_TPM2_Quote
        and then (not Node.Has_TPM2_EK or else not Node.TPM2_Quote_Verified)
      then
         Verdict := Refused_Unattested;
         return;
      end if;

      --  Homelab / workstation SAS pairing path
      if Channel = Channel_Pairing_SAS and then Policy.Allow_Pairing_SAS then
         if Pairing_Verified then
            Verdict := Auto_Approved;
         elsif Policy.Allow_Manual_Queue then
            Verdict := Awaiting_Operator_Approval;
         else
            Verdict := Refused_Unattested;
         end if;
         return;
      end if;

      --  Enterprise / cluster TPM2 EK allowlist zero-touch path
      if Channel = Channel_Fleet_CA_mTLS
        and then Node.Has_TPM2_EK
        and then Node.TPM2_Quote_Verified
        and then In_Allowlist (Allowlist, Node.TPM2_EK_SHA256)
      then
         Verdict := Auto_Approved;
         return;
      end if;

      if Policy.Allow_Manual_Queue then
         Verdict := Awaiting_Operator_Approval;
      else
         Verdict := Refused_Unknown_Hardware;
      end if;
   end Evaluate_Enrollment;

   procedure Admit_Claim
     (Claim              : Machine_Claim;
      Local_Node         : Node_Identity;
      Local_Inventory    : Disk_Policy.Disk_Inventory;
      Last_Applied_Epoch : Unsigned_64;
      Next_Epoch         : out Unsigned_64;
      Plan               : out Disk_Policy.Resolved_Plan;
      Policy_Verdict     : out Disk_Policy.Resolve_Verdict;
      Verdict            : out Claim_Verdict)
   is
      Pinned_Found : Boolean := False;
      Pinned_Idx   : Disk_Policy.Disk_Index := 1;
   begin
      Next_Epoch     := Last_Applied_Epoch;
      Plan           := (others => <>);
      Policy_Verdict := Disk_Policy.No_Matching_System_Disk;

      if not Claim.Signature_Verified then
         Verdict := Claim_Refused_Unsigned;
         return;
      end if;

      if not Is_Hex_64 (Local_Node.Hardware_ID)
        or else Local_Node.Hardware_ID = Zero_Hex_64
        or else Claim.Hardware_ID /= Local_Node.Hardware_ID
      then
         Verdict := Claim_Refused_Wrong_Hardware;
         return;
      end if;

      if Claim.Provision_Epoch <= Last_Applied_Epoch then
         Verdict := Claim_Refused_Epoch_Replay;
         return;
      end if;

      if Claim.Require_Secure_Boot and then not Local_Node.Secure_Boot_Enabled then
         Verdict := Claim_Refused_Insecure_Boot;
         return;
      end if;

      if Claim.Target_Generation = 0 or else Claim.Storehouse_URL.Length = 0 then
         Verdict := Claim_Refused_Invalid_Payload;
         return;
      end if;

      if Claim.Use_Explicit_Disk_Pin then
         if not Disk_Policy.Policy_Valid (Claim.Policy) then
            Policy_Verdict := Disk_Policy.Invalid_Policy;
            Verdict        := Claim_Refused_Invalid_Payload;
            return;
         end if;

         for I in 1 .. Local_Inventory.Count loop
            pragma Loop_Invariant
              (if Pinned_Found then
                 Pinned_Idx <= Local_Inventory.Count
                 and then Disk_Policy.Identity_Matches
                            (Local_Inventory.Disks (Pinned_Idx), Claim.Pinned_System_Disk));
            if Disk_Policy.Identity_Matches (Local_Inventory.Disks (I), Claim.Pinned_System_Disk) then
               Pinned_Found := True;
               Pinned_Idx   := I;
               exit;
            end if;
         end loop;

         if not Pinned_Found then
            Verdict := Claim_Refused_Pinned_Disk_Mismatch;
            return;
         end if;

         if Local_Inventory.Disks (Pinned_Idx).State = Disk_Policy.State_Other_Data
           and then not Claim.Allow_Wipe_Other_Data
         then
            Policy_Verdict := Disk_Policy.Needs_Confirmation;
            Verdict        := Claim_Refused_Other_Data_Unconfirmed;
            return;
         end if;

         Plan :=
           (Has_System_Disk => True,
            System_Disk     => Pinned_Idx,
            Data_Count      => 0,
            Data_Disks      => [others => 1],
            ESP_MiB         => Claim.Policy.ESP_MiB,
            Inode_Ratio     => Claim.Policy.Inode_Ratio);
         Policy_Verdict := Disk_Policy.Resolved;
         Next_Epoch     := Claim.Provision_Epoch;
         Verdict        := Claim_Admitted;
         return;
      end if;

      --  Declarative disk-policy resolution against live local inventory
      Disk_Policy.Resolve (Claim.Policy, Local_Inventory, Plan, Policy_Verdict);
      if Policy_Verdict /= Disk_Policy.Resolved then
         if Policy_Verdict = Disk_Policy.Needs_Confirmation then
            Verdict := Claim_Refused_Other_Data_Unconfirmed;
         else
            Verdict := Claim_Refused_Disk_Policy_Failed;
         end if;
         return;
      end if;

      Next_Epoch := Claim.Provision_Epoch;
      Verdict    := Claim_Admitted;
   end Admit_Claim;

end Node_Enrollment;
