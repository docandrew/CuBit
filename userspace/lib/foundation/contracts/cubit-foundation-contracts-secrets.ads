------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for secrets.svc
--  (CuBit.Secrets_Protocol + CuBit.Login_Helper_Protocol), shared by
--  secrets.svc, CuBit.Secrets.Client, and CuBit.Foundation.Audit (FOUND-001.1).
--
--  @description
--  Eliminates Writable loan mismatches between callers (wifi.svc, bluetooth.svc,
--  secrets.app, cussh.app, login helpers) and secrets.svc. Secret-bearing ops
--  explicitly declare Loan => Read_Write, Wipe_Loan => True so defense-in-depth
--  server-side zeroization stays active; pure policy/metadata inputs declare
--  Loan => Read_Only, Wipe_Loan => False.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Secrets_Protocol;
with CuBit.Login_Helper_Protocol;

package CuBit.Foundation.Contracts.Secrets with
   Pure,
   SPARK_Mode => On
is
   package SP  renames CuBit.Secrets_Protocol;
   package LHP renames CuBit.Login_Helper_Protocol;

   type Op_Kind is
     (Op_Store,
      Op_Forget,
      Op_Status,
      Op_Use,
      Op_Revoke_Use,
      Op_Unlock_Vault,
      Op_Lock_Vault,
      Op_Init_Builder_Key,
      Op_Get_Builder_Certs,
      Op_Sign_Program,
      Op_Vault_Info,
      Op_Enroll_Slot,
      Op_Revoke_Slot,
      Op_List_Metadata,
      Op_Enroll_Scoped_Signer,
      Op_Unlock_TPM_Policy,
      Op_Set_Process_Identity,
      Op_Revoke_Process,
      Op_Step_Up_Authenticate,
      Op_Reveal_Once,
      Op_Export_Backup,
      Op_Import_Backup,
      Op_Export_Install_Seed,
      Op_Set_Egress_Targets,
      Op_Store_For_App,
      Op_Identify_Process,
      Op_Enroll_HW_Factor,
      Op_Unlock_HW_Factor,
      Op_Export_Login_Attestation_Key,
      Op_Fetch_Secret_For_Login,
      Op_Fetch_Secret_For_SSH_Sign);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Store =>
        (Label          => Operation_Label (SP.Store_Operation),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => 2,
         Wipe_Loan      => True),
      Op_Forget =>
        (Label          => Operation_Label (SP.Forget_Operation),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => True),
      Op_Status =>
        (Label          => Operation_Label (SP.Status_Operation),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => True),
      Op_Use =>
        (Label          => Operation_Label (SP.Use_Operation),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (SP.Maximum_Value_Bytes),
         Wipe_Loan      => True),
      Op_Revoke_Use =>
        (Label          => Operation_Label (SP.Revoke_Use_Operation),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => True),
      Op_Unlock_Vault =>
        (Label          => Operation_Label (SP.Unlock_Vault_Operation),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => True),
      Op_Lock_Vault =>
        (Label          => Operation_Label (SP.Lock_Vault_Operation),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Init_Builder_Key =>
        (Label          => Operation_Label (SP.Init_Builder_Key_Operation),
         Required_Auth  => Auth_Builder,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (SP.Builder_Page_Bytes),
         Wipe_Loan      => False),
      Op_Get_Builder_Certs =>
        (Label          => Operation_Label (SP.Get_Builder_Certs_Operation),
         Required_Auth  => Auth_Builder,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (SP.Builder_Page_Bytes),
         Wipe_Loan      => False),
      Op_Sign_Program =>
        (Label          => Operation_Label (SP.Sign_Program_Operation),
         Required_Auth  => Auth_Builder,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (SP.Builder_Page_Bytes),
         Wipe_Loan      => False),
      Op_Vault_Info =>
        (Label          => Operation_Label (SP.Vault_Info_Operation),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Enroll_Slot =>
        (Label          => Operation_Label (SP.Enroll_Slot_Operation),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => True),
      Op_Revoke_Slot =>
        (Label          => Operation_Label (SP.Revoke_Slot_Operation),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_List_Metadata =>
        (Label          => Operation_Label (SP.List_Metadata_Operation),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Enroll_Scoped_Signer =>
        (Label          => Operation_Label (SP.Enroll_Scoped_Signer_Operation),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Unlock_TPM_Policy =>
        (Label          => Operation_Label (SP.Unlock_TPM_Policy_Operation),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Write,
         Min_Loan_Bytes => 160,
         Wipe_Loan      => True),
      Op_Set_Process_Identity =>
        (Label          => Operation_Label (SP.Set_Process_Identity_Operation),
         Required_Auth  => Auth_Policy,
         Loan           => Read_Only,
         Min_Loan_Bytes => Byte_Count (SP.Policy_Identity_Bytes),
         Wipe_Loan      => False),
      Op_Revoke_Process =>
        (Label          => Operation_Label (SP.Revoke_Process_Operation),
         Required_Auth  => Auth_Policy,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Step_Up_Authenticate =>
        (Label          => Operation_Label (SP.Step_Up_Authenticate_Operation),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => True),
      Op_Reveal_Once =>
        (Label          => Operation_Label (SP.Reveal_Once_Operation),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (SP.Maximum_Value_Bytes),
         Wipe_Loan      => True),
      Op_Export_Backup =>
        (Label          => Operation_Label (SP.Export_Backup_Operation),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (SP.Backup_Loan_Bytes),
         Wipe_Loan      => True),
      Op_Import_Backup =>
        (Label          => Operation_Label (SP.Import_Backup_Operation),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Write,
         Min_Loan_Bytes => 2,
         Wipe_Loan      => True),
      Op_Export_Install_Seed =>
        (Label          => Operation_Label (SP.Export_Install_Seed_Operation),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Set_Egress_Targets =>
        (Label          => Operation_Label (SP.Set_Egress_Targets_Operation),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Only,
         Min_Loan_Bytes => Byte_Count (SP.Target_List_Name_Bytes),
         Wipe_Loan      => False),
      Op_Store_For_App =>
        (Label          => Operation_Label (SP.Store_For_App_Operation),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (SP.Store_App_Off_Targets),
         Wipe_Loan      => True),
      Op_Identify_Process =>
        (Label          => Operation_Label (SP.Identify_Process_Operation),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Enroll_HW_Factor =>
        (Label          => Operation_Label (SP.Enroll_HW_Factor_Operation),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => True),
      Op_Unlock_HW_Factor =>
        (Label          => Operation_Label (SP.Unlock_HW_Factor_Operation),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => True),
      Op_Export_Login_Attestation_Key =>
        (Label          => Operation_Label (SP.Export_Login_Attestation_Key_Operation),
         Required_Auth  => Auth_Policy,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (LHP.Attest_Key_Bytes),
         Wipe_Loan      => False),
      Op_Fetch_Secret_For_Login =>
        (Label          => Operation_Label (LHP.Fetch_Secret_For_Login_Operation),
         Required_Auth  => Auth_Login_Helper,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => True),
      Op_Fetch_Secret_For_SSH_Sign =>
        (Label          => Operation_Label (LHP.Fetch_Secret_For_SSH_Sign_Operation),
         Required_Auth  => Auth_Login_Helper,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => True)];

   function Badge_Matches_Level
     (Raw_Tag  : Unsigned_64;
      Required : Authority_Level) return Boolean is
     (case Required is
         when Auth_Any          => Raw_Tag /= LHP.Secrets_Login_Helper_Tag,
         when Auth_Admin        => Raw_Tag = SP.Secrets_Admin_Tag,
         when Auth_Builder      => Raw_Tag = SP.Builder_Authority_Tag,
         when Auth_Policy       => Raw_Tag = SP.Policy_Tag,
         when Auth_Login_Helper => Raw_Tag = LHP.Secrets_Login_Helper_Tag,
         when Auth_System_TCB   => Raw_Tag /= LHP.Secrets_Login_Helper_Tag,
         when Auth_Observer | Auth_Client => False);

   procedure Lookup_Op
     (Label : Operation_Label;
      Found : out Boolean;
      Op    : out Op_Kind)
   with
      Global => null,
      Post   => (if Found then Contract (Op).Label = Label);

   procedure Lemma_All_Contracts_Valid_And_Unique
   with
      Ghost,
      Global => null,
      Post   =>
        (for all Op in Op_Kind => Contract_Valid (Contract (Op)))
        and then (for all A in Op_Kind =>
                    (for all B in Op_Kind =>
                       (if A /= B then Contract (A).Label /= Contract (B).Label)))
        and then not Badge_Matches_Level (LHP.Secrets_Login_Helper_Tag, Auth_Any)
        and then not Badge_Matches_Level (LHP.Secrets_Login_Helper_Tag, Auth_Admin)
        and then Badge_Matches_Level (LHP.Secrets_Login_Helper_Tag, Auth_Login_Helper);

end CuBit.Foundation.Contracts.Secrets;
