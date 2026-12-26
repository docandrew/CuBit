------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for hwkey.svc
--  (HWKey_Protocol).
------------------------------------------------------------------------------
pragma Ada_2022;
with HWKey_Protocol;

package CuBit.Foundation.Contracts.HWKey with
   Pure,
   SPARK_Mode => On
is
   package HP renames HWKey_Protocol;

   type Op_Kind is
     (Op_Status,
      Op_Unlock_PIV,
      Op_Unlock_TOTP,
      Op_Enroll_TOTP,
      Op_Enroll_PIV,
      Op_Sign,
      Op_FIDO2_Unlock,
      Op_FIDO2_List_Keys,
      Op_FIDO2_Sign_SSH,
      Op_Enroll_FIDO2,
      Op_FIDO2_Make_Vault_Cred,
      Op_FIDO2_HMAC_Secret,
      Op_PIV_ECDH_Derive,
      Op_OS_Verify_Code,
      Op_OS_Verify_Provision,
      Op_OS_Verify_Begin_Pair,
      Op_OS_Verify_Pending_Code,
      Op_OS_Verify_Confirm_Pair,
      Op_OS_Verify_Cancel_Pair,
      Op_Test_Control);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Status =>
        (Label          => Operation_Label (HP.Op_Status),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Unlock_PIV =>
        (Label          => Operation_Label (HP.Op_Unlock_PIV),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Unlock_TOTP =>
        (Label          => Operation_Label (HP.Op_Unlock_TOTP),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Enroll_TOTP =>
        (Label          => Operation_Label (HP.Op_Enroll_TOTP),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Enroll_PIV =>
        (Label          => Operation_Label (HP.Op_Enroll_PIV),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Sign =>
        (Label          => Operation_Label (HP.Op_Sign),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1_024,
         Wipe_Loan      => False),
      Op_FIDO2_Unlock =>
        (Label          => Operation_Label (HP.Op_FIDO2_Unlock),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Only,
         Min_Loan_Bytes => 4,
         Wipe_Loan      => False),
      Op_FIDO2_List_Keys =>
        (Label          => Operation_Label (HP.Op_FIDO2_List_Keys),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => True),
      Op_FIDO2_Sign_SSH =>
        (Label          => Operation_Label (HP.Op_FIDO2_Sign_SSH),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => True),
      Op_Enroll_FIDO2 =>
        (Label          => Operation_Label (HP.Op_Enroll_FIDO2),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Only,
         Min_Loan_Bytes => 4,
         Wipe_Loan      => False),
      Op_FIDO2_Make_Vault_Cred =>
        (Label          => Operation_Label (HP.Op_FIDO2_Make_Vault_Cred),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => True),
      Op_FIDO2_HMAC_Secret =>
        (Label          => Operation_Label (HP.Op_FIDO2_HMAC_Secret),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => True),
      Op_PIV_ECDH_Derive =>
        (Label          => Operation_Label (HP.Op_PIV_ECDH_Derive),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => True),
      Op_OS_Verify_Code =>
        (Label          => Operation_Label (HP.Op_OS_Verify_Code),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_OS_Verify_Provision =>
        (Label          => Operation_Label (HP.Op_OS_Verify_Provision),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_OS_Verify_Begin_Pair =>
        (Label          => Operation_Label (HP.Op_OS_Verify_Begin_Pair),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Write,
         Min_Loan_Bytes => 64,
         Wipe_Loan      => True),
      Op_OS_Verify_Pending_Code =>
        (Label          => Operation_Label (HP.Op_OS_Verify_Pending_Code),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_OS_Verify_Confirm_Pair =>
        (Label          => Operation_Label (HP.Op_OS_Verify_Confirm_Pair),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_OS_Verify_Cancel_Pair =>
        (Label          => Operation_Label (HP.Op_OS_Verify_Cancel_Pair),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Test_Control =>
        (Label          => Operation_Label (HP.Op_Test_Control),
         Required_Auth  => Auth_System_TCB,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False)];

   function Badge_Matches_Vault (Raw_Tag : Unsigned_64) return Boolean is
     (Raw_Tag = HP.HWKey_Vault_Tag);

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
        and then Badge_Matches_Vault (HP.HWKey_Vault_Tag)
        and then not Badge_Matches_Vault (0);

end CuBit.Foundation.Contracts.HWKey;
