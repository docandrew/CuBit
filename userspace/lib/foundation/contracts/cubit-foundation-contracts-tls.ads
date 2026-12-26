------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for tls.svc
--  (CuBit.TLS_Protocol + CuBit.Login_Helper_Protocol), shared by tls.svc,
--  CuBit.TLS.Client, and CuBit.Foundation.Audit.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.TLS_Protocol;
with CuBit.Login_Helper_Protocol;

package CuBit.Foundation.Contracts.TLS with
   Pure,
   SPARK_Mode => On
is
   package TP  renames CuBit.TLS_Protocol;
   package LHP renames CuBit.Login_Helper_Protocol;

   type Op_Kind is
     (Op_Open,
      Op_Write,
      Op_Read,
      Op_Shut,
      Op_Info,
      Op_Lend_Connection_To_Login_Helper,
      Op_Borrow_Connection_For_Login,
      Op_Return_Connection_After_Login,
      Op_Set_Scopes,
      Op_Revoke,
      Op_Set_Login_Attestation_Key);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Open =>
        (Label          => Operation_Label (TP.Open_Operation),
         Required_Auth  => Auth_Client,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Write =>
        (Label          => Operation_Label (TP.Write_Operation),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Read =>
        (Label          => Operation_Label (TP.Read_Operation),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Shut =>
        (Label          => Operation_Label (TP.Shut_Operation),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Info =>
        (Label          => Operation_Label (TP.Info_Operation),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Lend_Connection_To_Login_Helper =>
        (Label          => Operation_Label (TP.Lend_Connection_To_Login_Helper_Operation),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Borrow_Connection_For_Login =>
        (Label          => Operation_Label (TP.Borrow_Connection_For_Login_Operation),
         Required_Auth  => Auth_Login_Helper,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (LHP.Borrow_Reply_Bytes),
         Wipe_Loan      => False),
      Op_Return_Connection_After_Login =>
        (Label          => Operation_Label (TP.Return_Connection_After_Login_Operation),
         Required_Auth  => Auth_Login_Helper,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Set_Scopes =>
        (Label          => Operation_Label (TP.Set_Scopes_Operation),
         Required_Auth  => Auth_Policy,
         Loan           => Read_Only,
         Min_Loan_Bytes => Byte_Count (TP.Scope_Entry_Bytes),
         Wipe_Loan      => False),
      Op_Revoke =>
        (Label          => Operation_Label (TP.Revoke_Operation),
         Required_Auth  => Auth_Policy,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Set_Login_Attestation_Key =>
        (Label          => Operation_Label (TP.Set_Login_Attestation_Key_Operation),
         Required_Auth  => Auth_Policy,
         Loan           => Read_Only,
         Min_Loan_Bytes => Byte_Count (LHP.Attest_Key_Bytes),
         Wipe_Loan      => False)];

   function Badge_Matches_Level
     (Raw_Tag  : Unsigned_64;
      Required : Authority_Level) return Boolean is
     (case Required is
         when Auth_Any          => True,
         when Auth_Client       => Raw_Tag /= TP.Login_Helper_Tag,
         when Auth_Login_Helper => Raw_Tag = TP.Login_Helper_Tag,
         when Auth_Policy       => Raw_Tag = TP.Policy_Tag,
         when Auth_Observer | Auth_Admin | Auth_Builder | Auth_System_TCB => False);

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
        and then not Badge_Matches_Level (TP.Login_Helper_Tag, Auth_Client)
        and then Badge_Matches_Level (TP.Login_Helper_Tag, Auth_Login_Helper)
        and then Badge_Matches_Level (TP.Policy_Tag, Auth_Policy);

end CuBit.Foundation.Contracts.TLS;
