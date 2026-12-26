------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for config.svc
--  (CuBit.Config_Protocol + CuBit.Config_Inspection + ACL policy ops).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Config_Protocol;
with CuBit.Config_Inspection;

package CuBit.Foundation.Contracts.Config with
   Pure,
   SPARK_Mode => On
is
   package CP renames CuBit.Config_Protocol;
   package CI renames CuBit.Config_Inspection;

   Op_Set_ACL_Label    : constant Operation_Label := 16#0080#;
   Op_Revoke_ACL_Label : constant Operation_Label := 16#0081#;

   type Op_Kind is
     (Op_Get_Value,
      Op_Set_Value,
      Op_Delete_Value,
      Op_List_Keys,
      Op_Inspect_Read_Value,
      Op_Inspect_List_Keys,
      Op_Inspect_Probe,
      Op_Set_ACL,
      Op_Revoke_ACL);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Get_Value =>
        (Label          => Operation_Label (CP.Operation'Enum_Rep (CP.Get_Value)),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (CP.Maximum_Value),
         Wipe_Loan      => False),
      Op_Set_Value =>
        (Label          => Operation_Label (CP.Operation'Enum_Rep (CP.Set_Value)),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Delete_Value =>
        (Label          => Operation_Label (CP.Operation'Enum_Rep (CP.Delete_Value)),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_List_Keys =>
        (Label          => Operation_Label (CP.Operation'Enum_Rep (CP.List_Keys)),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (CP.Maximum_Value),
         Wipe_Loan      => False),
      Op_Inspect_Read_Value =>
        (Label          => Operation_Label (CI.Operation'Enum_Rep (CI.Read_Value)),
         Required_Auth  => Auth_Observer,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Inspect_List_Keys =>
        (Label          => Operation_Label (CI.Operation'Enum_Rep (CI.List_Keys)),
         Required_Auth  => Auth_Observer,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Inspect_Probe =>
        (Label          => Operation_Label (CI.Operation'Enum_Rep (CI.Probe)),
         Required_Auth  => Auth_Observer,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Set_ACL =>
        (Label          => Op_Set_ACL_Label,
         Required_Auth  => Auth_Policy,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Revoke_ACL =>
        (Label          => Op_Revoke_ACL_Label,
         Required_Auth  => Auth_Policy,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False)];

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
                       (if A /= B then Contract (A).Label /= Contract (B).Label)));

end CuBit.Foundation.Contracts.Config;
