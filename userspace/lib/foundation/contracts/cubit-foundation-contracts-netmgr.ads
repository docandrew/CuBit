------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for netmgr.svc
--  (CuBit.Net_Manager_Control).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Net_Manager_Control;

package CuBit.Foundation.Contracts.Netmgr with
   Pure,
   SPARK_Mode => On
is
   package NMC renames CuBit.Net_Manager_Control;

   type Op_Kind is
     (Op_Watch,
      Op_Apply,
      Op_Set_DNS);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Watch =>
        (Label          => Operation_Label (NMC.Operation'Enum_Rep (NMC.Watch)),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (NMC.Page_Bytes),
         Wipe_Loan      => False),
      Op_Apply =>
        (Label          => Operation_Label (NMC.Operation'Enum_Rep (NMC.Apply)),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Only,
         Min_Loan_Bytes => Byte_Count (NMC.Page_Bytes),
         Wipe_Loan      => False),
      Op_Set_DNS =>
        (Label          => Operation_Label (NMC.Operation'Enum_Rep (NMC.Set_DNS)),
         Required_Auth  => Auth_Admin,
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

end CuBit.Foundation.Contracts.Netmgr;
