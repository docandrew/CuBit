------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for installer.svc
--  (CuBit.Installer_Protocol).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Installer_Protocol;

package CuBit.Foundation.Contracts.Installer with
   Pure,
   SPARK_Mode => On
is
   package IP renames CuBit.Installer_Protocol;

   type Op_Kind is
     (Op_Disk_Info,
      Op_Install,
      Op_Install_Status,
      Op_Seed_Vault);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Disk_Info =>
        (Label          => Operation_Label (IP.Disk_Info),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (IP.Page_Bytes),
         Wipe_Loan      => False),
      Op_Install =>
        (Label          => Operation_Label (IP.Install),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Only,
         Min_Loan_Bytes => Byte_Count (IP.Page_Bytes),
         Wipe_Loan      => False),
      Op_Install_Status =>
        (Label          => Operation_Label (IP.Install_Status),
         Required_Auth  => Auth_Admin,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Seed_Vault =>
        (Label          => Operation_Label (IP.Seed_Vault),
         Required_Auth  => Auth_Admin,
         Loan           => Read_Only,
         Min_Loan_Bytes => 128,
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

end CuBit.Foundation.Contracts.Installer;
