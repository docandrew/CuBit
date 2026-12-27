------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for file-picker.app
--  ("Powerbox", CuBit.File_Picker_Protocol).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.File_Picker_Protocol;

package CuBit.Foundation.Contracts.File_Picker with
   Pure,
   SPARK_Mode => On
is
   package FPP renames CuBit.File_Picker_Protocol;

   type Op_Kind is
     (Op_Pick_Open,
      Op_Pick_Cancel,
      Op_Pick_Headless_Select);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Pick_Open =>
        (Label          => Operation_Label (FPP.Op_Pick_Open),
         Required_Auth  => Auth_Client,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (FPP.Loan_Bytes),
         Wipe_Loan      => False),
      Op_Pick_Cancel =>
        (Label          => Operation_Label (FPP.Op_Pick_Cancel),
         Required_Auth  => Auth_Client,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Pick_Headless_Select =>
        (Label          => Operation_Label (FPP.Op_Pick_Headless_Select),
         Required_Auth  => Auth_System_TCB,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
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

end CuBit.Foundation.Contracts.File_Picker;
