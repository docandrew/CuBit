------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for volume-backend
--  services (extfs.svc, fat32.svc, bcachefs.svc) operated by filesystem.svc.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Volume_Backend_Protocol;

package CuBit.Foundation.Contracts.Volume_Backend with
   Pure,
   SPARK_Mode => On
is
   package VBP renames CuBit.Volume_Backend_Protocol;

   type Op_Kind is
     (Op_Mount,
      Op_Flush_Volume,
      Op_Rebind,
      Op_Stat_Volume,
      Op_Lookup_Path,
      Op_Lookup_Child,
      Op_Stat_Object,
      Op_Read_Dir,
      Op_Read_Data,
      Op_Write_Data,
      Op_Create_File,
      Op_Resize_File,
      Op_Unlink,
      Op_Reclaim_Object,
      Op_Rename,
      Op_Mkdir,
      Op_Rmdir,
      Op_Open_Backend_Ring,
      Op_Close_Backend_Ring,
      Op_Read_Dir_Pages);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Mount =>
        (Label          => Operation_Label (VBP.Op_Mount),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Flush_Volume =>
        (Label          => Operation_Label (VBP.Op_Flush_Volume),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Rebind =>
        (Label          => Operation_Label (VBP.Op_Rebind),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Stat_Volume =>
        (Label          => Operation_Label (VBP.Op_Stat_Volume),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (VBP.Volume_Stat_Bytes),
         Wipe_Loan      => False),
      Op_Lookup_Path =>
        (Label          => Operation_Label (VBP.Op_Lookup_Path),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (VBP.Object_Attr_Bytes),
         Wipe_Loan      => False),
      Op_Lookup_Child =>
        (Label          => Operation_Label (VBP.Op_Lookup_Child),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (VBP.Object_Attr_Bytes),
         Wipe_Loan      => False),
      Op_Stat_Object =>
        (Label          => Operation_Label (VBP.Op_Stat_Object),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (VBP.Object_Attr_Bytes),
         Wipe_Loan      => False),
      Op_Read_Dir =>
        (Label          => Operation_Label (VBP.Op_Read_Dir),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
         Wipe_Loan      => False),
      Op_Read_Data =>
        (Label          => Operation_Label (VBP.Op_Read_Data),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Write_Data =>
        (Label          => Operation_Label (VBP.Op_Write_Data),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Create_File =>
        (Label          => Operation_Label (VBP.Op_Create_File),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (VBP.Object_Attr_Bytes),
         Wipe_Loan      => False),
      Op_Resize_File =>
        (Label          => Operation_Label (VBP.Op_Resize_File),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (VBP.Object_Attr_Bytes),
         Wipe_Loan      => False),
      Op_Unlink =>
        (Label          => Operation_Label (VBP.Op_Unlink),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (VBP.Object_Attr_Bytes),
         Wipe_Loan      => False),
      Op_Reclaim_Object =>
        (Label          => Operation_Label (VBP.Op_Reclaim_Object),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Rename =>
        (Label          => Operation_Label (VBP.Op_Rename),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (VBP.Object_Attr_Bytes),
         Wipe_Loan      => False),
      Op_Mkdir =>
        (Label          => Operation_Label (VBP.Op_Mkdir),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Rmdir =>
        (Label          => Operation_Label (VBP.Op_Rmdir),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Open_Backend_Ring =>
        (Label          => Operation_Label (VBP.Op_Open_Backend_Ring),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Close_Backend_Ring =>
        (Label          => Operation_Label (VBP.Op_Close_Backend_Ring),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Read_Dir_Pages =>
        (Label          => Operation_Label (VBP.Op_Read_Dir_Pages),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Page_Bytes,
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

end CuBit.Foundation.Contracts.Volume_Backend;
