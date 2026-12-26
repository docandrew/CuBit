------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth Operation_Contract table for filesystem.svc
--  (CuBit.Filesystems + CuBit.Filesystem_Queues).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Filesystems;
with CuBit.Filesystem_Queues;

package CuBit.Foundation.Contracts.Filesystem with
   SPARK_Mode => On
is
   package FS renames CuBit.Filesystems;
   package FQ renames CuBit.Filesystem_Queues;

   type Op_Kind is
     (Op_Open,
      Op_Close,
      Op_Read,
      Op_Write,
      Op_Open_Directory,
      Op_Seek,
      Op_Read_Directory_Page,
      Op_Rename,
      Op_Close_Directory,
      Op_Open_Child_Directory,
      Op_Rewind_Directory,
      Op_Flush_File,
      Op_Read_At,
      Op_Write_At,
      Op_Resize_File,
      Op_Unlink,
      Op_Mkdir,
      Op_Rmdir,
      Op_Wake,
      Op_Set_ACL,
      Op_Revoke_ACL,
      Op_Release_Owner);

   type Contract_Table is array (Op_Kind) of Operation_Contract;

   Contract : constant Contract_Table :=
     [Op_Open =>
        (Label          => Operation_Label (FS.OP_OPEN),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Close =>
        (Label          => Operation_Label (FS.OP_CLOSE),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Read =>
        (Label          => Operation_Label (FS.OP_READ),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Write =>
        (Label          => Operation_Label (FS.OP_WRITE),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Open_Directory =>
        (Label          => Operation_Label (FS.OP_OPEN_DIRECTORY),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Seek =>
        (Label          => Operation_Label (FS.OP_SEEK),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Read_Directory_Page =>
        (Label          => Operation_Label (FS.OP_READ_DIRECTORY_PAGE),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => Byte_Count (FS.DIRECTORY_PAGE_BYTES),
         Wipe_Loan      => False),
      Op_Rename =>
        (Label          => Operation_Label (FS.OP_RENAME),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 2,
         Wipe_Loan      => False),
      Op_Close_Directory =>
        (Label          => Operation_Label (FS.OP_CLOSE_DIRECTORY),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Open_Child_Directory =>
        (Label          => Operation_Label (FS.OP_OPEN_CHILD_DIRECTORY),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Rewind_Directory =>
        (Label          => Operation_Label (FS.OP_REWIND_DIRECTORY),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Flush_File =>
        (Label          => Operation_Label (FS.OP_FLUSH_FILE),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Read_At =>
        (Label          => Operation_Label (FS.OP_READ_AT),
         Required_Auth  => Auth_Any,
         Loan           => Read_Write,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Write_At =>
        (Label          => Operation_Label (FS.OP_WRITE_AT),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Resize_File =>
        (Label          => Operation_Label (FS.OP_RESIZE_FILE),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Unlink =>
        (Label          => Operation_Label (FS.OP_UNLINK),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Mkdir =>
        (Label          => Operation_Label (FS.OP_MKDIR),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Rmdir =>
        (Label          => Operation_Label (FS.OP_RMDIR),
         Required_Auth  => Auth_Any,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Wake =>
        (Label          => Operation_Label (FQ.OP_FS_WAKE),
         Required_Auth  => Auth_Any,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Set_ACL =>
        (Label          => Operation_Label (FS.OP_SET_ACL),
         Required_Auth  => Auth_Policy,
         Loan           => Read_Only,
         Min_Loan_Bytes => 1,
         Wipe_Loan      => False),
      Op_Revoke_ACL =>
        (Label          => Operation_Label (FS.OP_REVOKE_ACL),
         Required_Auth  => Auth_Policy,
         Loan           => None,
         Min_Loan_Bytes => Zero_Bytes,
         Wipe_Loan      => False),
      Op_Release_Owner =>
        (Label          => Operation_Label (FS.OP_RELEASE_OWNER),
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

end CuBit.Foundation.Contracts.Filesystem;
