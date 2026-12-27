------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for filesystem.svc (FOUND-001 / Wave 0B).
--
--  @description
--  Enforces CuBit.Foundation.Contracts.Filesystem Loan_Access contracts
--  (Read_Only for paths/writes/ACL, Read_Write for reads/dir pages, None
--  for close/seek/flush/resize), revokes peers after every lending call,
--  and preserves every distinct CuBit.Filesystems.REPLY_* refusal.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Filesystems;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Filesystem;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages;

package CuBit.Filesystem.Client is

   package F  renames CuBit.Foundation;
   package CF renames CuBit.Foundation.Contracts.Filesystem;
   package FS renames CuBit.Filesystems;
   package H  renames CuBit.Handles;

   Default_Deadline_Ms : constant F.Milliseconds := 5_000;

   type Outcome_Kind is
     (Done,
      Service_Unavailable,
      Timed_Out,
      Loan_Failed,
      Call_Ended,
      Call_Revoked,
      No_Space,
      Read_Only_FS,
      Out_Of_Range,
      Range_Unsupported,
      IO_Error,
      Access_Denied,
      Malformed_Filesystem,
      Wrong_Object_Type,
      Already_Exists,
      Not_Found,
      Recovery_Required,
      Durability_Unsupported,
      Unsupported_Object,
      Sharing_Violation,
      Not_Empty,
      Is_Directory,
      Invalid_Move,
      Cross_Volume,
      Cancelled,
      Deadline_Expired,
      Busy,
      Volume_Unavailable,
      Volume_Gone,
      Protocol_Error);

   function Succeeded (O : Outcome_Kind) return Boolean is (O = Done);
   function Classify_Reply_Label (Label : Unsigned_32) return Outcome_Kind;
   function Describe (O : Outcome_Kind) return String;

   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CF.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Msg   : out CuBit.Messages.Message;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CF.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Msg   : out CuBit.Messages.Message;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Open_File
     (Target      : H.Endpoint;
      Path        : String;
      Options     : FS.Open_Options;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply       : out FS.Open_Reply;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Close_File
     (Target      : H.Endpoint;
      Handle      : FS.File_Handle;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Read_At
     (Target      : H.Endpoint;
      Handle      : FS.File_Handle;
      Offset      : Unsigned_64;
      Count       : Unsigned_64;
      Loan        : CuBit.Memory_Loans.Buffer;
      Bytes_Read  : out Unsigned_64;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Write_At
     (Target        : H.Endpoint;
      Handle        : FS.File_Handle;
      Offset        : Unsigned_64;
      Count         : Unsigned_64;
      Loan          : CuBit.Memory_Loans.Buffer;
      Bytes_Written : out Unsigned_64;
      Outcome       : out Outcome_Kind;
      Deadline_Ms   : F.Milliseconds := Default_Deadline_Ms);

   procedure Flush_File
     (Target      : H.Endpoint;
      Handle      : FS.File_Handle;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Open_Directory
     (Target      : H.Endpoint;
      Path        : String;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply       : out FS.Open_Directory_Reply;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Read_Directory_Page
     (Target           : H.Endpoint;
      Handle           : FS.Directory_Handle;
      Loan             : CuBit.Memory_Loans.Buffer;
      Outcome          : out Outcome_Kind;
      Deadline_Ms      : F.Milliseconds := Default_Deadline_Ms;
      Include_Metadata : Boolean        := True);

   procedure Close_Directory
     (Target      : H.Endpoint;
      Handle      : FS.Directory_Handle;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Unlink
     (Target      : H.Endpoint;
      Path        : String;
      Loan        : CuBit.Memory_Loans.Buffer;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Mkdir
     (Target      : H.Endpoint;
      Path        : String;
      Loan        : CuBit.Memory_Loans.Buffer;
      New_Inode   : out Unsigned_64;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Rmdir
     (Target      : H.Endpoint;
      Path        : String;
      Loan        : CuBit.Memory_Loans.Buffer;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

end CuBit.Filesystem.Client;
