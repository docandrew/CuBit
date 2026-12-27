------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Secure_Zero;

package body CuBit.Filesystem.Client is

   package M renames CuBit.Messages;
   use type M.Call_Ending;
   use type F.Loan_Access;

   function Classify_Reply_Label (Label : Unsigned_32) return Outcome_Kind is
   begin
      if Label = FS.REPLY_OK then
         return Done;
      elsif Label = FS.REPLY_NO_SPACE then
         return No_Space;
      elsif Label = FS.REPLY_READ_ONLY then
         return Read_Only_FS;
      elsif Label = FS.REPLY_OUT_OF_RANGE then
         return Out_Of_Range;
      elsif Label = FS.REPLY_FILE_RANGE_UNSUPPORTED then
         return Range_Unsupported;
      elsif Label = FS.REPLY_IO_ERROR then
         return IO_Error;
      elsif Label = FS.REPLY_ACCESS_DENIED then
         return Access_Denied;
      elsif Label = FS.REPLY_MALFORMED_FILESYSTEM then
         return Malformed_Filesystem;
      elsif Label = FS.REPLY_WRONG_OBJECT_TYPE then
         return Wrong_Object_Type;
      elsif Label = FS.REPLY_ALREADY_EXISTS then
         return Already_Exists;
      elsif Label = FS.REPLY_NOT_FOUND then
         return Not_Found;
      elsif Label = FS.REPLY_RECOVERY_REQUIRED then
         return Recovery_Required;
      elsif Label = FS.REPLY_DURABILITY_UNSUPPORTED then
         return Durability_Unsupported;
      elsif Label = FS.REPLY_UNSUPPORTED_OBJECT then
         return Unsupported_Object;
      elsif Label = FS.REPLY_SHARING_VIOLATION then
         return Sharing_Violation;
      elsif Label = FS.REPLY_NOT_EMPTY then
         return Not_Empty;
      elsif Label = FS.REPLY_IS_DIRECTORY then
         return Is_Directory;
      elsif Label = FS.REPLY_INVALID_MOVE then
         return Invalid_Move;
      elsif Label = FS.REPLY_CROSS_VOLUME then
         return Cross_Volume;
      elsif Label = FS.REPLY_CANCELLED then
         return Cancelled;
      elsif Label = FS.REPLY_DEADLINE then
         return Deadline_Expired;
      elsif Label = FS.REPLY_BUSY then
         return Busy;
      elsif Label = FS.REPLY_VOLUME_UNAVAILABLE then
         return Volume_Unavailable;
      elsif Label = FS.REPLY_VOLUME_GONE then
         return Volume_Gone;
      else
         return Protocol_Error;
      end if;
   end Classify_Reply_Label;

   function Describe (O : Outcome_Kind) return String is
   begin
      case O is
         when Done                   => return "ok";
         when Service_Unavailable    => return "filesystem service unavailable";
         when Timed_Out              => return "filesystem request timed out";
         when Loan_Failed            => return "filesystem memory loan unavailable";
         when Call_Ended             => return "filesystem call ended by server";
         when Call_Revoked           => return "filesystem capability revoked";
         when No_Space               => return "no space left on volume";
         when Read_Only_FS           => return "read-only filesystem";
         when Out_Of_Range           => return "offset or count out of range";
         when Range_Unsupported      => return "file range unsupported";
         when IO_Error               => return "filesystem I/O error";
         when Access_Denied          => return "filesystem access denied";
         when Malformed_Filesystem   => return "malformed filesystem";
         when Wrong_Object_Type      => return "wrong filesystem object type";
         when Already_Exists         => return "already exists";
         when Not_Found              => return "not found";
         when Recovery_Required      => return "filesystem recovery required";
         when Durability_Unsupported => return "durability unsupported";
         when Unsupported_Object     => return "unsupported filesystem object";
         when Sharing_Violation      => return "file sharing violation";
         when Not_Empty              => return "directory not empty";
         when Is_Directory           => return "is a directory";
         when Invalid_Move           => return "invalid directory move";
         when Cross_Volume           => return "cross-volume rename";
         when Cancelled              => return "operation cancelled";
         when Deadline_Expired       => return "operation deadline expired";
         when Busy                   => return "filesystem busy";
         when Volume_Unavailable     => return "volume unavailable";
         when Volume_Gone            => return "volume removed or ejected";
         when Protocol_Error         => return "filesystem protocol error";
      end case;
   end Describe;

   procedure Classify_Tag
     (Tag     : M.MessageTag;
      Outcome : out Outcome_Kind)
   is
   begin
      case M.Ending_Of (Tag) is
         when M.Call_Answered      => Outcome := Classify_Reply_Label (Tag.label);
         when M.Call_Timed_Out     => Outcome := Timed_Out;
         when M.Call_Revoked       => Outcome := Call_Revoked;
         when M.Call_Ended         => Outcome := Call_Ended;
         when M.Call_Not_Delivered => Outcome := Service_Unavailable;
      end case;
   end Classify_Tag;

   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CF.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Msg   : out M.Message;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CF.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Msg := M.NULL_MESSAGE;
      Outcome := Service_Unavailable;
      if not H.Valid (Target) then
         return;
      end if;
      if C.Loan = F.None then
         Call_Contract_No_Loan (Target, Op, Words, Word_Count, Reply_Msg, Outcome, Deadline_Ms);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (C.Min_Loan_Bytes)
      then
         Outcome := Loan_Failed;
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := Words;
      Tag := CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Msg      => Msg,
         Item     => Loan,
         Writable => F.Loan_Writable (C.Loan),
         Deadline => M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      CuBit.Memory_Loans.Revoke_Peers (Loan);
      Msg.tag := Tag;
      Reply_Msg := Msg;
      Classify_Tag (Tag, Outcome);
      if C.Wipe_Loan then
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
      end if;
   end Call_Contract;

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CF.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Msg   : out M.Message;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CF.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Msg := M.NULL_MESSAGE;
      Outcome := Service_Unavailable;
      if not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := Words;
      Tag := M.capCall (Target, Msg, M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      Msg.tag := Tag;
      Reply_Msg := Msg;
      Classify_Tag (Tag, Outcome);
   end Call_Contract_No_Loan;

   procedure Write_Path_To_Loan
     (Path    : String;
      Loan    : CuBit.Memory_Loans.Buffer;
      Outcome : out Outcome_Kind)
   is
   begin
      if Path'Length = 0 or else Path'Length > FS.MAXIMUM_PATH_BYTES then
         Outcome := Protocol_Error;
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (Path'Length)
      then
         Outcome := Loan_Failed;
         return;
      end if;
      declare
         Buf : String (1 .. Path'Length) with Import, Address => Loan.Base;
      begin
         Buf := Path;
      end;
      Outcome := Done;
   end Write_Path_To_Loan;

   procedure Open_File
     (Target      : H.Endpoint;
      Path        : String;
      Options     : FS.Open_Options;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply       : out FS.Open_Reply;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Req     : M.Message;
      Rep_Msg : M.Message;
      Valid   : Boolean;
   begin
      Reply := (others => <>);
      Write_Path_To_Loan (Path, Loan, Outcome);
      if Outcome /= Done then
         return;
      end if;
      Req := FS.Open_Request (FS.Nonempty_Path_Byte_Count (Path'Length), Options);
      Call_Contract
        (Target, CF.Op_Open, Req.words, Req.tag.length, Loan, Rep_Msg, Outcome, Deadline_Ms);
      if Outcome = Done then
         FS.Decode_Open_Reply (Rep_Msg.tag, Rep_Msg, Reply, Valid);
         if not Valid then
            Outcome := Protocol_Error;
         end if;
      end if;
   end Open_File;

   procedure Close_File
     (Target      : H.Endpoint;
      Handle      : FS.File_Handle;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Req     : constant M.Message := FS.Close_Request (Handle);
      Rep_Msg : M.Message;
   begin
      Call_Contract_No_Loan
        (Target, CF.Op_Close, Req.words, Req.tag.length, Rep_Msg, Outcome, Deadline_Ms);
   end Close_File;

   procedure Read_At
     (Target      : H.Endpoint;
      Handle      : FS.File_Handle;
      Offset      : Unsigned_64;
      Count       : Unsigned_64;
      Loan        : CuBit.Memory_Loans.Buffer;
      Bytes_Read  : out Unsigned_64;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Req     : M.Message;
      Rep_Msg : M.Message;
      Valid   : Boolean;
   begin
      Bytes_Read := 0;
      if Count = 0 then
         Req := FS.Read_At_Request (Handle, 0, Offset);
         Call_Contract_No_Loan
           (Target, CF.Op_Read_At, Req.words, Req.tag.length, Rep_Msg, Outcome, Deadline_Ms);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Count
      then
         Outcome := Loan_Failed;
         return;
      end if;
      Req := FS.Read_At_Request (Handle, Count, Offset);
      Call_Contract
        (Target, CF.Op_Read_At, Req.words, Req.tag.length, Loan, Rep_Msg, Outcome, Deadline_Ms);
      if Outcome = Done then
         FS.Decode_Transfer_Reply (Rep_Msg.tag, Rep_Msg, Count, Bytes_Read, Valid);
         if not Valid then
            Outcome := Protocol_Error;
         end if;
      end if;
   end Read_At;

   procedure Write_At
     (Target        : H.Endpoint;
      Handle        : FS.File_Handle;
      Offset        : Unsigned_64;
      Count         : Unsigned_64;
      Loan          : CuBit.Memory_Loans.Buffer;
      Bytes_Written : out Unsigned_64;
      Outcome       : out Outcome_Kind;
      Deadline_Ms   : F.Milliseconds := Default_Deadline_Ms)
   is
      Req     : M.Message;
      Rep_Msg : M.Message;
      Valid   : Boolean;
   begin
      Bytes_Written := 0;
      if Count = 0 then
         Req := FS.Write_At_Request (Handle, 0, Offset);
         Call_Contract_No_Loan
           (Target, CF.Op_Write_At, Req.words, Req.tag.length, Rep_Msg, Outcome, Deadline_Ms);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Count
      then
         Outcome := Loan_Failed;
         return;
      end if;
      Req := FS.Write_At_Request (Handle, Count, Offset);
      Call_Contract
        (Target, CF.Op_Write_At, Req.words, Req.tag.length, Loan, Rep_Msg, Outcome, Deadline_Ms);
      if Outcome = Done then
         FS.Decode_Transfer_Reply (Rep_Msg.tag, Rep_Msg, Count, Bytes_Written, Valid);
         if not Valid then
            Outcome := Protocol_Error;
         end if;
      end if;
   end Write_At;

   procedure Flush_File
     (Target      : H.Endpoint;
      Handle      : FS.File_Handle;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Req     : constant M.Message := FS.Flush_Request (Handle);
      Rep_Msg : M.Message;
   begin
      Call_Contract_No_Loan
        (Target, CF.Op_Flush_File, Req.words, Req.tag.length, Rep_Msg, Outcome, Deadline_Ms);
   end Flush_File;

   procedure Open_Directory
     (Target      : H.Endpoint;
      Path        : String;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply       : out FS.Open_Directory_Reply;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Req     : M.Message;
      Rep_Msg : M.Message;
      Valid   : Boolean;
   begin
      Reply := (others => <>);
      if Path'Length > FS.MAXIMUM_PATH_BYTES then
         Outcome := Protocol_Error;
         return;
      end if;
      Req := FS.Open_Directory_Request (FS.Path_Byte_Count (Path'Length));
      if Path'Length = 0 then
         Call_Contract_No_Loan
           (Target, CF.Op_Open_Directory, Req.words, Req.tag.length, Rep_Msg, Outcome, Deadline_Ms);
      else
         Write_Path_To_Loan (Path, Loan, Outcome);
         if Outcome /= Done then
            return;
         end if;
         Call_Contract
           (Target, CF.Op_Open_Directory, Req.words, Req.tag.length, Loan, Rep_Msg, Outcome, Deadline_Ms);
      end if;
      if Outcome = Done then
         FS.Decode_Open_Directory_Reply (Rep_Msg.tag, Rep_Msg, Reply, Valid);
         if not Valid then
            Outcome := Protocol_Error;
         end if;
      end if;
   end Open_Directory;

   procedure Read_Directory_Page
     (Target           : H.Endpoint;
      Handle           : FS.Directory_Handle;
      Loan             : CuBit.Memory_Loans.Buffer;
      Outcome          : out Outcome_Kind;
      Deadline_Ms      : F.Milliseconds := Default_Deadline_Ms;
      Include_Metadata : Boolean        := True)
   is
      Req     : constant M.Message :=
        FS.Read_Directory_Page_Request (Handle, Include_Metadata => Include_Metadata);
      Rep_Msg : M.Message;
   begin
      Call_Contract
        (Target, CF.Op_Read_Directory_Page, Req.words, Req.tag.length, Loan, Rep_Msg, Outcome, Deadline_Ms);
   end Read_Directory_Page;

   procedure Close_Directory
     (Target      : H.Endpoint;
      Handle      : FS.Directory_Handle;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Req     : constant M.Message := FS.Close_Directory_Request (Handle);
      Rep_Msg : M.Message;
   begin
      Call_Contract_No_Loan
        (Target, CF.Op_Close_Directory, Req.words, Req.tag.length, Rep_Msg, Outcome, Deadline_Ms);
   end Close_Directory;

   procedure Unlink
     (Target      : H.Endpoint;
      Path        : String;
      Loan        : CuBit.Memory_Loans.Buffer;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Rep_Msg : M.Message;
   begin
      Write_Path_To_Loan (Path, Loan, Outcome);
      if Outcome /= Done then
         return;
      end if;
      Call_Contract
        (Target, CF.Op_Unlink,
         [0 => 0, 1 => Unsigned_64 (Path'Length), 2 => 0, 3 => 0], 4,
         Loan, Rep_Msg, Outcome, Deadline_Ms);
   end Unlink;

   procedure Mkdir
     (Target      : H.Endpoint;
      Path        : String;
      Loan        : CuBit.Memory_Loans.Buffer;
      New_Inode   : out Unsigned_64;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Rep_Msg : M.Message;
   begin
      New_Inode := 0;
      Write_Path_To_Loan (Path, Loan, Outcome);
      if Outcome /= Done then
         return;
      end if;
      Call_Contract
        (Target, CF.Op_Mkdir,
         [0 => 0, 1 => Unsigned_64 (Path'Length), 2 => 0, 3 => 0], 4,
         Loan, Rep_Msg, Outcome, Deadline_Ms);
      if Outcome = Done then
         New_Inode := Rep_Msg.words (0);
      end if;
   end Mkdir;

   procedure Rmdir
     (Target      : H.Endpoint;
      Path        : String;
      Loan        : CuBit.Memory_Loans.Buffer;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Rep_Msg : M.Message;
   begin
      Write_Path_To_Loan (Path, Loan, Outcome);
      if Outcome /= Done then
         return;
      end if;
      Call_Contract
        (Target, CF.Op_Rmdir,
         [0 => 0, 1 => Unsigned_64 (Path'Length), 2 => 0, 3 => 0], 4,
         Loan, Rep_Msg, Outcome, Deadline_Ms);
   end Rmdir;

end CuBit.Filesystem.Client;
