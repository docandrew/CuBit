------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved SFTP v3 binary wire codec (draft-ietf-secsh-filexfer-02).
--
--  @description
--  Powers CuSSH's live CWD-synced Files Drawer, ~1ms right-click path STAT
--  verification over the multiplexed SSH connection, directory browsing,
--  file download/upload, and live CuBit Text edit-and-push-back.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with SSH_Wire; use SSH_Wire;

package SSH_SFTP with SPARK_Mode => On is

   SFTP_Version : constant Unsigned_32 := 3;

   --  SFTP v3 packet types
   FXP_INIT           : constant Byte := 1;
   FXP_VERSION        : constant Byte := 2;
   FXP_OPEN           : constant Byte := 3;
   FXP_CLOSE          : constant Byte := 4;
   FXP_READ           : constant Byte := 5;
   FXP_WRITE          : constant Byte := 6;
   FXP_LSTAT          : constant Byte := 7;
   FXP_FSTAT          : constant Byte := 8;
   FXP_SETSTAT        : constant Byte := 9;
   FXP_OPENDIR        : constant Byte := 11;
   FXP_READDIR        : constant Byte := 12;
   FXP_REMOVE         : constant Byte := 13;
   FXP_MKDIR          : constant Byte := 14;
   FXP_RMDIR          : constant Byte := 15;
   FXP_REALPATH       : constant Byte := 16;
   FXP_STAT           : constant Byte := 17;
   FXP_RENAME         : constant Byte := 18;
   FXP_STATUS         : constant Byte := 101;
   FXP_HANDLE         : constant Byte := 102;
   FXP_DATA           : constant Byte := 103;
   FXP_NAME           : constant Byte := 104;
   FXP_ATTRS          : constant Byte := 105;
   FXP_EXTENDED       : constant Byte := 200;

   --  SFTP status codes
   FX_OK                : constant Unsigned_32 := 0;
   FX_EOF               : constant Unsigned_32 := 1;
   FX_NO_SUCH_FILE      : constant Unsigned_32 := 2;
   FX_PERMISSION_DENIED : constant Unsigned_32 := 3;
   FX_FAILURE           : constant Unsigned_32 := 4;

   --  SFTP open flags (pflags)
   FXF_READ   : constant Unsigned_32 := 16#0001#;
   FXF_WRITE  : constant Unsigned_32 := 16#0002#;
   FXF_APPEND : constant Unsigned_32 := 16#0004#;
   FXF_CREAT  : constant Unsigned_32 := 16#0008#;
   FXF_TRUNC  : constant Unsigned_32 := 16#0010#;
   FXF_EXCL   : constant Unsigned_32 := 16#0020#;

   --  ATTR flags
   ATTR_SIZE        : constant Unsigned_32 := 16#0001#;
   ATTR_UIDGID      : constant Unsigned_32 := 16#0002#;
   ATTR_PERMISSIONS : constant Unsigned_32 := 16#0004#;
   ATTR_ACMODTIME   : constant Unsigned_32 := 16#0008#;
   ATTR_EXTENDED    : constant Unsigned_32 := 16#8000_0000#;

   --  POSIX S_IFMT file-type bits inside Permissions
   S_IFMT  : constant Unsigned_32 := 16#F000#;
   S_IFDIR : constant Unsigned_32 := 16#4000#;
   S_IFREG : constant Unsigned_32 := 16#8000#;
   S_IFLNK : constant Unsigned_32 := 16#A000#;

   Max_Handle_Bytes : constant := 64;
   Max_Path_Bytes   : constant := 1_024;
   Max_Name_Bytes   : constant := 256;

   type SFTP_Handle is record
      Bytes : Byte_Seq (0 .. Max_Handle_Bytes - 1) := [others => 0];
      Len   : N32 := 0;
   end record;

   type File_Attrs is record
      Has_Size        : Boolean     := False;
      Size            : Unsigned_64 := 0;
      Has_Permissions : Boolean     := False;
      Permissions     : Unsigned_32 := 0;
      Has_Times       : Boolean     := False;
      Atime           : Unsigned_32 := 0;
      Mtime           : Unsigned_32 := 0;
   end record;

   function Is_Directory (A : File_Attrs) return Boolean is
     (A.Has_Permissions and then (A.Permissions and S_IFMT) = S_IFDIR);

   function Is_Regular_File (A : File_Attrs) return Boolean is
     (A.Has_Permissions and then (A.Permissions and S_IFMT) = S_IFREG);

   function Is_Symlink (A : File_Attrs) return Boolean is
     (A.Has_Permissions and then (A.Permissions and S_IFMT) = S_IFLNK);

   --  Request packet builders (prefixed with 4-byte SFTP packet length).
   procedure Build_Init (Buf : out Byte_Seq; Len : out N32)
   with Pre => Buf'First = 0 and then Buf'Last >= 15 and then Buf'Last < Max_Packet_Bytes;

   procedure Build_Path_Request
     (Pkt_Type : Byte;
      Req_ID   : Unsigned_32;
      Path     : String;
      Buf      : out Byte_Seq;
      Len      : out N32)
   with Pre => Path'Length <= Max_Path_Bytes
               and then Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   procedure Build_Open
     (Req_ID : Unsigned_32;
      Path   : String;
      PFlags : Unsigned_32;
      Buf    : out Byte_Seq;
      Len    : out N32)
   with Pre => Path'Length <= Max_Path_Bytes
               and then Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   procedure Build_Close
     (Req_ID : Unsigned_32;
      Handle : SFTP_Handle;
      Buf    : out Byte_Seq;
      Len    : out N32)
   with Pre => Handle.Len <= Max_Handle_Bytes
               and then Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   procedure Build_Readdir
     (Req_ID : Unsigned_32;
      Handle : SFTP_Handle;
      Buf    : out Byte_Seq;
      Len    : out N32)
   with Pre => Handle.Len <= Max_Handle_Bytes
               and then Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   procedure Build_Read
     (Req_ID : Unsigned_32;
      Handle : SFTP_Handle;
      Offset : Unsigned_64;
      Count  : Unsigned_32;
      Buf    : out Byte_Seq;
      Len    : out N32)
   with Pre => Handle.Len <= Max_Handle_Bytes
               and then Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   procedure Build_Write
     (Req_ID : Unsigned_32;
      Handle : SFTP_Handle;
      Offset : Unsigned_64;
      Data   : Byte_Seq;
      Buf    : out Byte_Seq;
      Len    : out N32)
   with Pre => Handle.Len <= Max_Handle_Bytes
               and then Data'First = 0 and then Data'Last < Max_Payload_Bytes
               and then Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   procedure Build_Rename
     (Req_ID   : Unsigned_32;
      Old_Path : String;
      New_Path : String;
      Buf      : out Byte_Seq;
      Len      : out N32)
   with Pre => Old_Path'Length <= Max_Path_Bytes
               and then New_Path'Length <= Max_Path_Bytes
               and then Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   --  OpenSSH posix-rename@openssh.com (FXP_EXTENDED): atomic POSIX rename(2)
   --  that replaces an existing destination file (standard SFTP v3 FXP_RENAME
   --  refuses to overwrite existing targets on OpenSSH sftp-server).
   procedure Build_Posix_Rename
     (Req_ID   : Unsigned_32;
      Old_Path : String;
      New_Path : String;
      Buf      : out Byte_Seq;
      Len      : out N32)
   with Pre => Old_Path'Length <= Max_Path_Bytes
               and then New_Path'Length <= Max_Path_Bytes
               and then Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   --  Parse File_Attrs starting at R.Pos inside Buf.
   procedure Parse_Attrs
     (Buf   : Byte_Seq;
      R     : in out Reader;
      Attrs : out File_Attrs)
   with Pre => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes
               and then R.Limit <= Buf'Length;

end SSH_SFTP;
