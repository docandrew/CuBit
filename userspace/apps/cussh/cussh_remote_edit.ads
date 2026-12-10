------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Live remote-file editing bridge between CuSSH and CuBit Text (`text.app`).
--
--  @description
--  Stages a downloaded remote file locally under `@nvme:0/Documents/CuSSH/`,
--  records its SHA-256 content digest, optionally launches `text.app`, and
--  periodically checks for local saves. Whenever the staged file's digest
--  changes, returns the updated bytes so CuSSH pushes them back atomically
--  over the active SSH connection's sibling SFTP channel.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles;
with CuBit.Memory_Loans;
with SPARKNaCl; use SPARKNaCl;
with SSH_SFTP;

package CuSSH_Remote_Edit is

   Max_Watched_Files : constant := 8;
   Max_Local_Path    : constant := 256;
   Max_Edit_Bytes    : constant N32 := 262_144;  --  256 KiB per live-edited file

   type Watched_File is record
      Active      : Boolean := False;
      Remote_Path : String (1 .. SSH_SFTP.Max_Path_Bytes) := [others => ' '];
      Remote_Len  : Natural range 0 .. SSH_SFTP.Max_Path_Bytes := 0;
      Local_Path  : String (1 .. Max_Local_Path) := [others => ' '];
      Local_Len   : Natural range 0 .. Max_Local_Path := 0;
      Last_Digest : Bytes_32 := [others => 0];
      Last_Size   : N32 := 0;
   end record;

   type Watch_Array is array (1 .. Max_Watched_Files) of Watched_File;

   type Manager is limited record
      FS_Ready : Boolean := False;
      FS_EP    : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Loan     : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Watches  : Watch_Array;
   end record;

   procedure Initialize
     (M     : in out Manager;
      FS_EP : in     CuBit.Handles.Endpoint;
      Has_FS : in    Boolean);

   --  Write downloaded bytes to `@nvme:0/Documents/CuSSH/<basename>` and
   --  register for automatic push-back on save.
   procedure Stage_For_Edit
     (M           : in out Manager;
      Remote_Path : in     String;
      Data        : in     Byte_Seq;
      Local_Out   : out    String;
      Local_Len   : out    Natural;
      OK          : out    Boolean);

   --  Write downloaded bytes to `@nvme:0/Documents/CuSSH/<basename>` without
   --  registering for push-back (plain "Download to Documents").
   procedure Save_Download
     (M           : in out Manager;
      Remote_Path : in     String;
      Data        : in     Byte_Seq;
      Local_Out   : out    String;
      Local_Len   : out    Natural;
      OK          : out    Boolean);

   --  Check watched staged files for modifications. If one changed on disk,
   --  copies its updated content into Out_Data (0 .. Out_Len - 1), updates
   --  Last_Digest, and returns Remote_Out (1 .. Remote_Len).
   procedure Poll_Modified
     (M          : in out Manager;
      Remote_Out : out    String;
      Remote_Len : out    Natural;
      Out_Data   : out    Byte_Seq;
      Out_Len    : out    N32;
      Changed    : out    Boolean);

   function Active_Count (M : Manager) return Natural;

   --  Persist / load newline-separated recent SSH targets (`user@host:port`)
   --  under @nvme:0/Documents/CuSSH/recent_hosts.txt for 1-click reconnect.
   procedure Load_Recent_Hosts
     (M        : in out Manager;
      Text_Out : out    String;
      Text_Len : out    Natural;
      OK       : out    Boolean);

   procedure Save_Recent_Hosts
     (M    : in out Manager;
      Text : in     String;
      OK   : out    Boolean);

   --  Read a local CuBit file (`@nvme:0/...`) into Out_Buf for upload/broadcast.
   procedure Read_Local_File
     (M       : in out Manager;
      Path    : String;
      Out_Buf : out Byte_Seq;
      Out_Len : out N32;
      OK      : out Boolean);

end CuSSH_Remote_Edit;
