------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Client adapter inside filesystem.svc for the VirtIO-9P host folder share
--  volume (@vmhost), speaking CuBit.Host_Share_Protocol to virtio-9p.drv.
--
--  @description
--  Mirrors ISO9660's attachment model: devmgr attaches virtio-9p.drv's
--  endpoint once via Fs_Attachments.Host_Share_Device. filesystem.svc
--  remains the sole authority for path canonicalization, capability scope
--  enforcement, and Trust Domain isolation; this package translates
--  admitted operations into bounded CuBit.Memory_Loans IPC calls.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Handles;
with CuBit.Host_Share_Protocol;

package NineP_Host is

   package HSP renames CuBit.Host_Share_Protocol;

   --  devmgr attaches virtio-9p.drv's endpoint once (Fs_Attachments).
   procedure Attach (Endpoint : CuBit.Handles.Endpoint; Attached : out Boolean);

   function Present return Boolean;
   function Is_Read_Only return Boolean;

   procedure Describe
     (Info       : out HSP.Share_Info_Record;
      Mounted_OK : out Boolean);

   procedure Open
     (Rel_Path    : String;
      Mode        : HSP.Open_Mode;
      Create_Mode : Unsigned_32;
      Handle      : out HSP.Remote_Handle_ID;
      Stat        : out HSP.Stat_Record;
      Status      : out Unsigned_32);

   procedure Close (Handle : HSP.Remote_Handle_ID);

   procedure Stat_Handle
     (Handle : HSP.Remote_Handle_ID;
      Stat   : out HSP.Stat_Record;
      Status : out Unsigned_32);

   procedure Read
     (Handle      : HSP.Remote_Handle_ID;
      Offset      : Unsigned_64;
      Count       : Unsigned_64;
      Destination : System.Address;
      Bytes       : out Unsigned_64;
      Status      : out Unsigned_32);

   procedure Write
     (Handle : HSP.Remote_Handle_ID;
      Offset : Unsigned_64;
      Count  : Unsigned_64;
      Source : System.Address;
      Bytes  : out Unsigned_64;
      Status : out Unsigned_32);

   procedure Truncate
     (Handle   : HSP.Remote_Handle_ID;
      New_Size : Unsigned_64;
      Status   : out Unsigned_32);

   procedure Flush
     (Handle : HSP.Remote_Handle_ID;
      Status : out Unsigned_32);

   procedure Readdir
     (Handle      : HSP.Remote_Handle_ID;
      Cookie      : Unsigned_64;
      Want_Stat   : Boolean;
      Batch       : out HSP.Dir_Entry_Batch;
      Count       : out Natural;
      At_End      : out Boolean;
      Next_Cookie : out Unsigned_64;
      Status      : out Unsigned_32);

   procedure Mkdir
     (Rel_Path : String;
      Mode     : Unsigned_32;
      Status   : out Unsigned_32);

   procedure Unlink
     (Rel_Path : String;
      Is_Dir   : Boolean;
      Status   : out Unsigned_32);

   procedure Rename
     (Old_Path : String;
      New_Path : String;
      Status   : out Unsigned_32);

end NineP_Host;
