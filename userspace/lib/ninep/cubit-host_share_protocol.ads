------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  IPC protocol between filesystem.svc and virtio-9p.drv for @vmhost shares.
--
--  @description
--  Defines message labels, strong handle/flag types, and fixed binary wire
--  records exchanged through a lent CuBit.Memory_Loans buffer.
--  filesystem.svc remains the sole authority for path canonicalization,
--  capability scope checks, and Trust Domain enforcement; virtio-9p.drv is
--  a purely mechanical 9P2000.L transport client.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Host_Share_Protocol with Pure, SPARK_Mode is

   --  IPC labels (words carried per operation documented below).
   Op_Info        : constant Unsigned_32 := 16#0420#;
   Op_Open        : constant Unsigned_32 := 16#0421#;
   Op_Close       : constant Unsigned_32 := 16#0422#;
   Op_Read        : constant Unsigned_32 := 16#0423#;
   Op_Readdir     : constant Unsigned_32 := 16#0424#;
   Op_Stat_Handle : constant Unsigned_32 := 16#0425#;
   Op_Write       : constant Unsigned_32 := 16#0426#;
   Op_Truncate    : constant Unsigned_32 := 16#0427#;
   Op_Flush       : constant Unsigned_32 := 16#0428#;
   Op_Mkdir       : constant Unsigned_32 := 16#0429#;
   Op_Unlink      : constant Unsigned_32 := 16#042A#;
   Op_Rename      : constant Unsigned_32 := 16#042B#;

   --  Remote handle IDs allocated by virtio-9p.drv (0 = none).
   Max_Remote_Handles : constant := 255;
   type Remote_Handle_ID is new Unsigned_32 range 0 .. Max_Remote_Handles;
   No_Remote_Handle : constant Remote_Handle_ID := 0;

   --  Maximum payload per IPC transfer (fits in 16 pages = 64 KiB loan buffer).
   Loan_Pages         : constant := 16;
   Loan_Bytes         : constant := Loan_Pages * 4096;
   Max_Transfer_Bytes : constant := 65_536;
   Max_Path_Bytes     : constant := 512;
   Max_Tag_Bytes      : constant := 32;
   Max_Name_Bytes     : constant := 255;

   --  Op_Open mode codes (words (1)).
   type Open_Mode is
     (Mode_Read_File,
      Mode_Read_Dir,
      Mode_Write_File,
      Mode_Create_File,
      Mode_Truncate_File);
   for Open_Mode use
     (Mode_Read_File     => 1,
      Mode_Read_Dir      => 2,
      Mode_Write_File    => 3,
      Mode_Create_File   => 4,
      Mode_Truncate_File => 5);

   --  Object kinds reported in Stat_Record and Dir_Record.
   type Object_Kind is (Kind_Other, Kind_File, Kind_Directory);
   for Object_Kind use (Kind_Other => 0, Kind_File => 1, Kind_Directory => 2);

   --  Share flags in Share_Info_Record.
   Flag_Read_Only : constant Unsigned_32 := 16#0000_0001#;

   --  Op_Info reply payload (placed at offset 0 of lent buffer).
   type Tag_Array is array (1 .. Max_Tag_Bytes) of Unsigned_8;
   type Share_Info_Record is record
      Flags        : Unsigned_32 := Flag_Read_Only;
      Block_Size   : Unsigned_32 := 4096;
      Total_Blocks : Unsigned_64 := 0;
      Free_Blocks  : Unsigned_64 := 0;
      Total_Inodes : Unsigned_64 := 0;
      Free_Inodes  : Unsigned_64 := 0;
      Tag_Length   : Unsigned_32 := 0;
      Tag_Bytes    : Tag_Array   := [others => 0];
   end record;
   Share_Info_Bytes : constant := 76;

   --  Stat_Record (placed at offset 0 of lent buffer on Op_Open / Op_Stat_Handle).
   type Stat_Record is record
      Kind        : Unsigned_32 := 0;   --  Object_Kind'Enum_Rep
      Mode        : Unsigned_32 := 0;
      Nlink       : Unsigned_32 := 0;
      Uid         : Unsigned_32 := 0;
      Gid         : Unsigned_32 := 0;
      Reserved    : Unsigned_32 := 0;
      Size_Bytes  : Unsigned_64 := 0;
      Qid_Path    : Unsigned_64 := 0;
      Qid_Version : Unsigned_32 := 0;
      Reserved2   : Unsigned_32 := 0;
      Mtime_Sec   : Unsigned_64 := 0;
      Ctime_Sec   : Unsigned_64 := 0;
      Atime_Sec   : Unsigned_64 := 0;
   end record;
   Stat_Record_Bytes : constant := 72;

   --  Fixed-size directory entry record returned in an array by Op_Readdir.
   --  At 328 bytes each, up to 128 entries (~42 KiB) fit in one 64 KiB loan.
   Max_Dir_Batch : constant := 128;
   type Dir_Name_Array is array (1 .. Max_Name_Bytes) of Unsigned_8;
   type Dir_Entry_Record is record
      Next_Cookie : Unsigned_64    := 0;
      Qid_Path    : Unsigned_64    := 0;
      Size_Bytes  : Unsigned_64    := 0;
      Mtime_Sec   : Unsigned_64    := 0;
      Ctime_Sec   : Unsigned_64    := 0;
      Atime_Sec   : Unsigned_64    := 0;
      Mode        : Unsigned_32    := 0;
      Nlink       : Unsigned_32    := 0;
      Uid         : Unsigned_32    := 0;
      Gid         : Unsigned_32    := 0;
      Kind        : Unsigned_8     := 0;   --  Object_Kind'Enum_Rep
      Has_Stat    : Unsigned_8     := 0;   --  1 if Size/Mode/Times populated
      Name_Length : Unsigned_8     := 0;
      Reserved    : Unsigned_8     := 0;
      Name        : Dir_Name_Array := [others => 0];
   end record;
   type Dir_Entry_Batch is array (1 .. Max_Dir_Batch) of Dir_Entry_Record;

   --  Wire reply status codes returned in message tag label:
   --    REPLY_OK, REPLY_NOT_FOUND, REPLY_ACCESS_DENIED, REPLY_READ_ONLY,
   --    REPLY_WRONG_OBJECT_TYPE, REPLY_ALREADY_EXISTS, REPLY_NO_SPACE,
   --    REPLY_IO_ERROR, REPLY_ERR (all standard CuBit.Messages / Filesystems).

end CuBit.Host_Share_Protocol;
