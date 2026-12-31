------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Universal Ada 2022 generic for isolated volume-backend filesystem services
--  (extfs.svc, fat32.svc, and future Ada/SPARK filesystems).
--
--  @description
--  Mirrors CuBit.Foundation.Block_Driver on the filesystem side, unifying:
--    * CuBit.Foundation.Service lifecycle, logstore routing, and Quiesce;
--    * Persistent zero-syscall Volume_Backend_Ring v2 transport (64-slot
--      ring, pre-mapped 1 MiB data arenas, NAPI busy-poll + Dekker sleep
--      arming) with automatic legacy Call_Lending IPC fallback;
--    * CuBit.Foundation.Contracts.Volume_Backend dispatch, caller
--      authorization, and automatic carried-handle cleanup on every error;
--    * Mount-slot tracking, Block_Ring_Client open/rebind/retire lifecycle,
--      and canonical Volume_Backend_Protocol wire encoding/decoding.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Volume_Backend_Protocol;
with Volume_Admission;
with CuBit.Foundation.Runtime;

generic
   type Mount_Slot is range <>;
   Service_Name              : String;
   Service_Role              : Role_ID := No_Role;
   Max_Carried_Handles       : Natural := 4;
   Route_Console_To_Logstore : Boolean := True;
   Poll_While_Busy_Window_Us : CuBit.Foundation.Runtime.Microseconds := 200;

   with procedure Mount_Volume
     (Slot          : Mount_Slot;
      Endpoint      : CuBit.Handles.Endpoint;
      Volume_Key    : Unsigned_64;
      Loan          : CuBit.Memory_Loans.Buffer;
      Buffer        : System.Address;
      Buffer_Bytes  : Unsigned_32;
      Window_First  : Unsigned_64;
      Window_Blocks : Unsigned_64;
      Root_Object   : out CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      Kind          : out CuBit.Volume_Backend_Protocol.Backend_Kind;
      Flags         : out Unsigned_32;
      Block_Size    : out Unsigned_32;
      Result        : out Volume_Admission.Admission_Result);

   with procedure Flush_Volume
     (Slot        : Mount_Slot;
      Detach      : Boolean;
      Dirty_After : out Boolean;
      Reply_Label : out Unsigned_32);

   with procedure Retire_Volume (Slot : Mount_Slot);

   with function Is_Dirty (Slot : Mount_Slot) return Boolean;
   with function Should_Flush_On_Quiesce (Slot : Mount_Slot) return Boolean;

   with procedure Rebind_Volume
     (Slot         : Mount_Slot;
      Endpoint     : CuBit.Handles.Endpoint;
      Loan         : CuBit.Memory_Loans.Buffer;
      Buffer       : System.Address;
      Buffer_Bytes : Unsigned_32;
      OK           : out Boolean);

   with procedure Stat_Volume
     (Slot : Mount_Slot;
      Stat : out CuBit.Volume_Backend_Protocol.Volume_Stat_Record);

   with procedure Lookup_Path
     (Slot        : Mount_Slot;
      Path        : String;
      Attr        : out CuBit.Volume_Backend_Protocol.Object_Attr_Record;
      Reply_Label : out Unsigned_32);

   with procedure Lookup_Child
     (Slot        : Mount_Slot;
      Dir_Object  : CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      Name        : String;
      Attr        : out CuBit.Volume_Backend_Protocol.Object_Attr_Record;
      Reply_Label : out Unsigned_32);

   with procedure Stat_Object
     (Slot        : Mount_Slot;
      Object_ID   : CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      Attr        : out CuBit.Volume_Backend_Protocol.Object_Attr_Record;
      Reply_Label : out Unsigned_32);

   with procedure Read_Dir
     (Slot         : Mount_Slot;
      Dir_Object   : CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      Cursor       : Unsigned_64;
      Want_Stat    : Boolean;
      Out_Addr     : System.Address;
      Out_Capacity : Unsigned_64;
      Entry_Count  : out Natural;
      Next_Cursor  : out Unsigned_64;
      At_End       : out Boolean;
      Reply_Label  : out Unsigned_32);

   with procedure Read_Data
     (Slot        : Mount_Slot;
      Object_ID   : CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      Offset      : Unsigned_64;
      Destination : System.Address;
      Count       : Unsigned_64;
      Bytes_Read  : out Unsigned_64;
      Reply_Label : out Unsigned_32);

   with procedure Write_Data
     (Slot          : Mount_Slot;
      Object_ID     : CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      Offset        : Unsigned_64;
      Source        : System.Address;
      Count         : Unsigned_64;
      Bytes_Written : out Unsigned_64;
      New_Size      : out Unsigned_64;
      Modified_Sec  : out Unsigned_64;
      Reply_Label   : out Unsigned_32);

   with procedure Create_File
     (Slot        : Mount_Slot;
      Dir_Object  : CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      Name        : String;
      Attr        : out CuBit.Volume_Backend_Protocol.Object_Attr_Record;
      Reply_Label : out Unsigned_32);

   with procedure Resize_File
     (Slot        : Mount_Slot;
      Object_ID   : CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      New_Size    : Unsigned_64;
      Attr        : out CuBit.Volume_Backend_Protocol.Object_Attr_Record;
      Reply_Label : out Unsigned_32);

   with procedure Unlink
     (Slot        : Mount_Slot;
      Path        : String;
      Keep_Orphan : Boolean;
      Has_Attr    : out Boolean;
      Attr        : out CuBit.Volume_Backend_Protocol.Object_Attr_Record;
      Reply_Label : out Unsigned_32);

   with procedure Reclaim_Object
     (Slot        : Mount_Slot;
      Object_ID   : CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      Reply_Label : out Unsigned_32);

   with procedure Rename
     (Slot          : Mount_Slot;
      Old_Path      : String;
      New_Path      : String;
      Keep_Replaced : Boolean;
      Has_Attr      : out Boolean;
      Attr          : out CuBit.Volume_Backend_Protocol.Object_Attr_Record;
      Reply_Label   : out Unsigned_32);

   with procedure Make_Directory
     (Slot           : Mount_Slot;
      Path           : String;
      Created_Object : out CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      Parent_Failed  : out Boolean;
      Reply_Label    : out Unsigned_32);

   with procedure Remove_Directory
     (Slot           : Mount_Slot;
      Path           : String;
      Removed_Object : out CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      Reply_Label    : out Unsigned_32);

   --  Optional fast-path packed Directory.Page.V2 batch reader (up to
   --  Max_Pages x 4 KiB directly into Out_Addr in one ring round-trip).
   --  Set Supported => False to let the VFS fall back to Op_Read_Dir.
   with procedure Read_Dir_Pages
     (Slot            : Mount_Slot;
      Dir_Object      : CuBit.Volume_Backend_Protocol.Volume_Object_ID;
      Object_Prefix   : Unsigned_64;
      Resume_Prefix   : Unsigned_64;
      Namespace_Stamp : Unsigned_64;
      Cursor          : in out Unsigned_64;
      Out_Addr        : System.Address;
      Max_Pages       : Positive;
      Filled          : in out Natural;
      At_End          : in out Boolean;
      Supported       : in out Boolean;
      Reply_Label     : in out Unsigned_32) is null;
package CuBit.Foundation.Filesystem is

   procedure Run
     (Devmgr       : CuBit.Handles.Endpoint     := CuBit.Handles.No_Endpoint;
      Registration : CuBit.Handles.Notification := CuBit.Handles.No_Notification);

end CuBit.Foundation.Filesystem;
