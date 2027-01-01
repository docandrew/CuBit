------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  VFS-side IPC client to isolated volume-backend services (extfs.svc,
--  fat32.svc, bcachefs.svc) over CuBit.Volume_Backend_Protocol.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Handles;
with CuBit.Volume_Backend_Protocol;
with Fs_Partitions;
with Volume_Admission;

package Fs_Volumes is

   package VBP renames CuBit.Volume_Backend_Protocol;

   type Backend_Slot is (Backend_Ext, Backend_Fat, Backend_Bcachefs);

   function Slot_Of_Kind (Kind : VBP.Backend_Kind) return Backend_Slot is
     (case Kind is
        when VBP.Backend_Ext2 | VBP.Backend_Ext3 => Backend_Ext,
        when VBP.Backend_FAT32                   => Backend_Fat,
        when VBP.Backend_Bcachefs                => Backend_Bcachefs);

   type Store is record
      Mounted        : Boolean              := False;
      Slot           : Backend_Slot         := Backend_Ext;
      Kind           : VBP.Backend_Kind     := VBP.Backend_Ext2;
      ID             : VBP.Mount_ID         := VBP.No_Mount;
      Root_ID        : VBP.Volume_Object_ID := VBP.No_Object;
      Block_Size     : Unsigned_32          := 4_096;
      Flags          : Unsigned_32          := 0;
      Transfer_Pages : Unsigned_64          := 16;
      Quarantined    : Boolean              := False;
   end record;

   type Dir_Entry_Batch is array (1 .. VBP.Max_Dir_Batch) of VBP.Backend_Dir_Entry;

   --  Backend service endpoint registration (startup or dynamic attach).
   procedure Register_Backend
     (Slot     : Backend_Slot;
      Endpoint : CuBit.Handles.Endpoint;
      OK       : out Boolean);

   procedure Clear_Backend (Slot : Backend_Slot);

   function Backend_Present (Slot : Backend_Slot) return Boolean;
   function Backend_Endpoint (Slot : Backend_Slot) return CuBit.Handles.Endpoint;
   function Any_Backend_Present return Boolean;

   function Is_Read_Only (Fs : Store) return Boolean is
     ((Fs.Flags and VBP.Flag_Read_Only) /= 0);

   function Is_Journaled (Fs : Store) return Boolean is
     ((Fs.Flags and VBP.Flag_Journaled) /= 0);

   function Can_Persist (Fs : Store) return Boolean is
     ((Fs.Flags and VBP.Flag_Durable_Flush) /= 0);

   function Root_Object (Fs : Store) return VBP.Volume_Object_ID is (Fs.Root_ID);
   function Uses_Ring (Fs : Store) return Boolean;

   --  Probe attached backends (extfs -> fat32 -> bcachefs) and admit volume.
   --  Block_Ep must be a Read_Write block-driver endpoint (not yet opened
   --  as a Block_Ring_Client by filesystem.svc when calling Op_Mount).
   procedure Mount_Volume
     (Fs             : out Store;
      Block_Ep       : CuBit.Handles.Endpoint;
      Volume_Key     : Unsigned_64;
      Transfer_Pages : Unsigned_64;
      Window         : Fs_Partitions.Volume_Window;
      Result         : out Volume_Admission.Admission_Result);

   procedure Rebind_Volume
     (Fs           : in out Store;
      New_Block_Ep : CuBit.Handles.Endpoint;
      Reply_Label  : out Unsigned_32);

   procedure Flush_Volume
     (Fs          : in out Store;
      Mode        : Unsigned_64;
      Dirty       : out Boolean;
      Reply_Label : out Unsigned_32);

   procedure Retire_Volume (Fs : in out Store);

   --  HOTSWAP-001.3: re-attach to an already-mounted backend session in a
   --  successor filesystem.svc after adopting its Mount_ID and Kind.
   procedure Restore_Mount
     (Fs             : out Store;
      Kind           : VBP.Backend_Kind;
      ID             : VBP.Mount_ID;
      Transfer_Pages : Unsigned_64;
      OK             : out Boolean);

   procedure Stat_Volume
     (Fs          : Store;
      Stat        : out VBP.Volume_Stat_Record;
      Reply_Label : out Unsigned_32);

   procedure Lookup_Path
     (Fs          : Store;
      Path        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32);

   --  Fast cached parent-directory ID lookup (skips backend round-trip when
   --  the directory path is already in the VFS dentry cache).
   procedure Lookup_Dir_ID
     (Fs          : Store;
      Path        : String;
      Dir_ID      : out VBP.Volume_Object_ID;
      Reply_Label : out Unsigned_32);

   --  Insert a newly created object's path and attributes into the VFS cache.
   procedure Cache_Remember_Path
     (Fs   : Store;
      Path : String;
      Attr : VBP.Object_Attr_Record);

   procedure Lookup_Child
     (Fs          : Store;
      Dir_ID      : VBP.Volume_Object_ID;
      Name        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32);

   procedure Stat_Object
     (Fs          : Store;
      Obj_ID      : VBP.Volume_Object_ID;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32);

   procedure Read_Dir
     (Fs          : Store;
      Dir_ID      : VBP.Volume_Object_ID;
      Cursor      : Unsigned_64;
      Want_Stat   : Boolean;
      Entries     : out Dir_Entry_Batch;
      Count       : out Natural;
      Next_Cursor : out Unsigned_64;
      At_End      : out Boolean;
      Reply_Label : out Unsigned_32);

   --  Fast multi-page packed Directory.Page.V2 reader (1 ring round-trip
   --  for up to Max_Pages x 4 KiB). Sets Supported => False if backend does
   --  not implement Op_Read_Dir_Pages.
   procedure Read_Dir_Pages
     (Fs              : Store;
      Dir_ID          : VBP.Volume_Object_ID;
      Object_Prefix   : Unsigned_64;
      Resume_Prefix   : Unsigned_64;
      Namespace_Stamp : Unsigned_64;
      Cursor          : in out Unsigned_64;
      Target          : System.Address;
      Max_Pages       : Positive;
      Filled          : out Natural;
      At_End          : out Boolean;
      Supported       : out Boolean;
      Reply_Label     : out Unsigned_32);

   procedure Read_Data
     (Fs          : Store;
      Obj_ID      : VBP.Volume_Object_ID;
      Offset      : Unsigned_64;
      Target      : System.Address;
      Count       : Unsigned_64;
      Bytes_Read  : out Unsigned_64;
      Reply_Label : out Unsigned_32);

   procedure Write_Data
     (Fs            : Store;
      Obj_ID        : VBP.Volume_Object_ID;
      Offset        : Unsigned_64;
      Source        : System.Address;
      Count         : Unsigned_64;
      Bytes_Written : out Unsigned_64;
      New_Size      : out Unsigned_64;
      New_Mtime     : out Unsigned_64;
      Reply_Label   : out Unsigned_32);

   procedure Create_File
     (Fs          : Store;
      Dir_ID      : VBP.Volume_Object_ID;
      Name        : String;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32);

   procedure Resize_File
     (Fs          : Store;
      Obj_ID      : VBP.Volume_Object_ID;
      New_Size    : Unsigned_64;
      Attr        : out VBP.Object_Attr_Record;
      Reply_Label : out Unsigned_32);

   procedure Unlink_Path
     (Fs            : Store;
      Path          : String;
      Keep_Orphan   : Boolean;
      Unlinked_Attr : out VBP.Object_Attr_Record;
      Reply_Label   : out Unsigned_32);

   procedure Reclaim_Object
     (Fs          : Store;
      Obj_ID      : VBP.Volume_Object_ID;
      Reply_Label : out Unsigned_32);

   procedure Rename_Path
     (Fs            : Store;
      Old_Path      : String;
      New_Path      : String;
      Keep_Replaced : Boolean;
      Replaced_Attr : out VBP.Object_Attr_Record;
      Reply_Label   : out Unsigned_32);

   procedure Make_Directory
     (Fs            : Store;
      Path          : String;
      Created_ID    : out VBP.Volume_Object_ID;
      Parent_Failed : out Boolean;
      Reply_Label   : out Unsigned_32);

   procedure Remove_Directory
     (Fs          : Store;
      Path        : String;
      Removed_ID  : out VBP.Volume_Object_ID;
      Reply_Label : out Unsigned_32);

end Fs_Volumes;
