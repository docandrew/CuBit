------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK canonical IPC wire protocol between VFS authority
--  (filesystem.svc) and isolated volume-backend services (extfs.svc,
--  fat32.svc, bcachefs.svc).
--
--  @description
--  Every multi-byte field uses explicit little-endian byte codecs matching the
--  canonical Rust layout byte-for-byte.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Volume_Backend_Protocol with
   Pure,
   SPARK_Mode => On
is
   ---------------------------------------------------------------------------
   --  Strong protocol scalar types
   ---------------------------------------------------------------------------
   type Mount_ID is new Unsigned_64;
   No_Mount : constant Mount_ID := 0;

   type Volume_Object_ID is new Unsigned_64;
   No_Object : constant Volume_Object_ID := 0;

   type Backend_Kind is
     (Backend_Ext2,
      Backend_Ext3,
      Backend_FAT32,
      Backend_Bcachefs);
   for Backend_Kind use
     (Backend_Ext2     => 1,
      Backend_Ext3     => 2,
      Backend_FAT32    => 3,
      Backend_Bcachefs => 4);

   Backend_Code_Ext2     : constant Unsigned_8 := 1;
   Backend_Code_Ext3     : constant Unsigned_8 := 2;
   Backend_Code_FAT32    : constant Unsigned_8 := 3;
   Backend_Code_Bcachefs : constant Unsigned_8 := 4;

   function To_Wire (Kind : Backend_Kind) return Unsigned_8 is
     (case Kind is
         when Backend_Ext2     => Backend_Code_Ext2,
         when Backend_Ext3     => Backend_Code_Ext3,
         when Backend_FAT32    => Backend_Code_FAT32,
         when Backend_Bcachefs => Backend_Code_Bcachefs);

   procedure From_Wire
     (Code  : Unsigned_8;
      Kind  : out Backend_Kind;
      Valid : out Boolean)
   with Post => (if Valid then To_Wire (Kind) = Code);

   type Object_Kind is
     (Kind_Regular,
      Kind_Directory,
      Kind_Symlink);
   for Object_Kind use
     (Kind_Regular   => 1,
      Kind_Directory => 2,
      Kind_Symlink   => 3);

   Object_Code_Regular   : constant Unsigned_32 := 1;
   Object_Code_Directory : constant Unsigned_32 := 2;
   Object_Code_Symlink   : constant Unsigned_32 := 3;

   function To_Wire (Kind : Object_Kind) return Unsigned_32 is
     (case Kind is
         when Kind_Regular   => Object_Code_Regular,
         when Kind_Directory => Object_Code_Directory,
         when Kind_Symlink   => Object_Code_Symlink);

   ---------------------------------------------------------------------------
   --  Opcodes (16#0501# .. 16#0512#) and backend-specific reply code
   ---------------------------------------------------------------------------
   Op_Mount          : constant Unsigned_32 := 16#0501#;
   Op_Flush_Volume   : constant Unsigned_32 := 16#0503#;
   Op_Rebind         : constant Unsigned_32 := 16#0504#;
   Op_Stat_Volume    : constant Unsigned_32 := 16#0505#;
   Op_Lookup_Path    : constant Unsigned_32 := 16#0506#;
   Op_Lookup_Child   : constant Unsigned_32 := 16#0507#;
   Op_Stat_Object    : constant Unsigned_32 := 16#0508#;
   Op_Read_Dir       : constant Unsigned_32 := 16#0509#;
   Op_Read_Data      : constant Unsigned_32 := 16#050A#;
   Op_Write_Data     : constant Unsigned_32 := 16#050B#;
   Op_Create_File    : constant Unsigned_32 := 16#050C#;
   Op_Resize_File    : constant Unsigned_32 := 16#050D#;
   Op_Unlink         : constant Unsigned_32 := 16#050E#;
   Op_Reclaim_Object : constant Unsigned_32 := 16#050F#;
   Op_Rename         : constant Unsigned_32 := 16#0510#;
   Op_Mkdir              : constant Unsigned_32 := 16#0511#;
   Op_Rmdir              : constant Unsigned_32 := 16#0512#;
   Op_Open_Backend_Ring  : constant Unsigned_32 := 16#0513#;
   Op_Close_Backend_Ring : constant Unsigned_32 := 16#0514#;
   Op_Read_Dir_Pages     : constant Unsigned_32 := 16#0515#;

   --  Format magic / feature set does not match this backend; probe next.
   REPLY_UNSUPPORTED_FS : constant Unsigned_32 := 16#F019#;

   ---------------------------------------------------------------------------
   --  Shared flags, loan geometry, and batch bounds
   ---------------------------------------------------------------------------
   Flag_Read_Only     : constant Unsigned_32 := 1;
   Flag_Journaled     : constant Unsigned_32 := 2;
   Flag_Durable_Flush : constant Unsigned_32 := 4;

   Flush_Sync         : constant Unsigned_64 := 0;
   Flush_Detach_Clean : constant Unsigned_64 := 1;
   Flush_Retire       : constant Unsigned_64 := 2;

   Read_Dir_Want_Stat         : constant Unsigned_64 := 1;
   Read_Dir_Pages_Input_Bytes : constant := 24;

   Object_Flag_Unsupported_Metadata : constant Unsigned_32 := 1;
   Object_Flag_No_Times             : constant Unsigned_32 := 2;

   Loan_Pages : constant := 16;
   Loan_Bytes : constant := Loan_Pages * 4_096;

   --  Persistent zero-syscall Volume_Backend_Ring v2 geometry:
   --    page 0: Request_Channels header
   --    page 1: 64 x 64-byte SQEs (client) / 64 x 64-byte CQEs (server)
   --    pages 2 .. 1 + Ring_Data_Pages: pre-mapped transfer arena (1 MiB)
   Ring_Protocol_Version : constant Unsigned_64 := 1;
   Ring_Slot_Bits        : constant := 6;
   Ring_Slots            : constant := 2 ** Ring_Slot_Bits;
   Ring_Page_Bytes       : constant := 4_096;
   Ring_Client_Hdr_Pages : constant := 2;
   Ring_Server_Hdr_Pages : constant := 2;
   Ring_Client_Arena_Off : constant := Ring_Client_Hdr_Pages * Ring_Page_Bytes;
   Ring_Server_Arena_Off : constant := Ring_Server_Hdr_Pages * Ring_Page_Bytes;
   Ring_Default_Pages    : constant := 256;   --  1 MiB per direction
   Ring_Max_Pages        : constant := 512;   --  2 MiB max per direction
   Ring_Default_Bytes    : constant := Ring_Default_Pages * Ring_Page_Bytes;
   Ring_Max_Dir_Batch    : constant := 1_024; --  1024 * 336 B = 344 KiB <= 1 MiB

   --  56-byte SQE payload (after 8-byte Token => 64-byte SQE, 64 fit in 1 page).
   type Ring_Request is record
      Opcode   : Unsigned_32 := 0;
      Flags    : Unsigned_32 := 0;
      W0       : Unsigned_64 := 0;
      W1       : Unsigned_64 := 0;
      W2       : Unsigned_64 := 0;
      W3       : Unsigned_64 := 0;
      Data_Len : Unsigned_64 := 0;
      Reserved : Unsigned_64 := 0;
   end record with Size => 448, Alignment => 8, Convention => C;

   for Ring_Request use record
      Opcode   at 0  range 0 .. 31;
      Flags    at 4  range 0 .. 31;
      W0       at 8  range 0 .. 63;
      W1       at 16 range 0 .. 63;
      W2       at 24 range 0 .. 63;
      W3       at 32 range 0 .. 63;
      Data_Len at 40 range 0 .. 63;
      Reserved at 48 range 0 .. 63;
   end record;

   --  56-byte CQE payload (after 8-byte Token => 64-byte CQE, 64 fit in 1 page).
   type Ring_Result is record
      Reply_Label : Unsigned_32 := 0;
      Word_Count  : Unsigned_32 := 0;
      W0          : Unsigned_64 := 0;
      W1          : Unsigned_64 := 0;
      W2          : Unsigned_64 := 0;
      W3          : Unsigned_64 := 0;
      Data_Len    : Unsigned_64 := 0;
      Reserved    : Unsigned_64 := 0;
   end record with Size => 448, Alignment => 8, Convention => C;

   for Ring_Result use record
      Reply_Label at 0  range 0 .. 31;
      Word_Count  at 4  range 0 .. 31;
      W0          at 8  range 0 .. 63;
      W1          at 16 range 0 .. 63;
      W2          at 24 range 0 .. 63;
      W3          at 32 range 0 .. 63;
      Data_Len    at 40 range 0 .. 63;
      Reserved    at 48 range 0 .. 63;
   end record;

   Max_Name_Bytes : constant := 255;
   Max_Dir_Batch  : constant := 128;

   Volume_Stat_Bytes       : constant := 64;
   Object_Attr_Bytes       : constant := 72;
   Backend_Dir_Entry_Bytes : constant := 336;

   type Byte_Buffer is array (Natural range <>) of Unsigned_8;
   subtype Volume_Stat_Bytes_Array is Byte_Buffer (0 .. Volume_Stat_Bytes - 1);
   subtype Object_Attr_Bytes_Array is Byte_Buffer (0 .. Object_Attr_Bytes - 1);
   subtype Dir_Entry_Bytes_Array   is Byte_Buffer (0 .. Backend_Dir_Entry_Bytes - 1);
   subtype Entry_Name_Bytes        is Byte_Buffer (1 .. Max_Name_Bytes);
   subtype Entry_Name_Length       is Natural range 0 .. Max_Name_Bytes;

   ---------------------------------------------------------------------------
   --  Op_Mount reply word 2:
   --    bits  0..7  = Backend_Kind
   --    bits  8..15 = Flags (Flag_Read_Only | Flag_Journaled | Flag_Durable_Flush)
   --    bits 32..63 = Block_Size (u32)
   ---------------------------------------------------------------------------
   function Pack_Mount_Info
     (Kind       : Backend_Kind;
      Flags      : Unsigned_32;
      Block_Size : Unsigned_32) return Unsigned_64;

   procedure Unpack_Mount_Info
     (Word       : Unsigned_64;
      Kind       : out Backend_Kind;
      Flags      : out Unsigned_32;
      Block_Size : out Unsigned_32;
      Valid      : out Boolean);

   ---------------------------------------------------------------------------
   --  Volume_Stat_Record (64 bytes, little-endian)
   ---------------------------------------------------------------------------
   type Volume_Stat_Record is record
      Kind             : Backend_Kind := Backend_Ext2;
      Flags            : Unsigned_32  := 0;
      Block_Size       : Unsigned_32  := 4_096;
      Dirty_Flag       : Unsigned_32  := 0;
      Total_Blocks     : Unsigned_64  := 0;
      Free_Blocks      : Unsigned_64  := 0;
      Releasing_Blocks : Unsigned_64  := 0;
      Total_Inodes     : Unsigned_64  := 0;
      Free_Inodes      : Unsigned_64  := 0;
      Reserved         : Unsigned_64  := 0;
   end record;

   procedure Encode_Volume_Stat
     (Item : Volume_Stat_Record;
      Buf  : out Volume_Stat_Bytes_Array);

   procedure Decode_Volume_Stat
     (Buf   : Volume_Stat_Bytes_Array;
      Item  : out Volume_Stat_Record;
      Valid : out Boolean);

   ---------------------------------------------------------------------------
   --  Object_Attr_Record (72 bytes, little-endian)
   ---------------------------------------------------------------------------
   type Object_Attr_Record is record
      Object_ID    : Volume_Object_ID := No_Object;
      Size_Bytes   : Unsigned_64      := 0;
      Modified_Sec : Unsigned_64      := 0;
      Changed_Sec  : Unsigned_64      := 0;
      Accessed_Sec : Unsigned_64      := 0;
      Generation   : Unsigned_32      := 0;
      Mode         : Unsigned_32      := 0;
      Nlink        : Unsigned_32      := 0;
      Uid          : Unsigned_32      := 0;
      Gid          : Unsigned_32      := 0;
      Object_Flags : Unsigned_32      := 0;
      Kind         : Object_Kind      := Kind_Regular;
      Reserved     : Unsigned_32      := 0;
   end record;

   Null_Object_Attr : constant Object_Attr_Record := (others => <>);

   procedure Encode_Object_Attr
     (Item : Object_Attr_Record;
      Buf  : out Object_Attr_Bytes_Array);

   procedure Decode_Object_Attr
     (Buf             : Object_Attr_Bytes_Array;
      Item            : out Object_Attr_Record;
      Valid           : out Boolean;
      Allow_No_Object : Boolean := False);

   ---------------------------------------------------------------------------
   --  Backend_Dir_Entry (336 bytes, little-endian)
   ---------------------------------------------------------------------------
   type Backend_Dir_Entry is record
      Object_ID    : Volume_Object_ID  := No_Object;
      Next_Cursor  : Unsigned_64       := 0;
      Size_Bytes   : Unsigned_64       := 0;
      Modified_Sec : Unsigned_64       := 0;
      Changed_Sec  : Unsigned_64       := 0;
      Accessed_Sec : Unsigned_64       := 0;
      Mode         : Unsigned_32       := 0;
      Nlink        : Unsigned_32       := 0;
      Uid          : Unsigned_32       := 0;
      Gid          : Unsigned_32       := 0;
      Kind         : Unsigned_8        := 0;
      Has_Stat     : Unsigned_8        := 0;
      Name_Len     : Entry_Name_Length := 0;
      Name         : Entry_Name_Bytes  := [others => 0];
   end record;

   procedure Encode_Dir_Entry
     (Item : Backend_Dir_Entry;
      Buf  : out Dir_Entry_Bytes_Array);

   procedure Decode_Dir_Entry
     (Buf   : Dir_Entry_Bytes_Array;
      Item  : out Backend_Dir_Entry;
      Valid : out Boolean);

end CuBit.Volume_Backend_Protocol;
