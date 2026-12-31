------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK wire codecs and invariants for stateful filesystem.svc and
--  nvme.svc hot-swap handoff sections (HOTSWAP-001.3).
--
--  @description
--  Encodes and validates pointer-free binary sections carried inside a
--  Service_Handoff_ABI ("CBSHND01") SHA-384-sealed capsule:
--    - Sec_FS_Volumes         : mounted volume registrations, system alias,
--                               transfer page counts, and endpoint slot indices
--    - Sec_FS_Handles         : open & retired file/directory handles, byte
--                               offsets, generations, owner PIDs, access rights
--    - Sec_FS_Gone_Marks      : FS-034 removed/ejected handle tombstones
--    - Sec_FS_Orphans         : POSIX unlinked-but-open inode references
--    - Sec_FS_Locks           : active flock(2) holds with proved lock-table
--                               consistency check (no conflicting exclusive)
--    - Sec_FS_ACL_Profiles    : per-PID file access policies
--    - Sec_FS_Domain_Ceilings : Trust Domain ceilings and frozen flags
--    - Sec_NVMe_Controller    : NVMe controller BAR0/DMA geometry, namespace
--                               size/sector size, volatile cache & MSI-X state
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Service_Handoff_ABI;

package FS_Handoff_ABI with SPARK_Mode, Pure is

   package SHA renames Service_Handoff_ABI;

   ---------------------------------------------------------------------------
   --  Section Kind Codes
   ---------------------------------------------------------------------------
   Sec_FS_Volumes         : constant Unsigned_32 := 16#0101#;
   Sec_FS_Handles         : constant Unsigned_32 := 16#0102#;
   Sec_FS_Gone_Marks      : constant Unsigned_32 := 16#0103#;
   Sec_FS_Orphans         : constant Unsigned_32 := 16#0104#;
   Sec_FS_Locks           : constant Unsigned_32 := 16#0105#;
   Sec_FS_ACL_Profiles    : constant Unsigned_32 := 16#0106#;
   Sec_FS_Domain_Ceilings : constant Unsigned_32 := 16#0107#;
   Sec_NVMe_Controller    : constant Unsigned_32 := 16#0201#;

   Section_Version_V1 : constant Unsigned_16 := 1;

   ---------------------------------------------------------------------------
   --  Bounded Sizing Constants (matching Fs_Server & Volume_Lists ceilings)
   ---------------------------------------------------------------------------
   Max_Volumes             : constant := 16;
   Max_Exported_Endpoints  : constant := Max_Volumes + 8;
   Max_Volume_Name         : constant := 48;
   Max_Handles             : constant := 2_048;
   Max_Locks               : constant := 2_048;
   Max_ACL_Profiles        : constant := 64;
   Max_Scope_Entries       : constant := 32;
   Max_Prefix_Bytes        : constant := 128;
   Max_NVMe_Model          : constant := 40;
   Max_NVMe_Serial         : constant := 20;

   Volume_Header_Bytes : constant := 16;
   Volume_Record_Bytes : constant := 80;
   Handle_Header_Bytes : constant := 24;
   Handle_Record_Bytes : constant := 56;
   Gone_Record_Bytes   : constant := 24;
   Orphan_Record_Bytes : constant := 16;
   Lock_Record_Bytes   : constant := 24;
   NVMe_Record_Bytes   : constant := 128;

   ---------------------------------------------------------------------------
   --  1. Volumes Section (Sec_FS_Volumes)
   ---------------------------------------------------------------------------
   Vol_Flag_Has_Endpoint : constant Unsigned_8 := 16#01#;
   Vol_Flag_Admitted     : constant Unsigned_8 := 16#02#;

   type Volume_Meta is record
      Volume_Count         : Unsigned_32 := 0;
      System_Volume        : Unsigned_32 := 0;
      System_Rank          : Unsigned_8  := 0; --  0..3 (No_System..Installed_Root)
      Default_Write_Volume : Unsigned_32 := 0;
      Endpoint_Count       : Unsigned_16 := 0;
   end record;

   type Volume_Record is record
      Volume_Index    : Unsigned_32 := 1;
      Name_Length     : Natural range 0 .. Max_Volume_Name := 0;
      Name            : String (1 .. Max_Volume_Name) := [others => ' '];
      Transfer_Pages  : Unsigned_32 := 1;
      Ready_Role      : Unsigned_64 := 0;
      Flags           : Unsigned_8  := 0;
      Endpoint_Slot   : Unsigned_16 := 0; --  0 = none, 1..N = index in transferred endpoints
      Backend_Kind    : Unsigned_8  := 0; --  0 = none, 1..4 = CuBit.Volume_Backend_Protocol kind
      Backend_Ep_Slot : Unsigned_16 := 0; --  0 = none, 1..N = index in transferred endpoints
      Mount_ID        : Unsigned_64 := 0;
   end record;

   procedure Encode_Volume_Meta
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : Volume_Meta)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Volume_Header_Bytes - 1;

   procedure Decode_Volume_Meta
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : out Volume_Meta;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Volume_Header_Bytes - 1,
          Post => (if OK then Meta.Volume_Count <= Max_Volumes
                              and then Meta.System_Volume <= Meta.Volume_Count
                              and then Meta.Default_Write_Volume <= Meta.Volume_Count
                              and then Meta.System_Rank <= 3
                              and then Meta.Endpoint_Count <= Max_Exported_Endpoints);

   procedure Encode_Volume_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Volume_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Volume_Record_Bytes - 1;

   procedure Decode_Volume_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Volume_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Volume_Record_Bytes - 1,
          Post => (if OK then Item.Volume_Index in 1 .. Max_Volumes
                              and then Item.Name_Length in 1 .. Max_Volume_Name
                              and then Item.Transfer_Pages in 1 .. 4096
                              and then Item.Endpoint_Slot <= Max_Exported_Endpoints
                              and then Item.Backend_Ep_Slot <= Max_Exported_Endpoints
                              and then Item.Backend_Kind <= 4);

   ---------------------------------------------------------------------------
   --  2. Open Handles Section (Sec_FS_Handles)
   ---------------------------------------------------------------------------
   Handle_Flag_Active      : constant Unsigned_8 := 16#01#;
   Handle_Flag_Retired     : constant Unsigned_8 := 16#02#;
   Handle_Flag_Parked_Idle : constant Unsigned_8 := 16#04#;

   FS_Kind_CPIO     : constant Unsigned_8 := 0;
   FS_Kind_ISO      : constant Unsigned_8 := 1;
   FS_Kind_EXT2     : constant Unsigned_8 := 2;
   FS_Kind_NineP    : constant Unsigned_8 := 3;
   FS_Kind_FAT32    : constant Unsigned_8 := 4;
   FS_Kind_Bcachefs : constant Unsigned_8 := 5;

   Obj_Kind_File      : constant Unsigned_8 := 0;
   Obj_Kind_Directory : constant Unsigned_8 := 1;

   type Handle_Meta is record
      Handle_Count  : Unsigned_32 := 0;
      Plain_Cursor  : Unsigned_32 := 64;
      Version_Clock : Unsigned_64 := 0;
   end record;

   type Handle_Record is record
      Slot            : Unsigned_32 := 0;
      Generation      : Unsigned_32 := 1;
      Filesystem_Kind : Unsigned_8  := FS_Kind_EXT2;
      Object_Kind     : Unsigned_8  := Obj_Kind_File;
      Open_Rights     : Unsigned_8  := 0;
      Flags           : Unsigned_8  := 0;
      Volume_Index    : Unsigned_32 := 1;
      Inode_Num       : Unsigned_64 := 0;
      CPIO_File_Idx   : Unsigned_32 := 0;
      Offset          : Unsigned_64 := 0;
      Owner_PID       : Unsigned_64 := 0;
   end record;

   procedure Encode_Handle_Meta
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : Handle_Meta)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Handle_Header_Bytes - 1;

   procedure Decode_Handle_Meta
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : out Handle_Meta;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Handle_Header_Bytes - 1,
          Post => (if OK then Meta.Handle_Count <= Max_Handles
                              and then Meta.Plain_Cursor in 64 .. Max_Handles - 1);

   procedure Encode_Handle_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Handle_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Handle_Record_Bytes - 1;

   procedure Decode_Handle_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Handle_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Handle_Record_Bytes - 1,
          Post => (if OK then Item.Slot < Max_Handles
                              and then Item.Generation >= 1
                              and then Item.Filesystem_Kind <= FS_Kind_Bcachefs
                              and then Item.Object_Kind <= Obj_Kind_Directory
                              and then Item.Volume_Index in 1 .. Max_Volumes);

   ---------------------------------------------------------------------------
   --  3. Advisory File Locks Section (Sec_FS_Locks) + Proved Consistency
   ---------------------------------------------------------------------------
   Lock_Mode_Shared    : constant Unsigned_8 := 1;
   Lock_Mode_Exclusive : constant Unsigned_8 := 2;

   type Lock_Record is record
      Slot       : Unsigned_32 := 0;
      Object_Key : Unsigned_64 := 0;
      Mode       : Unsigned_8  := Lock_Mode_Shared;
   end record;

   type Lock_Record_Array is array (Natural range <>) of Lock_Record;

   procedure Encode_Lock_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Lock_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Lock_Record_Bytes - 1;

   procedure Decode_Lock_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Lock_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Lock_Record_Bytes - 1,
          Post => (if OK then Item.Slot < Max_Handles
                              and then Item.Mode in Lock_Mode_Shared .. Lock_Mode_Exclusive);

   --  Proves that a decoded lock list satisfies flock(2) mutual exclusion:
   --  no duplicate slots, and no two entries hold the same Object_Key unless
   --  both hold it Shared.
   function Locks_Consistent (Items : Lock_Record_Array) return Boolean
     with Pre  => Items'Length <= Max_Locks,
          Post => Locks_Consistent'Result =
            (for all I in Items'Range =>
               Items (I).Slot < Max_Handles
               and then Items (I).Mode in Lock_Mode_Shared .. Lock_Mode_Exclusive
               and then (for all J in Items'Range =>
                           (if I /= J then
                              Items (I).Slot /= Items (J).Slot
                              and then (if Items (I).Object_Key = Items (J).Object_Key then
                                          Items (I).Mode = Lock_Mode_Shared
                                          and then Items (J).Mode = Lock_Mode_Shared))));

   ---------------------------------------------------------------------------
   --  4. Gone Marks & Unlinked Orphans (Sec_FS_Gone_Marks, Sec_FS_Orphans)
   ---------------------------------------------------------------------------
   type Gone_Record is record
      Slot       : Unsigned_32 := 0;
      Generation : Unsigned_32 := 1;
      Owner_PID  : Unsigned_64 := 0;
      Reason     : Unsigned_8  := 0;
   end record;

   type Orphan_Record is record
      Volume_Index : Unsigned_32 := 1;
      Inode_Num    : Unsigned_64 := 0;
   end record;

   procedure Encode_Gone_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Gone_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Gone_Record_Bytes - 1;

   procedure Decode_Gone_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Gone_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Gone_Record_Bytes - 1,
          Post => (if OK then Item.Slot < Max_Handles and then Item.Generation >= 1);

   procedure Encode_Orphan_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Orphan_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Orphan_Record_Bytes - 1;

   procedure Decode_Orphan_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Orphan_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Orphan_Record_Bytes - 1,
          Post => (if OK then Item.Volume_Index in 1 .. Max_Volumes
                              and then Item.Inode_Num > 0);

   ---------------------------------------------------------------------------
   --  5. NVMe Block Driver Controller Handoff Section (Sec_NVMe_Controller)
   ---------------------------------------------------------------------------
   NVMe_Flag_Volatile_Cache : constant Unsigned_8 := 16#01#;
   NVMe_Flag_Use_Interrupts : constant Unsigned_8 := 16#02#;
   NVMe_Flag_IOMMU_Bound    : constant Unsigned_8 := 16#04#;

   type NVMe_State_Record is record
      BAR0_Phys             : Unsigned_64 := 0;
      DMA_Phys              : Unsigned_64 := 0;
      NS_Block_Count        : Unsigned_64 := 0;
      NS_Sector_Size        : Unsigned_32 := 512;
      Max_Transfer_Bytes    : Unsigned_32 := 0;
      Flags                 : Unsigned_8  := 0;
      PCI_Bus               : Unsigned_8  := 0;
      PCI_Device            : Unsigned_8  := 0;
      PCI_Function          : Unsigned_8  := 0;
      Controller_Generation : Unsigned_64 := 0;
      Model_Length          : Natural range 0 .. Max_NVMe_Model := 0;
      Model                 : String (1 .. Max_NVMe_Model) := [others => ' '];
      Serial_Length         : Natural range 0 .. Max_NVMe_Serial := 0;
      Serial                : String (1 .. Max_NVMe_Serial) := [others => ' '];
   end record;

   function Valid_Sector_Size (Bytes : Unsigned_32) return Boolean is
     (Bytes = 512 or else Bytes = 4096);

   procedure Encode_NVMe_State
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : NVMe_State_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= NVMe_Record_Bytes - 1;

   procedure Decode_NVMe_State
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out NVMe_State_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= NVMe_Record_Bytes - 1,
          Post => (if OK then Item.BAR0_Phys /= 0
                              and then Item.NS_Block_Count > 0
                              and then Valid_Sector_Size (Item.NS_Sector_Size)
                              and then Item.Max_Transfer_Bytes >= Item.NS_Sector_Size);

   --  Hardware identity match check when successor nvme.svc adopts a capsule:
   --  BAR0, namespace block count, sector size, and PCI BDF must match exactly.
   function NVMe_Identity_Matches (Saved, Live : NVMe_State_Record) return Boolean is
     (Saved.BAR0_Phys = Live.BAR0_Phys
      and then Saved.NS_Block_Count = Live.NS_Block_Count
      and then Saved.NS_Sector_Size = Live.NS_Sector_Size
      and then Saved.PCI_Bus = Live.PCI_Bus
      and then Saved.PCI_Device = Live.PCI_Device
      and then Saved.PCI_Function = Live.PCI_Function);

end FS_Handoff_ABI;
