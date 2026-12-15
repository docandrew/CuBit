------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Native 64-bit UEFI bootloader-to-kernel handoff contract (CuBit_Boot_Info).
--
--  @description
--  Pure SPARK fixed-layout record shared directly by cubit-boot (UEFI x86-64)
--  and cubit_kernel (direct 64-bit long-mode entry). Replaces Multiboot1/2
--  tag serialization, 32-bit address truncation, and fake EGA text fallbacks.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit_Boot_Info with SPARK_Mode, Pure is

   --  Passed in RDI at 64-bit kernel entry and echoed in Head.Magic ("CUBITB01").
   Boot_Magic      : constant Unsigned_64 := 16#4355_4249_5442_3031#;
   --  Passed in RDI at 64-bit hot-swap kernel entry ("CUBITH01").
   Hot_Swap_Magic  : constant Unsigned_64 := 16#4355_4249_5448_3031#;
   ABI_Version     : constant Unsigned_32 := 2;
   Bootstrap_Limit : constant Unsigned_64 := 2 ** 30; --  1 GiB bootstrap window

   Max_Regions         : constant := 512;
   Max_Modules         : constant := 64;
   Max_Module_Name     : constant := 64;
   Max_RSDP_Bytes      : constant := 64;
   Max_Trust_Key_Bytes : constant := 48;

   --  Header flags bitmask
   Flag_Has_Framebuffer       : constant Unsigned_32 := 16#0000_0001#;
   Flag_Has_ACPI_RSDP         : constant Unsigned_32 := 16#0000_0002#;
   Flag_ACPI_RSDP_V2          : constant Unsigned_32 := 16#0000_0004#;
   Flag_Secure_Boot_On        : constant Unsigned_32 := 16#0000_0008#;
   Flag_Has_Trust_Anchor      : constant Unsigned_32 := 16#0000_0010#;
   Flag_Trust_Anchor_Embedded : constant Unsigned_32 := 16#0000_0020#;
   Flag_Boot_Manifest_Signed  : constant Unsigned_32 := 16#0000_0040#;
   Flag_PreBoot_DMA_Protected : constant Unsigned_32 := 16#0000_0080#;
   Flag_Has_Next_Anchor       : constant Unsigned_32 := 16#0000_0100#;
   Valid_Flags_Mask           : constant Unsigned_32 := 16#0000_01FF#;

   --  Crypto-agile trust anchor algorithm codes (aligned with Kernel_Signature_ABI)
   Trust_Alg_None       : constant Unsigned_16 := 0;
   Trust_Alg_Ed25519    : constant Unsigned_16 := 1;
   Trust_Alg_ECDSA_P384 : constant Unsigned_16 := 2;
   Trust_Alg_ML_DSA_65  : constant Unsigned_16 := 3;
   Trust_Alg_ML_DSA_87  : constant Unsigned_16 := 4;

   --  Wire region kind codes
   Wire_Kind_Usable       : constant Unsigned_32 := 1;
   Wire_Kind_Reserved     : constant Unsigned_32 := 2;
   Wire_Kind_ACPI_Reclaim : constant Unsigned_32 := 3;
   Wire_Kind_ACPI_NVS     : constant Unsigned_32 := 4;
   Wire_Kind_Defective    : constant Unsigned_32 := 5;

   --  Shared byte/region types used by boot admission, Boot_Modules, and ACPI
   subtype Buffer_Index is Natural range 0 .. Natural'Last - 1;
   type Bytes is array (Buffer_Index range <>) of Unsigned_8;

   type Region_Kind is (Usable, Reserved, ACPI_Reclaim, ACPI_NVS, Defective);

   type Decoded_Region is record
      First, Last : Unsigned_64 := 0;
      Kind        : Region_Kind := Reserved;
      Empty       : Boolean     := True;
   end record;

   type Entries is array (Positive range <>) of Decoded_Region;

   function Valid (Item : Decoded_Region; Maximum : Unsigned_64) return Boolean is
     (Item.Empty or else (Item.First <= Item.Last and then Item.Last <= Maximum));

   function Read_32 (Data : Bytes; Offset : Natural) return Unsigned_32
     with Pre => Offset <= Data'Length and then Data'Length - Offset >= 4;

   --  Wire structures (fixed-layout, little-endian, 8-byte aligned)
   subtype RSDP_Index is Natural range 0 .. Max_RSDP_Bytes - 1;
   subtype RSDP_Length_Range is Natural range 0 .. Max_RSDP_Bytes;
   type RSDP_Bytes is array (RSDP_Index) of Unsigned_8;
   for RSDP_Bytes'Size use Max_RSDP_Bytes * 8;

   type RSDP_Info is record
      Present : Boolean           := False;
      Is_V2   : Boolean           := False;
      Length  : RSDP_Length_Range := 0;
      Data    : RSDP_Bytes        := [others => 0];
   end record;

   type Header_Record is record
      Magic           : Unsigned_64 := 0;
      Version         : Unsigned_32 := 0;
      Total_Size      : Unsigned_32 := 0;
      Flags           : Unsigned_32 := 0;
      Region_Count    : Unsigned_32 := 0;
      Module_Count    : Unsigned_32 := 0;
      RSDP_Length          : Unsigned_32 := 0;
      Boot_Generation      : Unsigned_32 := 0;
      Min_Security_Version : Unsigned_32 := 0;
      Reserved_1           : Unsigned_64 := 0;
      Reserved_2      : Unsigned_64 := 0;
      Reserved_3      : Unsigned_64 := 0;
   end record with Alignment => 8;
   for Header_Record use record
      Magic           at  0 range 0 .. 63;
      Version         at  8 range 0 .. 31;
      Total_Size      at 12 range 0 .. 31;
      Flags           at 16 range 0 .. 31;
      Region_Count    at 20 range 0 .. 31;
      Module_Count    at 24 range 0 .. 31;
      RSDP_Length     at 28 range 0 .. 31;
      Boot_Generation      at 32 range 0 .. 31;
      Min_Security_Version at 36 range 0 .. 31;
      Reserved_1           at 40 range 0 .. 63;
      Reserved_2      at 48 range 0 .. 63;
      Reserved_3      at 56 range 0 .. 63;
   end record;
   Header_Bytes : constant := 64;
   for Header_Record'Size use Header_Bytes * 8;

   type Framebuffer_Record is record
      Base           : Unsigned_64 := 0;
      Pitch          : Unsigned_32 := 0;
      Width          : Unsigned_32 := 0;
      Height         : Unsigned_32 := 0;
      Depth          : Unsigned_8  := 0;
      Red_Position   : Unsigned_8  := 0;
      Red_Size       : Unsigned_8  := 0;
      Green_Position : Unsigned_8  := 0;
      Green_Size     : Unsigned_8  := 0;
      Blue_Position  : Unsigned_8  := 0;
      Blue_Size      : Unsigned_8  := 0;
      Pad            : Unsigned_8  := 0;
      Reserved       : Unsigned_32 := 0;
   end record with Alignment => 8;
   for Framebuffer_Record use record
      Base           at  0 range 0 .. 63;
      Pitch          at  8 range 0 .. 31;
      Width          at 12 range 0 .. 31;
      Height         at 16 range 0 .. 31;
      Depth          at 20 range 0 .. 7;
      Red_Position   at 21 range 0 .. 7;
      Red_Size       at 22 range 0 .. 7;
      Green_Position at 23 range 0 .. 7;
      Green_Size     at 24 range 0 .. 7;
      Blue_Position  at 25 range 0 .. 7;
      Blue_Size      at 26 range 0 .. 7;
      Pad            at 27 range 0 .. 7;
      Reserved       at 28 range 0 .. 31;
   end record;
   Framebuffer_Bytes : constant := 32;
   for Framebuffer_Record'Size use Framebuffer_Bytes * 8;

   type Region_Record is record
      Base     : Unsigned_64 := 0;
      Length   : Unsigned_64 := 0;
      Kind     : Unsigned_32 := Wire_Kind_Reserved;
      Reserved : Unsigned_32 := 0;
   end record with Alignment => 8;
   for Region_Record use record
      Base     at  0 range 0 .. 63;
      Length   at  8 range 0 .. 63;
      Kind     at 16 range 0 .. 31;
      Reserved at 20 range 0 .. 31;
   end record;
   Region_Record_Bytes : constant := 24;
   for Region_Record'Size use Region_Record_Bytes * 8;

   subtype Region_Index is Positive range 1 .. Max_Regions;
   subtype Region_Count_Range is Natural range 0 .. Max_Regions;
   type Region_Table is array (Region_Index) of Region_Record with Alignment => 8;
   Region_Table_Bytes : constant := Max_Regions * Region_Record_Bytes;
   for Region_Table'Size use Region_Table_Bytes * 8;

   subtype Module_Name_String is String (1 .. Max_Module_Name);
   type Module_Record is record
      First       : Unsigned_64        := 0;
      Limit       : Unsigned_64        := 0;
      Name_Length : Unsigned_32        := 0;
      Reserved    : Unsigned_32        := 0;
      Name        : Module_Name_String := [others => ' '];
   end record with Alignment => 8;
   for Module_Record use record
      First       at  0 range 0 .. 63;
      Limit       at  8 range 0 .. 63;
      Name_Length at 16 range 0 .. 31;
      Reserved    at 20 range 0 .. 31;
      Name        at 24 range 0 .. Max_Module_Name * 8 - 1;
   end record;
   Module_Record_Bytes : constant := 88;
   for Module_Record'Size use Module_Record_Bytes * 8;

   subtype Module_Index is Positive range 1 .. Max_Modules;
   subtype Module_Count_Range is Natural range 0 .. Max_Modules;
   type Module_Table is array (Module_Index) of Module_Record with Alignment => 8;
   Module_Table_Bytes : constant := Max_Modules * Module_Record_Bytes;
   for Module_Table'Size use Module_Table_Bytes * 8;

   subtype Trust_Key_Index is Natural range 0 .. Max_Trust_Key_Bytes - 1;
   type Trust_Key_Bytes is array (Trust_Key_Index) of Unsigned_8;
   for Trust_Key_Bytes'Size use Max_Trust_Key_Bytes * 8;

   type Trust_Anchor_Record is record
      Algorithm : Unsigned_16     := Trust_Alg_None;
      Key_Bytes : Unsigned_16     := 0;
      Reserved  : Unsigned_32     := 0;
      Key_ID    : Unsigned_64     := 0;
      Key_Data  : Trust_Key_Bytes := [others => 0];
   end record with Alignment => 8;
   for Trust_Anchor_Record use record
      Algorithm at  0 range 0 .. 15;
      Key_Bytes at  2 range 0 .. 15;
      Reserved  at  4 range 0 .. 31;
      Key_ID    at  8 range 0 .. 63;
      Key_Data  at 16 range 0 .. Max_Trust_Key_Bytes * 8 - 1;
   end record;
   Trust_Anchor_Bytes : constant := 64;
   for Trust_Anchor_Record'Size use Trust_Anchor_Bytes * 8;

   Framebuffer_Offset       : constant := Header_Bytes;
   RSDP_Offset              : constant := Framebuffer_Offset + Framebuffer_Bytes;
   Trust_Anchor_Offset      : constant := RSDP_Offset + Max_RSDP_Bytes;
   Next_Trust_Anchor_Offset : constant := Trust_Anchor_Offset + Trust_Anchor_Bytes;
   Regions_Offset           : constant := Next_Trust_Anchor_Offset + Trust_Anchor_Bytes;
   Modules_Offset           : constant := Regions_Offset + Region_Table_Bytes;
   Raw_Block_Bytes          : constant := Modules_Offset + Module_Table_Bytes;
   Raw_Block_Pages          : constant := (Raw_Block_Bytes + 4095) / 4096;

   type Raw_Block is record
      Head              : Header_Record;
      Framebuffer       : Framebuffer_Record;
      RSDP              : RSDP_Bytes;
      Trust_Anchor      : Trust_Anchor_Record;
      Next_Trust_Anchor : Trust_Anchor_Record;
      Regions           : Region_Table;
      Modules           : Module_Table;
   end record with Alignment => 8;
   for Raw_Block use record
      Head              at 0                        range 0 .. Header_Bytes * 8 - 1;
      Framebuffer       at Framebuffer_Offset       range 0 .. Framebuffer_Bytes * 8 - 1;
      RSDP              at RSDP_Offset              range 0 .. Max_RSDP_Bytes * 8 - 1;
      Trust_Anchor      at Trust_Anchor_Offset      range 0 .. Trust_Anchor_Bytes * 8 - 1;
      Next_Trust_Anchor at Next_Trust_Anchor_Offset range 0 .. Trust_Anchor_Bytes * 8 - 1;
      Regions           at Regions_Offset           range 0 .. Region_Table_Bytes * 8 - 1;
      Modules           at Modules_Offset           range 0 .. Module_Table_Bytes * 8 - 1;
   end record;
   for Raw_Block'Size use Raw_Block_Bytes * 8;

   --  Map a UEFI EFI_MEMORY_TYPE code to a wire memory region kind.
   --  Loader/BootServices regions become Usable after ExitBootServices.
   function UEFI_To_Region_Kind (UEFI_Type : Unsigned_32) return Unsigned_32 is
     (case UEFI_Type is
        when 1 | 2 | 3 | 4 | 7 => Wire_Kind_Usable,
        when 9                 => Wire_Kind_ACPI_Reclaim,
        when 10                => Wire_Kind_ACPI_NVS,
        when 8                 => Wire_Kind_Defective,
        when others            => Wire_Kind_Reserved);

   --  Builder operations (used by cubit-boot)
   procedure Initialize (Block : out Raw_Block);

   procedure Add_Region
     (Block  : in out Raw_Block;
      Base   : Unsigned_64;
      Length : Unsigned_64;
      Kind   : Unsigned_32;
      OK     : out Boolean)
   with Pre  => Block.Head.Region_Count <= Unsigned_32 (Max_Regions),
        Post => Block.Head.Region_Count <= Unsigned_32 (Max_Regions);

   procedure Add_Module
     (Block : in out Raw_Block;
      First : Unsigned_64;
      Limit : Unsigned_64;
      Name  : String;
      OK    : out Boolean)
   with Pre  => Block.Head.Module_Count <= Unsigned_32 (Max_Modules),
        Post => Block.Head.Module_Count <= Unsigned_32 (Max_Modules);

   procedure Set_Framebuffer
     (Block          : in out Raw_Block;
      Base           : Unsigned_64;
      Pitch          : Unsigned_32;
      Width          : Unsigned_32;
      Height         : Unsigned_32;
      Depth          : Unsigned_8 := 32;
      Red_Position   : Unsigned_8 := 16;
      Red_Size       : Unsigned_8 := 8;
      Green_Position : Unsigned_8 := 8;
      Green_Size     : Unsigned_8 := 8;
      Blue_Position  : Unsigned_8 := 0;
      Blue_Size      : Unsigned_8 := 8);

   procedure Set_ACPI_RSDP
     (Block : in out Raw_Block;
      RSDP  : RSDP_Info;
      OK    : out Boolean);

   procedure Set_Trust_Anchor
     (Block           : in out Raw_Block;
      Anchor          : Trust_Anchor_Record;
      Embedded        : Boolean;
      Manifest_Signed : Boolean;
      OK              : out Boolean);

   procedure Set_Next_Trust_Anchor
     (Block  : in out Raw_Block;
      Anchor : Trust_Anchor_Record;
      OK     : out Boolean);

   procedure Finalize
     (Block                 : in out Raw_Block;
      Boot_Generation       : Unsigned_32 := 0;
      Secure_Boot_On        : Boolean := False;
      Min_Security_Version  : Unsigned_32 := 0;
      PreBoot_DMA_Protected : Boolean := False;
      OK                    : out Boolean)
   with Post => (if OK then
                   Block.Head.Magic = Boot_Magic
                   and then Block.Head.Version = ABI_Version
                   and then Block.Head.Total_Size = Unsigned_32 (Raw_Block_Bytes)
                   and then Block.Head.Region_Count in 1 .. Unsigned_32 (Max_Regions)
                   and then Block.Head.Module_Count <= Unsigned_32 (Max_Modules));

   --  Kernel admission & validation (replaces Multiboot_Entry + Multiboot2_Info)
   type Admission_Status is
     (Success,
      Wrong_Magic,
      Invalid_Address,
      Unsupported_Version,
      Bad_Size,
      Bad_Flags,
      Empty_Map,
      Too_Many_Regions,
      Invalid_Region,
      Too_Many_Modules,
      Invalid_Module,
      Invalid_RSDP,
      Invalid_Trust_Anchor,
      Capacity_Exceeded);

   procedure Admit_Address
     (Magic  : Unsigned_64;
      Base   : Unsigned_64;
      Limit  : Unsigned_64;
      Result : out Admission_Status)
   with Post =>
     (if Result = Success then
        Magic = Boot_Magic
        and then Base > 0
        and then Base mod 8 = 0
        and then Base < Limit
        and then Unsigned_64 (Raw_Block_Bytes) <= Limit - Base);

   procedure Validate
     (Raw             : Raw_Block;
      Maximum_Address : Unsigned_64;
      Map             : out Entries;
      Count           : out Natural;
      Result          : out Admission_Status)
   with Post =>
     Count <= Map'Length
     and then (if Result /= Success then Count = 0
               else Count > 0
                    and then Raw.Head.Magic = Boot_Magic
                    and then Raw.Head.Version = ABI_Version
                    and then Raw.Head.Total_Size = Unsigned_32 (Raw_Block_Bytes)
                    and then Raw.Head.Region_Count in 1 .. Unsigned_32 (Max_Regions)
                    and then Raw.Head.Module_Count <= Unsigned_32 (Max_Modules)
                    and then (for all I in Map'First .. Map'First + (Count - 1) =>
                                Valid (Map (I), Maximum_Address)));

end CuBit_Boot_Info;
