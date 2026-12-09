------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  SPARK-proved Multiboot2 information block builder matching CuBit kernel's
--  Multiboot2_Info.Parse contract (Tags 3, 6, 8, 14/15, and 0).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Multiboot2_Builder with SPARK_Mode, Pure is

   Loader_Magic     : constant Unsigned_32 := 16#36D76289#;
   Max_Output_Bytes : constant := 65536;
   Max_Map_Entries  : constant := 256;
   Max_RSDP_Bytes   : constant := 64;
   Max_Module_Name  : constant := 64;

   subtype Byte is Unsigned_8;
   type Byte_Array is array (Natural range <>) of Byte;

   --  Multiboot2 memory map entry kinds (matching Multiboot2_Info.Decode)
   Kind_Usable       : constant Unsigned_32 := 1;
   Kind_Reserved     : constant Unsigned_32 := 2;
   Kind_ACPI_Reclaim : constant Unsigned_32 := 3;
   Kind_ACPI_NVS     : constant Unsigned_32 := 4;
   Kind_Defective    : constant Unsigned_32 := 5;

   type Memory_Region is record
      Base   : Unsigned_64 := 0;
      Length : Unsigned_64 := 0;
      Kind   : Unsigned_32 := Kind_Reserved;
   end record;

   subtype Region_Index is Positive range 1 .. Max_Map_Entries;
   subtype Region_Count is Natural range 0 .. Max_Map_Entries;
   type Region_Array is array (Region_Index) of Memory_Region;

   type Framebuffer_Info is record
      Kind           : Unsigned_8  := 1; --  1 = direct RGB, 2 = EGA text fallback (headless)
      Base           : Unsigned_64 := 0;
      Pitch          : Unsigned_32 := 0;
      Width          : Unsigned_32 := 0;
      Height         : Unsigned_32 := 0;
      Depth          : Unsigned_8  := 32;
      Red_Position   : Unsigned_8  := 16;
      Red_Size       : Unsigned_8  := 8;
      Green_Position : Unsigned_8  := 8;
      Green_Size     : Unsigned_8  := 8;
      Blue_Position  : Unsigned_8  := 0;
      Blue_Size      : Unsigned_8  := 8;
   end record;

   subtype RSDP_Length is Natural range 0 .. Max_RSDP_Bytes;
   type RSDP_Info is record
      Present  : Boolean     := False;
      Is_V2    : Boolean     := False;
      Length   : RSDP_Length := 0;
      Data     : Byte_Array (0 .. Max_RSDP_Bytes - 1) := [others => 0];
   end record;

   subtype Name_Length is Natural range 0 .. Max_Module_Name;
   type Module_Info is record
      Present  : Boolean     := False;
      First    : Unsigned_32 := 0;
      Limit    : Unsigned_32 := 0;
      Name_Len : Name_Length := 0;
      Name     : String (1 .. Max_Module_Name) := [others => ' '];
   end record;

   --  Map a UEFI EFI_MEMORY_TYPE code to a Multiboot2 memory map kind.
   --  Loader/BootServices regions become Usable (1) after ExitBootServices.
   function UEFI_To_MB2_Kind (UEFI_Type : Unsigned_32) return Unsigned_32 is
     (case UEFI_Type is
        when 1 | 2 | 3 | 4 | 7 => Kind_Usable,
        when 9                 => Kind_ACPI_Reclaim,
        when 10                => Kind_ACPI_NVS,
        when 8                 => Kind_Defective,
        when others            => Kind_Reserved);

   --  Append or coalesce a region into Regions (1 .. Count).
   procedure Add_Region
     (Regions : in out Region_Array;
      Count   : in out Region_Count;
      Base    : Unsigned_64;
      Length  : Unsigned_64;
      Kind    : Unsigned_32;
      OK      : out Boolean);

   --  Build the complete 8-byte-aligned Multiboot2 info block into Output.
   procedure Build
     (Regions    : Region_Array;
      Count      : Region_Count;
      FB         : Framebuffer_Info;
      RSDP       : RSDP_Info;
      Module     : Module_Info;
      Output     : out Byte_Array;
      Out_Length : out Natural;
      OK         : out Boolean)
   with Pre  => Output'First = 0 and then Output'Length <= Max_Output_Bytes,
        Post => Out_Length <= Output'Length
                and then (if not OK then Out_Length = 0
                          else Out_Length >= 16 and then Out_Length mod 8 = 0);

end Multiboot2_Builder;
