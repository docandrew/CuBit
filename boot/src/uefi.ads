------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  Minimal UEFI 2.10 protocol bindings over the efi_crt0 bridge.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit_Boot_Info;
with Boot_Policy;

package UEFI is

   subtype EFI_Status is Unsigned_64;
   subtype EFI_Handle is System.Address;

   EFI_Success          : constant EFI_Status := 0;
   EFI_Buffer_Too_Small : constant EFI_Status := 16#8000_0000_0000_0005#;

   type GUID_Bytes is array (0 .. 7) of Unsigned_8 with Convention => C;

   type EFI_GUID is record
      Data1 : Unsigned_32;
      Data2 : Unsigned_16;
      Data3 : Unsigned_16;
      Data4 : GUID_Bytes;
   end record with Convention => C, Size => 128;

   --  GOP summary returned by Query_GOP / Select_GOP_Mode
   type GOP_Info is record
      Present           : Boolean     := False;
      Mode_Index        : Unsigned_32 := 0;
      Max_Mode          : Unsigned_32 := 0;
      Width             : Unsigned_32 := 0;
      Height            : Unsigned_32 := 0;
      Pixels_Per_Scan   : Unsigned_32 := 0;
      Pixel_Format      : Unsigned_32 := 0;
      Framebuffer_Base  : Unsigned_64 := 0;
      Framebuffer_Size  : Unsigned_64 := 0;
   end record;

   --  Memory map summary returned by Query_Memory_Map
   type Memory_Summary is record
      OK               : Boolean     := False;
      Descriptor_Count : Unsigned_64 := 0;
      Descriptor_Size  : Unsigned_64 := 0;
      Usable_Pages     : Unsigned_64 := 0;
      Usable_MiB       : Unsigned_64 := 0;
   end record;

   procedure Initialize (Image : EFI_Handle; Sys_Table : System.Address);

   procedure Put (Text : String);
   procedure Put_Line (Text : String);
   procedure Put_U64 (Value : Unsigned_64);
   procedure Put_Hex64 (Value : Unsigned_64);

   --  When Muted = True (GOP graphics active), suppress UEFI ConOut drawing so
   --  firmware text does not clobber our GOP backdrop while keeping COM1 serial logs.
   procedure Set_Console_Muted (Muted : Boolean);

   procedure Disable_Watchdog;

   procedure Query_GOP (Info : out GOP_Info);

   --  Ensure an active BGRX_8888 (format 1) linear framebuffer mode if available.
   procedure Select_GOP_Mode (Info : out GOP_Info);

   --  Switch GOP to an exact BGRX_8888 resolution (Target_Width x Target_Height)
   --  when advertised by firmware; keeps the current mode if absent.
   procedure Set_GOP_Mode
     (Target_Width  : Unsigned_32;
      Target_Height : Unsigned_32;
      Info          : in out GOP_Info);

   procedure Query_Memory_Map (Summary : out Memory_Summary);

   --  Scan EFI_SYSTEM_TABLE.ConfigurationTable for ACPI 2.0 (preferred) or 1.0 RSDP.
   procedure Find_ACPI_RSDP (RSDP : out CuBit_Boot_Info.RSDP_Info);

   --  ACPI Boot Graphics Resource Table (BGRT) describing the OEM POST logo
   --  already displayed on the GOP framebuffer for flicker-free seamless boot.
   type BGRT_Info is record
      Present       : Boolean     := False;
      Displayed     : Boolean     := False;
      Image_Address : Unsigned_64 := 0;
      Offset_X      : Unsigned_32 := 0;
      Offset_Y      : Unsigned_32 := 0;
   end record;

   procedure Query_BGRT
     (RSDP : CuBit_Boot_Info.RSDP_Info;
      Info : out BGRT_Info);

   --  ACPI Serial Port Console Redirection (SPCR) PL011 / SBSA UART discovery.
   procedure Query_SPCR_PL011
     (RSDP      : CuBit_Boot_Info.RSDP_Info;
      Phys_Base : out Unsigned_64;
      Found     : out Boolean);

   --  BOOT-001.12 Part 2: Discover Intel VT-d DRHD remapping units from ACPI
   --  DMAR via SPARK-proved Boot_Policy.Extract_PreBoot_DRHDs, check whether
   --  firmware exposes EDKII_IOMMU_PROTOCOL, and engage pre-boot deny-all VT-d
   --  translation immediately after ExitBootServices so zero DMA window exists
   --  before the kernel's DMA_Remapping.Setup takes over.
   procedure Discover_DMAR
     (RSDP         : CuBit_Boot_Info.RSDP_Info;
      Plan         : out Boot_Policy.PreBoot_DRHD_Plan;
      FW_IOMMU_Up  : out Boolean);

   procedure Engage_PreBoot_VTD
     (Plan            : Boot_Policy.PreBoot_DRHD_Plan;
      Deny_Root_Page  : Unsigned_64;
      IGD_Root_Page   : Unsigned_64;
      IGD_Bus0_Page   : Unsigned_64;
      Protected_Units : out Natural);

   --  Allocate page-aligned EfiLoaderData RAM strictly below Max_Addr.
   procedure Allocate_Low_Pages
     (Pages    : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean);

   --  Allocate page-aligned EfiLoaderData RAM within [Min_Addr, Max_Addr].
   --  Tries AllocateMaxAddress first and falls back to scanning GetMemoryMap
   --  for an EfiConventionalMemory run in range (using AllocateAddress).
   procedure Allocate_Range_Pages
     (Pages    : Unsigned_64;
      Min_Addr : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean);

   --  Allocate page-aligned executable EfiLoaderCode RAM strictly below Max_Addr.
   procedure Allocate_Low_Code_Pages
     (Pages    : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean);

   --  Allocate page-aligned executable EfiLoaderCode RAM within [Min_Addr, Max_Addr].
   procedure Allocate_Range_Code_Pages
     (Pages    : Unsigned_64;
      Min_Addr : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean);

   --  Copy the most recent UEFI allocation / ESP file error detail into Buf.
   procedure Get_Last_Error
     (Buf : out String;
      Len : out Natural);

   --  Allocate page-aligned EfiReservedMemoryType RAM strictly below Max_Addr
   --  (retained across ExitBootServices so pre-boot VT-d root/context tables
   --  are never overwritten before kernel DMA_Remapping.Setup takes over).
   procedure Allocate_Low_Reserved_Pages
     (Pages    : Unsigned_64;
      Max_Addr : Unsigned_64;
      Addr     : out Unsigned_64;
      OK       : out Boolean);

   --  Release pages previously allocated via Allocate_Low_Pages*.
   procedure Free_Pages (Addr : Unsigned_64; Pages : Unsigned_64);

   --  Secure Boot / Setup Mode status read from UEFI global NVRAM variables
   type Secure_Boot_Info is record
      Secure_Boot_Known : Boolean := False;
      Secure_Boot_On    : Boolean := False;
      Setup_Mode_Known  : Boolean := False;
      Setup_Mode_On     : Boolean := False;
   end record;

   type Input_Key is record
      Scan_Code    : Unsigned_16 := 0;
      Unicode_Char : Unsigned_16 := 0;
   end record with Convention => C, Size => 32;

   procedure Query_Secure_Boot (Info : out Secure_Boot_Info);

   --  Enroll a signed EFI_VARIABLE_AUTHENTICATION_2 bundle (DB.AUT, KEK.AUT,
   --  PK.AUT, or DBX.AUT) via RuntimeServices->SetVariable. Set Append => True
   --  for incremental User-Mode dbx updates (EFI_VARIABLE_APPEND_WRITE).
   procedure Enroll_Secure_Boot_Variable
     (Name        : String;
      Is_Image_DB : Boolean;
      Data_Addr   : Unsigned_64;
      Data_Len    : Unsigned_64;
      OK          : out Boolean;
      Append      : Boolean := False);

   --  BOOT-001.9: Read/write monotonic minimum Security Version Number (SVN)
   --  stored in a Boot-Services-Only Non-Volatile UEFI variable (NV|BS, NO RT)
   --  so post-ExitBootServices OS/kernel code cannot lower or delete it.
   procedure Read_Min_SVN
     (Min_SVN : out Unsigned_32;
      Found   : out Boolean);

   procedure Write_Min_SVN
     (Min_SVN : Unsigned_32;
      OK      : out Boolean);

   --  Non-blocking UEFI ConIn->ReadKeyStroke and BootServices->Stall.
   procedure Read_Key (Key : out Input_Key; Got_Key : out Boolean);
   procedure Stall_Ms (Milliseconds : Unsigned_64);

   --  Check whether a file exists on the boot ESP without reading it whole.
   function ESP_File_Exists (Path : String) return Boolean;

   --  Delete a file from the boot ESP (used for one-shot markers like BOOT_FW_UI).
   procedure Delete_ESP_File (Path : String; OK : out Boolean);

   --  Arm UEFI 2.10 OsIndications bit 0 (EFI_OS_INDICATIONS_BOOT_TO_FW_UI)
   --  if the firmware advertises support in OsIndicationsSupported.
   procedure Request_Boot_To_FW_UI
     (Supported : out Boolean;
      OK        : out Boolean);

   --  Measure Data_Addr (Data_Len bytes) into TPM2 PCR via EFI_TCG2_PROTOCOL
   --  if a TPM 2.0 device is present. Returns Present=False cleanly if absent.
   procedure Measure_TPM2_PCR
     (PCR         : Unsigned_32;
      Data_Addr   : Unsigned_64;
      Data_Len    : Unsigned_64;
      Description : String;
      Present     : out Boolean;
      OK          : out Boolean);

   --  Read a small ASCII file (e.g. "\EFI\CUBIT\BOOT.CCL") from the boot ESP.
   procedure Read_ESP_File
     (Path   : String;
      Buffer : out String;
      Length : out Natural;
      OK     : out Boolean);

   --  Overwrite/create a small ASCII file (e.g. "\EFI\CUBIT\STATE.CCL") on ESP.
   procedure Write_ESP_File
     (Path : String;
      Data : String;
      OK   : out Boolean);

   type Progress_Callback is access procedure;

   --  Read an arbitrarily large file (kernel / initrd) from the boot ESP into
   --  newly allocated page-aligned RAM strictly below Max_Addr (and >= Min_Addr).
   procedure Read_ESP_File_Allocated
     (Path     : String;
      Min_Addr : Unsigned_64;
      Max_Addr : Unsigned_64;
      Max_Size : Unsigned_64;
      Addr     : out Unsigned_64;
      Size     : out Unsigned_64;
      OK       : out Boolean;
      On_Chunk : Progress_Callback := null);

   --  Execute the UEFI GetMemoryMap + ExitBootServices retry loop, then
   --  populate the coalesced CuBit_Boot_Info memory region table. After this
   --  succeeds, NO UEFI Boot Services may be called.
   procedure Exit_Boot_Services_And_Capture
     (Block : in out CuBit_Boot_Info.Raw_Block;
      OK    : out Boolean);

   procedure Warm_Reboot;
   procedure Shutdown;

end UEFI;
