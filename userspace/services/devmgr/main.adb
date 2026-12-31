------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Userspace Device Manager
--
--  Responsible for PCI scanning, service spawning, capability granting,
--  and startup ordering. Replaces the kernel-side policy in modules.adb.
------------------------------------------------------------------------------
pragma Ada_2022;
with ACPI_CMOS_Handover_Protocol;
with CuBit.Barriers;
with CuBit.Filesystems.Access_Control;
with CuBit.Waits;
with Devmgr_Children;
with Devmgr_PCI_Broker;
with ACPI_PCI_Window_Exchange; use type ACPI_PCI_Window_Exchange.Disposition;
with CuBit.Child_Exits;
with Interfaces; use Interfaces;
with CuBit.Log_Protocol;
with CuBit.Secrets_Protocol;
with CuBit.Handles;
with CuBit.Input;
with CuBit.Input_Rings;
with CuBit.Channel_Contracts;
with CuBit.Channel_Protocol;
with CuBit.Channels;
with CuBit.Process_Events;
with CuBit.Handles.Boot_Roots;
with CuBit.Handles.Control;
with CuBit.Handles.Devices;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Service_Replacement;
with Memory_Object_ABI;
with Service_Handoff_ABI;
with Root_Handoff_ABI;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA384;
with CuBit.Memory_Loans;
with CuBit.Owned_Reservations;
with System_Publications;
with CuBit.Service_Exchange;
with CuBit.ACPI_Window_Exchange;
with CuBit.ACPI_Memory_Classes;
with Devmgr_Port_Claims;
with Devmgr_Memory_Claims;
with Devmgr_Data_Windows;
with Devmgr_Growable;
with Devmgr_Heap;
with Devmgr_ACPI_Windows;
with Devmgr_Phase_Declarations;
with CuBit.Firmware_Data_Exchange;
with CuBit.Platform_Pool_Exchange;
with CuBit.GPIO_Bootstrap_Exchange;
with CuBit.Consumer_Initialization_Exchange;
with CuBit.HID_Offer_Exchange;
with CuBit.ACPI_Devices;
with Notification_ABI;
with ACPI_Host_Bridge_Snapshot;
with HID_Offer_Payload;
with Devmgr_HID_Offers;
with CuBit.Child_Specs;
with CuBit.Child_Starts;
with GPIO_Admin_Wire;
with GPIO_Control_Wire;
with GPIO_Bootstrap_Payload;
with Platform_Quirks.GPIO_Bootstrap_Admission;
with CuBit.Handles.Platform_Pools;
with Devmgr_Platform_Pool;
with Platform_Identity;
with Platform_Quirks;
with Platform_Quirks.Sideband;
with Platform_Quirks.Intel_P2SB;
with Platform_Quirks.Intel_GPIO_Communities;
with Platform_Pool_ABI;
with Capability_ABI;
with CuBit.Firmware_Snapshot;
with CuBit.Firmware_Snapshot.Whole_Tables;
with Firmware_Tables;
with Firmware_Tables.MCFG;
with CuBit.ACPI_SCI_Route;
with CuBit.Handles.Lines;
with Interrupt_Line_ABI;
with Ada.Unchecked_Deallocation;
with CuBit.Disk_Install;
with CuBit.Block_Devices;
with CuBit.Startup_Tables;
with Devmgr_Authority;
with Devmgr_Launches;
with Fs_Attachments;
with Devmgr_USB_Disks;
with CuBit.Disk_Presence;
with CuBit.Block_Unit_Badges;
with Native_GPU_Probe_Protocol;
with Boot_RTC;
with CCL.Configurations;
with CCL.Declarations;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Messages; use CuBit.Messages;
with PCI_Power_Control;
with PCI_BAR_Placement;
with PCI_BAR_Assignment;
with Devmgr_Host_Windows;
with Devmgr_Host_Bridge_Consumer;
with DMA_Allocation_ABI;
with CuBit.Launch_Configurations;
with CuBit.System_Facts;
with Launch_Configuration;
with CuBit.Network_Authority;
with CuBit.Devices;
with CuBit.Virtio_Net_Control;
with CuBit.Virtio_Input_Control;
with CuBit.Virtio_9P_Control;
with CuBit.Virtio_Serial_Control;
with CuBit.Virtio_Serial_Protocol;
with CuBit.NVMe_Control;
with CuBit.Device_Interrupts;
with Device_Vector_ABI;
with CCL.Resource_Sections;
with Driver_Manifests;
with Devmgr_Bindings;
with Devmgr_Graphics_Report;
with CuBit.Process_IDs;
with CuBit.Graphics_Report;
with Devmgr_Windows;
with CCL.Device_Sections;
with CCL.Device_Index;
with CuBit.Driver_Readiness;
with Intel_GPU_ADLN_Devices;
with PCI_Message_Interrupts;
with PCI_Message_Functions;
with PCI_Capabilities;
with PCI_BAR_Extents;
with CuBit.Filesystems;
with CuBit.File_Access;
with Cpio;
with Deferred_Warnings;
with Driver_Log_Issuances;
with CuBit.Console_Route;
with CuBit.Late_Introduction;
with Source_Notices;
with CuBit.Log_Sources;
with XHCI_DMA_Layout;
with Contiguous_Memory;
with XHCI_Capabilities;
with XHCI_Legacy;
with XHCI_Bring_Up_Report;
with XHCI_Controller_Identity;
with Domain_Identities;
with USB_CCID_Protocol;
with CuBit.TPM_Protocol;
with USB_Music_Protocol;
with CuBit.USB_Video_Protocol;
with USB_HID_Raw_Protocol;
with CuBit.USB_BT_Protocol;
with Intel_GPU_Probe;
with Intel_GPU_Display_Pages;
with Intel_GPU_Pipe_Pages;
with Intel_GPU_Modeset_Pages;
with Intel_GPU_PHY_Pages;
with Intel_GPU_Resources;
with Intel_GPU_Reset_Pages;
with Intel_GPU_Display_Claim;
with Intel_GPU_Boot;
with Radeon_GPU_Boot;
with Intel_GPU_PCI_Power;
with Intel_GPU_ADS_Backing;
with Intel_GPU_Buffer_Backing;
with Intel_GPU_Extent_Allocator;
with Intel_GPU_Metadata_Platform;
with Intel_GPU_Metadata_Release;
with Intel_GPU_Record_Growth;
with Intel_GPU_Record_Growth.Releasing;
with Intel_GPU_Extent_Growth;
with Intel_GPU_Allocation_Growth;
with Intel_GPU_Physical_Extents;
with Intel_GPU_Extent_Directory;
with Intel_GPU_Buffer_Reply;
with Intel_GPU_PCI_Interrupts;
with Intel_GPU_MSI_Enable;
with Intel_GPU_PCI_IRQ_Disable;
with Intel_GPU_GGTT_Access;
with Intel_GPU_Broker_Request;
with Intel_Render_Admission;
with Intel_Render_Broker;
with CuBit.Handles.Notifications;
with CuBit.Control_Events;
with CuBit.System_Stops;
with Devmgr_Driver_Stops;
with CuBit.Monotonic;
with CuBit.Foundation;
with CuBit.Foundation.Authority_Policy;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;

procedure main is
   use ASCII;
   package Fnd renames CuBit.Foundation;
   package FAP renames CuBit.Foundation.Authority_Policy;
   package FRT renames CuBit.Foundation.Runtime;
   use type Fnd.Milliseconds;
   use type Fnd.Authority_Badge;

   --  IPC labels (must match kernel/src/ipc_labels.ads)
   REPLY_OK  : constant Unsigned_32 := 16#F000#;
   REPLY_ERR : constant Unsigned_32 := 16#F001#;

   --  Compile-time guarantee: every devmgr System-only USB/TPM discovery
   --  opcode MUST be pairwise distinct (prevents silent dispatch collisions).
   pragma Compile_Time_Error
     (USB_CCID_Protocol.Op_Devmgr_Get_CCID = USB_Music_Protocol.Op_Devmgr_Get_USB_Music
      or else USB_CCID_Protocol.Op_Devmgr_Get_CCID = CuBit.USB_BT_Protocol.Op_Devmgr_Get_USB_BT
      or else USB_CCID_Protocol.Op_Devmgr_Get_CCID = USB_HID_Raw_Protocol.Op_Devmgr_Get_USB_HID_Power
      or else USB_CCID_Protocol.Op_Devmgr_Get_CCID = CuBit.USB_Video_Protocol.Op_Devmgr_Get_USB_Video
      or else USB_CCID_Protocol.Op_Devmgr_Get_CCID = CuBit.TPM_Protocol.Op_Devmgr_Get_TPM_MMIO
      or else USB_Music_Protocol.Op_Devmgr_Get_USB_Music = CuBit.USB_BT_Protocol.Op_Devmgr_Get_USB_BT
      or else USB_Music_Protocol.Op_Devmgr_Get_USB_Music = USB_HID_Raw_Protocol.Op_Devmgr_Get_USB_HID_Power
      or else USB_Music_Protocol.Op_Devmgr_Get_USB_Music = CuBit.USB_Video_Protocol.Op_Devmgr_Get_USB_Video
      or else USB_Music_Protocol.Op_Devmgr_Get_USB_Music = CuBit.TPM_Protocol.Op_Devmgr_Get_TPM_MMIO
      or else CuBit.USB_BT_Protocol.Op_Devmgr_Get_USB_BT = USB_HID_Raw_Protocol.Op_Devmgr_Get_USB_HID_Power
      or else CuBit.USB_BT_Protocol.Op_Devmgr_Get_USB_BT = CuBit.USB_Video_Protocol.Op_Devmgr_Get_USB_Video
      or else CuBit.USB_BT_Protocol.Op_Devmgr_Get_USB_BT = CuBit.TPM_Protocol.Op_Devmgr_Get_TPM_MMIO
      or else USB_HID_Raw_Protocol.Op_Devmgr_Get_USB_HID_Power = CuBit.USB_Video_Protocol.Op_Devmgr_Get_USB_Video
      or else USB_HID_Raw_Protocol.Op_Devmgr_Get_USB_HID_Power = CuBit.TPM_Protocol.Op_Devmgr_Get_TPM_MMIO
      or else CuBit.USB_Video_Protocol.Op_Devmgr_Get_USB_Video = CuBit.TPM_Protocol.Op_Devmgr_Get_TPM_MMIO,
      "devmgr discovery opcodes must be pairwise distinct");

   --  Sysinfo / driver ID constants
   DRIVER_NETSTACK : constant Unsigned_64 := 3;
   DRIVER_PROCMGR  : constant Unsigned_64 := 4;
   DRIVER_FS       : constant Unsigned_64 := 6;
   DRIVER_DEVMGR   : constant Unsigned_64 := 7;
   DRIVER_MIXER    : constant Unsigned_64 := 9;
   DRIVER_CONFIG   : constant Unsigned_64 := 11;
   DRIVER_NETMGR   : constant Unsigned_64 := 12;
   DRIVER_DESKTOP  : constant Unsigned_64 := 15;
   DRIVER_GPU      : constant Unsigned_64 := 17;
   DRIVER_WIFI     : constant Unsigned_64 := 33;

   --  Address where kernel mapped the initrd into our space; we map it at
   --  the same address into the filesystem and the RAM block driver.
   INITRD_BASE : constant Unsigned_64 := Launch_Configuration.Boot_Image_Address;

   package LC renames Launch_Configuration;
   --  The boot framebuffer's physical pages (the kernel's launch
   --  configuration for devmgr), passed on to procmgr.
   bootFramebuffer : LC.Physical_Span;

   --  DMA virtual base for drivers
   DMA_VIRT_BASE : constant Unsigned_64 := 16#0000_7000_0000_0000#;

   --  A legacy PCI interrupt line's vector (the IOAPIC routes line N to
   --  LEGACY_VECTOR_BASE + N).
   LEGACY_VECTOR_BASE : constant Unsigned_64 := 32;
   --  Legacy lines with a fixed vector (LEGACY_VECTOR_BASE + line).
   ISA_LINES          : constant Unsigned_8 := 16;

   --  PCI config I/O ports
   PCI_CONFIG_ADDR : constant Unsigned_16 := 16#0CF8#;
   PCI_CONFIG_DATA : constant Unsigned_16 := 16#0CFC#;

   --  PCI base classes and class codes (base class << 8 | subclass).
   CLASS_BASE_STORAGE    : constant Unsigned_8 := 16#01#;
   CLASS_BASE_NETWORK    : constant Unsigned_8 := 16#02#;
   CLASS_BASE_DISPLAY    : constant Unsigned_8 := 16#03#;
   CLASS_BASE_MULTIMEDIA : constant Unsigned_8 := 16#04#;
   CLASS_BASE_SERIAL_BUS : constant Unsigned_8 := 16#0C#;
   CLASS_STORAGE_IDE   : constant Unsigned_16 := 16#0101#;
   CLASS_MULTIMEDIA_HDA : constant Unsigned_16 := 16#0403#;
   CLASS_DISPLAY_VGA    : constant Unsigned_16 := 16#0300#;
   CLASS_SERIAL_USB     : constant Unsigned_16 := 16#0C03#;

   --  PCI config space offsets
   PCI_VENDOR_ID       : constant Unsigned_8 := 0;
   PCI_DEVICE_ID       : constant Unsigned_8 := 2;
   PCI_COMMAND         : constant Unsigned_8 := 4;
   PCI_STATUS          : constant Unsigned_8 := 6;
   PCI_REVISION_ID     : constant Unsigned_8 := 8;
   PCI_PROG_IF         : constant Unsigned_8 := 9;
   PCI_CLASS_DEVICE    : constant Unsigned_8 := 10;
   PCI_HEADER_TYPE     : constant Unsigned_8 := 14;
   PCI_BASEADDR_0      : constant Unsigned_8 := 16;
   PCI_BASEADDR_1      : constant Unsigned_8 := 20;
   PCI_CAP_PTR         : constant Unsigned_8 := 52;
   PCI_INTERRUPT_LINE  : constant Unsigned_8 := 60;
   PCI_HEADER_MULTIFUNCTION : constant Unsigned_8 := 16#80#;
   PCI_PROG_IF_XHCI         : constant Unsigned_8 := 16#30#;
   --  Command register bit 2: the function may issue memory requests (DMA
   --  and MSI writes). Off until a driver is bound (IOMMU-001).
   PCI_COMMAND_BUS_MASTER   : constant Unsigned_16 := 16#0004#;

   --  VirtIO modern PCI capability types
   PCI_CAP_ID_VENDOR_SPECIFIC : constant Unsigned_8 := 9;
   VIRTIO_PCI_CAP_COMMON_CFG        : constant Unsigned_8 := 1;
   VIRTIO_PCI_CAP_NOTIFY_CFG        : constant Unsigned_8 := 2;
   VIRTIO_PCI_CAP_ISR_CFG           : constant Unsigned_8 := 3;
   VIRTIO_PCI_CAP_DEVICE_CFG        : constant Unsigned_8 := 4;
   VIRTIO_PCI_CAP_SHARED_MEMORY_CFG : constant Unsigned_8 := 8;

   --  devmgr's authority (CAP-002): the roots the kernel placed in its
   --  table, reported in its launch configuration. Every capability it
   --  hands out is a narrowed copy of one of them or of a SPAWN result.
   package H renames CuBit.Handles;
   package HC renames CuBit.Handles.Control;
   package STP renames CuBit.System_Stops;
   package IPC renames CuBit.Handles.IPC;
   package DL renames Devmgr_Launches;
   package DLI renames Driver_Log_Issuances;
   package ST renames CuBit.Startup_Tables;
   use type IPC.Reply_Outcome;
   use type DL.Child;
   use type CuBit.Devices.Device_Kind;
   --  Set first thing in the body (Devmgr_Authority.Initialize).
   Root : CuBit.Handles.Boot_Roots.Roots;

   --  DMA memory for one PCI function (IOMMU-001): the kernel maps it into
   --  that function's IOMMU domain only and binds the domain to the driver
   --  (DMA_Allocation_ABI); devmgr's PCI configuration ports are the
   --  authority. Without an IOMMU the block is unconfined, as before.
   function allocDeviceDma
     (targetPID : Process_ID;
      order     : Unsigned_64;
      virtBase  : Unsigned_64;
      authority : CuBit.Handles.Process;
      bus, slot, func : Unsigned_8) return Unsigned_64 is
     (HC.Allocate_Device_DMA
        (targetPID, authority, order, virtBase, DMA_Allocation_ABI.Mode_Ordinary, 0,
         DMA_Allocation_ABI.Requester (bus, slot, func), Root.PCI_Ports));

   Read_Write_Grant : constant H.Rights := (Read | Write | Grant => True, others => False);

   --  Who holds which I/O ports: the kernel's and devmgr's own ranges,
   --  drivers' ranges (Give_Ports, given back when the driver exits) and
   --  the ACPI windows procmgr asked for (CuBit.ACPI_Window_Exchange). On
   --  the heap: as many as are held (LIM-001b). Set in the body.
   package Ledgers renames Devmgr_Authority.Ledgers;
   use type Ledgers.Port_Store.Growth_Status;
   Port_Claims : Ledgers.Port_Ledger;
   package CMOS_Wire renames ACPI_CMOS_Handover_Protocol;
   CMOS_History : Boot_RTC.Handover_History;
   CMOS_Claimed, CMOS_Offered, CMOS_Bootstrap_Open : Boolean := False;


   --  A ledger or record store that could not grow: named, with the
   --  demand and the capacity kept.
   procedure Warn_Capacity (What : String; Report : Ledgers.Capacity_Report);

   --  PCI device info (found during scanning)
   type PCIDeviceInfo is record
      found    : Boolean := False;
      bus      : Unsigned_8 := 0;
      slot     : Unsigned_8 := 0;
      func     : Unsigned_8 := 0;
   end record;

   function Same_Location
      (left, right : PCIDeviceInfo) return Boolean
   is
     (left.found and then right.found and then
      left.bus = right.bus and then left.slot = right.slot and then
      left.func = right.func);

   type BAR_Snapshot is record
      Base  : Unsigned_64 := 0;
      Size  : Unsigned_64 := 0;
      Flags : Unsigned_64 := 0;
   end record;
   type BAR_Snapshot_Array is array (0 .. 5) of BAR_Snapshot;

   type Inventory_Device is record
      location       : PCIDeviceInfo;
      vendorID       : Unsigned_16 := 0;
      deviceID       : Unsigned_16 := 0;
      classCode      : Unsigned_16 := 0;
      progIf         : Unsigned_8 := 0;
      revisionID     : Unsigned_8 := 0;
      headerType     : Unsigned_8 := 0;
      subVendorID    : Unsigned_16 := 0;
      subDeviceID    : Unsigned_16 := 0;
      commandReg     : Unsigned_16 := 0;
      statusReg      : Unsigned_16 := 0;
      irqLine        : Unsigned_8 := 0;
      irqPin         : Unsigned_8 := 0;
      bars           : BAR_Snapshot_Array := [others => (others => <>)];
      kind           : CuBit.Devices.Device_Kind := CuBit.Devices.Other_Device;
      --  Its MSI and MSI-X capabilities (the capability walk at scan time).
      interrupts     : PCI_Capabilities.Interrupt_Facts;
      --  ACPI platform MMIO devices (e.g. Raspberry Pi 5 RP1 PNP0D10 xHCI)
      --  that do not live behind PCI config space.
      isPlatformMMIO : Boolean := False;
      platformPhys   : Unsigned_64 := 0;
      platformSize   : Unsigned_64 := 0;
      dmaNonCoherent : Boolean := False;
   end record;
   subtype Inventory_Index is
     Positive range 1 .. CuBit.Devices.MAX_PCI_DEVICES;
   type Inventory_Array is array (Inventory_Index) of Inventory_Device;
   inventory : Inventory_Array := [others => (others => <>)];
   inventoryCount : Natural range 0 .. CuBit.Devices.MAX_PCI_DEVICES := 0;
   inventoryOverflow : Boolean := False;

   type USB_Inventory_Entry is record
      Used           : Boolean := False;
      Controller_Idx : Natural := 0;
      Slot           : Unsigned_8 := 0;
      W0, W1, W2     : Unsigned_64 := 0;
   end record;
   usbInventory : array (1 .. CuBit.Devices.MAX_USB_DEVICES) of USB_Inventory_Entry :=
     [others => (others => <>)];

   type XHCI_Diagnostic_Snapshot is record
      valid             : Boolean := False;
      decodedReports    : Unsigned_64 := 0;
      motionReports     : Unsigned_64 := 0;
      buttonTransitions : Unsigned_32 := 0;
      completionErrors  : Unsigned_32 := 0;
      lastReport        : Unsigned_32 := 0;
      lastLength        : Unsigned_8 := 0;
      lastCompletion    : Unsigned_8 := 0;
      interruptMode     : CuBit.Devices.Interrupt_Mode :=
        CuBit.Devices.Interrupt_Polling;
   end record;
   --  Each xHCI instance's last published statistics, by its device.
   xhciDiagnostics : array (Inventory_Index) of XHCI_Diagnostic_Snapshot;

   ataDev    : PCIDeviceInfo;
   gpuDev    : PCIDeviceInfo;
   inputDev  : PCIDeviceInfo;
   ninePDev  : PCIDeviceInfo;
   serialDev : PCIDeviceInfo;
   intelDev : PCIDeviceInfo;
   radeonDev : PCIDeviceInfo;
   Radeon_Child : DL.Child := DL.No_Child;
   Radeon_PID : Process_ID := No_Process;
   Radeon_Control : CuBit.Handles.Process := CuBit.Handles.No_Process;
   Radeon_Mailbox : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Radeon_Broker : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Radeon_MSI_Enabled : Boolean := False;
   type Radeon_Slab_Phys_Table is array (0 .. Radeon_GPU_Boot.Sysmem_Max_Slabs - 1) of Unsigned_64;
   Radeon_Slab_Phys : Radeon_Slab_Phys_Table := [others => 0];
   Intel_Inspection_PID : Process_ID := No_Process;
   --  intel-gpu's launch: devmgr's process control and untagged endpoint
   --  (Grant: admitted applications get copies badged with their session),
   --  and devmgr's own copy badged Intel_GPU_Boot.Broker_Tag, through which
   --  it submits configuration and admission requests.
   --  The badge on intel-gpu's endpoint to devmgr ("device-manager"): its
   --  runtime requests are recognized by it.
   Intel_Ready_Tag : constant Unsigned_64 := Intel_GPU_Boot.Configure_Label;
   Intel_Child   : DL.Child := DL.No_Child;
   Intel_Control : H.Process;
   Intel_Mailbox : H.Endpoint;
   Intel_Broker  : H.Endpoint;
   --  VirtIO-GPU Venus render-control broker state (active only when QEMU/host
   --  exposes VIRTIO_PCI_CAP_SHARED_MEMORY_CFG / hostmem and neither Intel nor
   --  Radeon GPU is active).
   Virtio_Ready_Tag             : constant Unsigned_64 := 16#5647#;
   Virtio_Broker_Tag            : constant Unsigned_64 := 16#5642#;
   Virtio_Venus_DMA_Query_Label : constant Unsigned_32 := 16#0B81#;
   Virtio_Venus_Enabled         : Boolean := False;
   virtioGpuPID                 : Process_ID := No_Process;
   Virtio_Mailbox               : H.Endpoint := H.No_Endpoint;
   Virtio_Broker                : H.Endpoint := H.No_Endpoint;
   Virtio_Venus_DMA_Phys        : Unsigned_64 := 0;
   Virtio_Venus_DMA_Bytes       : Unsigned_64 := 0;
   VIRTIO_VENUS_DMA_VIRT_BASE   : constant Unsigned_64 := 16#0000_7000_1000_0000#;
   package GP renames Native_GPU_Probe_Protocol;
   function Intel_Driver return H.Endpoint is
     (if Intel_Inspection_PID /= No_Process then Intel_Broker
      elsif Radeon_PID /= No_Process then Radeon_Broker
      elsif Virtio_Venus_Enabled then Virtio_Broker
      else H.No_Endpoint);
   function Intel_Driver_PID return Unsigned_64 is
     (To_Word
        (if Intel_Inspection_PID /= No_Process then Intel_Inspection_PID
         elsif Radeon_PID /= No_Process then Radeon_PID
         elsif Virtio_Venus_Enabled then virtioGpuPID
         else No_Process));
   function Intel_Render_Source return H.Endpoint is
     (if Intel_Inspection_PID /= No_Process then Intel_Mailbox
      elsif Radeon_PID /= No_Process then Radeon_Mailbox
      elsif Virtio_Venus_Enabled then Virtio_Mailbox
      else H.No_Endpoint);
   function Is_Render_Control_Driver (From : Process_ID; Tag : Unsigned_64) return Boolean is
     ((Intel_Inspection_PID /= No_Process and then From = Intel_Inspection_PID
       and then Tag = Intel_Ready_Tag)
      or else
      (Radeon_PID /= No_Process and then From = Radeon_PID
       and then Tag = Radeon_GPU_Boot.Ready_Tag)
      or else
      (Virtio_Venus_Enabled and then virtioGpuPID /= No_Process
       and then From = virtioGpuPID and then Tag = Virtio_Ready_Tag));
   package GPU_Launch is new Intel_Render_Broker
     (Intel_Driver, Intel_Driver_PID, Intel_Render_Source, 16#4750_1000#, 16#4750_1FFF#);
   GPU_Launches : GPU_Launch.Broker;
   --  IPC rev 2 inverted pull wakers and pending slots:
   --  devmgr never calls or submits to procmgr or intel-gpu.
   Procmgr_Action_Waker : CuBit.Handles.Notifications.Waker :=
     CuBit.Handles.Notifications.No_Waker;
   Pending_HID_Kind  : Unsigned_64 := 0;
   Pending_HID_Word1 : Unsigned_64 := 0;
   Pending_HID_Word2 : Unsigned_64 := 0;
   Pending_HID_Token : Unsigned_64 := 0;
   Pending_HID_Taken : Boolean := False;

   Intel_Control_Waker : CuBit.Handles.Notifications.Waker :=
     CuBit.Handles.Notifications.No_Waker;
   Intel_Control_Slot_Count : constant Protocol_Flags := 15;
   Intel_Control_Tokens : array (Protocol_Flags range 1 .. Intel_Control_Slot_Count) of Unsigned_64 :=
     [others => 0];
   Intel_Control_Cursor : Protocol_Flags := 1;

   procedure Ring_Procmgr_Actions is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if CuBit.Handles.Notifications.Valid (Procmgr_Action_Waker) then
         Ignore := CuBit.Handles.Notifications.Wake (Procmgr_Action_Waker);
      end if;
   end Ring_Procmgr_Actions;

   procedure Ring_Intel_Control is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if CuBit.Handles.Notifications.Valid (Intel_Control_Waker) then
         Ignore := CuBit.Handles.Notifications.Wake (Intel_Control_Waker);
      end if;
   end Ring_Intel_Control;
   GPU_Viewer_PID : Process_ID := No_Process;
   GPU_Viewer_Child : DL.Child := DL.No_Child;
   GPU_Viewer_Ready, GPU_Viewer_Desktop_Bound : Boolean := False;
   --  Static bring-up ownership: no general PCI changes after handoff. The
   --  one-shot IRQ-disable executor below has its own exact word allowlist.
   --  No runtime suspend/rebind is supported while this claim exists. Keep
   --  it frozen even if the child exits; recovery requires a device lifecycle.
   Intel_Config_Frozen : Boolean := False;
   Intel_Claim_Base : Unsigned_64 := 0;
   Intel_Claim_Identity : Unsigned_32 := 0;
   Intel_Forcewake_Granted : Boolean := False;
   Intel_Reset_Granted : array (Intel_GPU_Reset_Pages.Page_Index) of Boolean := [others => False];
   Intel_Reset_Authorized : Boolean := False;
   Intel_Display_Ownership : Intel_GPU_Display_Claim.Claim;
   Intel_Display_Granted : array (Intel_GPU_Display_Pages.Page_Index) of Boolean := [others => False];
   Intel_PHY_Granted : array (Intel_GPU_PHY_Pages.Page_Index) of Boolean := [others => False];
   Intel_Pipe_Granted : array (Intel_GPU_Pipe_Pages.Page_Index) of Boolean := [others => False];
   Intel_Modeset_Granted : array (Intel_GPU_Modeset_Pages.Page) of Boolean := [others => False];
   Intel_GGTT_Granted : Boolean := False;
   Intel_GGTT_BAR, Intel_GGTT_Bytes : Unsigned_64 := 0;
   Intel_GGTT_Write_Attempted : Boolean := False;
   Intel_Buffer_Attempted : Boolean := False;
   Intel_Buffer_Physical : Unsigned_64 := 0;
   Intel_ADS_Attempted : Boolean := False;
   Intel_ADS_Physical : Unsigned_64 := 0;
   function Context_Allocation_Ready return Boolean is
     (Intel_Inspection_PID /= No_Process and then Intel_Reset_Authorized and then
      Intel_Config_Frozen and then Intel_GGTT_Granted);
   function Allocate_Buffer_Block (CPU : Unsigned_64) return Unsigned_64;
   package Buffer_Allocations is new Intel_GPU_Extent_Allocator
     (Context_Allocation_Ready, Allocate_Buffer_Block);
   Intel_Buffer_Pool : Buffer_Allocations.Pool;
   Intel_Heap_Configured : Boolean := False;
   Intel_Requested_Bytes : Unsigned_64 := 0;
   --  DMA modes (kernel ALLOC_DMA): mapped write-back, and mapped below
   --  the ceiling.
   DMA_Mode_Retained   : constant Unsigned_64 := 1;
   DMA_Mode_Buffer     : constant Unsigned_64 := 3;
   --  The retained buffer intel-gpu asks for once (16#022C#): 2^8 pages
   --  mapped at a fixed address, below 4 GiB like every Intel DMA block.
   Intel_Retained_Order   : constant Unsigned_64 := 8;
   Intel_Retained_Virtual : constant Unsigned_64 := 16#6100_0000#;
   Intel_Retained_Bytes   : constant Unsigned_64 := 1024 * 1024;
   Intel_DMA_Ceiling      : constant Unsigned_64 := 2 ** 32;
   function Allocate_Buffer_Block (CPU : Unsigned_64) return Unsigned_64 is
     (HC.Allocate_DMA (Intel_Inspection_PID, Intel_Control,
       Intel_GPU_Physical_Extents.Allocation_Order, CPU, DMA_Mode_Buffer,
       Buffer_Allocations.DMA_Ceiling (Intel_Buffer_Pool)));
   package Intel_Extent_Growth is new Intel_GPU_Extent_Growth
     (Buffer_Allocations, Intel_Buffer_Pool, Intel_GPU_Metadata_Platform.Storage,
      Context_Allocation_Ready);
   Intel_Buffer_Arena_Granted : Boolean := False;
   -- Metadata policy is independent of BO/RAM size. Reserve VA lazily and
   -- commit only demanded chunks; this is not a preallocated million objects.
   Intel_Metadata_Quota : constant Unsigned_64 := 64 * 1024 * 1024;
   Intel_Record_Quota : constant Positive := 1_048_576;
   --  The saved reply of the allocation request in progress.
   Intel_Allocation_Reply : H.Reply := H.No_Reply;
   function Intel_Record_Capacity return Positive is
     (Buffer_Allocations.Record_Capacity (Intel_Buffer_Pool));
   procedure Publish_Intel_Records
     (Base, Bytes : Unsigned_64; Accepted : out Boolean) is
   begin
      Buffer_Allocations.Extend_Records (Intel_Buffer_Pool, Base, Bytes, Accepted);
   end Publish_Intel_Records;
   package Intel_Record_Growth is new Intel_GPU_Record_Growth
     (Intel_GPU_Metadata_Platform.Storage, Intel_Record_Capacity, Publish_Intel_Records);
   function Save_Intel_Allocation_Reply return Boolean is
      Saved : constant IPC.Saved_Reply := IPC.Save_Reply;
   begin
      if Saved.Saved then
         Intel_Allocation_Reply := Saved.Handle;
      end if;
      return Saved.Saved;
   end Save_Intel_Allocation_Reply;
   procedure Acquire_Intel_Buffer
     (Index : Positive; Pages : Intel_GPU_Buffer_Backing.Page_Count;
      Generation : Unsigned_32; Buffer : out Intel_GPU_Buffer_Reply.Extent_View;
      Success, Pending : out Boolean) is
      Empty : Intel_GPU_Buffer_Reply.Extent_View;
   begin
      if not Intel_Heap_Configured then
         declare
            Policy : constant Intel_GPU_Buffer_Backing.Heap_Policy :=
              Intel_GPU_Buffer_Backing.Native_System_Heap
                (CuBit.System_Facts.Memory_Bytes);
         begin
            Buffer_Allocations.Configure_Heap
              (Intel_Buffer_Pool, Policy.Byte_Quota, Policy.DMA_Limit,
               Intel_Heap_Configured);
         end;
         if not Intel_Heap_Configured then
            Buffer := Empty;
            Success := False; Pending := False;
            return;
         end if;
      end if;
      Intel_Extent_Growth.Step
        (To_Word (Intel_Inspection_PID), Index, Pages, Generation, Buffer, Success, Pending);
   end Acquire_Intel_Buffer;
   procedure Reply_Intel_Allocation
     (Index : Positive; Generation : Unsigned_32;
      Buffer : Intel_GPU_Buffer_Reply.Extent_View; Success : Boolean) is
      Response : Message :=
        (tag => (label => 16#F001#, length => 0,
                 protocol => 0, ipc => <>, reserved => 0), authorityTag => 0, words => [others => 0], senderDomain => <>);
      Delivery : Boolean;
      pragma Unreferenced (Delivery);
   begin
      if Success then
         Intel_Buffer_Arena_Granted := True;
         Response :=
           (tag => (label => 16#F004#, length => 4,
                    protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
            words => [Intel_GPU_Buffer_Reply.CPU_Address (Buffer),
              Intel_GPU_Buffer_Reply.Byte_Count (Buffer), To_Word (Intel_Inspection_PID),
              Intel_GPU_Buffer_Backing.Allocation_Key (Index, Generation)], senderDomain => <>);
      else
         Response :=
           (tag => (label => 16#F001#, length => 4,
                    protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
            words => [Intel_GPU_Buffer_Backing.Denial_Version,
              Intel_GPU_Buffer_Backing.Allocation_Key (Index, Generation),
              Intel_Requested_Bytes,
              Unsigned_64 (Intel_GPU_Buffer_Backing.Allocation_Reason'Pos
                (Buffer_Allocations.Last_Allocation_Reason (Intel_Buffer_Pool)))], senderDomain => <>);
      end if;
      -- Delivery failure consumes the saved capability, not the allocation.
      -- Retained backing must not be recycled on ambiguous client delivery.
      Delivery := IPC.Answer (Intel_Allocation_Reply, Response);
      Intel_Allocation_Reply := H.No_Reply;
   end Reply_Intel_Allocation;
   package Intel_Allocation_Growth is new Intel_GPU_Allocation_Growth
     (Intel_Record_Growth, Context_Allocation_Ready, Save_Intel_Allocation_Reply,
      Acquire_Intel_Buffer, Reply_Intel_Allocation);
   Intel_Allocations : Intel_Allocation_Growth.Dispatcher;
   package Intel_Record_Release is new Intel_Record_Growth.Releasing
     (Intel_GPU_Metadata_Release.Releasing.Release);
   procedure Reset_Intel_Allocations is new Intel_Allocation_Growth.Reset
     (Intel_Record_Release.Release);
   procedure Reset_Intel_Extent_Growth is new Intel_Extent_Growth.Reset
     (Intel_GPU_Metadata_Release.Releasing.Release);
   gpuIsPrimary : Boolean := False;

   --  Service PIDs
   extfsPID      : Process_ID := No_Process;
   fat32PID      : Process_ID := No_Process;
   filesystemPID : Process_ID := No_Process;
   ataPID        : Process_ID := No_Process;
   ramdiskPID    : Process_ID := No_Process;
   netstackPID   : Process_ID := No_Process;
   netIOBase : Unsigned_64 := 0;
   --  A modern (virtio 1.0) device: its register layout within the mapped
   --  BAR (CuBit.Virtio_Net_Control.Configure_Modern).
   netModern : Boolean := False;
   netCommonOff, netDeviceOff, netNotifyOff, netNotifyMult : Unsigned_64 := 0;
   netModernBytes : Unsigned_64 := 0;
   netTransportReady : Boolean := False;
   procmgrPID    : Process_ID := No_Process;
   mixerPID      : Process_ID := No_Process;
   ps2PID        : Process_ID := No_Process;
   configPID     : Process_ID := No_Process;
   netmgrPID     : Process_ID := No_Process;
   wifiPID       : Process_ID := No_Process;
   --  virtioGpuPID declared earlier near Virtio_Venus_Enabled.
   --  GPU-014: the renderer report (Devmgr_Graphics_Report).
   graphicsReport : Devmgr_Graphics_Report.Report := Devmgr_Graphics_Report.Empty;
   graphicsHalves : Devmgr_Graphics_Report.Pending := Devmgr_Graphics_Report.No_Pending;
   virtioInputPID  : Process_ID := No_Process;
   virtio9PPID     : Process_ID := No_Process;
   virtioSerialPID : Process_ID := No_Process;
   --  Their launches (Devmgr_Launches).
   extfsChild, fat32Child, filesystemChild, ataChild, ramdiskChild, netstackChild,
     procmgrChild, mixerChild, ps2Child,
     configChild, netmgrChild, wifiChild, virtioGpuChild,
     virtioInputChild, virtio9PChild, virtioSerialChild : DL.Child := DL.No_Child;

   --  CPIO archive
   cpioArchive : Cpio.Archive;
   cpioOk      : Boolean := False;

   --  Number of CPUs
   numCPUs : Unsigned_64 := 1;

   --  Round-robin CPU counter for app placement
   nextAppCPU : Natural := 1;

   reterr : constant Unsigned_64 := Unsigned_64'Last;

   --  Our PID (discovered via Registered_Driver at startup)
   myPID : Process_ID := No_Process;

   ---------------------------------------------------------------------------
   -- Platform PCI config space access: x86-64 I/O ports (0xCF8/0xCFC) or
   -- ACPI MCFG ECAM MMIO (AArch64 / no legacy I/O ports).
   ---------------------------------------------------------------------------
   ECAM_VIRT_BASE : constant Unsigned_64 := 16#0000_6100_0000_0000#;
   Max_ECAM_Allocs : constant := 16;

   type ECAM_Alloc is record
      Base      : Unsigned_64 := 0;
      First_Bus : Unsigned_8 := 0;
      Last_Bus  : Unsigned_8 := 0;
      Valid     : Boolean := False;
   end record;

   type Bus_Map_State is (Bus_Unmapped, Bus_Mapped, Bus_Unavailable);

   Legacy_Ports_Present : Boolean := True;
   GIC_ITS_Present      : Boolean := False;
   GIC_ITS_ID           : Unsigned_32 := 0;
   GIC_ITS_Doorbell     : Unsigned_64 := 0;
   GICv2m_Present       : Boolean := False;
   GICv2m_Doorbell      : Unsigned_64 := 0;
   GICv2m_SPI_Base      : Unsigned_32 := 0;
   GICv2m_SPI_Count     : Unsigned_32 := 0;
   Use_ECAM             : Boolean := False;
   ECAM_Allocs          : array (1 .. Max_ECAM_Allocs) of ECAM_Alloc := [others => <>];
   ECAM_Alloc_Count     : Natural range 0 .. Max_ECAM_Allocs := 0;
   ECAM_Bus_States      : array (Unsigned_8) of Bus_Map_State := [others => Bus_Unmapped];

   function Ensure_ECAM_Bus (bus : Unsigned_8) return Boolean is
      Phys : Unsigned_64 := 0;
      Found : Boolean := False;
      Mem : H.Device_Memory;
      Page_Bytes : constant := 4096;
      Bus_Pages : constant := 256;
      Bus_Bytes : constant := Bus_Pages * Page_Bytes;
   begin
      case ECAM_Bus_States (bus) is
         when Bus_Mapped      => return True;
         when Bus_Unavailable => return False;
         when Bus_Unmapped    => null;
      end case;

      for K in 1 .. ECAM_Alloc_Count loop
         if ECAM_Allocs (K).Valid and then
           bus >= ECAM_Allocs (K).First_Bus and then bus <= ECAM_Allocs (K).Last_Bus
         then
            Phys := ECAM_Allocs (K).Base + Unsigned_64 (bus) * Bus_Bytes;
            Found := True;
            exit;
         end if;
      end loop;

      if not Found then
         ECAM_Bus_States (bus) := Bus_Unavailable;
         return False;
      end if;

      Mem := Devmgr_Authority.ECAM_Root (Phys, Bus_Bytes);
      if not H.Valid (Mem) then
         ECAM_Bus_States (bus) := Bus_Unavailable;
         return False;
      end if;

      if mapInto (myPID, Phys,
                  ECAM_VIRT_BASE + Unsigned_64 (bus) * Bus_Bytes,
                  Bus_Pages, MAP_INTO_DEVICE, Root.Process_Root, Mem) = reterr
      then
         ECAM_Bus_States (bus) := Bus_Unavailable;
         return False;
      end if;
      ECAM_Bus_States (bus) := Bus_Mapped;
      return True;
   end Ensure_ECAM_Bus;

   function ECAM_Addr (bus, pSlot, func, offset : Unsigned_8) return Unsigned_64 is
     (ECAM_VIRT_BASE +
      Shift_Left (Unsigned_64 (bus), 20) +
      Shift_Left (Unsigned_64 (pSlot), 15) +
      Shift_Left (Unsigned_64 (func), 12) +
      Unsigned_64 (offset and 16#FC#));

   procedure Initialize_Platform_PCI is
      package WT renames CuBit.Firmware_Snapshot.Whole_Tables;
      package FT renames Firmware_Tables;
      use type WT.Read_Status;

      Tables : constant CuBit.Firmware_Snapshot.Authority :=
        CuBit.Firmware_Snapshot.Held (Root.Firmware_Snapshot_Root);

      procedure Check_MADT is
         Table : CuBit.Firmware_Snapshot.Table_ID;
         Bytes : WT.Table_Bytes;
         Status : WT.Read_Status;
      begin
         WT.Find (Tables, "APIC", Table, Bytes, Status);
         if Status /= WT.Found or else Bytes < 45 then
            return;
         end if;
         declare
            Data : WT.Byte_Array (1 .. Bytes);
            Pos : Positive := 45;

            function LE16 (I : Positive) return Unsigned_16 is
              (Unsigned_16 (Data (I)) or Shift_Left (Unsigned_16 (Data (I + 1)), 8));

            function LE32 (I : Positive) return Unsigned_32 is
              (Unsigned_32 (LE16 (I)) or Shift_Left (Unsigned_32 (LE16 (I + 2)), 16));

            function LE64 (I : Positive) return Unsigned_64 is
              (Unsigned_64 (LE32 (I)) or Shift_Left (Unsigned_64 (LE32 (I + 4)), 32));
         begin
            WT.Copy (Tables, Table, Data, Status);
            if Status /= WT.Found then
               return;
            end if;
            while Pos + 1 <= Data'Last loop
               declare
                  Entry_Type : constant Unsigned_8 := Data (Pos);
                  Entry_Len  : constant Unsigned_8 := Data (Pos + 1);
               begin
                  exit when Entry_Len < 2 or else Pos + Natural (Entry_Len) - 1 > Data'Last;
                  --  MADT types 11 (GICC), 12 (GICD), 13 (GIC MSI Frame), 14 (GICR), 15 (GIC ITS).
                  if Entry_Type in 11 | 12 | 13 | 14 | 15 then
                     Legacy_Ports_Present := False;
                  end if;
                  if Entry_Type = 15 and then Entry_Len >= 20 and then not GIC_ITS_Present then
                     declare
                        ITS_ID    : constant Unsigned_32 := LE32 (Pos + 4);
                        Phys_Base : constant Unsigned_64 := LE64 (Pos + 8);
                     begin
                        if Phys_Base /= 0 then
                           GIC_ITS_Present := True;
                           GIC_ITS_ID := ITS_ID;
                           GIC_ITS_Doorbell := Phys_Base + 16#10040#;
                        end if;
                     end;
                  end if;
                  if Entry_Type = 13 and then Entry_Len >= 24 and then not GICv2m_Present then
                     declare
                        Phys_Base : constant Unsigned_64 := LE64 (Pos + 8);
                        Flags     : constant Unsigned_32 := LE32 (Pos + 16);
                        SPI_Count : constant Unsigned_32 := Unsigned_32 (LE16 (Pos + 20));
                        SPI_Base  : constant Unsigned_32 := Unsigned_32 (LE16 (Pos + 22));
                     begin
                        --  The GICv2m frame MMIO is sealed as Kernel_MMIO, so
                        --  userspace reads SPI_Base/SPI_Count from MADT
                        --  (Flags bit 0 = 1: firmware supplies the override).
                        if Phys_Base /= 0 and then (Flags and 1) /= 0
                          and then SPI_Count > 0 and then SPI_Base >= 32
                        then
                           GICv2m_Present := True;
                           GICv2m_Doorbell := Phys_Base + 16#0040#;
                           GICv2m_SPI_Base := SPI_Base;
                           GICv2m_SPI_Count := SPI_Count;
                        end if;
                     end;
                  end if;
                  Pos := Pos + Natural (Entry_Len);
               end;
            end loop;
         end;
      end Check_MADT;

      procedure Load_MCFG is
         Table : CuBit.Firmware_Snapshot.Table_ID;
         Bytes : WT.Table_Bytes;
         Status : WT.Read_Status;
      begin
         WT.Find (Tables, "MCFG", Table, Bytes, Status);
         if Status /= WT.Found or else Bytes < FT.MCFG.Fixed_Size then
            return;
         end if;
         declare
            Data : WT.Byte_Array (1 .. Bytes);
            FT_Data : FT.Bytes (1 .. Bytes);
            Meta : FT.MCFG.Table_Metadata;
         begin
            WT.Copy (Tables, Table, Data, Status);
            if Status /= WT.Found then
               return;
            end if;
            for I in Data'Range loop
               FT_Data (I) := Data (I);
            end loop;
            Meta := FT.MCFG.Decode (FT_Data);
            if not Meta.Valid then
               return;
            end if;
            for Idx in 1 .. Meta.Count loop
               declare
                  R : constant FT.MCFG.Allocation_Result :=
                    FT.MCFG.Read_Allocation (FT_Data, Idx);
               begin
                  if R.Valid and then R.Value.Segment = 0 and then R.Value.Base /= 0
                    and then R.Value.First_Bus <= R.Value.Last_Bus
                    and then ECAM_Alloc_Count < Max_ECAM_Allocs
                  then
                     ECAM_Alloc_Count := ECAM_Alloc_Count + 1;
                     ECAM_Allocs (ECAM_Alloc_Count) :=
                       (Base      => R.Value.Base,
                        First_Bus => R.Value.First_Bus,
                        Last_Bus  => R.Value.Last_Bus,
                        Valid     => True);
                  end if;
               end;
            end loop;
         end;
      end Load_MCFG;

      ignore : Unsigned_64;
   begin
      ECAM_Alloc_Count := 0;
      Legacy_Ports_Present := True;
      GIC_ITS_Present := False;
      GIC_ITS_ID := 0;
      GIC_ITS_Doorbell := 0;
      GICv2m_Present := False;
      GICv2m_Doorbell := 0;
      GICv2m_SPI_Base := 0;
      GICv2m_SPI_Count := 0;
      Use_ECAM := False;
      ECAM_Bus_States := [others => Bus_Unmapped];

      Check_MADT;
      Load_MCFG;

      if GIC_ITS_Present then
         debugPrint ("devmgr: GIC ITS doorbell=" &
                     Devmgr_Bindings.Hex (GIC_ITS_Doorbell, 16) &
                     " its_id=" & Unsigned_32'Image (GIC_ITS_ID) & LF);
      elsif GICv2m_Present then
         debugPrint ("devmgr: GICv2m MSI frame doorbell=" &
                     Devmgr_Bindings.Hex (GICv2m_Doorbell, 16) &
                     " spi=" & Unsigned_32'Image (GICv2m_SPI_Base) &
                     " count=" & Unsigned_32'Image (GICv2m_SPI_Count) & LF);
      end if;

      if Legacy_Ports_Present and then ECAM_Alloc_Count > 0 then
         --  If ACPI MADT did not declare GIC, still avoid x86 port I/O
         --  when 0xCF8 does not latch PCI config mechanism 1.
         ignore := portOutp32 (Root.PCI_Ports, PCI_CONFIG_ADDR, 16#8000_0000#);
         if (portInp32 (Root.PCI_Ports, PCI_CONFIG_ADDR) and 16#8000_0000#) = 0 then
            Legacy_Ports_Present := False;
         end if;
      end if;

      if not Legacy_Ports_Present and then ECAM_Alloc_Count > 0 then
         Use_ECAM := True;
         debugPrint ("devmgr: using ACPI MCFG PCIe ECAM (legacy I/O ports disabled)" & LF);
      elsif not Legacy_Ports_Present then
         debugPrint ("devmgr: legacy I/O ports disabled and no MCFG ECAM found" & LF);
      end if;
   end Initialize_Platform_PCI;
   function pciReadConfig32 (bus    : Unsigned_8;
                             pSlot  : Unsigned_8;
                             func   : Unsigned_8;
                             offset : Unsigned_8) return Unsigned_32
   is
      addr : Unsigned_32;
      ignore : Unsigned_64;
   begin
      if Use_ECAM then
         if not Ensure_ECAM_Bus (bus) then
            return 16#FFFF_FFFF#;
         end if;
         return CuBit.Barriers.MMIO_Read32
           (To_Address (Integer_Address (ECAM_Addr (bus, pSlot, func, offset))));
      end if;
      if not Legacy_Ports_Present then
         return 16#FFFF_FFFF#;
      end if;
      addr := 16#8000_0000# or
              Shift_Left (Unsigned_32 (bus), 16) or
              Shift_Left (Unsigned_32 (pSlot), 11) or
              Shift_Left (Unsigned_32 (func), 8) or
              Unsigned_32 (offset and 16#FC#);
      ignore := portOutp32 (Root.PCI_Ports, PCI_CONFIG_ADDR, addr);
      return Unsigned_32 (portInp32 (Root.PCI_Ports, PCI_CONFIG_DATA) and 16#FFFF_FFFF#);
   end pciReadConfig32;

   function pciReadConfig16 (bus    : Unsigned_8;
                             pSlot  : Unsigned_8;
                             func   : Unsigned_8;
                             offset : Unsigned_8) return Unsigned_16
   is
      addr : Unsigned_32;
      ignore : Unsigned_64;
      data : Unsigned_64;
   begin
      if Use_ECAM or else not Legacy_Ports_Present then
         declare
            D32 : constant Unsigned_32 := pciReadConfig32 (bus, pSlot, func, offset);
         begin
            if (offset and 2) /= 0 then
               return Unsigned_16 (Shift_Right (D32, 16) and 16#FFFF#);
            else
               return Unsigned_16 (D32 and 16#FFFF#);
            end if;
         end;
      end if;
      addr := 16#8000_0000# or
              Shift_Left (Unsigned_32 (bus), 16) or
              Shift_Left (Unsigned_32 (pSlot), 11) or
              Shift_Left (Unsigned_32 (func), 8) or
              Unsigned_32 (offset and 16#FC#);
      ignore := portOutp32 (Root.PCI_Ports, PCI_CONFIG_ADDR, addr);
      data := portInp32 (Root.PCI_Ports, PCI_CONFIG_DATA);
      --  Select correct 16-bit word within the 32-bit register
      if (offset and 2) /= 0 then
         return Unsigned_16 (Shift_Right (Unsigned_32 (data), 16)
                             and 16#FFFF#);
      else
         return Unsigned_16 (data and 16#FFFF#);
      end if;
   end pciReadConfig16;

   function pciReadConfig8 (bus    : Unsigned_8;
                            pSlot  : Unsigned_8;
                            func   : Unsigned_8;
                            offset : Unsigned_8) return Unsigned_8
   is
      data32 : Unsigned_32;
      byteOff : constant Natural := Natural (offset and 3);
   begin
      data32 := pciReadConfig32 (bus, pSlot, func, offset);
      return Unsigned_8 (Shift_Right (data32, byteOff * 8) and 16#FF#);
   end pciReadConfig8;

   procedure pciWriteConfig32 (bus    : Unsigned_8;
                               pSlot  : Unsigned_8;
                               func   : Unsigned_8;
                               offset : Unsigned_8;
                               value  : Unsigned_32)
   is
      addr   : Unsigned_32;
      ignore : Unsigned_64;
   begin
      if Intel_Config_Frozen and then intelDev.found and then
        bus = intelDev.bus and then pSlot = intelDev.slot and then func = intelDev.func
      then
         debugPrint ("devmgr: rejected PCI write to claimed Intel GPU" & LF);
         return;
      end if;
      if Use_ECAM then
         if not Ensure_ECAM_Bus (bus) then
            return;
         end if;
         CuBit.Barriers.MMIO_Write32
           (To_Address (Integer_Address (ECAM_Addr (bus, pSlot, func, offset))),
            value);
         return;
      end if;
      if not Legacy_Ports_Present then
         return;
      end if;
      addr := 16#8000_0000# or
              Shift_Left (Unsigned_32 (bus), 16) or
              Shift_Left (Unsigned_32 (pSlot), 11) or
              Shift_Left (Unsigned_32 (func), 8) or
              Unsigned_32 (offset and 16#FC#);
      ignore := portOutp32 (Root.PCI_Ports, PCI_CONFIG_ADDR, addr);
      ignore := portOutp32 (Root.PCI_Ports, PCI_CONFIG_DATA, value);
   end pciWriteConfig32;

   procedure pciWriteConfig16 (bus    : Unsigned_8;
                               pSlot  : Unsigned_8;
                               func   : Unsigned_8;
                               offset : Unsigned_8;
                               value  : Unsigned_16)
   is
      addr : Unsigned_32;
      ignore : Unsigned_64;
   begin
      if Intel_Config_Frozen and then intelDev.found and then
        bus = intelDev.bus and then pSlot = intelDev.slot and then func = intelDev.func
      then
         debugPrint ("devmgr: rejected PCI write to claimed Intel GPU" & LF);
         return;
      end if;
      if Use_ECAM then
         if not Ensure_ECAM_Bus (bus) then
            return;
         end if;
         CuBit.Barriers.MMIO_Write16
           (To_Address (Integer_Address
              (ECAM_Addr (bus, pSlot, func, offset) + Unsigned_64 (offset and 2))),
            value);
         return;
      end if;
      if not Legacy_Ports_Present then
         return;
      end if;
      addr := 16#8000_0000# or
              Shift_Left (Unsigned_32 (bus), 16) or
              Shift_Left (Unsigned_32 (pSlot), 11) or
              Shift_Left (Unsigned_32 (func), 8) or
              Unsigned_32 (offset and 16#FC#);
      ignore := portOutp32 (Root.PCI_Ports, PCI_CONFIG_ADDR, addr);
      -- Never widen this into a DWORD read/modify/write: e.g. COMMAND's
      -- neighboring STATUS word contains write-one-to-clear bits. PCI
      -- mechanism 1 selects the word with the CFC/CFE data-port lane.
      ignore := portOutp16
        (Root.PCI_Ports, PCI_CONFIG_DATA + Unsigned_16 (offset and 2), value);
   end pciWriteConfig16;

   ---------------------------------------------------------------------------
   --  The capability list of one function (PCI_Capabilities: bounded,
   --  loop- and truncation-safe), read through configuration reads.
   ---------------------------------------------------------------------------
   walkDevice : PCIDeviceInfo;
   function Read_Walk_Byte (Offset : PCI_Capabilities.Config_Offset) return Unsigned_8 is
     (pciReadConfig8 (walkDevice.bus, walkDevice.slot, walkDevice.func, Unsigned_8 (Offset)));
   package Capability_Walk is new PCI_Capabilities.Walks (Read_Walk_Byte);

   function Interrupt_Facts_Of (dev : PCIDeviceInfo) return PCI_Capabilities.Interrupt_Facts is
   begin
      walkDevice := dev;
      return Capability_Walk.Interrupts;
   end Interrupt_Facts_Of;

   --  A function's PCI routing ID: bus << 8 | device << 3 | function.
   ROUTING_BUS_SHIFT    : constant := 8;
   ROUTING_DEVICE_SHIFT : constant := 3;
   function Routing_Of (dev : PCIDeviceInfo) return LC.Routing_ID is
     (Shift_Left (Unsigned_64 (dev.bus), ROUTING_BUS_SHIFT) or
      Shift_Left (Unsigned_64 (dev.slot), ROUTING_DEVICE_SHIFT) or Unsigned_64 (dev.func));

   Intel_IRQ_Active, Intel_IRQ_Plan_Ready : Boolean := False;
   --  intel-gpu's MSI enable (Intel_GPU_MSI_Enable): admitted at most once.
   Intel_MSI_Enable_Attempted : Boolean := False;
   Intel_IRQ_Plan : Intel_GPU_PCI_Interrupts.Disable_Plan;
   function Intel_Config_Address (Offset : Natural) return Unsigned_32 is
     (16#8000_0000# or Shift_Left (Unsigned_32 (intelDev.bus), 16) or
      Shift_Left (Unsigned_32 (intelDev.slot), 11) or
      Shift_Left (Unsigned_32 (intelDev.func), 8) or (Unsigned_32 (Offset) and 16#FC#));
   procedure Read_Intel_IRQ_Config
     (Data : out Intel_GPU_PCI_Power.Configuration; Success : out Boolean)
   is
      Raw : Unsigned_64;
      Plan : Intel_GPU_Resources.Mapping_Plan;
      function Word32 (Offset : Natural) return Unsigned_32 is
        (Unsigned_32 (Data (Offset)) or Shift_Left (Unsigned_32 (Data (Offset + 1)), 8) or
         Shift_Left (Unsigned_32 (Data (Offset + 2)), 16) or
         Shift_Left (Unsigned_32 (Data (Offset + 3)), 24));
      use type Intel_GPU_Resources.Admission_Status;
      use type Intel_GPU_PCI_Power.Power_Status;
   begin
      Success := False; Intel_IRQ_Plan_Ready := False;
      Data := [others => 255];
      if not Intel_IRQ_Active or else not Intel_Config_Frozen or else
        not intelDev.found or else not Intel_GPU_ADLN_Devices.Supported_Identity (Intel_Claim_Identity)
      then return; end if;
      for Index in 0 .. 63 loop
         if portOutp32 (Root.PCI_Ports, PCI_CONFIG_ADDR, Intel_Config_Address (Index * 4)) /= 0 then return; end if;
         Raw := portInp32 (Root.PCI_Ports, PCI_CONFIG_DATA);
         if Raw = reterr then return; end if;
         for Byte in 0 .. 3 loop
            Data (Index * 4 + Byte) := Unsigned_8 (Shift_Right (Raw, Byte * 8) and 255);
         end loop;
      end loop;
      Plan := Intel_GPU_Resources.Plan_ADLN_Registers
        (Intel_GPU_Probe.Alder_Lake_N, Unsigned_16 (Word32 (4) and 16#FFFF#),
         Word32 (16#10#), Word32 (16#14#), 0, 4096);
      Success := Word32 (0) = Intel_Claim_Identity and then
        Intel_GPU_PCI_Power.Decode (Data) = Intel_GPU_PCI_Power.D0 and then
        Plan.Status = Intel_GPU_Resources.Admitted and then Plan.Physical_Base = Intel_Claim_Base;
      if Success then
         Intel_IRQ_Plan := Intel_GPU_PCI_Interrupts.Plan_Disable (Data);
         Intel_IRQ_Plan_Ready := Intel_GPU_PCI_Interrupts.Valid (Intel_IRQ_Plan);
      end if;
   end Read_Intel_IRQ_Config;
   procedure Write_Intel_IRQ_Word
     (Offset : Natural; Value : Unsigned_16; Success : out Boolean)
   is
      Allowed : Boolean := False;
   begin
      Success := False;
      if not Intel_IRQ_Active or else not Intel_IRQ_Plan_Ready then return; end if;
      for I in 1 .. Intel_GPU_PCI_Interrupts.Count (Intel_IRQ_Plan) loop
         Allowed := Allowed or
           (Offset = Intel_GPU_PCI_Interrupts.Offset (Intel_IRQ_Plan, I) and then
            Value = Intel_GPU_PCI_Interrupts.After (Intel_IRQ_Plan, I));
      end loop;
      Intel_IRQ_Plan_Ready := False; -- one write per fresh admitted snapshot
      if not Allowed then return; end if;
      if portOutp32 (Root.PCI_Ports, PCI_CONFIG_ADDR, Intel_Config_Address (Offset)) /= 0 then return; end if;
      Success := portOutp16 (Root.PCI_Ports, PCI_CONFIG_DATA + Unsigned_16 (Offset mod 4), Value) = 0;
   end Write_Intel_IRQ_Word;
   package Intel_IRQ_Disable is new Intel_GPU_PCI_IRQ_Disable
     (Read_Intel_IRQ_Config, Write_Intel_IRQ_Word);

   ---------------------------------------------------------------------------
   --  Device memory by PCI decode (PCI_BAR_Extents): at enumeration, before
   --  any driver starts, every assigned memory BAR (and enabled expansion
   --  ROM) of a function is sized once, and its whole extent is claimed
   --  for devices in the claim ledger; so is a type-1 bridge's memory and
   --  prefetchable window (read, never probed). A firmware-data envelope
   --  never overlaps one (Serve_Data_Window). An extent that could not be
   --  recorded makes every firmware-data request refused: for the heap,
   --  Capacity; over an ACPI window, Overlaps_Device (devmgr cannot tell
   --  which pages are the device's).
   ---------------------------------------------------------------------------
   package BX renames PCI_BAR_Extents;
   use type BX.BAR_Kind;
   use type BX.Extent_Status;
   --  Configuration registers (PCI Local Bus 3.0, 6.1; PCI-to-PCI Bridge
   --  1.2, 3.2): the layout, memory decode and the ROM and window registers.
   PCI_HEADER_LAYOUT_MASK   : constant Unsigned_8 := 16#7F#;
   PCI_HEADER_GENERAL       : constant Unsigned_8 := 0;
   PCI_HEADER_BRIDGE        : constant Unsigned_8 := 1;
   PCI_GENERAL_BARS         : constant := 6;
   PCI_BRIDGE_BARS          : constant := 2;
   PCI_REGISTER_BYTES       : constant := 4;
   PCI_COMMAND_MEMORY       : constant Unsigned_16 := 16#0002#;
   PCI_EXPANSION_ROM        : constant Unsigned_8 := 16#30#;
   PCI_BRIDGE_EXPANSION_ROM : constant Unsigned_8 := 16#38#;
   PCI_MEMORY_BASE          : constant Unsigned_8 := 16#20#;
   PCI_MEMORY_LIMIT         : constant Unsigned_8 := 16#22#;
   PCI_PREFETCH_BASE        : constant Unsigned_8 := 16#24#;
   PCI_PREFETCH_LIMIT       : constant Unsigned_8 := 16#26#;
   PCI_PREFETCH_BASE_UPPER  : constant Unsigned_8 := 16#28#;
   PCI_PREFETCH_LIMIT_UPPER : constant Unsigned_8 := 16#2C#;
   --  A host bridge's memory decode stays on while it is sized (as Linux's
   --  mmio_always_on): turning it off can cut the CPU off from memory.
   CLASS_BRIDGE_HOST        : constant Unsigned_16 := 16#0600#;

   --  Extents recorded, and why any was not.
   PCI_Extents_Claimed     : Natural := 0;
   PCI_Extents_Short       : Boolean := False;   --  the ledger could not grow
   PCI_Extents_Conflicting : Natural := 0;       --  over an ACPI window

   --  Every extent claimed (pages), for decisions that need the list
   --  itself (the GPIO bootstrap admission's Overlaps_BAR).
   package BAR_Extent_Store is new Devmgr_Growable
     (Devmgr_Data_Windows.Page_Range, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   BAR_Extents_Claimed : BAR_Extent_Store.Store;
   BAR_Extents_Whole   : Boolean := True;   --  False: the list could not grow

   --  What an extent is, for its log lines.
   type Extent_Kind is (BAR_Extent, ROM_Extent, Memory_Window, Prefetch_Window);
   function Extent_Name (Kind : Extent_Kind; Index : Natural) return String is
     (case Kind is
        when BAR_Extent      => "BAR" & Character'Val (Character'Pos ('0') + Index mod PCI_GENERAL_BARS),
        when ROM_Extent      => "ROM",
        when Memory_Window   => "memory window",
        when Prefetch_Window => "prefetchable window");

   --  An extent that could not be recorded (firmware data is refused from
   --  then on), named after the scan so one boot photo shows which.
   type Extent_Why is (Ledger_Full, Over_ACPI);
   type Extent_Failure is record
      Location   : PCIDeviceInfo;
      Kind       : Extent_Kind := BAR_Extent;
      Index      : Natural := 0;
      First_Page : Unsigned_64 := 0;
      End_Page   : Unsigned_64 := 0;
      Why        : Extent_Why := Over_ACPI;
   end record;
   package Failure_Store is new Devmgr_Growable
     (Extent_Failure, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   PCI_Extent_Failures : Failure_Store.Store;
   PCI_Failures_Unlisted : Natural := 0;   --  failures the list itself had no room for

   --  Display-class functions, sized after the scan (PCI_BAR_Extents: the
   --  active boot display is never probed).
   type Display_Function is record
      Location : PCIDeviceInfo;
      Vendor, Device : Unsigned_16 := 0;
   end record;
   package Display_Store is new Devmgr_Growable
     (Display_Function, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   use type Display_Store.Growth_Status;
   Display_Functions : Display_Store.Store;

   ---------------------------------------------------------------------------
   -- PCI bus scan: find devices by class code
   ---------------------------------------------------------------------------
   procedure scanPCI is
      function Hex (Value : Unsigned_64; Digits_Count : Positive) return String is
         Result : String (1 .. Digits_Count);
         Characters : constant String := "0123456789ABCDEF";
         Remaining : Unsigned_64 := Value;
      begin
         for I in reverse Result'Range loop
            Result (I) := Characters (Natural (Remaining and 15) + 1);
            Remaining := Shift_Right (Remaining, 4);
         end loop;
         return Result;
      end Hex;

      function Location_Text (Location : PCIDeviceInfo) return String is
        (Hex (Unsigned_64 (Location.bus), 2) & ":" & Hex (Unsigned_64 (Location.slot), 2) & "." &
         Hex (Unsigned_64 (Location.func), 1));

      --  Record one extent (Kind and Index name it; Detail adds to its log
      --  line) for devices; a failure is kept for the warning after the scan.
      procedure Claim_Extent
        (Location : PCIDeviceInfo; Kind : Extent_Kind; Index : Natural; Detail : String;
         E : BX.Extent)
      is
         What : constant String := Extent_Name (Kind, Index) & Detail;
         Result : Devmgr_Memory_Claims.Claim_Result;
         Report : Ledgers.Capacity_Report;
         use type Devmgr_Memory_Claims.Claim_Result;

         procedure Keep (Why : Extent_Why) is
            Room : Failure_Store.Capacity_Report;
            use type Failure_Store.Growth_Status;
         begin
            Failure_Store.Append
              (PCI_Extent_Failures,
               (Location => Location, Kind => Kind, Index => Index, First_Page => E.First_Page,
                End_Page => E.End_Page, Why => Why), Room);
            if Room.Status /= Failure_Store.Grown then
               PCI_Failures_Unlisted := PCI_Failures_Unlisted + 1;
            end if;
         end Keep;
      begin
         if E.Status = BX.Overflows then
            debugPrint ("devmgr: PCI " & Location_Text (Location) & " " & What &
                        " wraps past the address space; claimed from its base up" & LF);
         end if;
         if not BX.Claimable (E) or else E.First_Page >= E.End_Page
           or else E.End_Page > Devmgr_Memory_Claims.Page_Limit
         then
            return;
         end if;
         Devmgr_Authority.Claim_Device_Pages (E.First_Page, E.End_Page, Result, Report);
         if Result = Devmgr_Memory_Claims.Granted then
            PCI_Extents_Claimed := PCI_Extents_Claimed + 1;
            declare
               Room : BAR_Extent_Store.Capacity_Report;
               use type BAR_Extent_Store.Growth_Status;
            begin
               BAR_Extent_Store.Append
                 (BAR_Extents_Claimed,
                  (First_Page => E.First_Page, Pages => E.End_Page - E.First_Page), Room);
               if Room.Status /= BAR_Extent_Store.Grown then
                  BAR_Extents_Whole := False;
               end if;
            end;
            debugPrint ("devmgr: PCI " & Location_Text (Location) & " " & What & " " &
                        Hex (E.First_Page * BX.Page_Bytes, 16) & " +" &
                        Hex ((E.End_Page - E.First_Page) * BX.Page_Bytes, 16) &
                        " claimed for the device" & LF);
         elsif Result = Devmgr_Memory_Claims.Needs_Room then
            PCI_Extents_Short := True;
            Warn_Capacity ("memory claims (PCI BAR extents)", Report);
            Keep (Ledger_Full);
         else
            PCI_Extents_Conflicting := PCI_Extents_Conflicting + 1;
            debugPrint ("devmgr: PCI " & Location_Text (Location) & " " & What & " " &
                        Hex (E.First_Page * BX.Page_Bytes, 16) &
                        " overlaps an ACPI window; not recorded" & LF);
            Keep (Over_ACPI);
         end if;
      end Claim_Extent;

      --  Size every assigned memory BAR of the function, and its enabled
      --  expansion ROM, once: with its memory decode off (a host bridge's
      --  stays on), all-ones written to each (both dwords of a 64-bit
      --  BAR), the implemented bits read back, the BAR restored, then the
      --  command register restored exactly. A BAR at 0 is unassigned and
      --  an I/O BAR is no memory: neither is written. A function with no
      --  assigned memory BAR is not touched. Then a bridge's windows.
      procedure Probe_PCI_Memory (Location : PCIDeviceInfo; Class_Code : Unsigned_16) is
         Layout : constant Unsigned_8 :=
           pciReadConfig8 (Location.bus, Location.slot, Location.func, PCI_HEADER_TYPE)
           and PCI_HEADER_LAYOUT_MASK;
         BARs : constant Natural :=
           (if Layout = PCI_HEADER_GENERAL then PCI_GENERAL_BARS
            elsif Layout = PCI_HEADER_BRIDGE then PCI_BRIDGE_BARS else 0);
         ROM_Register : constant Unsigned_8 :=
           (if Layout = PCI_HEADER_BRIDGE then PCI_BRIDGE_EXPANSION_ROM else PCI_EXPANSION_ROM);
         --  One per BAR register: the header's own layout.
         type Probe is record
            Register : Unsigned_8 := 0;
            Index    : Natural := 0;
            Wide     : Boolean := False;
            Low, High : Unsigned_32 := 0;              --  as found
            Low_Probe, High_Probe : Unsigned_32 := 0;  --  read back after all-ones
         end record;
         Probes : array (0 .. PCI_GENERAL_BARS - 1) of Probe;
         Count : Natural := 0;
         Has_ROM : Boolean := False;
         ROM : Probe;
         Index : Natural := 0;
         Low, High : Unsigned_32;
         Wide : Boolean;
         Command : Unsigned_16;
         Keep_Decode : constant Boolean := Class_Code = CLASS_BRIDGE_HOST;

         function Read32 (Register : Unsigned_8) return Unsigned_32 is
           (pciReadConfig32 (Location.bus, Location.slot, Location.func, Register));
         procedure Write32 (Register : Unsigned_8; Value : Unsigned_32) is
         begin
            pciWriteConfig32 (Location.bus, Location.slot, Location.func, Register, Value);
         end Write32;
         function Read16 (Register : Unsigned_8) return Unsigned_16 is
           (pciReadConfig16 (Location.bus, Location.slot, Location.func, Register));
      begin
         if BARs = 0 then
            return;
         end if;
         --  The assigned memory BARs, read without disturbing anything.
         while Index < BARs loop
            Low := Read32 (PCI_BASEADDR_0 + Unsigned_8 (Index) * PCI_REGISTER_BYTES);
            Wide := BX.Kind_Of (Low) = BX.Memory_64 and then Index + 1 < BARs;
            High := (if Wide then Read32 (PCI_BASEADDR_0 + Unsigned_8 (Index + 1) * PCI_REGISTER_BYTES)
                     else 0);
            if BX.Kind_Of (Low) /= BX.IO_Space and then BX.Base_Of (Low, High) /= 0 then
               Probes (Count) := (Register => PCI_BASEADDR_0 + Unsigned_8 (Index) * PCI_REGISTER_BYTES,
                                  Index => Index, Wide => Wide, Low => Low, High => High,
                                  others => 0);
               Count := Count + 1;
            elsif BX.Kind_Of (Low) = BX.IO_Space
              and then (Low and not Unsigned_32 (16#3#)) /= 0
              and then Index in BAR_Snapshot_Array'Range
              and then inventoryCount > 0
              and then Same_Location (inventory (inventoryCount).location, Location)
            then
               inventory (inventoryCount).bars (Index) :=
                 (Base  => Unsigned_64 (Low and not Unsigned_32 (16#3#)),
                  Size  => 0,
                  Flags => CuBit.Devices.BAR_FLAG_PRESENT or CuBit.Devices.BAR_FLAG_IO_SPACE);
            end if;
            Index := Index + (if Wide then 2 else 1);
         end loop;
         Low := Read32 (ROM_Register);
         if (Low and BX.ROM_Enable) /= 0 and then (Low and BX.ROM_Address_Mask) /= 0 then
            Has_ROM := True;
            ROM := (Register => ROM_Register, Low => Low, others => <>);
         end if;

         if Count > 0 or else Has_ROM then
            Command := Read16 (PCI_COMMAND);
            if not Keep_Decode then
               pciWriteConfig16 (Location.bus, Location.slot, Location.func, PCI_COMMAND,
                                 Command and not PCI_COMMAND_MEMORY);
            end if;
            for K in 0 .. Count - 1 loop
               declare
                  P : Probe renames Probes (K);
               begin
                  Write32 (P.Register, BX.BAR_All_Ones);
                  if P.Wide then
                     Write32 (P.Register + PCI_REGISTER_BYTES, BX.BAR_All_Ones);
                  end if;
                  P.Low_Probe := Read32 (P.Register);
                  if P.Wide then
                     P.High_Probe := Read32 (P.Register + PCI_REGISTER_BYTES);
                     Write32 (P.Register + PCI_REGISTER_BYTES, P.High);
                  end if;
                  Write32 (P.Register, P.Low);
               end;
            end loop;
            if Has_ROM then
               --  The address bits, enable clear: the ROM decodes nothing meanwhile.
               Write32 (ROM.Register, BX.ROM_Address_Mask);
               ROM.Low_Probe := Read32 (ROM.Register);
               Write32 (ROM.Register, ROM.Low);
            end if;
            if not Keep_Decode then
               pciWriteConfig16 (Location.bus, Location.slot, Location.func, PCI_COMMAND, Command);
            end if;
         end if;

         for K in 0 .. Count - 1 loop
            declare
               P : constant Probe := Probes (K);
               Base_Addr : constant Unsigned_64 := BX.Base_Of (P.Low, P.High);
               Bar_Size  : constant Unsigned_64 :=
                 BX.Size_Of (BX.Address_Mask (P.Low_Probe, P.High_Probe, P.Wide));
            begin
               if P.Index in BAR_Snapshot_Array'Range
                 and then inventoryCount > 0
                 and then Same_Location (inventory (inventoryCount).location, Location)
               then
                  inventory (inventoryCount).bars (P.Index) :=
                    (Base  => Base_Addr,
                     Size  => Bar_Size,
                     Flags => CuBit.Devices.BAR_FLAG_PRESENT
                              or (if P.Wide then CuBit.Devices.BAR_FLAG_64BIT else 0)
                              or (if BX.Prefetchable (P.Low) then CuBit.Devices.BAR_FLAG_PREFETCHABLE else 0));
               end if;
               Claim_Extent
                 (Location, BAR_Extent, P.Index,
                  (if P.Wide then " 64-bit" else "") &
                    (if BX.Prefetchable (P.Low) then " prefetchable" else ""),
                  BX.Extent_Of (Base_Addr, Bar_Size));
            end;
         end loop;
         if Has_ROM then
            Claim_Extent (Location, ROM_Extent, 0, "",
                          BX.Extent_Of (Unsigned_64 (ROM.Low and BX.ROM_Address_Mask),
                                        BX.Size_Of (BX.ROM_Mask (ROM.Low_Probe))));
         end if;

         if Layout = PCI_HEADER_BRIDGE then
            Claim_Extent
              (Location, Memory_Window, 0, "",
               BX.Window_Extent (BX.Window_Base (Read16 (PCI_MEMORY_BASE), 0, False),
                                 BX.Window_Limit (Read16 (PCI_MEMORY_LIMIT), 0, False)));
            declare
               Base : constant Unsigned_16 := Read16 (PCI_PREFETCH_BASE);
               Wide_Window : constant Boolean :=
                 (Base and BX.Window_Type_Mask) = BX.Window_Type_64;
               Base_Upper : constant Unsigned_32 :=
                 (if Wide_Window then Read32 (PCI_PREFETCH_BASE_UPPER) else 0);
               Limit_Upper : constant Unsigned_32 :=
                 (if Wide_Window then Read32 (PCI_PREFETCH_LIMIT_UPPER) else 0);
            begin
               Claim_Extent
                 (Location, Prefetch_Window, 0, "",
                  BX.Window_Extent
                    (BX.Window_Base (Base, Base_Upper, Wide_Window),
                     BX.Window_Limit (Read16 (PCI_PREFETCH_LIMIT), Limit_Upper, Wide_Window)));
            end;
         end if;
      end Probe_PCI_Memory;

      --  The active boot display's memory BARs, never probed (PCI_BAR_
      --  Extents): a documented size where one is known, otherwise from the
      --  BAR's base up to the next claimed range (fail closed). Documented
      --  extents first, so the bounded ones stop at them. Why names the
      --  reason for the log.
      procedure Claim_Unprobed (F : Display_Function; Why : String) is
         Location : constant PCIDeviceInfo := F.Location;
         function Read32 (Register : Unsigned_8) return Unsigned_32 is
           (pciReadConfig32 (Location.bus, Location.slot, Location.func, Register));
         Low, High : Unsigned_32;
         Wide : Boolean;
         Index : Natural;
         Base, Size : Unsigned_64;
      begin
         for Pass in 1 .. 2 loop
            Index := 0;
            while Index < PCI_GENERAL_BARS loop
               Low := Read32 (PCI_BASEADDR_0 + Unsigned_8 (Index) * PCI_REGISTER_BYTES);
               Wide := BX.Kind_Of (Low) = BX.Memory_64 and then Index + 1 < PCI_GENERAL_BARS;
               High := (if Wide then Read32 (PCI_BASEADDR_0 + Unsigned_8 (Index + 1) * PCI_REGISTER_BYTES)
                        else 0);
               Base := BX.Base_Of (Low, High);
               Size := BX.Documented_Size (F.Vendor, F.Device, Index);
               if BX.Kind_Of (Low) /= BX.IO_Space and then Base /= 0 then
                  if Pass = 1 and then Size /= 0 then
                     debugPrint ("devmgr: PCI " & Location_Text (Location) & " " &
                                 Extent_Name (BAR_Extent, Index) & " not probed (" & Why &
                                 "): its documented size" & LF);
                     Claim_Extent (Location, BAR_Extent, Index, "", BX.Extent_Of (Base, Size));
                  elsif Pass = 2 and then Size = 0 then
                     debugPrint ("devmgr: PCI " & Location_Text (Location) & " " &
                                 Extent_Name (BAR_Extent, Index) & " not probed (" & Why &
                                 "): no documented size, claimed up to the next claimed range" & LF);
                     Claim_Extent
                       (Location, BAR_Extent, Index, "",
                        BX.Bounded_Extent (Base, Wide,
                                           Devmgr_Authority.Next_Claim_Start (Base / BX.Page_Bytes)));
                  end if;
               end if;
               Index := Index + (if Wide then 2 else 1);
            end loop;
         end loop;
         Low := Read32 (PCI_EXPANSION_ROM);
         if (Low and BX.ROM_Enable) /= 0 and then (Low and BX.ROM_Address_Mask) /= 0 then
            Base := Unsigned_64 (Low and BX.ROM_Address_Mask);
            debugPrint ("devmgr: PCI " & Location_Text (Location) & " ROM not probed (" & Why &
                        "): claimed up to the next claimed range" & LF);
            Claim_Extent (Location, ROM_Extent, 0, "",
                          BX.Bounded_Extent (Base, False,
                                             Devmgr_Authority.Next_Claim_Start (Base / BX.Page_Bytes)));
         end if;
      end Claim_Unprobed;

      --  A function's memory decode, claimed for devices before any driver
      --  starts: probed now, or (a display) after the scan.
      procedure Claim_PCI_Memory
        (Location : PCIDeviceInfo; Vendor, Device, Class_Code : Unsigned_16)
      is
         Room : Display_Store.Capacity_Report;
         F : constant Display_Function := (Location => Location, Vendor => Vendor, Device => Device);
      begin
         if not BX.Display_Class (Class_Code) then
            Probe_PCI_Memory (Location, Class_Code);
            return;
         end if;
         Display_Store.Append (Display_Functions, F, Room);
         if Room.Status /= Display_Store.Grown then
            --  Not kept for the scanout decision: never probed, then.
            Claim_Unprobed (F, "no room to decide whether it is the boot display");
         end if;
      end Claim_PCI_Memory;

      --  After the scan: the display function whose memory BAR holds the
      --  firmware framebuffer (the greatest BAR base at or below it) and
      --  every Intel display keep their decode on and are claimed from what
      --  devmgr knows; the other displays are probed. Probed ones first, so
      --  the unprobed bounded extents stop at them.
      procedure Claim_Display_Memory is
         Count : constant Natural := Display_Store.Length (Display_Functions);
         Bases : BX.Base_Array (1 .. Count * PCI_GENERAL_BARS) := [others => 0];
         Holder : Natural;
         Scanout : Natural := 0;
         Low, High : Unsigned_32;
         Wide : Boolean;
         Index : Natural;
         function Unprobed (K : Positive) return Boolean is
            Item : constant Display_Function := Display_Store.Element_At (Display_Functions, K);
         begin
            return K = Scanout
              or else Item.Vendor = BX.Intel_Vendor
              or else BX.Is_AMD_APU_Display (Item.Vendor, Item.Device);
         end Unprobed;
      begin
         if Count = 0 then
            return;
         end if;
         for K in 1 .. Count loop
            declare
               L : constant PCIDeviceInfo := Display_Store.Element_At (Display_Functions, K).Location;
            begin
               Index := 0;
               while Index < PCI_GENERAL_BARS loop
                  Low := pciReadConfig32 (L.bus, L.slot, L.func,
                                          PCI_BASEADDR_0 + Unsigned_8 (Index) * PCI_REGISTER_BYTES);
                  Wide := BX.Kind_Of (Low) = BX.Memory_64 and then Index + 1 < PCI_GENERAL_BARS;
                  High := (if Wide then pciReadConfig32
                             (L.bus, L.slot, L.func,
                              PCI_BASEADDR_0 + Unsigned_8 (Index + 1) * PCI_REGISTER_BYTES)
                           else 0);
                  if BX.Kind_Of (Low) /= BX.IO_Space then
                     Bases ((K - 1) * PCI_GENERAL_BARS + Index + 1) := BX.Base_Of (Low, High);
                  end if;
                  Index := Index + (if Wide then 2 else 1);
               end loop;
            end;
         end loop;
         Holder := BX.Scanout_Holder (Bases, bootFramebuffer.First, bootFramebuffer.Bytes);
         if Holder /= 0 then
            Scanout := (Holder - 1) / PCI_GENERAL_BARS + 1;
         end if;
         for K in 1 .. Count loop
            if not Unprobed (K) then
               Probe_PCI_Memory (Display_Store.Element_At (Display_Functions, K).Location, 0);
            end if;
         end loop;
         for K in 1 .. Count loop
            if Unprobed (K) then
               declare
                  Item : constant Display_Function :=
                    Display_Store.Element_At (Display_Functions, K);
               begin
                  Claim_Unprobed (Item,
                                  (if K = Scanout then "the boot display: holds the firmware framebuffer"
                                   elsif Item.Vendor = BX.Intel_Vendor then
                                     "an Intel display: its firmware scanout may be live"
                                   else
                                     "an AMD APU display: its firmware scanout may be live"));
               end;
            end if;
         end loop;
         Display_Store.Clear (Display_Functions);
      end Claim_Display_Memory;

      procedure Report_Intel_Display (Location : PCIDeviceInfo;
                                      Device : Unsigned_16;
                                      Class_Code : Unsigned_16) is
         use Intel_GPU_Probe;
         Header : constant Unsigned_8 := pciReadConfig8
           (Location.bus, Location.slot, Location.func, PCI_HEADER_TYPE);
         Family : constant Platform := Identify
           (16#8086#, Device, Unsigned_8 (Shift_Right (Class_Code, 8)));
         Index : Natural range 0 .. 6 := 0;
         Low, High : Unsigned_32;
         Resource : BAR_Result;
         Register_Plan : Intel_GPU_Resources.Mapping_Plan;
      begin
         -- Whole bounded lines survive diagnostic capture without fragment loss.
         -- Configuration reads only: never probe sizes, enable bus mastering,
         -- map registers, or claim ownership of the active firmware scanout.
         debugPrint ("intel-gpu: PCI " & Hex (Unsigned_64 (Location.bus), 2)
           & ":" & Hex (Unsigned_64 (Location.slot), 2) & "."
           & Hex (Unsigned_64 (Location.func), 1) & " device="
           & Hex (Unsigned_64 (Device), 4) & " revision="
           & Hex (Unsigned_64 (pciReadConfig8
             (Location.bus, Location.slot, Location.func, 8)), 2)
           & " family=" & Platform'Image (Family) & LF);
         debugPrint ("intel-gpu: command=" & Hex (Unsigned_64
           (pciReadConfig16 (Location.bus, Location.slot, Location.func,
                            PCI_COMMAND)), 4) & " header="
           & Hex (Unsigned_64 (Header), 2) & LF);
         if (Header and 16#7F#) /= 0 then
            debugPrint ("intel-gpu: unsupported PCI header; no BAR scan" & LF);
            return;
         end if;
         while Index < 6 loop
            Low := pciReadConfig32 (Location.bus, Location.slot, Location.func,
                                   Unsigned_8 (16 + Index * 4));
            High := 0;
            if (Low and 7) = 4 and then Index < 5 then
               High := pciReadConfig32
                 (Location.bus, Location.slot, Location.func,
                  Unsigned_8 (20 + Index * 4));
            end if;
            Resource := Decode_BAR (Low, High, Index < 5);
            if Index = 0 then
               Register_Plan := Intel_GPU_Resources.Plan_ADLN_Registers
                 (Family, pciReadConfig16 (Location.bus, Location.slot,
                  Location.func, PCI_COMMAND), Low, High, 0, 16#20_0000#);
               debugPrint ("intel-gpu: register-region plan=" &
                 Intel_GPU_Resources.Admission_Status'Image (Register_Plan.Status)
                 & " base=" & Hex (Register_Plan.Physical_Base, 16)
                 & " bytes=" & Hex (Register_Plan.Bytes, 8) & LF);
            end if;
            debugPrint ("intel-gpu: BAR" & Hex (Unsigned_64 (Index), 1)
              & " " & BAR_Status'Image (Resource.Status)
              & " base=" & Hex (Resource.Base, 16)
              & " raw=" & Hex (Unsigned_64 (High), 8) & ":"
              & Hex (Unsigned_64 (Low), 8) & " size=unknown" & LF);
            exit when Index + Resource.Words >= 6;
            Index := Index + Resource.Words;
         end loop;
         debugPrint ("intel-gpu: inventory only; firmware display retained" & LF);
      end Report_Intel_Display;

      procedure Report_Radeon_Display (Location : PCIDeviceInfo;
                                       Device : Unsigned_16;
                                       Class_Code : Unsigned_16) is
         pragma Unreferenced (Class_Code);
         Command : constant Unsigned_16 := pciReadConfig16
           (Location.bus, Location.slot, Location.func, PCI_COMMAND);
         Rev : constant Unsigned_8 := pciReadConfig8
           (Location.bus, Location.slot, Location.func, PCI_REVISION_ID);
         BAR0_Lo : constant Unsigned_32 := pciReadConfig32
           (Location.bus, Location.slot, Location.func, 16#10#);
         BAR0_Hi : constant Unsigned_32 := pciReadConfig32
           (Location.bus, Location.slot, Location.func, 16#14#);
         BAR2_Lo : constant Unsigned_32 := pciReadConfig32
           (Location.bus, Location.slot, Location.func, 16#18#);
         BAR2_Hi : constant Unsigned_32 := pciReadConfig32
           (Location.bus, Location.slot, Location.func, 16#1C#);
         BAR5_Lo : constant Unsigned_32 := pciReadConfig32
           (Location.bus, Location.slot, Location.func, 16#24#);
         BAR0 : constant Unsigned_64 :=
           Unsigned_64 (BAR0_Lo and 16#FFFF_FFF0#) or Shift_Left (Unsigned_64 (BAR0_Hi), 32);
         BAR2 : constant Unsigned_64 :=
           Unsigned_64 (BAR2_Lo and 16#FFFF_FFF0#) or Shift_Left (Unsigned_64 (BAR2_Hi), 32);
         BAR5 : constant Unsigned_64 := Unsigned_64 (BAR5_Lo and 16#FFFF_FFF0#);
      begin
         --  Config reads only: never probe BAR sizes or disrupt UEFI GOP.
         debugPrint ("radeon-gpu: PCI " & Hex (Unsigned_64 (Location.bus), 2)
           & ":" & Hex (Unsigned_64 (Location.slot), 2) & "."
           & Hex (Unsigned_64 (Location.func), 1) & " device=1002:"
           & Hex (Unsigned_64 (Device), 4) & " rev=" & Hex (Unsigned_64 (Rev), 2)
           & " cmd=" & Hex (Unsigned_64 (Command), 4) & LF);
         debugPrint ("radeon-gpu: BAR0(VRAM)=" & Hex (BAR0, 16)
           & " BAR2(DB)=" & Hex (BAR2, 16)
           & " BAR5(MMIO)=" & Hex (BAR5, 8) & LF);
      end Report_Radeon_Display;

      procedure printHexNibble (value : Unsigned_8) is
         hexCharacters : constant String := "0123456789ABCDEF";
      begin
         debugPrint
           ("" & hexCharacters (Natural (value and 16#0F#) + 1));
      end printHexNibble;

      procedure printHex8 (value : Unsigned_8) is
      begin
         printHexNibble (Shift_Right (value, 4));
         printHexNibble (value);
      end printHex8;

      procedure printHex16 (value : Unsigned_16) is
      begin
         printHex8 (Unsigned_8 (Shift_Right (value, 8)));
         printHex8 (Unsigned_8 (value and 16#FF#));
      end printHex16;

      procedure observeFunction
        (bus   : Unsigned_8;
         pSlot : Unsigned_8;
         func  : Unsigned_8)
      is
         vendorID  : constant Unsigned_16 :=
           pciReadConfig16 (bus, pSlot, func, PCI_VENDOR_ID);
         deviceID  : Unsigned_16;
         classCode : Unsigned_16;
         progIf    : Unsigned_8;
         location  : constant PCIDeviceInfo :=
           (found => True, bus => bus, slot => pSlot, func => func);
         observedKind : CuBit.Devices.Device_Kind :=
           CuBit.Devices.Other_Device;
      begin
         if vendorID = 16#FFFF# then
            return;
         end if;

         deviceID := pciReadConfig16 (bus, pSlot, func, 2);
         classCode := Unsigned_16
           (Shift_Right
              (pciReadConfig32 (bus, pSlot, func, PCI_CLASS_DEVICE), 16)
            and 16#FFFF#);
         progIf := pciReadConfig8 (bus, pSlot, func, PCI_PROG_IF);

         debugPrint ("devmgr: PCI ");
         printHex8 (bus);
         debugPrint (":");
         printHex8 (pSlot);
         debugPrint (".");
         printHexNibble (func);
         debugPrint (" vendor=");
         printHex16 (vendorID);
         debugPrint (" device=");
         printHex16 (deviceID);
         debugPrint (" class=");
         printHex16 (classCode);
         debugPrint (" prog-if=");
         printHex8 (progIf);

         --  What kind of device it is, for the Devices app. Which driver
         --  drives it is the drivers' declared matches' decision
         --  (Bind_Devices), not this classification's.
         case Unsigned_8 (Shift_Right (classCode, 8)) is
            when CLASS_BASE_STORAGE => observedKind := CuBit.Devices.Storage_Controller;
            when CLASS_BASE_NETWORK => observedKind := CuBit.Devices.Network_Controller;
            when CLASS_BASE_DISPLAY => observedKind := CuBit.Devices.Display_Controller;
            when CLASS_BASE_MULTIMEDIA =>
               if classCode = CLASS_MULTIMEDIA_HDA then
                  observedKind := CuBit.Devices.Audio_Controller;
               end if;
            when CLASS_BASE_SERIAL_BUS =>
               if classCode = CLASS_SERIAL_USB and then progIf = PCI_PROG_IF_XHCI then
                  observedKind := CuBit.Devices.USB_Controller;
               end if;
            when others => null;
         end case;

         if inventoryCount < inventory'Length then
            declare
               Hdr : constant Unsigned_8 := pciReadConfig8 (bus, pSlot, func, PCI_HEADER_TYPE);
               Is_Gen : constant Boolean := (Hdr and 16#7F#) = 0;
            begin
               inventoryCount := inventoryCount + 1;
               inventory (inventoryCount) :=
                 (location    => location,
                  vendorID    => vendorID,
                  deviceID    => deviceID,
                  classCode   => classCode,
                  progIf      => progIf,
                  revisionID  => pciReadConfig8 (bus, pSlot, func, 16#08#),
                  headerType  => Hdr,
                  subVendorID => (if Is_Gen then pciReadConfig16 (bus, pSlot, func, 16#2C#) else 0),
                  subDeviceID => (if Is_Gen then pciReadConfig16 (bus, pSlot, func, 16#2E#) else 0),
                  commandReg  => pciReadConfig16 (bus, pSlot, func, PCI_COMMAND),
                  statusReg   => pciReadConfig16 (bus, pSlot, func, 16#06#),
                  irqLine     => pciReadConfig8 (bus, pSlot, func, 16#3C#),
                  irqPin      => pciReadConfig8 (bus, pSlot, func, 16#3D#),
                  kind        => observedKind,
                  interrupts  => Interrupt_Facts_Of (location),
                  others      => <>);
            end;
         else
            inventoryOverflow := True;
         end if;

         debugPrint (LF & "");
         --  Its memory decode, claimed for devices before any driver starts.
         Claim_PCI_Memory (location, vendorID, deviceID, classCode);
         --  Bus mastering off until a driver is bound (IOMMU-001): every
         --  binding turns it on with the function's DMA domain. Left alone:
         --  bridges (they forward their devices' DMA), display controllers
         --  (the firmware scanout may be live) and USB controllers (firmware
         --  legacy emulation runs until the xHCI driver's BIOS handoff).
         declare
            Command : constant Unsigned_16 := pciReadConfig16 (bus, pSlot, func, PCI_COMMAND);
         begin
            if (pciReadConfig8 (bus, pSlot, func, PCI_HEADER_TYPE) and PCI_HEADER_LAYOUT_MASK)
                 = PCI_HEADER_GENERAL
              and then Unsigned_8 (Shift_Right (classCode, 8)) /= CLASS_BASE_DISPLAY
              and then classCode /= CLASS_SERIAL_USB
              and then (Command and PCI_COMMAND_BUS_MASTER) /= 0
            then
               pciWriteConfig16 (bus, pSlot, func, PCI_COMMAND,
                                 Command and not PCI_COMMAND_BUS_MASTER);
               debugPrint ("devmgr: PCI " & Hex (Unsigned_64 (bus), 2) & ":"
                 & Hex (Unsigned_64 (pSlot), 2) & "." & Hex (Unsigned_64 (func), 1)
                 & " bus mastering off until bound" & LF);
            end if;
         end;
         if vendorID = 16#8086# and then Shift_Right (classCode, 8) = 3 then
            Report_Intel_Display (location, deviceID, classCode);
         elsif PCI_BAR_Extents.Is_AMD_APU_Display (vendorID, deviceID) then
            Report_Radeon_Display (location, deviceID, classCode);
         end if;
      end observeFunction;

      vendorID  : Unsigned_16;
      lastFunc  : Unsigned_8;
      maxBus    : Unsigned_8 := (if Use_ECAM then 0 else 255);
      bus       : Unsigned_8 := 0;
   begin
      --  PCI devices on real machines are not confined to bus zero or
      --  function zero.  Probe every bus, and probe functions 1..7 only when
      --  function zero advertises a multifunction device.  Configuration
      --  reads for absent buses and slots return 0xFFFF.
      loop
         for pSlot in Unsigned_8 range 0 .. 31 loop
            vendorID := pciReadConfig16 (bus, pSlot, 0, PCI_VENDOR_ID);
            if vendorID /= 16#FFFF# then
               if (pciReadConfig8 (bus, pSlot, 0, PCI_HEADER_TYPE) and
                   PCI_HEADER_MULTIFUNCTION) /= 0
               then
                  lastFunc := 7;
               else
                  lastFunc := 0;
               end if;

               for func in Unsigned_8 range 0 .. lastFunc loop
                  if (pciReadConfig8 (bus, pSlot, func, PCI_HEADER_TYPE) and
                      PCI_HEADER_LAYOUT_MASK) = PCI_HEADER_BRIDGE
                  then
                     declare
                        Sub_Bus : constant Unsigned_8 :=
                          pciReadConfig8 (bus, pSlot, func, 16#1A#);
                     begin
                        if Sub_Bus > maxBus then
                           maxBus := Sub_Bus;
                        end if;
                     end;
                  end if;
                  observeFunction (bus, pSlot, func);
               end loop;
            end if;
         end loop;
         exit when bus >= maxBus;
         bus := bus + 1;
      end loop;
      Claim_Display_Memory;
   end scanPCI;

   ---------------------------------------------------------------------------
   --  Discover ACPI platform xHCI controllers (HID = "PNP0D10") from DSDT.
   --  Supports both:
   --    1) Raspberry Pi 5 RP1 bridge (Device RP1B with firmware-patched PBAR
   --       and _CCA, containing XHC0/XHC1 PNP0D10 children at PBAR + offset),
   --    2) Generic static ACPI PNP0D10 QWordMemory / Memory32Fixed devices.
   ---------------------------------------------------------------------------
   procedure Discover_ACPI_Platform_XHCI is
      package WT renames CuBit.Firmware_Snapshot.Whole_Tables;
      use type WT.Read_Status;
      use type Devmgr_Memory_Claims.Claim_Result;

      Tables : constant CuBit.Firmware_Snapshot.Authority :=
        CuBit.Firmware_Snapshot.Held (Root.Firmware_Snapshot_Root);
      Table  : CuBit.Firmware_Snapshot.Table_ID;
      Bytes  : WT.Table_Bytes;
      Status : WT.Read_Status;
      PAGE_BYTES            : constant Unsigned_64 := 4096;
      XHCI_Manifest_Reg_Max : constant Unsigned_64 := 65536;
      RP1_Unpatched_PBAR    : constant Unsigned_64 := 16#ABCD_EF01_2345_6789#;
      Platform_Bus          : constant Unsigned_8 := 16#FE#;
   begin
      WT.Find (Tables, "DSDT", Table, Bytes, Status);
      if Status /= WT.Found or else Bytes < 40 then
         return;
      end if;

      declare
         Data : WT.Byte_Array (1 .. Bytes);

         function LE32 (I : Positive) return Unsigned_32 is
           (Unsigned_32 (Data (I))
            or Shift_Left (Unsigned_32 (Data (I + 1)), 8)
            or Shift_Left (Unsigned_32 (Data (I + 2)), 16)
            or Shift_Left (Unsigned_32 (Data (I + 3)), 24));

         function LE64 (I : Positive) return Unsigned_64 is
           (Unsigned_64 (LE32 (I)) or Shift_Left (Unsigned_64 (LE32 (I + 4)), 32));

         function Match_Bytes (Pos : Positive; Pat : WT.Byte_Array) return Boolean is
         begin
            if Pos + Pat'Length - 1 > Data'Last then
               return False;
            end if;
            for K in 0 .. Pat'Length - 1 loop
               if Data (Pos + K) /= Pat (Pat'First + K) then
                  return False;
               end if;
            end loop;
            return True;
         end Match_Bytes;

         function Find_Pattern (From, Limit : Positive; Pat : WT.Byte_Array) return Natural is
         begin
            if Limit < From or else Limit - From + 1 < Pat'Length then
               return 0;
            end if;
            for P in From .. Limit - Pat'Length + 1 loop
               if Match_Bytes (P, Pat) then
                  return P;
               end if;
            end loop;
            return 0;
         end Find_Pattern;

         function Decode_Device_Bounds
           (Dev_Pos : Positive;
            Name_At : out Positive;
            End_At  : out Positive) return Boolean
         is
            B0    : Unsigned_8;
            Extra : Natural;
            PLen  : Natural;
         begin
            Name_At := Dev_Pos;
            End_At  := Dev_Pos;
            if Dev_Pos + 6 > Data'Last
              or else Data (Dev_Pos) /= 16#5B#
              or else Data (Dev_Pos + 1) /= 16#82#
            then
               return False;
            end if;
            B0 := Data (Dev_Pos + 2);
            Extra := Natural (Shift_Right (B0, 6));
            if Dev_Pos + 2 + Extra + 4 > Data'Last then
               return False;
            end if;
            if Extra = 0 then
               PLen := Natural (B0 and 16#3F#);
            else
               PLen := Natural (B0 and 16#0F#);
               for K in 1 .. Extra loop
                  PLen := PLen + Natural (Data (Dev_Pos + 2 + K)) * (2 ** (4 + 8 * (K - 1)));
               end loop;
            end if;
            if PLen < 5 + Extra then
               return False;
            end if;
            Name_At := Dev_Pos + 3 + Extra;
            End_At  := Natural'Min (Data'Last, Dev_Pos + 1 + PLen);
            return Name_At + 3 <= End_At;
         end Decode_Device_Bounds;

         procedure Register_Platform_XHCI
           (Base_Phys   : Unsigned_64;
            Region_Len  : Unsigned_64;
            UID         : Unsigned_8;
            Coherent    : Boolean;
            Vendor_ID   : Unsigned_16;
            Device_ID   : Unsigned_16)
         is
            Clamped  : constant Unsigned_64 :=
              Unsigned_64'Min (Unsigned_64'Max (Region_Len, PAGE_BYTES), XHCI_Manifest_Reg_Max);
            Pages    : constant Unsigned_64 := (Clamped + PAGE_BYTES - 1) / PAGE_BYTES;
            First_Pg : constant Unsigned_64 := Base_Phys / PAGE_BYTES;
            End_Pg   : constant Unsigned_64 := First_Pg + Pages;
            Claim_R  : Devmgr_Memory_Claims.Claim_Result;
            Report   : Ledgers.Capacity_Report;
            Loc      : constant PCIDeviceInfo :=
              (found => True, bus => Platform_Bus, slot => 0, func => UID and 16#07#);
         begin
            if Base_Phys = 0 or else (Base_Phys mod PAGE_BYTES) /= 0
              or else Pages = 0
              or else End_Pg > Devmgr_Memory_Claims.Page_Limit
            then
               return;
            end if;
            --  Skip duplicates if already registered
            for K in 1 .. inventoryCount loop
               if inventory (K).isPlatformMMIO and then inventory (K).platformPhys = Base_Phys then
                  return;
               end if;
            end loop;
            if inventoryCount = inventory'Length then
               inventoryOverflow := True;
               return;
            end if;

            Devmgr_Authority.Claim_Device_Pages (First_Pg, End_Pg, Claim_R, Report);
            if Claim_R /= Devmgr_Memory_Claims.Granted then
               debugPrint ("devmgr: ACPI PNP0D10 xHCI claim refused at " &
                           Devmgr_Bindings.Hex (Base_Phys, 16) & LF);
               return;
            end if;
            PCI_Extents_Claimed := PCI_Extents_Claimed + 1;

            inventoryCount := inventoryCount + 1;
            inventory (inventoryCount) :=
              (location       => Loc,
               vendorID       => Vendor_ID,
               deviceID       => Device_ID,
               classCode      => 16#0C03#,
               progIf         => 16#30#,
               kind           => CuBit.Devices.USB_Controller,
               interrupts     => (others => <>),
               isPlatformMMIO => True,
               platformPhys   => Base_Phys,
               platformSize   => Pages * PAGE_BYTES,
               dmaNonCoherent => not Coherent,
               bars           =>
                 [0 => (Base => Base_Phys, Size => Pages * PAGE_BYTES,
                        Flags => CuBit.Devices.BAR_FLAG_PRESENT or CuBit.Devices.BAR_FLAG_64BIT),
                  others => (others => <>)],
               others         => <>);
            debugPrint ("devmgr: ACPI PNP0D10 xHCI uid=" & Unsigned_8'Image (UID) &
                        " base=" & Devmgr_Bindings.Hex (Base_Phys, 16) &
                        " size=" & Devmgr_Bindings.Hex (Pages * PAGE_BYTES, 8) &
                        (if Coherent then " cca=1" else " cca=0 (non-coherent)") & LF);
         end Register_Platform_XHCI;

         --  AML byte patterns (ASCII / ACPI 6.5)
         Pat_RP1B    : constant WT.Byte_Array (1 .. 4) := [16#52#, 16#50#, 16#31#, 16#42#]; --  "RP1B"
         Pat_PBAR    : constant WT.Byte_Array (1 .. 6) := [16#08#, 16#50#, 16#42#, 16#41#, 16#52#, 16#0E#];
         Pat_CCA     : constant WT.Byte_Array (1 .. 5) := [16#08#, 16#5F#, 16#43#, 16#43#, 16#41#];
         Pat_HID_XHC : constant WT.Byte_Array (1 .. 14) :=
           [16#08#, 16#5F#, 16#48#, 16#49#, 16#44#, 16#0D#,
            16#50#, 16#4E#, 16#50#, 16#30#, 16#44#, 16#31#, 16#30#, 16#00#]; --  Name(_HID, "PNP0D10")
         Pat_UID     : constant WT.Byte_Array (1 .. 5) := [16#08#, 16#5F#, 16#55#, 16#49#, 16#44#];
         Pat_Add_PB  : constant WT.Byte_Array (1 .. 6) := [16#72#, 16#50#, 16#42#, 16#41#, 16#52#, 16#0C#];
         Pat_LE00    : constant WT.Byte_Array (1 .. 4) := [16#4C#, 16#45#, 16#30#, 16#30#];
         Pat_QWord   : constant WT.Byte_Array (1 .. 3) := [16#8A#, 16#2B#, 16#00#];
         Pat_Mem32   : constant WT.Byte_Array (1 .. 3) := [16#86#, 16#09#, 16#00#];

         RP1_First : Natural := 0;
         RP1_Last  : Natural := 0;
         Pos       : Positive := 37;
         Next_UID  : Unsigned_8 := 0;
      begin
         WT.Copy (Tables, Table, Data, Status);
         if Status /= WT.Found then
            return;
         end if;

         while Pos + 6 <= Data'Last loop
            if Data (Pos) = 16#5B# and then Data (Pos + 1) = 16#82# then
               declare
                  Name_At, End_At : Positive;
               begin
                  if Decode_Device_Bounds (Pos, Name_At, End_At) then
                     if Match_Bytes (Name_At, Pat_RP1B) then
                        --  Raspberry Pi 5 RP1 bridge container
                        RP1_First := Pos;
                        RP1_Last  := End_At;
                        declare
                           PB_Pos   : constant Natural := Find_Pattern (Name_At + 4, End_At, Pat_PBAR);
                           CCA_Pos  : constant Natural := Find_Pattern (Name_At + 4, End_At, Pat_CCA);
                           PBAR     : Unsigned_64 := 0;
                           Coherent : Boolean := False;
                           Sub_Pos  : Positive := Name_At + 4;
                        begin
                           if PB_Pos > 0 and then PB_Pos + 13 <= End_At then
                              PBAR := LE64 (PB_Pos + 6);
                           end if;
                           if CCA_Pos > 0 and then CCA_Pos + 5 <= End_At then
                              Coherent := Data (CCA_Pos + 5) = 16#01#;
                           end if;
                           if PBAR /= 0 and then PBAR /= RP1_Unpatched_PBAR
                             and then (PBAR mod PAGE_BYTES) = 0
                           then
                              debugPrint ("devmgr: ACPI RP1B bridge PBAR=" &
                                          Devmgr_Bindings.Hex (PBAR, 16) &
                                          (if Coherent then " cca=1" else " cca=0") & LF);
                              while Sub_Pos + 6 <= End_At loop
                                 if Data (Sub_Pos) = 16#5B# and then Data (Sub_Pos + 1) = 16#82# then
                                    declare
                                       C_Name, C_End : Positive;
                                    begin
                                       if Decode_Device_Bounds (Sub_Pos, C_Name, C_End)
                                         and then C_End <= End_At
                                       then
                                          if Find_Pattern (C_Name + 4, C_End, Pat_HID_XHC) > 0 then
                                             declare
                                                UID_Pos : constant Natural :=
                                                  Find_Pattern (C_Name + 4, C_End, Pat_UID);
                                                Add_Pos : constant Natural :=
                                                  Find_Pattern (C_Name + 4, C_End, Pat_Add_PB);
                                                LE_Pos  : constant Natural :=
                                                  Find_Pattern (C_Name + 4, C_End, Pat_LE00);
                                                UID_Val : Unsigned_8 := Next_UID;
                                                Offset  : Unsigned_64 := 0;
                                                Reg_Len : Unsigned_64 := XHCI_Manifest_Reg_Max;
                                             begin
                                                if UID_Pos > 0 and then UID_Pos + 5 <= C_End then
                                                   if Data (UID_Pos + 5) = 16#00# then
                                                      UID_Val := 0;
                                                   elsif Data (UID_Pos + 5) = 16#01# then
                                                      UID_Val := 1;
                                                   elsif Data (UID_Pos + 5) = 16#0A#
                                                     and then UID_Pos + 6 <= C_End
                                                   then
                                                      UID_Val := Data (UID_Pos + 6);
                                                   end if;
                                                end if;
                                                if Add_Pos > 0 and then Add_Pos + 9 <= C_End then
                                                   Offset := Unsigned_64 (LE32 (Add_Pos + 6));
                                                end if;
                                                if LE_Pos >= 6 and then Data (LE_Pos - 6) = 16#70#
                                                  and then Data (LE_Pos - 5) = 16#0C#
                                                then
                                                   Reg_Len := Unsigned_64 (LE32 (LE_Pos - 4));
                                                end if;
                                                if Offset /= 0 then
                                                   Register_Platform_XHCI
                                                     (Base_Phys  => PBAR + Offset,
                                                      Region_Len => Reg_Len,
                                                      UID        => UID_Val,
                                                      Coherent   => Coherent,
                                                      Vendor_ID  => 16#1DE4#,
                                                      Device_ID  => 16#0001#);
                                                   Next_UID := Next_UID + 1;
                                                end if;
                                             end;
                                          end if;
                                          Sub_Pos := C_End + 1;
                                       else
                                          Sub_Pos := Sub_Pos + 1;
                                       end if;
                                    end;
                                 else
                                    Sub_Pos := Sub_Pos + 1;
                                 end if;
                              end loop;
                           end if;
                        end;
                        Pos := End_At + 1;
                     elsif (RP1_First = 0 or else Pos < RP1_First or else Pos > RP1_Last)
                       and then Find_Pattern (Name_At + 4, End_At, Pat_HID_XHC) > 0
                     then
                        --  Generic static ACPI PNP0D10 controller (non-RP1 ARM64 platforms)
                        declare
                           QW_Pos   : constant Natural := Find_Pattern (Name_At + 4, End_At, Pat_QWord);
                           M32_Pos  : constant Natural := Find_Pattern (Name_At + 4, End_At, Pat_Mem32);
                           CCA_Pos  : constant Natural := Find_Pattern (Name_At + 4, End_At, Pat_CCA);
                           Coherent : Boolean := True;
                           Base_P   : Unsigned_64 := 0;
                           Len_P    : Unsigned_64 := 0;
                        begin
                           if CCA_Pos > 0 and then CCA_Pos + 5 <= End_At then
                              Coherent := Data (CCA_Pos + 5) /= 16#00#;
                           end if;
                           if QW_Pos > 0 and then QW_Pos + 45 <= End_At then
                              Base_P := LE64 (QW_Pos + 14);
                              Len_P  := LE64 (QW_Pos + 38);
                           elsif M32_Pos > 0 and then M32_Pos + 11 <= End_At then
                              Base_P := Unsigned_64 (LE32 (M32_Pos + 4));
                              Len_P  := Unsigned_64 (LE32 (M32_Pos + 8));
                           end if;
                           if Base_P /= 0 and then Len_P >= PAGE_BYTES then
                              Register_Platform_XHCI
                                (Base_Phys  => Base_P,
                                 Region_Len => Len_P,
                                 UID        => Next_UID,
                                 Coherent   => Coherent,
                                 Vendor_ID  => 16#0000#,
                                 Device_ID  => 16#0000#);
                              Next_UID := Next_UID + 1;
                           end if;
                        end;
                        Pos := End_At + 1;
                     else
                        Pos := Name_At + 4;
                     end if;
                  else
                     Pos := Pos + 1;
                  end if;
               end;
            else
               Pos := Pos + 1;
            end if;
         end loop;
      end;
   end Discover_ACPI_Platform_XHCI;

   ---------------------------------------------------------------------------
   -- Spawn a service from the CPIO initrd.
   -- Returns new PID, or 0 on failure.
   ---------------------------------------------------------------------------
   type Declared_System_Volume is
     (No_Declared_Volume, Volume_Any, Volume_NVMe, Volume_UFS);

   Optical_Storage_Ready : Boolean := False;
   Declared_Volume       : Declared_System_Volume := No_Declared_Volume;
   ATA_Storage_Ready     : Boolean := False;
   NVMe_Storage_Ready    : Boolean := False;
   UFS_Storage_Ready     : Boolean := False;

   function Installed_System_Storage_Ready return Boolean is
     (case Declared_Volume is
        when No_Declared_Volume => False,
        when Volume_Any         =>
          UFS_Storage_Ready or else NVMe_Storage_Ready or else ATA_Storage_Ready,
        when Volume_NVMe        => NVMe_Storage_Ready,
        when Volume_UFS         => UFS_Storage_Ready);

   --  An xHCI driver's bring-up report (XHCI_Bring_Up_Report), wherever
   --  devmgr receives: True when From is an xhci.drv instance whose report
   --  is pending and Msg is it (answered and acted on here).
   function XHCI_Report (From : Process_ID; Msg : Message) return Boolean;
   --  An xhci.drv instance's USB disk report (CuBit.Disk_Presence, FS-034),
   --  wherever devmgr receives: noted and answered. Its boot disks report
   --  after its bring-up report, while devmgr's startup may still be
   --  waiting on other drivers; taken there too, each is attached once
   --  devmgr's loop runs (Pump_USB_Disks).
   procedure Take_Disk_Report (From : Process_ID; Msg : Message);
   --  Before devmgr needs what USB storage may hold (a boot image missing
   --  from the initrd, intel-gpu's firmware, procmgr's programs): receive
   --  until every accepted xHCI controller has reported, answering what
   --  arrives meanwhile as waitReady does, for at most
   --  XHCI_Bring_Up_Wait_Ms. The controllers come up side by side while
   --  devmgr starts everything else.
   procedure Await_XHCI_Bring_Ups;
   --  A ceiling, not an expected time: a controller enumerating several
   --  devices that each run into a control-transfer timeout (5 s, as
   --  Linux's USB_CTRL_GET_TIMEOUT). Past it boot goes on, and the
   --  controller's devices attach when its report arrives.
   XHCI_Bring_Up_Wait_Ms : constant := 10_000;

   Boot_Buffer : System.Address := System.Null_Address;
   Boot_Loan : CuBit.Memory_Loans.Buffer;
   Boot_Granted : Boolean := False;
   Boot_Read_Policy : Boolean := False;
   Boot_Buffer_Bytes : constant Unsigned_64 := 8 * 1024 * 1024;
   --  SYSCALL_SPAWN refuses addresses inside the memory-object aperture
   --  (Process.User_Memory.Admitted), so optical ELF images read through
   --  Boot_Loan are copied into an owned reservation before DL.Spawn.
   Boot_Spawn_Base      : Unsigned_64 := 0;
   Boot_Spawn_Committed : Unsigned_64 := 0;
   --  devmgr's own endpoints to the filesystem and config services (the
   --  SPAWN endpoints of those children).
   Filesystem_Endpoint : H.Endpoint := H.No_Endpoint;
   Config_Endpoint     : H.Endpoint := H.No_Endpoint;

   function Read_Boot_Image (Name : String) return Unsigned_64 is
      Request : Message;
      Tag : MessageTag;
      Size, Read_Bytes : Unsigned_64;
      Handle : CuBit.Filesystems.File_Handle;
   begin
      if not (Optical_Storage_Ready or else Installed_System_Storage_Ready)
        or else Name'Length not in 1 .. 256
      then
         return 0;
      end if;
      if not Boot_Granted then
         CuBit.Memory_Loans.Create_Mapped (Boot_Buffer_Bytes / 4096, Boot_Loan, Boot_Granted);
         if not Boot_Granted then return 0; end if;
         Boot_Buffer := Boot_Loan.Base;
      end if;
      if not Boot_Read_Policy then
         declare
            Policy : CuBit.File_Access.Wire_Bytes
              (1 .. CuBit.File_Access.Wire_Entry_Bytes)
              with Import, Address => Boot_Buffer;
         begin
            CuBit.Filesystems.Access_Control.Encode_Single_Scope
              (Prefix => "",
               Rights => [CuBit.File_Access.Read_Objects => True, others => False],
               Data   => Policy);
         end;
         Request := CuBit.Filesystems.Access_Control.Set_Scoped_Profile_Request
           (Target      => Registered_Driver (DRIVER_DEVMGR),
            Domain      => Domain_Identities.System_Domain,
            Entry_Count => 1);
         Tag := CuBit.Memory_Loans.Call_Lending
           (Filesystem_Endpoint, Request, Boot_Loan, Writable => False,
            Deadline => CuBit.Messages.Wait_Forever);
         if Tag.label /= REPLY_OK then return 0; end if;
         Boot_Read_Policy := True;
      end if;
      declare
         Path : String (1 .. Name'Length) with Import, Address => Boot_Buffer;
      begin
         Path := Name;
      end;
      Request := CuBit.Filesystems.Open_Request
        (CuBit.Filesystems.Nonempty_Path_Byte_Count (Name'Length));
      Tag := CuBit.Memory_Loans.Call_Lending
        (Filesystem_Endpoint, Request, Boot_Loan, Writable => False,
         Deadline => CuBit.Messages.Wait_Forever);
      declare
         Open_Info : CuBit.Filesystems.Open_Reply;
         Open_OK   : Boolean;
         Got       : Unsigned_64;
         Read_OK   : Boolean;
         Close_OK  : Boolean;
      begin
         CuBit.Filesystems.Decode_Open_Reply (Tag, Request, Open_Info, Open_OK);
         if not Open_OK then return 0; end if;
         Handle := Open_Info.Handle;
         Size := Open_Info.Size_Bytes;
         Read_Bytes := 0;
         if Size in 1 .. Boot_Buffer_Bytes then
            Request := CuBit.Filesystems.Read_Request (Handle, Size);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Filesystem_Endpoint, Request, Boot_Loan, Writable => True,
               Deadline => CuBit.Messages.Wait_Forever);
            CuBit.Filesystems.Decode_Transfer_Reply (Tag, Request, Size, Got, Read_OK);
            if Read_OK and then Got = Size then Read_Bytes := Size; end if;
         end if;
         Request := CuBit.Filesystems.Close_Request (Handle);
         Tag := capCall (Filesystem_Endpoint, Request, CuBit.Messages.Wait_Forever);
         CuBit.Filesystems.Decode_OK_Reply (Tag, Request, Close_OK);
         if not Close_OK then return 0; end if;
      end;
      if Read_Bytes > 0 then
         declare
            Needed : constant Unsigned_64 := CuBit.Owned_Reservations.Page_Round (Read_Bytes);
         begin
            if Needed = 0 or else Needed > Boot_Buffer_Bytes then
               return 0;
            end if;
            if Boot_Spawn_Base = 0 then
               Boot_Spawn_Base := CuBit.Owned_Reservations.Reserve (Boot_Buffer_Bytes);
               if Boot_Spawn_Base = 0 then
                  return 0;
               end if;
            end if;
            if Needed > Boot_Spawn_Committed then
               if not CuBit.Owned_Reservations.Change
                 (Boot_Spawn_Base + Boot_Spawn_Committed,
                  Needed - Boot_Spawn_Committed,
                  CuBit.Owned_Reservations.Commit)
               then
                  return 0;
               end if;
               Boot_Spawn_Committed := Needed;
            end if;
            CuBit.Memory_Loans.Revoke_Peers (Boot_Loan);
            declare
               type Byte_Buf is array (1 .. Natural (Read_Bytes)) of Unsigned_8;
               Src : Byte_Buf with Import, Address => Boot_Buffer;
               Dst : Byte_Buf with Import, Address => To_Address (Integer_Address (Boot_Spawn_Base));
            begin
               Dst := Src;
            end;
         end;
      end if;
      return Read_Bytes;
   end Read_Boot_Image;

   --  Refused maps and mints reach logstore once it runs (the kernel's own
   --  "kernel: device-memory denied" record says why).
   --  logstore's untagged endpoint, once procmgr offered it
   --  (CuBit.Service_Exchange.Available), and the desktop's.
   Logstore_Endpoint : H.Endpoint := H.No_Endpoint;
   Desktop_Endpoint  : H.Endpoint := H.No_Endpoint;
   Secrets_Endpoint  : H.Endpoint := H.No_Endpoint;
   function Logstore return H.Endpoint is (Logstore_Endpoint);
   --  Who each child is, for logstore (LOG-003): its records keep its name
   --  after it exits.
   package Sources is new Source_Notices
     (Issuance => CuBit.Log_Sources.Device_Manager_Issuance, Collector => Logstore);

   ---------------------------------------------------------------------------
   --  Spawn a program from the boot image (or, for optical boot, the
   --  filesystem) suspended: No_Child on failure. What it is given is
   --  decided before it runs (Devmgr_Launches).
   ---------------------------------------------------------------------------
   function spawnFromBootStorage (name : String) return DL.Child
   is
      idx  : Natural;
      addr : Unsigned_64;
      size : Unsigned_64;
      Spawned : DL.Child;
   begin
      idx := Cpio.findFile (cpioArchive, name);
      if idx >= cpioArchive.count then
         --  Not in the initrd: read directly from an already-ready installed
         --  system volume (@system) or optical medium (@cd:0). Only wait on
         --  xHCI bring-up when booting from live optical storage (where @cd:0
         --  may still be enumerating on USB).
         size := Read_Boot_Image (name);
         if size = 0 and then not Installed_System_Storage_Ready then
            Await_XHCI_Bring_Ups;
            size := Read_Boot_Image (name);
         end if;
         if size = 0 then
            debugPrint ("devmgr: boot image unavailable: " & name & LF);
            return DL.No_Child;
         end if;
         addr := Boot_Spawn_Base;
         debugPrint ("devmgr: loaded from filesystem: " & name & LF);
      else
         addr := INITRD_BASE +
                 cpioArchive.files (idx).dataOff;
         size := cpioArchive.files (idx).dataSize;
      end if;
      Spawned := DL.Spawn (name, To_Address (Integer_Address (addr)), size);
      --  A driver's own .cubit.devices must say what the image's driver
      --  index bound it by (HW-002): an index cannot bind a driver to a
      --  device the driver never declared.
      if Spawned /= DL.No_Child then
         declare
            Driver : constant CCL.Device_Index.Driver_Count := Devmgr_Bindings.Driver_Named (name);
            Own : constant CCL.Device_Sections.Match_Table := DL.Devices_Of (Spawned);
         begin
            if (if Driver = 0 then Own.Count > 0
                else not Devmgr_Bindings.Agrees (Driver, Own))
            then
               debugPrint ("devmgr: " & name & " declares devices other than the image's " &
                           "driver index lists; not started" & LF);
               DL.Abandon (Spawned);
               return DL.No_Child;
            end if;
         end;
         --  devmgr reads no package identity: the program's name says who.
         Sources.Started (DL.PID (Spawned), "", name);
      end if;
      return Spawned;
   end spawnFromBootStorage;

   function PID_Of (Item : DL.Child) return Process_ID is
     (if Item = DL.No_Child then No_Process else DL.PID (Item));

   ---------------------------------------------------------------------------
   -- Mint a capability into a target process
   ---------------------------------------------------------------------------
   package Warnings is new Deferred_Warnings
     (Issuance => DLI.Fixed (DLI.Device_Manager), Collector => Logstore, Before_Bind => Sources.Pump);
   --  PCI-BAR-001: acpi.svc's host-bridge snapshot channel.
   package Host_Bridge is new Devmgr_Host_Bridge_Consumer (Report => Warnings.Inform);
   function Hex (Value : Unsigned_64) return String renames Warnings.Hex;
   --  Refused launches (a child's startup entry, spawn, install) as warnings.
   procedure Forward_Launch_Refusals is new DL.Forward_Refusals (Warnings.Warn);

   --  "devmgr: child <name> (<identity>) stopped (killed or faulted)" or
   --  "... exited code N": a driver or service devmgr started has ended.
   --  The kernel's "kernel: process killed" record says why when it faulted.
   Exit_Check_Interval_Ms : constant := 250;
   Next_Exit_Check : Unsigned_64 := 0;
   --  An xhci.drv instance ended: its USB disks go (FS-034).
   procedure USB_Driver_Ended (Child : Process_ID);

   --  GPU-014: devmgr's own entry in the renderer report, the GPU and its
   --  driver, once the GPU drivers have started (Devmgr_Graphics_Report).
   procedure Report_GPU is
      package DGR renames Devmgr_Graphics_Report;
      Facts : DGR.GPU_Facts;
      Bound : constant PCIDeviceInfo :=
        (if intelDev.found then intelDev
         elsif radeonDev.found then radeonDev
         else gpuDev);
      Location : PCIDeviceInfo;
   begin
      Facts.Since := CuBit.Graphics_Report.Milliseconds'Min
        (CuBit.Monotonic.Milliseconds, CuBit.Graphics_Report.Maximum_Milliseconds);
      if intelDev.found then
         Facts.Driver := DGR.Intel_GPU;
         Facts.Running := Intel_Inspection_PID /= No_Process;
      elsif radeonDev.found then
         Facts.Driver := DGR.Radeon_GPU;
         Facts.Running := Radeon_PID /= No_Process;
      elsif gpuDev.found then
         Facts.Driver := DGR.Virtio_GPU;
         Facts.Running := virtioGpuPID /= No_Process;
      end if;
      for I in 1 .. inventoryCount loop
         if inventory (I).kind = CuBit.Devices.Display_Controller
           and then (not Facts.Display_Present or else Same_Location (inventory (I).location, Bound))
         then
            Facts.Display_Present := True;
            Facts.Vendor := inventory (I).vendorID;
            Facts.Device := inventory (I).deviceID;
            Location := inventory (I).location;
            Facts.Location := Shift_Left (CuBit.Graphics_Report.Subject_Id (Location.bus), 8)
              or Shift_Left (CuBit.Graphics_Report.Subject_Id (Location.slot), 3)
              or CuBit.Graphics_Report.Subject_Id (Location.func);
         end if;
      end loop;
      declare
         Item : constant CuBit.Graphics_Report.Report_Entry := DGR.GPU_Entry (Facts);
      begin
         DGR.Post (graphicsReport, Item, DGR.No_Poster);
         debugPrint ("devmgr: renderer report gpu " & CuBit.Graphics_Report.Image (Item.Subject) & " "
                     & CuBit.Graphics_Report.Image (Item.Device) & " "
                     & CuBit.Graphics_Report.Path_Name (Item.Path) & " "
                     & CuBit.Graphics_Report.Reason_Name (Item.Why) & LF);
      end;
   end Report_GPU;

   procedure HID_Driver_Exited (Child : Process_ID);

   procedure Log_Child_Exits (Now : Unsigned_64) is
      Child  : Process_ID;
      Name   : Devmgr_Children.Child_Name;
      Length : Natural;
      Report : CuBit.Child_Exits.Report;
      Found  : Boolean;
      use type CuBit.Child_Exits.Termination_Kind;
   begin
      if Now < Next_Exit_Check then
         return;
      end if;
      Next_Exit_Check := (if Now <= Unsigned_64'Last - Exit_Check_Interval_Ms
                          then Now + Exit_Check_Interval_Ms else Unsigned_64'Last);
      loop
         Devmgr_Children.Take_Next_Exit (Child, Name, Length, Report, Found);
         exit when not Found;
         Sources.Exited (Child);
         USB_Driver_Ended (Child);
         HID_Driver_Exited (Child);
         DL.Forget_Introductions (Child);
         declare
            Line : constant String :=
              "devmgr: child " & Name (1 .. Length) & " (" & Hex (To_Word (Child)) & ") " &
              (if Report.Kind = CuBit.Child_Exits.Stopped
               then "stopped (killed or faulted)"
               else "exited code" & Unsigned_64'Image (Report.Code) &
                 --  The GPU viewer's codes say why it ended.
                 (if Child = GPU_Viewer_PID and then GPU_Viewer_PID /= No_Process
                  then " (" & GP.Exit_Name (Report.Code) & ")" else ""));
         begin
            if Report.Kind = CuBit.Child_Exits.Stopped or else Report.Code /= 0 then
               Warnings.Warn (Line);
            else
               Warnings.Inform (Line);
            end if;
         end;
         --  Its I/O ports are free again (a restarted driver claims them
         --  anew); ACPI windows and other drivers' ports stay.
         declare
            Released : Natural;
         begin
            Ledgers.Release_Owner (Port_Claims, To_Word (Child), Released);
            if Released > 0 then
               debugPrint ("devmgr: ports of " & Name (1 .. Length) & " released:" &
                           Natural'Image (Released) & LF);
            end if;
         end;
      end loop;
   end Log_Child_Exits;


   ---------------------------------------------------------------------------
   -- String comparison (freestanding: can't use "=" which generates memcmp)
   ---------------------------------------------------------------------------
   function strEq (a : String; b : String) return Boolean is
   begin
      if a'Length /= b'Length then
         return False;
      end if;
      for i in 0 .. a'Length - 1 loop
         if a (a'First + i) /= b (b'First + i) then
            return False;
         end if;
      end loop;
      return True;
   end strEq;

   ---------------------------------------------------------------------------
   --  Devices bound by presence (HW-002, docs/device-matching.md). Every
   --  driver in the image is in its driver index; each present device binds
   --  the driver whose declared entry matches it most specifically. One
   --  line per device says which, or that nothing matched.
   ---------------------------------------------------------------------------
   package DS renames CCL.Device_Sections;
   package DI renames CCL.Device_Index;
   use type DI.Binding_Kind;
   use type DI.Decode_Status;
   DEVICE_INDEX_FILE : constant String := "devices.index";
   deviceBindings : array (Inventory_Index) of DI.Binding := [others => (others => <>)];
   --  Platform devices (devmgr's platform catalog). Assumed present: the
   --  PS/2 controller and the CMOS clock (no ACPI/FADT check yet). The
   --  primary ATA channel is present when PCI shows an IDE controller.
   ps2Present, ataPrimaryPresent : Boolean := False;

   function PCI_Function_Of (Item : Inventory_Device) return DS.PCI_Function is
     (Vendor    => Item.vendorID,
      Device    => Item.deviceID,
      Class     => Unsigned_8 (Shift_Right (Item.classCode, 8)),
      Subclass  => Unsigned_8 (Item.classCode and 16#FF#),
      Program   => Item.progIf);

   --  Drivers devmgr has dedicated setup for that start one instance per
   --  bound device, each with its own device's registers, vectors, DMA and
   --  location (Driver_Instance).
   function Starts_Per_Device (Name : String) return Boolean is
     (strEq (Name, "nvme.drv") or else strEq (Name, "xhci.drv")
      or else strEq (Name, "hda.drv") or else strEq (Name, "virtio-net.drv"));

   --  Drivers devmgr has dedicated setup for that start one instance in
   --  all: virtio-gpu, virtio-input and intel-gpu drive one display or
   --  tablet; ata and ps2 are platform devices.
   function Starts_Once (Name : String) return Boolean is
     (strEq (Name, "virtio-gpu.drv") or else strEq (Name, "virtio-input.drv")
      or else strEq (Name, "virtio-9p.drv")
      or else strEq (Name, "virtio-serial.drv")
      or else strEq (Name, "intel-gpu.drv") or else strEq (Name, "radeon-gpu.drv")
      or else strEq (Name, "ata.drv") or else strEq (Name, "ps2.drv"));

   --  Every other PCI driver gets the generic launch (Launch_Generic_PCI).
   function Has_Driver_Setup (Name : String) return Boolean is
     (Starts_Per_Device (Name) or else Starts_Once (Name));

   --  Which of several bound devices a single-instance setup starts: the
   --  first for these, the last in scan order for the rest (as before
   --  HW-002's matching).
   function Starts_First (Name : String) return Boolean is
     (strEq (Name, "virtio-input.drv") or else strEq (Name, "virtio-9p.drv")
      or else strEq (Name, "virtio-serial.drv")
      or else strEq (Name, "intel-gpu.drv")
      or else strEq (Name, "radeon-gpu.drv"));

   --  Whether inventory entry I is bound to driver Name.
   function Bound_To (I : Inventory_Index; Name : String) return Boolean is
     (I <= inventoryCount and then deviceBindings (I).Kind = DI.Bound
      and then Devmgr_Bindings.Driver_Named (Name) /= 0
      and then deviceBindings (I).Driver = Devmgr_Bindings.Driver_Named (Name));

   --  Entry I's place among the devices bound to Name, from 0, in PCI
   --  location order (the scan's order): the instance's stable name
   --  (nvme:0, nvme:1) for one machine's hardware.
   function Ordinal_Of (I : Inventory_Index; Name : String) return Natural is
      Count : Natural := 0;
   begin
      for J in 1 .. I - 1 loop
         if Bound_To (J, Name) then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Ordinal_Of;

   --  The device bound to driver Name: the first one, or the last one
   --  (the PCI scan's order) when Last_Match.
   function Bound_Location (Name : String; Last_Match : Boolean) return PCIDeviceInfo is
      Driver : constant DI.Driver_Count := Devmgr_Bindings.Driver_Named (Name);
      Result : PCIDeviceInfo;
   begin
      if Driver = 0 then
         return Result;
      end if;
      for I in 1 .. inventoryCount loop
         if deviceBindings (I).Kind = DI.Bound and then deviceBindings (I).Driver = Driver then
            Result := inventory (I).location;
            exit when not Last_Match;
         end if;
      end loop;
      return Result;
   end Bound_Location;

   function Location_Text (Location : PCIDeviceInfo) return String is
     (Devmgr_Bindings.Hex (Unsigned_64 (Location.bus), 2) & ":" &
      Devmgr_Bindings.Hex (Unsigned_64 (Location.slot), 2) & "." &
      Devmgr_Bindings.Hex (Unsigned_64 (Location.func), 1));

   function Decimal (Value : Natural) return String is
      Image : constant String := Natural'Image (Value);
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   --  " msi=1/<vectors> msix=1/<table entries>", 0 for an absent one, and
   --  the walk's end when the capability list is broken.
   function Interrupt_Text (F : PCI_Capabilities.Interrupt_Facts) return String is
     (" msi=" & (if F.MSI = PCI_Capabilities.No_Entry then "0" else "1/" & Decimal (F.MSI_Vectors)) &
      " msix=" & (if F.MSIX = PCI_Capabilities.No_Entry then "0" else "1/" & Decimal (F.MSIX_Vectors)) &
      (case F.Status is
          when PCI_Capabilities.Truncated => " caps=truncated",
          when PCI_Capabilities.Looped    => " caps=looped",
          when PCI_Capabilities.No_List | PCI_Capabilities.Complete => ""));

   function Device_Text (Item : Inventory_Device) return String is
     (Location_Text (Item.location) & " " &
      Devmgr_Bindings.Hex (Unsigned_64 (Item.vendorID), 4) & ":" &
      Devmgr_Bindings.Hex (Unsigned_64 (Item.deviceID), 4) & " class " &
      Devmgr_Bindings.Hex (Unsigned_64 (Shift_Right (Item.classCode, 8)), 2) & "." &
      Devmgr_Bindings.Hex (Unsigned_64 (Item.classCode and 16#FF#), 2) & "." &
      Devmgr_Bindings.Hex (Unsigned_64 (Item.progIf), 2));

   --  Whether driver Name is the one bound to platform device P.
   function Platform_Bound (Name : String; P : DS.Platform_Device) return Boolean is
     (Devmgr_Bindings.Driver_Named (Name) /= 0
      and then Devmgr_Bindings.Platform_Driver (P) = Devmgr_Bindings.Driver_Named (Name));

   procedure Bind_Devices is
      Index_File : constant Natural := Cpio.findFile (cpioArchive, DEVICE_INDEX_FILE);
      Status : DI.Decode_Status := DI.Invalid_Length;
      Bound_Total, Unbound_Total : Natural := 0;
      Index : DI.Index;
   begin
      if Index_File < cpioArchive.count
        and then cpioArchive.files (Index_File).dataSize <= DI.MAX_INDEX_BYTES
      then
         declare
            Data : constant DI.Byte_Array (1 .. Natural (cpioArchive.files (Index_File).dataSize))
              with Import, Address => To_Address (Integer_Address
                (INITRD_BASE + cpioArchive.files (Index_File).dataOff));
         begin
            Devmgr_Bindings.Load (Data, Status);
         end;
      end if;
      if Status /= DI.Decoded then
         Warnings.Warn ("devmgr: no valid " & DEVICE_INDEX_FILE & " (" &
           DI.Status_Name (Status) & "); no driver is bound");
         return;
      end if;
      Index := Devmgr_Bindings.Index;
      for I in 1 .. inventoryCount loop
         Devmgr_Bindings.Bind (PCI_Function_Of (inventory (I)), deviceBindings (I));
      end loop;
      ataPrimaryPresent := (for some I in 1 .. inventoryCount =>
                              inventory (I).classCode = CLASS_STORAGE_IDE);
      ps2Present := Legacy_Ports_Present;

      --  The devices devmgr's single-instance setups will start.
      gpuDev    := Bound_Location ("virtio-gpu.drv", not Starts_First ("virtio-gpu.drv"));
      inputDev  := Bound_Location ("virtio-input.drv", not Starts_First ("virtio-input.drv"));
      ninePDev  := Bound_Location ("virtio-9p.drv", not Starts_First ("virtio-9p.drv"));
      serialDev := Bound_Location ("virtio-serial.drv", not Starts_First ("virtio-serial.drv"));
      intelDev  := Bound_Location ("intel-gpu.drv", not Starts_First ("intel-gpu.drv"));
      radeonDev := Bound_Location ("radeon-gpu.drv", not Starts_First ("radeon-gpu.drv"));
      for I in 1 .. inventoryCount loop
         if Same_Location (inventory (I).location, gpuDev) then
            gpuIsPrimary := inventory (I).classCode = CLASS_DISPLAY_VGA
              or else bootFramebuffer.Bytes = 0;
         end if;
      end loop;

      for I in 1 .. inventoryCount loop
         declare
            B : constant DI.Binding := deviceBindings (I);
            Item : constant Inventory_Device := inventory (I);
         begin
            case B.Kind is
               when DI.Unbound =>
                  Unbound_Total := Unbound_Total + 1;
                  Warnings.Inform ("devmgr: match " & Device_Text (Item) &
                    Interrupt_Text (Item.interrupts) & " -> unmatched");
               when DI.Ambiguous =>
                  Unbound_Total := Unbound_Total + 1;
                  Warnings.Warn ("devmgr: match " & Device_Text (Item) &
                    Interrupt_Text (Item.interrupts) & " -> ambiguous: " &
                    Devmgr_Bindings.Name_Of (B.Driver) & " and " &
                    Devmgr_Bindings.Name_Of (B.Rival) & " match equally; neither started");
               when DI.Bound =>
                  Bound_Total := Bound_Total + 1;
                  declare
                     Name : constant String := Devmgr_Bindings.Name_Of (B.Driver);
                     Line : constant String :=
                       "devmgr: match " & Device_Text (Item) & Interrupt_Text (Item.interrupts) &
                       " -> " & Name & " (" &
                       Devmgr_Bindings.Image (Index.Drivers (B.Driver).Matches.Entries (B.At_Entry)) & ")";
                     Started : constant Boolean :=
                       not Starts_Once (Name)
                       or else Same_Location
                         (Item.location, Bound_Location (Name, Last_Match => not Starts_First (Name)));
                  begin
                     if Started then
                        Warnings.Inform (Line);
                     else
                        Warnings.Inform (Line & "; not started: devmgr starts one " & Name);
                     end if;
                  end;
            end case;
         end;
      end loop;

      --  Platform devices, and entries devmgr does not enumerate.
      for D in 1 .. Index.Count loop
         for E in 1 .. Index.Drivers (D).Matches.Count loop
            declare
               M : constant DS.Device_Match := Index.Drivers (D).Matches.Entries (E);
               Name : constant String := Devmgr_Bindings.Name_Of (D);
               use type DS.Match_Kind;
               use type CCL.Resource_Sections.Platform_Device;
            begin
               case M.Kind is
                  when DS.Platform =>
                     if (M.Device = CCL.Resource_Sections.PS2_Controller and then ps2Present)
                       or else (M.Device = CCL.Resource_Sections.ATA_Primary and then ataPrimaryPresent)
                       or else M.Device = CCL.Resource_Sections.CMOS_RTC
                     then
                        Warnings.Inform ("devmgr: match platform " &
                                         Devmgr_Bindings.Platform_Name (M.Device) & " -> " & Name);
                     else
                        Warnings.Inform ("devmgr: match platform " &
                                         Devmgr_Bindings.Platform_Name (M.Device) & " absent; " &
                                         Name & " not started");
                     end if;
                  when DS.ACPI_ID =>
                     debugPrint ("devmgr: " & Name & " declares " & Devmgr_Bindings.Image (M) &
                                 ": launched when devmgr admits that ACPI device" & LF);
                  when DS.USB_Class =>
                     debugPrint ("devmgr: " & Name & " declares " & Devmgr_Bindings.Image (M) &
                                 ": not enumerated by devmgr" & LF);
                  when DS.PCI_IDs | DS.PCI_Class =>
                     null;
               end case;
            end;
         end loop;
      end loop;
      Warnings.Inform ("devmgr: drivers bound to" & Natural'Image (Bound_Total) &
        " PCI devices;" & Natural'Image (Unbound_Total) & " matched no driver" &
        (if inventoryOverflow then " (inventory overflowed)" else ""));
   end Bind_Devices;


   ---------------------------------------------------------------------------
   -- Interrupt steering by driver role
   ---------------------------------------------------------------------------
   --  The CPU a driver's message interrupts are delivered to
   --  (docs/msi-interrupts.md), spread by role. No thread is pinned there.
   function cpuFor (name : String) return Natural is
      cpu : Unsigned_64 := 0;
   begin
      if numCPUs <= 1 then
         return 0;
      end if;

      --  Storage and input interrupts on CPU 0
      if strEq (name, "filesystem.svc") or strEq (name, "extfs.svc") or
         strEq (name, "fat32.svc") or strEq (name, "bcachefs.svc") or
         strEq (name, "ata.drv") or
         strEq (name, "nvme.drv") or strEq (name, "ramdisk.drv") or
         strEq (name, "virtio-9p.drv") or strEq (name, "virtio-serial.drv") or
         strEq (name, "procmgr.svc") or
         strEq (name, "ps2.drv") or strEq (name, "xhci.drv") or
         strEq (name, "virtio-input.drv")
      then
         cpu := 0;
      --  Network services on CPU 1
      --  The NIC driver polls while traffic flows (CuBit.Busy_Poll), so
      --  it gets a CPU of its own when there are enough.
      elsif strEq (name, "virtio-net.drv") and then numCPUs > 3 then
         cpu := 3;
      elsif strEq (name, "netstack.svc") or
            strEq (name, "virtio-net.drv") or
            strEq (name, "netmgr.svc") or
            strEq (name, "wifi.svc")
      then
         if numCPUs > 1 then
            cpu := 1;
         end if;
      --  Display/GPU work gets its own CPU when available.
      elsif strEq (name, "virtio-gpu.drv") then
         if numCPUs > 2 then
            cpu := 2;
         elsif numCPUs > 1 then
            cpu := 1;
         end if;
      --  Other apps round-robin across CPUs 1..N-1
      else
         cpu := Unsigned_64 (nextAppCPU);
         nextAppCPU := nextAppCPU + 1;
         if nextAppCPU >= Natural (numCPUs) then
            nextAppCPU := 1;
         end if;
      end if;
      return Natural (cpu);
   end cpuFor;

   --  The CPU each driver's device vectors are steered to (cpuOf).
   type Placement is record
      PID : Process_ID := No_Process;
      CPU : Natural := 0;
   end record;
   MAX_PLACEMENTS : constant := 64;
   placements : array (1 .. MAX_PLACEMENTS) of Placement;
   placementCount : Natural range 0 .. MAX_PLACEMENTS := 0;

   --  The CPU a driver's message interrupts are steered to, spread over the
   --  CPUs by role (cpuFor). The driver's threads are not pinned there: the
   --  scheduler places every thread (docs/scheduler.md: no devmgr pinning).
   procedure steerInterrupts (child : DL.Child;
                              name  : String)
   is
      cpu : Natural;
      pid : constant Process_ID := PID_Of (child);
   begin
      if numCPUs <= 1 or else child = DL.No_Child then
         return;
      end if;
      cpu := cpuFor (name);
      if placementCount < MAX_PLACEMENTS then
         placementCount := placementCount + 1;
         placements (placementCount) := (pid, cpu);
      end if;
   end steerInterrupts;

   --  The CPU pid's vectors are steered to; CPU 0 when none was chosen.
   function cpuOf (pid : Process_ID) return Natural is
   begin
      for I in reverse 1 .. placementCount loop
         if placements (I).PID = pid then
            return placements (I).CPU;
         end if;
      end loop;
      return 0;
   end cpuOf;


   --  IPC ready protocol constants
   OP_READY       : constant Unsigned_32 := CuBit.Driver_Readiness.Ready_Label;
   OP_NOT_PRESENT : constant Unsigned_32 := CuBit.Driver_Readiness.Not_Present_Label;
   --  The most one program's real-time reservation may take (procmgr's
   --  copy of the scheduling root, SCHED-001): a quarter of one CPU, as
   --  mixer.svc's 1.5 ms of 5 ms is three tenths. An app's audio thread
   --  asks for less (Neon Blast's synthesizer: 2 ms of every 10 ms).
   Program_Realtime_Budget_Us : constant := 250_000;
   Program_Realtime_Period_Us : constant := 1_000_000;

   --  Real-time CPU for the audio pair (docs/scheduler.md, "Soft real
   --  time"): the reservation its manifest's (scheduling ...) request
   --  declares, narrowed from devmgr's root; the kernel's admission still
   --  bounds the system total. mixer.svc mixes each period in it, and
   --  hda.drv takes each period interrupt in it, so neither waits behind
   --  ordinary work for a slice to end. False: it declares none.
   function Give_Declared_Scheduling (Item : DL.Child) return Boolean is
      package RS renames CCL.Resource_Sections;
      use type RS.Resource_Kind;
      Plan : constant RS.Section_Plan := DL.Resources_Of (Item);
   begin
      for I in 1 .. Plan.Count loop
         if Plan.Entries (I).Kind = RS.Scheduling then
            return DL.Give_First
              (Item, ST.Scheduling,
               H.Narrowed (Root.Scheduling_Root,
                           Budget => Plan.Entries (I).Amount,
                           Period => Plan.Entries (I).Extra));
         end if;
      end loop;
      return False;
   end Give_Declared_Scheduling;

   ---------------------------------------------------------------------------
   -- Wait for a driver to signal readiness via IPC.
   -- Returns True if driver sent OP_READY, False if OP_NOT_PRESENT.
   ---------------------------------------------------------------------------
   --  A request whose tag carries this flag accepts a capability in the reply.
   Accepting : constant IPC_Flags := (Accepts_Capability => True, others => False);

   procedure Give_Boot_CMOS (From : Process_ID);
   procedure Record_USB_Device_Report (From : Process_ID; Msg : Message);

   --  What devmgr's startup waits (waitReady, Await_XHCI_Bring_Ups) do
   --  with a message that is not the one they wait for.
   procedure Answer_Startup_Message (sender : Process_ID; msg : Message) is
      ignore : Unsigned_64;
   begin
      if msg.tag.label = CuBit.Late_Introduction.Await_Request
        and then msg.authorityTag = CuBit.Late_Introduction.Introducer_Tag
      then
         --  A child's introduction thread (the driver awaited may be the
         --  one asking): never its ready message.
         DL.Await (sender, msg);
      elsif msg.tag.label = CuBit.Late_Introduction.Refresh_Wifi_Request
        and then msg.authorityTag = CuBit.Late_Introduction.Introducer_Tag
      then
         DL.Refresh_Wifi (sender, msg);
      elsif XHCI_Report (sender, msg) then
         null;
      elsif msg.tag.label = CuBit.Disk_Presence.Report_Label then
         Take_Disk_Report (sender, msg);
      elsif msg.tag.label = CuBit.Devices.OP_PUBLISH_USB_DEVICE then
         Record_USB_Device_Report (sender, msg);
      elsif sender = Intel_Inspection_PID and then sender /= No_Process and then
        msg.authorityTag = Intel_Ready_Tag
      then
         --  intel-gpu's runtime requests wait for the service loop: busy.
         ignore := reply (sender,
           (tag => (label => 16#F002#, length => 0,
                    protocol => 0, ipc => <>, reserved => 0), authorityTag => 0, words => [others => 0], senderDomain => <>));
      else
         ignore := reply (sender, NULL_MESSAGE);
      end if;
   end Answer_Startup_Message;

   function waitReady (driverPID : Process_ID) return Boolean is
      sender   : Process_ID;
      rdyMsg   : Message;
      received : Boolean;
      ignore   : Unsigned_64;
   begin
      loop
         FRT.Receive_Request_Until (FRT.Wait_Forever_Ms, sender, rdyMsg, received);
         if received then
            if CMOS_Bootstrap_Open and then driverPID = procmgrPID
              and then sender = procmgrPID and then procmgrPID /= No_Process
              and then rdyMsg.tag = (label => CMOS_Wire.Request_Label,
                length => CMOS_Wire.Request_Words, protocol => 0, ipc => Accepting, reserved => 0)
            then
               -- Bootstrap receive/reply only. No outbound procmgr call is
               -- possible here; its startup plan and driver launches start later.
               Give_Boot_CMOS (sender);
            elsif sender = driverPID and then not
              (rdyMsg.tag.label = CuBit.Late_Introduction.Await_Request
               and then rdyMsg.authorityTag = CuBit.Late_Introduction.Introducer_Tag)
            then
               ignore := reply (sender, NULL_MESSAGE);
               return rdyMsg.tag.label = OP_READY;
            elsif sender /= No_Process then
               Answer_Startup_Message (sender, rdyMsg);
            end if;
         end if;
      end loop;
   end waitReady;

   ---------------------------------------------------------------------------
   -- Send a wildcard ACL to the filesystem server for a target process
   ---------------------------------------------------------------------------
   OP_CONFIG_SET_ACL : constant Unsigned_32 := 16#0080#;

   procedure Grant_Firmware_Scope
     (Launch : DL.Child; Path : String; Driver_Label : String)
   is
      Child   : constant Process_ID := DL.PID (Launch);
      Request : Message := NULL_MESSAGE;
      Tag     : MessageTag;
      Loan    : CuBit.Memory_Loans.Buffer;
      Granted : Boolean := False;
   begin
      if filesystemPID = No_Process or else not H.Valid (Filesystem_Endpoint) or else
        Child = No_Process or else
        Path'Length > CuBit.File_Access.Maximum_Prefix_Bytes or else
        not CuBit.File_Access.Valid_Path (Path)
      then
         DL.Withhold (Launch, "firmware");
         return;
      end if;

      --  Allocate a dedicated 1-page loan instead of relying on Boot_Loan:
      --  hot-swaps and drivers bundled in an initrd (e.g., development-initrd)
      --  may run without Read_Boot_Image ever allocating Boot_Loan.
      CuBit.Memory_Loans.Create_Mapped (1, Loan, Granted);
      if not Granted or else Loan.Base = System.Null_Address then
         DL.Withhold (Launch, "firmware");
         Warnings.Warn ("devmgr: " & Driver_Label & " firmware ACL loan allocation failed");
         return;
      end if;

      declare
         Policy : CuBit.File_Access.Wire_Bytes
           (1 .. CuBit.File_Access.Wire_Entry_Bytes)
           with Import, Address => Loan.Base;
      begin
         CuBit.Filesystems.Access_Control.Encode_Single_Scope
           (Prefix => Path,
            Rights => [CuBit.File_Access.Read_Objects => True, others => False],
            Data   => Policy);
      end;
      Request := CuBit.Filesystems.Access_Control.Set_Scoped_Profile_Request
        (Target      => Child,
         Domain      => Domain_Identities.System_Domain,
         Entry_Count => 1);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Filesystem_Endpoint, Request, Loan, Writable => False,
         Deadline => CuBit.Messages.Wait_Forever);
      CuBit.Memory_Loans.Close (Loan);
      if Tag = (label => CuBit.Filesystems.REPLY_OK, length => 1, protocol => 0, ipc => <>, reserved => 0) and then
        Request.words = [0, 0, 0, 0]
      then
         DL.Give (Launch, "firmware", H.Copy (Filesystem_Endpoint, H.Read_Write));
         Warnings.Inform ("devmgr: " & Driver_Label & " firmware read scope installed (" & Path & ")");
      else
         DL.Withhold (Launch, "firmware");
         Warnings.Warn ("devmgr: " & Driver_Label & " firmware read scope rejected (" & Path & ")");
      end if;
   end Grant_Firmware_Scope;

   procedure Grant_Intel_Firmware (Launch : DL.Child) is
   begin
      --  The one GuC every ADL-N loads: intel-gpu picks it from its family
      --  table (Intel_GPU_ADLN_Devices.GuC_Path; Linux i915 intel_uc_fw.c
      --  v6.12 lines 293-300 give ADL-N the ADL-S tgl blob).
      Grant_Firmware_Scope (Launch, "firmware/intel/tgl_guc_70.bin", "Intel");
   end Grant_Intel_Firmware;

   procedure Grant_Radeon_Firmware (Launch : DL.Child) is
   begin
      --  Scoped read-only directory grant for vendored AMD Radeon microcode
      --  blobs (PSP 13.0.5, GC 10.3.6, SDMA 5.2.6, DCN 3.1.5 DMCUB).
      Grant_Firmware_Scope (Launch, "firmware/amdgpu/", "Radeon");
   end Grant_Radeon_Firmware;

   procedure sendWildcardACL (targetPID : Process_ID) is
      aclMsg : Message;
      ignore : MessageTag;
   begin
      if filesystemPID = No_Process or else targetPID = No_Process then
         return;
      end if;
      aclMsg := CuBit.Filesystems.Access_Control.Set_Bootstrap_Wildcard_Request
        (Target => targetPID,
         Domain => Domain_Identities.System_Domain);
      ignore := capCall (Filesystem_Endpoint, aclMsg, CuBit.Messages.Wait_Forever);
   end sendWildcardACL;

   ---------------------------------------------------------------------------
   -- Send a wildcard ACL to the config store for a target process
   ---------------------------------------------------------------------------
   procedure sendWildcardACLConfig (targetPID : Process_ID) is
      aclMsg : Message;
      ignore : MessageTag;
   begin
      if configPID = No_Process then
         return;
      end if;
      aclMsg.tag := (label  => OP_CONFIG_SET_ACL,
                      length => 4,
                      protocol  => 0, ipc => <>,
                      reserved  => 0);
      aclMsg.authorityTag := 0;
      aclMsg.words := [0 => To_Word (targetPID), 1 => 0, 2 => 0, 3 => 0];
      ignore := capCall (Config_Endpoint, aclMsg, CuBit.Messages.Wait_Forever);
   end sendWildcardACLConfig;

   ---------------------------------------------------------------------------
   --  Install the Config scopes a child's manifest declares in config.svc
   --  (CAP-003): exactly those, read from its ELF, never a wildcard. A
   --  child that declares none gets no ACL, so Config denies it.
   ---------------------------------------------------------------------------
   --  config.svc's ACL record (Config_Authority_Wire): rights mask, prefix
   --  length, six zero bytes, the prefix.
   ACL_ENTRY_BYTES   : constant := 72;
   ACL_RIGHTS_BYTE   : constant := 1;
   ACL_LENGTH_BYTE   : constant := 2;
   ACL_PREFIX_FIRST  : constant := 9;
   ACL_PAGE_BYTES    : constant := 4096;
   type ACL_Page is array (1 .. ACL_PAGE_BYTES) of Unsigned_8;
   pragma Compile_Time_Error
     (Driver_Manifests.MAX_SCOPES * ACL_ENTRY_BYTES > ACL_PAGE_BYTES, "ACL records exceed one page");

   procedure sendDeclaredConfigScopes (Item : DL.Child; Name : String) is
      Count : constant Natural := DL.Config_Total (Item);
      Buf : CuBit.Memory_Loans.Buffer;
      Lent : Boolean;
      aclMsg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if configPID = No_Process or else Count = 0 then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         debugPrint ("devmgr: config scopes not installed (no grant): " & Name & LF);
         return;
      end if;
      declare
         Shared : ACL_Page with Import, Address => Buf.Base;
      begin
         Shared := [others => 0];
         for I in 1 .. Count loop
            declare
               Scope : constant Driver_Manifests.Config_Scope := DL.Config_Scope (Item, I);
               Base : constant Natural := (I - 1) * ACL_ENTRY_BYTES;
            begin
               Shared (Base + ACL_RIGHTS_BYTE) := Scope.Rights;
               Shared (Base + ACL_LENGTH_BYTE) := Unsigned_8 (Scope.Length);
               for J in 1 .. Scope.Length loop
                  Shared (Base + ACL_PREFIX_FIRST + J - 1) := Scope.Prefix (J);
               end loop;
            end;
         end loop;
      end;
      aclMsg.tag := (label => OP_CONFIG_SET_ACL, length => 4, protocol => 0, ipc => <>, reserved => 0);
      aclMsg.words := [0 => To_Word (DL.PID (Item)), 1 => Unsigned_64 (Count), 2 => 0, 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending (Config_Endpoint, aclMsg, Buf, Writable => False);
      if Tag.label /= REPLY_OK then
         debugPrint ("devmgr: config.svc refused the declared config scopes of " & Name & LF);
      end if;
      CuBit.Memory_Loans.Close (Buf);
   end sendDeclaredConfigScopes;

   ---------------------------------------------------------------------------
   --  Attach a block driver devmgr started to the running filesystem: an
   --  offer of a Read+Write copy of the driver's endpoint (Fs_Attachments).
   ---------------------------------------------------------------------------
   pragma Compile_Time_Error
     (CuBit.Devices.MAX_PCI_DEVICES > Fs_Attachments.Maximum_Ordinal + 1,
      "a device ordinal must fit Fs_Attachments.Device_Ordinal");
   --  storage.system-volume (system.ccl): "ufs:0", "nvme:0", or "system"
   --  marks the installed system's root so devmgr lets the filesystem write
   --  it and launches any generic storage driver (UFS) before procmgr.
   System_Volume_Key       : constant String := "storage.system-volume";
   --  The value as CCL text (a string literal), or its contents.
   System_Volume_UFS       : constant String := """ufs:0""";
   System_Volume_Text      : constant String := "ufs:0";
   System_Volume_NVMe      : constant String := """nvme:0""";
   System_Volume_NVMe_Text : constant String := "nvme:0";
   System_Volume_Any       : constant String := """system""";
   System_Volume_Any_Text  : constant String := "system";
   System_Disk_Writable : Boolean := False;

   function Attach_Storage
     (Which : Fs_Attachments.Device; Driver : DL.Child;
      Ordinal : Fs_Attachments.Device_Ordinal := 0) return Boolean;
   --  HOTSWAP-001.3: live block-driver hot-swap helpers.
   function Flush_Filesystem_Volumes return Boolean;
   function Rebind_Storage
     (Which : Fs_Attachments.Device; Driver : DL.Child;
      Ordinal : Fs_Attachments.Device_Ordinal := 0) return Boolean;
   --  The same, offering Copy of the driver's endpoint (a write-badged one
   --  for the system disk).
   function Attach_Storage_With
     (Which : Fs_Attachments.Device; Ordinal : Fs_Attachments.Device_Ordinal;
      Copy : H.Derivation; System_Disk : Boolean := False) return Boolean;

   function Attach_Storage
     (Which : Fs_Attachments.Device; Driver : DL.Child;
      Ordinal : Fs_Attachments.Device_Ordinal := 0) return Boolean
   is
   begin
      if Driver = DL.No_Child then
         return False;
      end if;
      return Attach_Storage_With (Which, Ordinal, H.Copy (DL.Mailbox (Driver), Read_Write_Grant));
   end Attach_Storage;

   function Flush_Filesystem_Volumes return Boolean is
      Request : Message :=
        (tag => (label => Fs_Attachments.Flush_Label, length => 0,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [others => 0], senderDomain => <>);
      Reply : MessageTag;
   begin
      if not H.Valid (Filesystem_Endpoint) then
         return False;
      end if;
      Reply := capCall (Filesystem_Endpoint, Request, CuBit.Messages.Wait_Forever);
      return Reply.label = REPLY_OK;
   end Flush_Filesystem_Volumes;

   function Rebind_Storage
     (Which : Fs_Attachments.Device; Driver : DL.Child;
      Ordinal : Fs_Attachments.Device_Ordinal := 0) return Boolean
   is
      Request : Message :=
        (tag => (label => Fs_Attachments.Rebind_Label, length => Fs_Attachments.Rebind_Words,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [Fs_Attachments.Device_Code (Which), Unsigned_64 (Ordinal), 0, 0],
         senderDomain => <>);
      Reply : MessageTag;
   begin
      if Driver = DL.No_Child or else not H.Valid (Filesystem_Endpoint) then
         return False;
      end if;
      Reply := IPC.Call_With
        (Filesystem_Endpoint, Request, CuBit.Monotonic.Milliseconds + 5_000,
         [IPC.Copied (H.Copy (DL.Mailbox (Driver), Read_Write_Grant))], 0).Tag;
      return Reply.label = REPLY_OK;
   end Rebind_Storage;

   --  The attach call itself, waiting until Deadline at most.
   function Offer_Storage
     (Which : Fs_Attachments.Device; Ordinal : Fs_Attachments.Device_Ordinal;
      Copy : H.Derivation; System_Disk : Boolean; Deadline : Unsigned_64)
      return Devmgr_USB_Disks.Call_Outcome
   is
      Request : Message :=
        (tag => (label => Fs_Attachments.Attach_Label, length => Fs_Attachments.Attach_Words,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [Fs_Attachments.Device_Code (Which), Unsigned_64 (Ordinal),
                   (if System_Disk then Fs_Attachments.System_Disk else Fs_Attachments.Data_Disk), 0], senderDomain => <>);
      Reply : MessageTag;
   begin
      Reply := IPC.Call_With (Filesystem_Endpoint, Request, Deadline, [IPC.Copied (Copy)], 0).Tag;
      return (case Ending_Of (Reply) is
                when Call_Answered =>
                  (if Reply.label = REPLY_OK then Devmgr_USB_Disks.Answered_OK
                   else Devmgr_USB_Disks.Answered_Refused),
                when Call_Timed_Out | Call_Revoked | Call_Not_Delivered | Call_Ended =>
                  Devmgr_USB_Disks.Not_Answered);
   end Offer_Storage;

   function Attach_Storage_With
     (Which : Fs_Attachments.Device; Ordinal : Fs_Attachments.Device_Ordinal;
      Copy : H.Derivation; System_Disk : Boolean := False) return Boolean
   is
      Request : Message :=
        (tag => (label => Fs_Attachments.Attach_Label, length => Fs_Attachments.Attach_Words,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [Fs_Attachments.Device_Code (Which), Unsigned_64 (Ordinal),
                   (if System_Disk then Fs_Attachments.System_Disk else Fs_Attachments.Data_Disk), 0], senderDomain => <>);
      Reply : MessageTag;
   begin
      if not H.Valid (Filesystem_Endpoint) then
         return False;
      end if;
      Reply := IPC.Call_With
        (Filesystem_Endpoint, Request, CuBit.Messages.Wait_Forever, [IPC.Copied (Copy)], 0).Tag;
      if Reply.label /= REPLY_OK then
         debugPrint ("devmgr: filesystem refused a block device" & LF);
         return False;
      end if;
      return True;
   end Attach_Storage_With;

   ---------------------------------------------------------------------------
   --  Runtime grants (PLAN §9 item 4): a driver's request that accepts a
   --  capability (Accepting, above) is answered with REPLY_WITH_CAPABILITY.
   ---------------------------------------------------------------------------

   --  The shared driver log budget and the issuances of devmgr's drivers
   --  in it (CuBit.Log_Protocol.Publisher_Tag).
   Driver_Log_Budget  : constant CuBit.Log_Protocol.Budget_Id := DLI.Budget;
   function Intel_Log_Issuance return DLI.Issuance is (DLI.Fixed (DLI.Intel_GPU));
   function Radeon_Log_Issuance return DLI.Issuance is (DLI.Fixed (DLI.Radeon_GPU));
   --  netmgr's link and configuration lines (docs/net-link.md).
   function Netmgr_Log_Issuance return DLI.Issuance is (DLI.Fixed (DLI.Netmgr));
   --  wifi.svc's join and connection lines (docs/wifi.md).
   function Wifi_Log_Issuance return DLI.Issuance is (DLI.Fixed (DLI.Wifi));
   --  Every other publisher's (generic and ACPI drivers, each xhci, hda and
   --  nvme instance): the next one, never shared (Driver_Log_Issuances).
   Issuances : DLI.Allocator;
   function Next_Log_Issuance return Unsigned_64 is
      Value : Unsigned_64;
      Granted : Boolean;
   begin
      DLI.Allocate (Issuances, Value, Granted);
      if not Granted then
         Warnings.Warn ("devmgr: driver log issuances used up; a driver runs without logstore");
      end if;
      return Value;
   end Next_Log_Issuance;

   --  A child's (service "logstore" ...) requests: a publisher endpoint
   --  badged with Issuance, now if logstore is known, else by late
   --  introduction once procmgr offers it (optional requests only).
   procedure Give_Logstore (Item : DL.Child; Issuance : Unsigned_64) is
      Tag : constant Unsigned_64 :=
        (if Issuance in DLI.Issuance then CuBit.Log_Protocol.Publisher_Tag (Driver_Log_Budget, Issuance) else 0);
   begin
      if Tag = 0 then
         return;
      elsif H.Valid (Logstore_Endpoint) then
         DL.Give_Service (Item, Unsigned_32 (DRIVER_LOGSTORE), H.Badged (Logstore_Endpoint, H.Read_Write, Tag));
      else
         DL.Give_Service_Later (Item, Unsigned_32 (DRIVER_LOGSTORE), Tag);
      end if;
   end Give_Logstore;

   --  A child's optional (service "secrets" ...) request (wifi.svc): untagged
   --  Read_Write copy now if secrets.svc is known, else by late introduction
   --  once procmgr offers it via Service_Exchange.Available.
   procedure Give_Secrets (Item : DL.Child) is
   begin
      if H.Valid (Secrets_Endpoint) then
         DL.Give_Service
           (Item, Unsigned_32 (CuBit.Secrets_Protocol.Service_Role),
            H.Copy (Secrets_Endpoint, H.Read_Write));
      else
         DL.Give_Service_Later (Item, Unsigned_32 (CuBit.Secrets_Protocol.Service_Role), 0);
      end if;
   end Give_Secrets;

   procedure Warn_Capacity (What : String; Report : Ledgers.Capacity_Report) is
   begin
      Warnings.Warn ("devmgr: " & Ledgers.Capacity_Text (What, Report));
   end Warn_Capacity;

   procedure Refuse (From : Process_ID; Answered : Boolean) is
      ignore : Unsigned_64;
   begin
      if not Answered then
         ignore := reply (From, (tag => (label => REPLY_ERR, length => 0,
                                         protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
                                 words => [others => 0], senderDomain => <>));
      end if;
   end Refuse;

   --  Answer From's request (REPLY_OK, Length words) with Copy. True when
   --  it was transferred. Otherwise From was answered all the same: with
   --  the refusal the kernel reports, or REPLY_ERR when nothing was sent
   --  (the request did not accept a capability, or the copy would amplify).
   function Answer_With
     (From : Process_ID; Words : MessageWords; Length : Unsigned_8;
      Copy : H.Derivation) return Boolean
   is
      Result : constant IPC.Reply_Result := IPC.Reply_With
        (From, (tag => (label => REPLY_OK, length => Length,
                        protocol => 0, ipc => <>, reserved => 0), authorityTag => 0, words => Words, senderDomain => <>),
         [IPC.Copied (Copy)]);
   begin
      case Result.Outcome is
         when IPC.Transferred => return True;
         when IPC.Delivered_Refused =>
            Warnings.Warn ("devmgr: grant refused by the requester's table: " &
              H.Refusal'Image (Result.Why));
            return False;
         when IPC.Refused =>
            Refuse (From, Answered => False);
            return False;
      end case;
   end Answer_With;

   procedure Close_Quietly (Item : H.Endpoint) is
      Ignore : constant IPC.Close_Result := IPC.Close (Item);
   begin
      null;
   end Close_Quietly;

   ---------------------------------------------------------------------------
   --  Message-signaled interrupts (docs/msi-interrupts.md)
   --
   --  For each driver whose manifest asks for MSI or MSI-X, devmgr allocates
   --  a block of vectors from the kernel through its vector authority. The
   --  kernel binds the block to the driver and installs the driver's CAP_IRQ
   --  in the slot the manifest named. devmgr then programs the function:
   --  every MSI-X entry written masked with the function masked, then
   --  unmasked once the driver is ready (PCI_Message_Functions). Vectors go
   --  to the local APIC of the CPU the driver's vectors are steered to (cpuOf). A block
   --  is released only after the function is masked and disabled.
   ---------------------------------------------------------------------------
   --  Memory BARs up to Limit bytes (xHCI's arena bound by default).
   XHCI_BAR_LIMIT : constant Unsigned_64 := 1024 * 1024;
   function probeMemoryBARSize
     (dev : PCIDeviceInfo; bar : Unsigned_8; Limit : Unsigned_64 := XHCI_BAR_LIMIT)
      return Unsigned_64;

   --  PCI command register bits.
   PCI_COMMAND_INTX_DISABLE   : constant Unsigned_16 := 16#0400#;
   PCI_COMMAND_MEMORY_BUS_MASTER : constant Unsigned_16 := 16#0006#;
   PCI_BAR_IO                 : constant Unsigned_32 := 16#0000_0001#;
   PCI_BAR_TYPE_MASK          : constant Unsigned_32 := 16#0000_0006#;
   PCI_BAR_TYPE_64            : constant Unsigned_32 := 16#0000_0004#;
   PCI_BAR_ADDRESS_MASK       : constant Unsigned_32 := 16#FFFF_FFF0#;
   PCI_BAR_BYTES              : constant := 4;
   PAGE_BYTES                 : constant := 4096;

   --  MSI-X tables are mapped into devmgr, one window per programmed
   --  function. A table is at most 2048 entries (32 KiB) and may start
   --  anywhere in its page, so a window holds nine pages. As many windows
   --  as inventory entries: every device can have its own driver.
   MSIX_TABLE_WINDOW_BASE  : constant Unsigned_64 := 16#0000_6000_2000_0000#;
   MSIX_TABLE_WINDOW_BYTES : constant Unsigned_64 := 16#0001_0000#;
   MAX_MESSAGE_FUNCTIONS   : constant := CuBit.Devices.MAX_PCI_DEVICES;
   subtype Table_Window is Natural range 0 .. MAX_MESSAGE_FUNCTIONS - 1;
   nextTableWindow : Natural := 0;

   type Message_Mode is (Polled, MSI_Mode, MSIX_Mode);

   --  One device function's message interrupts, as programmed.
   type Message_Function is record
      Mode       : Message_Mode := Polled;
      Device     : PCIDeviceInfo;
      Capability : Unsigned_8 := 0;
      --  devmgr's virtual address of MSI-X entry 0.
      Table      : Unsigned_64 := 0;
      Vectors    : CuBit.Device_Interrupts.Allocation;
      Owner      : DL.Child := DL.No_Child;
   end record;

   --  The function the hardware callbacks below act on.
   current : Message_Function;

   procedure Write_Entry
     (Index : PCI_Message_Interrupts.Entry_Index;
      Register : PCI_Message_Interrupts.Entry_Register;
      Value : Unsigned_32)
   is
   begin
      CuBit.Barriers.MMIO_Write32
        (To_Address (Integer_Address
           (current.Table + PCI_Message_Interrupts.Entry_Offset (Index, Register))),
         Value);
   end Write_Entry;

   function Read_Function_16 (Offset : Natural) return Unsigned_16 is
     (pciReadConfig16 (current.Device.bus, current.Device.slot,
                       current.Device.func, current.Capability + Unsigned_8 (Offset)));

   procedure Write_Function_16 (Offset : Natural; Value : Unsigned_16) is
   begin
      pciWriteConfig16 (current.Device.bus, current.Device.slot,
                        current.Device.func, current.Capability + Unsigned_8 (Offset), Value);
   end Write_Function_16;

   procedure Write_Function_32 (Offset : Natural; Value : Unsigned_32) is
   begin
      pciWriteConfig32 (current.Device.bus, current.Device.slot,
                        current.Device.func, current.Capability + Unsigned_8 (Offset), Value);
   end Write_Function_32;

   package Message_Functions is new PCI_Message_Functions
     (Write_Entry, Read_Function_16, Write_Function_16, Write_Function_32);


   --  A memory BAR's physical base and size, or zero bytes.
   procedure Memory_BAR
     (dev : PCIDeviceInfo; index : Natural; base, bytes : out Unsigned_64)
   is
      register : constant Unsigned_8 :=
        PCI_BASEADDR_0 + Unsigned_8 (index) * PCI_BAR_BYTES;
      low : constant Unsigned_32 :=
        pciReadConfig32 (dev.bus, dev.slot, dev.func, register);
      wide : constant Boolean := (low and PCI_BAR_TYPE_MASK) = PCI_BAR_TYPE_64;
   begin
      base := 0;
      bytes := 0;
      if index >= PCI_Message_Interrupts.BAR_COUNT or else
        (low and PCI_BAR_IO) /= 0 or else
        (wide and then index = PCI_Message_Interrupts.BAR_COUNT - 1)
      then
         return;
      end if;
      base := Unsigned_64 (low and PCI_BAR_ADDRESS_MASK);
      if wide then
         base := base or Shift_Left
           (Unsigned_64 (pciReadConfig32 (dev.bus, dev.slot, dev.func,
                                          register + PCI_BAR_BYTES)), 32);
      end if;
      bytes := PCI_BAR_Extents.Documented_Size
        (pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_VENDOR_ID),
         pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_DEVICE_ID),
         index);
      if bytes = 0 then
         bytes := probeMemoryBARSize
           (dev, register, CCL.Resource_Sections.MAX_DEVICE_MEMORY_BYTES);
      end if;
      if base = 0 or else base > Unsigned_64'Last - bytes then
         bytes := 0;
      end if;
   end Memory_BAR;

   --  Whether a table or PBA of length bytes at locator lies in a memory BAR.
   function Locates (dev : PCIDeviceInfo; locator : Unsigned_32; length : Unsigned_64;
                     address : out Unsigned_64) return Boolean
   is
      base, bytes : Unsigned_64;
      offset : constant Unsigned_64 := PCI_Message_Interrupts.Locator_Offset (locator);
   begin
      Memory_BAR (dev, PCI_Message_Interrupts.Locator_BAR (locator), base, bytes);
      address := base + offset;
      return bytes /= 0 and then length <= bytes and then offset <= bytes - length;
   end Locates;

   procedure Disable_INTx (dev : PCIDeviceInfo) is
   begin
      pciWriteConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND,
        pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND) or
          PCI_COMMAND_INTX_DISABLE);
   end Disable_INTx;

   procedure Report (F : Message_Function; Name : String) is
   begin
      if F.Mode = Polled then
         debugPrint ("devmgr: " & Name & " interrupts polled (no message vector)" & LF);
      else
         debugPrint ("devmgr: " & Name & " " &
           (if F.Mode = MSIX_Mode then "MSI-X" else "MSI") & " vector" &
           Natural'Image (F.Vectors.Head) &
           (if F.Vectors.Count > 1 then " +" & Natural'Image (F.Vectors.Count - 1)
            else "") &
           (if Legacy_Ports_Present then " -> APIC"
            elsif GIC_ITS_Present then " -> GIC-ITS/CPU"
            else " -> GIC/CPU") &
           Natural'Image (F.Vectors.Destination) & LF);
      end if;
   end Report;

   ---------------------------------------------------------------------------
   --  Setup_Message_Interrupts
   --  Allocate and program dev's vectors for owner, as its manifest asks:
   --  MSI-X when the function has it, else one MSI. The function stays
   --  masked (MSI-X) until Open_Message_Interrupts. Enable_MSI False leaves
   --  MSI programmed but off, for a driver that enables it later.
   ---------------------------------------------------------------------------
   --  The block's interrupt capability, which the kernel placed in the
   --  owner when it allocated the block, answers the owner's interrupt
   --  binding.
   procedure Bind_Vectors (F : Message_Function) is
   begin
      if not DL.Give_First_Placed (F.Owner, ST.Interrupt, F.Vectors.Owner_Handle) then
         debugPrint ("devmgr: manifest declares no interrupt binding" & LF);
      end if;
   end Bind_Vectors;

   procedure Setup_Message_Interrupts
     (dev        : PCIDeviceInfo;
      owner      : DL.Child;
      name       : String;
      F          : out Message_Function;
      Enable_MSI : Boolean := True)
   is
      use PCI_Message_Interrupts;
      request : constant Driver_Manifests.Interrupt_Request :=
        DL.Interrupt_Of (owner);
      --  The capability walk refuses an MSI or MSI-X structure that runs
      --  past configuration space, so the offsets below stay inside it.
      facts : constant PCI_Capabilities.Interrupt_Facts := Interrupt_Facts_Of (dev);
      msix : constant Unsigned_8 := Unsigned_8 (facts.MSIX);
      msi  : constant Unsigned_8 := Unsigned_8 (facts.MSI);
      cpu  : constant Natural := cpuOf (DL.PID (owner));
      --  The last vector allocation the kernel refused, for the warning.
      refused : Boolean := False;
      why     : CuBit.Handles.Refusal := CuBit.Handles.ABI.Invalid_Argument;

      Requester_ID : constant Unsigned_16 :=
        Shift_Left (Unsigned_16 (dev.bus), 8)
        or Shift_Left (Unsigned_16 (dev.slot), 3)
        or Unsigned_16 (dev.func);

      Target_Doorbell : Unsigned_64 := 0;
      Target_Data     : Unsigned_32 := 0;
      Target_OK       : Boolean := False;

      procedure Bind_Platform_Message_Target
        (Alloc    : CuBit.Device_Interrupts.Allocation;
         Doorbell : out Unsigned_64;
         Data     : out Unsigned_32;
         OK       : out Boolean)
      is
         ITS_Res : CuBit.Device_Interrupts.MSI_Binding;
      begin
         Doorbell := 0;
         Data := 0;
         OK := False;
         if Legacy_Ports_Present then
            OK := True;
         elsif GIC_ITS_Present then
            ITS_Res := CuBit.Device_Interrupts.Bind_MSI_Device
              (Head         => Alloc.Head,
               Count        => Alloc.Count,
               Requester_ID => Requester_ID,
               CPU          => cpu,
               Authority    => Root.Vector_Authority);
            if ITS_Res.Bound and then ITS_Res.Doorbell /= 0 then
               Doorbell := ITS_Res.Doorbell;
               Data := ITS_Res.Event_Base;
               OK := True;
            end if;
         elsif GICv2m_Present then
            if Unsigned_64 (Alloc.Head - Device_Vector_ABI.First_Vector) +
              Unsigned_64 (Alloc.Count) <= Unsigned_64 (GICv2m_SPI_Count)
            then
               Doorbell := GICv2m_Doorbell;
               Data := GICv2m_SPI_Base + Unsigned_32 (Alloc.Head - Device_Vector_ABI.First_Vector);
               OK := True;
            end if;
         end if;
      end Bind_Platform_Message_Target;

      function Doorbell_Low return Unsigned_32 is
        (Unsigned_32 (Target_Doorbell and 16#FFFF_FFFF#));

      function Doorbell_High return Unsigned_32 is
        (Unsigned_32 (Shift_Right (Target_Doorbell, 32)));
   begin
      F := (Device => dev, Owner => owner, others => <>);
      if not Legacy_Ports_Present and then not GIC_ITS_Present and then not GICv2m_Present then
         debugPrint ("devmgr: " & name & " using polled mode (no platform MSI controller)" & LF);
         return;
      end if;
      if not request.Present then
         debugPrint ("devmgr: " & name & " manifest asks for no message interrupt" & LF);
         return;
      end if;

      if msix /= 0 and then request.Mode in CCL.Resource_Sections.MSI_X and then
        nextTableWindow <= Table_Window'Last
      then
         declare
            control : constant Unsigned_16 :=
              pciReadConfig16 (dev.bus, dev.slot, dev.func, msix + MSIX_CONTROL_OFFSET);
            count : constant Device_Vector_ABI.Block_Size :=
              Natural'Min (request.Vectors, Table_Size (control));
            table_locator : constant Unsigned_32 :=
              pciReadConfig32 (dev.bus, dev.slot, dev.func, msix + MSIX_TABLE_OFFSET);
            pba_locator : constant Unsigned_32 :=
              pciReadConfig32 (dev.bus, dev.slot, dev.func, msix + MSIX_PBA_OFFSET);
            --  One pending bit per entry, in QWORDs.
            pba_bytes : constant Unsigned_64 :=
              Unsigned_64 ((Table_Size (control) + 63) / 64 * 8);
            table, pba, page, window : Unsigned_64;
            pages : Unsigned_64;
         begin
            if not Locates (dev, table_locator,
                            Unsigned_64 (Table_Size (control)) * ENTRY_BYTES, table)
              or else not Locates (dev, pba_locator, pba_bytes, pba)
            then
               debugPrint ("devmgr: " & name & " MSI-X table or PBA outside its BAR" & LF);
            else
               page := table - table mod PAGE_BYTES;
               pages := (table mod PAGE_BYTES + Unsigned_64 (count) * ENTRY_BYTES +
                         PAGE_BYTES - 1) / PAGE_BYTES;
               window := MSIX_TABLE_WINDOW_BASE +
                 Unsigned_64 (nextTableWindow) * MSIX_TABLE_WINDOW_BYTES;
               if mapInto (myPID, page, window, pages, MAP_INTO_DEVICE, Root.Process_Root,
                           Devmgr_Authority.Device_Region (page, pages * PAGE_BYTES)) = reterr
               then
                  Warnings.Warn ("devmgr: " & name & " MSI-X table map refused " &
                    Hex (page) & " +" & Hex (pages * PAGE_BYTES));
               else
                  nextTableWindow := nextTableWindow + 1;
                  F.Vectors := CuBit.Device_Interrupts.Allocate
                    (DL.PID (owner), DL.Control (owner), count, cpu, Root.Vector_Authority);
                  if not F.Vectors.Valid then
                     refused := True;
                     why := F.Vectors.Why;
                  else
                     Bind_Platform_Message_Target
                       (F.Vectors, Target_Doorbell, Target_Data, Target_OK);
                     if not Target_OK then
                        declare
                           Ignore_Rel : constant Boolean :=
                             CuBit.Device_Interrupts.Release (F.Vectors.Head, Root.Vector_Authority);
                        begin
                           null;
                        end;
                        F.Vectors := (others => <>);
                        refused := True;
                     else
                        Bind_Vectors (F);
                        F.Mode := MSIX_Mode;
                        F.Capability := msix;
                        F.Table := window + table mod PAGE_BYTES;
                        current := F;
                        if Legacy_Ports_Present then
                           Message_Functions.Program_MSIX
                             (F.Vectors.Head, F.Vectors.Count, F.Vectors.Destination);
                        else
                           Message_Functions.Program_MSIX_At
                             (Doorbell_Low, Doorbell_High, Target_Data, F.Vectors.Count);
                        end if;
                        Disable_INTx (dev);
                     end if;
                  end if;
               end if;
            end if;
         end;
      end if;

      if F.Mode = Polled and then msi /= 0 then
         F.Vectors := CuBit.Device_Interrupts.Allocate
           (DL.PID (owner), DL.Control (owner), 1, cpu, Root.Vector_Authority);
         if not F.Vectors.Valid then
            refused := True;
            why := F.Vectors.Why;
         else
            Bind_Platform_Message_Target
              (F.Vectors, Target_Doorbell, Target_Data, Target_OK);
            if not Target_OK then
               declare
                  Ignore_Rel : constant Boolean :=
                    CuBit.Device_Interrupts.Release (F.Vectors.Head, Root.Vector_Authority);
               begin
                  null;
               end;
               F.Vectors := (others => <>);
               refused := True;
            else
               Bind_Vectors (F);
               F.Mode := MSI_Mode;
               F.Capability := msi;
               current := F;
               if Legacy_Ports_Present then
                  if Enable_MSI then
                     Message_Functions.Program_MSI (F.Vectors.Head, F.Vectors.Destination);
                     Disable_INTx (dev);
                  else
                     Message_Functions.Prepare_MSI (F.Vectors.Head, F.Vectors.Destination);
                  end if;
               else
                  if Enable_MSI then
                     Message_Functions.Program_MSI_At
                       (Doorbell_Low, Doorbell_High, Target_Data);
                     Disable_INTx (dev);
                  else
                     Message_Functions.Prepare_MSI_At
                       (Doorbell_Low, Doorbell_High, Target_Data);
                  end if;
               end if;
            end if;
         end if;
      end if;
      if F.Mode = Polled then
         Warnings.Warn ("devmgr: " & name & " " & Location_Text (dev) &
           " has no message vector (MSI-X cap" & Unsigned_8'Image (msix) &
           ", MSI cap" & Unsigned_8'Image (msi) & ")" &
           (if refused then ": vector allocation refused, " & DL.Text (why) else ""));
      end if;
      Report (F, name);
   end Setup_Message_Interrupts;

   --  The driver is ready: unmask its entries and the function. Messages
   --  raised while masked were held pending and are sent now.
   procedure Open_Message_Interrupts (F : Message_Function) is
   begin
      if F.Mode = MSIX_Mode then
         current := F;
         Message_Functions.Open_MSIX (F.Vectors.Count);
      end if;
   end Open_Message_Interrupts;

   --  Mask and disable the function, then release its vectors.
   procedure Close_Message_Interrupts (F : in out Message_Function) is
   begin
      current := F;
      case F.Mode is
         when MSIX_Mode => Message_Functions.Close_MSIX (F.Vectors.Count);
         when MSI_Mode  => Message_Functions.Close_MSI;
         when Polled    => return;
      end case;
      if not CuBit.Device_Interrupts.Release (F.Vectors.Head, Root.Vector_Authority) then
         debugPrint ("devmgr: device vector release refused" & LF);
      end if;
      F.Mode := Polled;
   end Close_Message_Interrupts;

   gpuInterrupts, intelInterrupts, radeonInterrupts : Message_Function;

   ---------------------------------------------------------------------------
   --  Per-device instances (Starts_Per_Device: xhci, nvme, hda, virtio-net). Each bound
   --  device gets its own driver, launched with that device's register
   --  window, vectors, DMA region and PCI location only. Indexed by the
   --  device's inventory entry: as many instances as devices, no fixed
   --  instance count.
   ---------------------------------------------------------------------------
   type Driver_Instance is record
      Child      : DL.Child := DL.No_Child;
      PID        : Process_ID := No_Process;
      Interrupts : Message_Function;
      --  xhci.drv: configure accepted, its bring-up report still to come
      --  (XHCI_Bring_Up_Report), and when devmgr sent the configuration.
      Bring_Up_Pending : Boolean := False;
      Configured_At    : Unsigned_64 := 0;
   end record;
   instances : array (Inventory_Index) of Driver_Instance;

   --  The inventory entry of the running instance of Name that From is,
   --  or 0.
   function Instance_Of (From : Process_ID; Name : String) return Natural is
   begin
      if From = No_Process then
         return 0;
      end if;
      for I in 1 .. inventoryCount loop
         if instances (I).PID = From and then Bound_To (I, Name) then
            return I;
         end if;
      end loop;
      return 0;
   end Instance_Of;

   --  Record a one-way USB device attach/detach snapshot from an xhci.drv
   --  instance (called during both startup bring-up waits and the service loop).
   procedure Record_USB_Device_Report (From : Process_ID; Msg : Message) is
      Ctrl : constant Natural := Instance_Of (From, "xhci.drv");
   begin
      if Ctrl = 0 or else Msg.tag.length < 3 then
         return;
      end if;
      declare
         Slot_ID : constant Unsigned_8 := Unsigned_8 (Msg.words (0) and 16#FF#);
         Present : constant Boolean := (Shift_Right (Msg.words (0), 32) and 1) /= 0;
         Found   : Natural := 0;
         Free_Ix : Natural := 0;
      begin
         for I in usbInventory'Range loop
            if usbInventory (I).Used
              and then usbInventory (I).Controller_Idx = Ctrl
              and then usbInventory (I).Slot = Slot_ID
            then
               Found := I;
               exit;
            elsif not usbInventory (I).Used and then Free_Ix = 0 then
               Free_Ix := I;
            end if;
         end loop;
         if Present then
            declare
               Target : constant Natural := (if Found > 0 then Found else Free_Ix);
            begin
               if Target > 0 then
                  usbInventory (Target) :=
                    (Used => True, Controller_Idx => Ctrl, Slot => Slot_ID,
                     W0 => Msg.words (0), W1 => Msg.words (1), W2 => Msg.words (2));
               end if;
            end;
         elsif Found > 0 then
            usbInventory (Found) := (others => <>);
         end if;
      end;
   end Record_USB_Device_Report;

   --  The statistics OP_XHCI_DIAGNOSTICS reports: those of the xHCI
   --  instance that decoded the most pointer reports (the one the mouse
   --  is on), or an invalid snapshot before any published.
   function Pointer_Diagnostics return XHCI_Diagnostic_Snapshot is
      Best : XHCI_Diagnostic_Snapshot;
   begin
      for I in 1 .. inventoryCount loop
         if xhciDiagnostics (I).valid and then
           (not Best.valid or else xhciDiagnostics (I).decodedReports > Best.decodedReports)
         then
            Best := xhciDiagnostics (I);
         end if;
      end loop;
      return Best;
   end Pointer_Diagnostics;

   --  "<name> <bus:dev.fn>": how devmgr's lines name one instance.
   function Instance_Text (I : Inventory_Index; Name : String) return String is
     (Name & " " & Location_Text (inventory (I).location));

   ---------------------------------------------------------------------------
   --  USB disks (FS-034). Each xhci.drv instance reports the disks it
   --  serves as they come and go (CuBit.Disk_Presence, submitted, never a
   --  call: devmgr calls the drivers). Each disk is the filesystem's
   --  @usb:N (Devmgr_USB_Disks), attached with a copy of its driver's
   --  endpoint badged with the disk's unit (CuBit.Block_Unit_Badges): the
   --  write grant for that disk alone, which also routes its requests. The
   --  boot medium has no unit and stays the read-only optical volume.
   --  Calls to the filesystem carry a short deadline and are tried again
   --  later if unanswered, so a filesystem busy with a slow stick never
   --  holds devmgr's loop.
   ---------------------------------------------------------------------------
   USB_Disks : Devmgr_USB_Disks.Table;

   function USB_Name (Name : Fs_Attachments.Device_Ordinal) return String is
     ("@usb:" & Natural'Image (Name) (2 .. Natural'Image (Name)'Last));

   procedure Note_Disk_Report (From : Process_ID; Msg : Message; Taken : out Boolean) is
      package DP renames CuBit.Disk_Presence;
      package DU renames Devmgr_USB_Disks;
      Driver : constant Natural := Instance_Of (From, "xhci.drv");
      Item : DP.Report;
      Valid : Boolean;
      Placed : DU.Placement;
      Found : Boolean;
      Name : DU.Ordinal;
   begin
      DP.Decode (Natural (Msg.tag.length), [Msg.words (DP.Unit_Word), Msg.words (DP.State_Word)],
                 Item, Valid);
      Taken := Driver /= 0 and then Valid and then DU.Valid (USB_Disks);
      if not Taken then
         Warnings.Warn ("devmgr: disk report refused (not an xhci.drv instance, or malformed)");
         return;
      end if;
      case Item.State is
         when DP.Present =>
            DU.Note_Present (USB_Disks, Driver, Item.Unit, Item.Write_Protected, Placed, Name);
            case Placed is
               when DU.Placed =>
                  Warnings.Inform ("devmgr: " & Instance_Text (Driver, "xhci.drv") & " disk unit" &
                                   Item.Unit'Image & " is " & USB_Name (Name) &
                                   (if Item.Write_Protected then " (write protected)" else ""));
               when DU.Already_Known => null;
               when DU.No_Free_Name =>
                  Warnings.Warn ("devmgr: " & Instance_Text (Driver, "xhci.drv") & " disk unit" &
                                 Item.Unit'Image & " not attached: CAPACITY USB disk names: all" &
                                 Natural'Image (DU.Maximum_Disks) & " in use");
            end case;
         when DP.Gone =>
            DU.Note_Gone (USB_Disks, Driver, Item.Unit, Found, Name);
            if Found then
               Warnings.Inform ("devmgr: " & USB_Name (Name) & " gone (" &
                                Instance_Text (Driver, "xhci.drv") & " unit" & Item.Unit'Image & ")");
            end if;
      end case;
   end Note_Disk_Report;

   --  Submitted with a completion: answered, so the driver knows the report
   --  arrived (REPLY_OK), or that devmgr refused it (REPLY_ERR).
   procedure Take_Disk_Report (From : Process_ID; Msg : Message) is
      Taken : Boolean;
      Ignore : Unsigned_64;
   begin
      Note_Disk_Report (From, Msg, Taken);
      Refuse (From, Answered => Taken);
      if Taken then
         Ignore := reply (From, (tag => (label => REPLY_OK, length => 0, protocol => 0,
                                         ipc => <>, reserved => 0),
                                 authorityTag => 0, words => [others => 0], senderDomain => <>));
      end if;
   end Take_Disk_Report;

   --  One owed attach or detach call per turn.
   procedure Pump_USB_Disks (Now : Unsigned_64) is
      package DU renames Devmgr_USB_Disks;
      Found : Boolean;
      Name : DU.Ordinal;
      Outcome : DU.Call_Outcome;
   begin
      if not DU.Valid (USB_Disks) then
         return;
      end if;
      DU.Next_Due (USB_Disks, Now, Found, Name);
      if not Found then
         return;
      end if;
      if not H.Valid (Filesystem_Endpoint) then
         DU.Postpone (USB_Disks, Name, Now);
         return;
      end if;
      declare
         D : constant DU.Disk := USB_Disks (Name);
      begin
         case D.State is
            when DU.Attach_Owed =>
               if D.Driver not in 1 .. inventoryCount or else instances (D.Driver).Child = DL.No_Child
                 or else D.Unit = CuBit.Block_Unit_Badges.No_Unit
               then
                  DU.Postpone (USB_Disks, Name, Now);
                  return;
               end if;
               Outcome := Offer_Storage
                 (Fs_Attachments.USB_Disk_Device, Name,
                  H.Badged (DL.Mailbox (instances (D.Driver).Child), Read_Write_Grant,
                            CuBit.Block_Unit_Badges.Badge (D.Unit)),
                  System_Disk => False,
                  Deadline => Deadline_After (DU.Call_Deadline_Ms));
               DU.Attach_Done (USB_Disks, Name, Outcome, CuBit.Monotonic.Milliseconds);
               Warnings.Inform ("devmgr: " & USB_Name (Name) &
                                (case Outcome is
                                   when DU.Answered_OK => " attached",
                                   when DU.Answered_Refused => " refused by the filesystem",
                                   when DU.Not_Answered => " attach not answered in time; trying again"));
            when DU.Detach_Owed =>
               declare
                  Request : Message :=
                    (tag => (label => Fs_Attachments.Detach_Label, length => Fs_Attachments.Detach_Words,
                             protocol => 0, ipc => <>, reserved => 0),
                     authorityTag => 0,
                     words => [Fs_Attachments.Device_Code (Fs_Attachments.USB_Disk_Device),
                               Unsigned_64 (Name), 0, 0], senderDomain => <>);
                  Reply : constant MessageTag :=
                    capCall (Filesystem_Endpoint, Request, Deadline_After (DU.Call_Deadline_Ms));
               begin
                  Outcome := (case Ending_Of (Reply) is
                                when Call_Answered =>
                                  (if Reply.label = REPLY_OK then DU.Answered_OK else DU.Answered_Refused),
                                when others => DU.Not_Answered);
                  DU.Detach_Done (USB_Disks, Name, Outcome, CuBit.Monotonic.Milliseconds);
                  Warnings.Inform ("devmgr: " & USB_Name (Name) &
                                   (case Outcome is
                                      when DU.Answered_OK => " detached",
                                      when DU.Answered_Refused => " detach refused; trying again",
                                      when DU.Not_Answered => " detach not answered in time; trying again"));
               end;
            when others =>
               null;
         end case;
      end;
   end Pump_USB_Disks;

   procedure USB_Driver_Ended (Child : Process_ID) is
      Driver : constant Natural := Instance_Of (Child, "xhci.drv");
   begin
      if Driver /= 0 and then Devmgr_USB_Disks.Valid (USB_Disks) then
         Devmgr_USB_Disks.Driver_Ended (USB_Disks, Driver);
      end if;
   end USB_Driver_Ended;

   NVME_REGISTER_BYTES : constant Unsigned_64 := 16#4000#;
   HDA_REGISTER_BYTES  : constant Unsigned_64 := 16#4000#;

   --  Answer a device-memory binding of child (Name, or its first one)
   --  with [Physical, Physical + Bytes) of the device-memory root covering
   --  it, with Kept rights.
   procedure Give_Registers
     (child : DL.Child; what : String; Physical, Bytes : Unsigned_64;
      Kept : H.Rights; Name : String := "")
   is
   begin
      if not Devmgr_Authority.Covered (Physical, Bytes) then
         Warnings.Warn ("devmgr: " & what & " registers outside device memory " &
           Hex (Physical) & " +" & Hex (Bytes));
      elsif Name'Length > 0 then
         DL.Give (child, Name, Devmgr_Authority.Device_Copy (Physical, Bytes, Kept));
      elsif not DL.Give_First
        (child, ST.Device_Memory, Devmgr_Authority.Device_Copy (Physical, Bytes, Kept))
      then
         debugPrint ("devmgr: " & what & " manifest declares no device memory" & LF);
      end if;
   end Give_Registers;

   ---------------------------------------------------------------------------
   --  Legacy interrupt lines (Interrupt_Line_ABI): who devmgr gave each to.
   --  A line routed to a driver is never the SCI's, and the SCI's line
   --  (claimed for ACPI for the rest of the boot) is never a driver's: the
   --  two would disagree on trigger mode and on who clears the source. The
   --  table is the hardware's line set, not a capacity.
   ---------------------------------------------------------------------------
   package LA renames Interrupt_Line_ABI;
   package SR renames CuBit.ACPI_SCI_Route;
   use type LA.Route_Outcome;
   use type SR.Refusal;
   type Line_Holder is (Unclaimed, Driver_Line, ACPI_Line);
   Line_Holders : array (LA.Line_Vector) of Line_Holder := [others => Unclaimed];

   --  An interrupt route from devmgr's own sealed FADT and MADT: the SCI's
   --  (SCI) or ISA IRQ IRQ's. Read False: a table could not be read.
   type Firmware_Route (Read : Boolean := False) is record
      case Read is
         when True  => Result : SR.Resolution;
         when False => null;
      end case;
   end record;

   function Resolve_Line (SCI : Boolean; IRQ : SR.ISA_IRQ := 0) return Firmware_Route is
      package WT renames CuBit.Firmware_Snapshot.Whole_Tables;
      subtype Bytes_Type is WT.Byte_Array;
      type Table_Access is access Bytes_Type;
      procedure Free is new Ada.Unchecked_Deallocation (Bytes_Type, Table_Access);
      function To_SR (Data : Bytes_Type) return SR.Byte_Array is
         Out_Data : SR.Byte_Array (1 .. Data'Length);
      begin
         for I in Out_Data'Range loop
            Out_Data (I) := Data (Data'First + I - 1);
         end loop;
         return Out_Data;
      end To_SR;
      use type WT.Read_Status;
      Tables : constant CuBit.Firmware_Snapshot.Authority :=
        CuBit.Firmware_Snapshot.Held (Root.Firmware_Snapshot_Root);

      --  The whole table named Signature (sized from its own extent; empty
      --  when there is none).
      procedure Load (Signature : String; Into : out Table_Access; Status : out WT.Read_Status) is
         Table : CuBit.Firmware_Snapshot.Table_ID;
         Bytes : WT.Table_Bytes;
      begin
         WT.Find (Tables, Signature, Table, Bytes, Status);
         if Status = WT.Found then
            Into := new Bytes_Type (1 .. Bytes);
            WT.Copy (Tables, Table, Into.all, Status);
         else
            Into := new Bytes_Type (1 .. 0);
         end if;
      end Load;

      FADT, MADT : Table_Access;
      FADT_Status : WT.Read_Status := WT.Absent;
      MADT_Status : WT.Read_Status;
      Result : Firmware_Route;
   begin
      if SCI then
         Load (SR.FADT_Signature, FADT, FADT_Status);
      else
         FADT := new Bytes_Type (1 .. 0);
      end if;
      Load (SR.MADT_Signature, MADT, MADT_Status);
      if FADT_Status = WT.Read_Failed or else MADT_Status = WT.Read_Failed then
         Result := (Read => False);
      elsif FADT_Status = WT.Too_Large or else MADT_Status = WT.Too_Large then
         Result := (Read => True, Result => (Routed => False, Why => SR.Too_Large, Seen => <>));
      elsif SCI then
         Result := (Read => True, Result => SR.Resolve_SCI (To_SR (FADT.all), To_SR (MADT.all)));
      else
         Result := (Read => True, Result => SR.Resolve_ISA (To_SR (MADT.all), IRQ, SCI => False));
      end if;
      Free (FADT);
      Free (MADT);
      return Result;
   end Resolve_Line;

   --  "GSI 9 level/active-low (override)": a route for the log.
   function Route_Text (Item : SR.Line_Route) return String is
     ("GSI" & Unsigned_32'Image (Item.GSI) & " " &
      (case Item.Trigger is when LA.Level => "level", when LA.Edge => "edge") & "/" &
      (case Item.Polarity is
         when LA.Active_Low => "active-low", when LA.Active_High => "active-high") &
      (if Item.Overridden then " (MADT override)" else " (default)"));

   --  Answer an interrupt binding of child (Name, or its first one) with a
   --  legacy line (vector) and route the line to it with Trigger and
   --  Polarity. Never the SCI's line.
   --  Routed: the line is the child's (Give_Line's outcome, for a caller
   --  that tells the child so).
   procedure Give_Line (child : DL.Child; Name : String; Vector : Unsigned_64;
                        Trigger : LA.Trigger_Mode; Polarity : LA.Pin_Polarity;
                        Routed : out Boolean) is
      Outcome : LA.Route_Outcome;
   begin
      Routed := False;
      if Vector not in LA.First_Vector .. LA.Last_Vector then
         Warnings.Warn ("devmgr: interrupt vector" & Unsigned_64'Image (Vector) &
                        " for " & (if Name'Length > 0 then Name else "an interrupt binding") &
                        " is not a legacy line; not routed");
         return;
      elsif Line_Holders (LA.Line_Vector (Vector)) = ACPI_Line then
         Warnings.Warn ("devmgr: legacy line" & Unsigned_64'Image (Vector) &
                        " refused for " & Name & ": it is ACPI's SCI line");
         return;
      end if;
      declare
         Copy : constant H.Derivation :=
           H.Narrowed (Root.Legacy_Interrupts, H.Read_Only, Vector, 1);
      begin
         if Name'Length > 0 then
            DL.Give (child, Name, Copy);
         elsif not DL.Give_First (child, ST.Interrupt, Copy) then
            debugPrint ("devmgr: manifest declares no interrupt binding" & LF);
         end if;
      end;
      Outcome := CuBit.Handles.Lines.Route
        (LA.Line_Vector (Vector), DL.PID (child), 0, Trigger, Polarity,
         DL.Control (child), Root.Legacy_Interrupts);
      if Outcome = LA.Routed then
         Line_Holders (LA.Line_Vector (Vector)) := Driver_Line;
         Routed := True;
      else
         Warnings.Warn ("devmgr: legacy line" & Unsigned_64'Image (Vector) & " for " & Name &
                        " not routed: " & LA.Route_Outcome'Image (Outcome));
      end if;
   end Give_Line;

   procedure Give_Line (child : DL.Child; Name : String; Vector : Unsigned_64;
                        Trigger : LA.Trigger_Mode := LA.Edge;
                        Polarity : LA.Pin_Polarity := LA.Active_High) is
      Routed : Boolean;
   begin
      Give_Line (child, Name, Vector, Trigger, Polarity, Routed);
   end Give_Line;

   --  Answer an interrupt binding of child with ISA IRQ IRQ's line, where
   --  the MADT's Interrupt Source Overrides put it (identity, edge, active
   --  high without one). Without a MADT there is no I/O APIC: the IRQ is
   --  the 8259's input of that number.
   procedure Give_ISA_Line (child : DL.Child; Name : String; IRQ : SR.ISA_IRQ) is
      Found : constant Firmware_Route := Resolve_Line (SCI => False, IRQ => IRQ);
   begin
      if not Found.Read then
         Warnings.Warn ("devmgr: ISA IRQ" & Natural'Image (IRQ) & " for " & Name &
                        " not routed: the firmware tables could not be read");
      elsif Found.Result.Routed then
         if Found.Result.Route.Overridden then
            debugPrint ("devmgr: ISA IRQ" & Natural'Image (IRQ) & " for " & Name & " is " &
                        Route_Text (Found.Result.Route) & LF);
         end if;
         Give_Line (child, Name, Unsigned_64 (Found.Result.Vector),
                    Found.Result.Route.Trigger, Found.Result.Route.Polarity);
      elsif Found.Result.Why = SR.No_MADT and then IRQ in LA.Line_Input then
         Give_Line (child, Name, Unsigned_64 (LA.Vector_Of (IRQ)));
      else
         Warnings.Warn ("devmgr: ISA IRQ" & Natural'Image (IRQ) & " for " & Name &
                        " not routed: " & SR.Refusal'Image (Found.Result.Why));
      end if;
   end Give_ISA_Line;

   --  Answer an I/O port binding of child.
   procedure Give_Ports (child : DL.Child; Name : String; First, Count : Unsigned_64) is
      Granted : Boolean;
      Report : Ledgers.Capacity_Report;
      Owner : constant Unsigned_64 := To_Word (DL.PID (child));
   begin
      --  Never ports of an ACPI window (Devmgr_Port_Claims); the driver's
      --  until it exits.
      if Owner = Devmgr_Port_Claims.No_Owner then
         Granted := False;
      else
         Ledgers.Take (Port_Claims, First, Count, Devmgr_Port_Claims.Driver, Owner, Granted, Report);
      end if;
      if Granted then
         DL.Give (child, Name, H.Narrowed (Root.IO_Ports_Root, H.Read_Write, First, Count));
      elsif Owner /= Devmgr_Port_Claims.No_Owner
        and then Report.Status /= Ledgers.Port_Store.Grown
      then
         Warn_Capacity ("port claims (ports " & Hex (First) & " for " & Name & ")", Report);
      else
         Warnings.Warn ("devmgr: ports " & Hex (First) & " +" & Hex (Count) &
                        " refused for " & Name & ": held by an ACPI window or out of range");
      end if;
   end Give_Ports;

   --  procmgr asks for one ACPI I/O window for a program its startup plan
   --  approved (CuBit.ACPI_Window_Exchange): claimed for ACPI for the rest
   --  of the boot, never ports a driver, devmgr or the kernel holds.
   procedure Give_Boot_CMOS (From : Process_ID) is
   begin
      if not CMOS_Bootstrap_Open or else From /= procmgrPID
        or else not CMOS_Claimed or else CMOS_Offered
        or else not CMOS_History.Selector_Completed or else not CMOS_History.Legacy_Validated
      then Refuse (From, Answered => False); return; end if;
      -- Latch before carriage: even an unaccepted/unknown reply is not replayed.
      CMOS_Offered := True;
      declare
         Frame : constant CMOS_Wire.Words := CMOS_Wire.Encode
           ((CMOS_Wire.Legacy_64, CMOS_History.NMI_Disabled));
         Delivery : constant IPC.Reply_Result := IPC.Reply_With
           (From, (tag => (label => CMOS_Wire.Reply_Label,
                     length => CMOS_Wire.Reply_Words, protocol => 0, ipc => <>, reserved => 0),
                   authorityTag => 0, words => [Frame (0), Frame (1), Frame (2), Frame (3)], senderDomain => <>),
            [IPC.Copied (H.Narrowed (Root.IO_Ports_Root, Read_Write_Grant, CMOS_Wire.First_Port, 2))]);
      begin
         case Delivery.Outcome is
            when IPC.Transferred => debugPrint ("devmgr: cmos bootstrap grant sent ports70/71" & LF);
            when others => debugPrint ("devmgr: cmos bootstrap grant not accepted" & LF);
         end case;
      end;
   end Give_Boot_CMOS;

   procedure Give_ACPI_Window (From : Process_ID; Msg : Message) is
      package AX renames CuBit.ACPI_Window_Exchange;
      First : constant Unsigned_64 := Msg.words (AX.First_Word);
      Count : constant Unsigned_64 := Msg.words (AX.Count_Word);
      Granted : Boolean := False;
      Report : Ledgers.Capacity_Report;
   begin
      if Count in 1 .. AX.Maximum_Window_Ports then
         Ledgers.Take (Port_Claims, First, Count, Devmgr_Port_Claims.ACPI,
                       Devmgr_Port_Claims.No_Owner, Granted, Report);
         if not Granted and then Report.Status /= Ledgers.Port_Store.Grown then
            Warn_Capacity ("port claims (ACPI window " & Hex (First) & ")", Report);
         end if;
      end if;
      if not Granted then
         Warnings.Warn ("devmgr: ACPI window " & Hex (First) & " +" & Hex (Count) &
                        " refused: ports already held, or not a window");
         Refuse (From, Answered => False);
      elsif not Answer_With
        (From, [First, Count, 0, 0], AX.Request_Words,
         H.Narrowed (Root.IO_Ports_Root, Read_Write_Grant, First, Count))
      then
         Warnings.Warn ("devmgr: ACPI window " & Hex (First) & " not transferred");
      else
         debugPrint ("devmgr: ACPI window " & Hex (First) & " +" & Hex (Count) & " granted" & LF);
      end if;
   end Give_ACPI_Window;

   --  procmgr asks for ACPI firmware-memory window K (CuBit.ACPI_Window_
   --  Exchange, Memory_Window_Request): the K-th root claimed for ACPI at
   --  start (Devmgr_Authority), whole, with read, grant, and write when its
   --  kind is writable (PCI configuration never is).
   procedure Give_ACPI_Memory_Window (From : Process_ID; Msg : Message) is
      package AX renames CuBit.ACPI_Window_Exchange;
      Read_Grant : constant H.Rights := (Read | Grant => True, others => False);
      K : constant Unsigned_64 := Msg.words (AX.Window_Word);
      Firmware_Windows : constant Natural := Devmgr_Authority.ACPI_Window_Count;
      --  Every window acpi.svc's launch grant gets, ascending by address
      --  (CuBit.ACPI_Windows.Launch needs them so): devmgr's firmware
      --  windows and the PCI configuration roots of the segment-0 buses it
      --  found functions on (one root a bus, read only; user decision
      --  2026-12-01: acpi.svc reads PCI configuration from windows granted
      --  at launch; procmgr installs them only for a program its startup
      --  plan approves with acpi-pci-config).
      Most : constant := 64;
      All_Windows : array (1 .. Most) of Devmgr_Authority.ACPI_Window;
      Total : Natural := 0;
      W : Devmgr_Authority.ACPI_Window;
      Found : Boolean;
   begin
      for F in 1 .. Natural'Min (Firmware_Windows, Most) loop
         Total := Total + 1;
         All_Windows (Total) := Devmgr_Authority.ACPI_Window_At (F);
      end loop;
      for B in Unsigned_8 loop
         exit when Total = Most;
         if (for some I in 1 .. inventoryCount =>
                not inventory (I).isPlatformMMIO and then inventory (I).location.bus = B)
         then
            Devmgr_PCI_Broker.Root_Of_Bus (Root.Firmware_Snapshot_Root, B, W.Memory, Found);
            if Found then
               declare
                  D : constant IPC.Description := IPC.Describe (W.Memory);
               begin
                  Total := Total + 1;
                  All_Windows (Total) := (Memory => W.Memory, First => D.Object, Bytes => D.Parameter,
                                          Kind => CuBit.ACPI_Memory_Classes.PCI_Config);
               end;
            elsif K = 1 then   --  said once a launch, not once a window asked
               Warnings.Warn ("devmgr: ACPI PCI configuration of bus" & Unsigned_8'Image (B) &
                              " has no root; not granted");
            end if;
         end if;
      end loop;
      --  Ascending by address (insertion sort; at most Most windows).
      for I in 2 .. Total loop
         declare
            Item : constant Devmgr_Authority.ACPI_Window := All_Windows (I);
            J : Natural := I - 1;
         begin
            while J >= 1 and then All_Windows (J).First > Item.First loop
               All_Windows (J + 1) := All_Windows (J);
               J := J - 1;
            end loop;
            All_Windows (J + 1) := Item;
         end;
      end loop;
      if K not in 1 .. Unsigned_64 (Total) then
         Refuse (From, Answered => False);   --  the windows end
         return;
      end if;
      W := All_Windows (Positive (K));
      declare
      begin
         if not Answer_With (From, [W.First, W.Bytes, 0, 0], AX.Request_Words,
                             H.Copy (W.Memory,
                                     (if CuBit.ACPI_Memory_Classes.Writable_Of (W.Kind)
                                      then Read_Write_Grant else Read_Grant)))
         then
            Warnings.Warn ("devmgr: ACPI memory window " & Hex (W.First) & " not transferred");
         else
            debugPrint ("devmgr: ACPI memory window " & Hex (W.First) & " +" & Hex (W.Bytes) &
                        " granted" & LF);
         end if;
      end;
   end Give_ACPI_Memory_Window;

   --  procmgr asks for ACPI's SCI line for a program its startup plan
   --  approved for the ACPI hardware (CuBit.ACPI_Window_Exchange,
   --  SCI_Request): resolved from devmgr's own sealed FADT and MADT, never
   --  from the request; claimed for ACPI for the rest of the boot (the same
   --  line again for a restarted backend), never a driver's line.
   procedure Give_ACPI_SCI (From : Process_ID) is
      package AX renames CuBit.ACPI_Window_Exchange;
      use type AX.SCI_Refusal;
      Read_Grant : constant H.Rights := (Read | Grant => True, others => False);
      Found : constant Firmware_Route := Resolve_Line (SCI => True);

      procedure Refuse_SCI (Why : AX.SCI_Refusal; Detail : SR.Refusal := SR.Refusal'First) is
         ignore : Unsigned_64;
      begin
         Warnings.Warn ("devmgr: ACPI SCI refused: " & AX.SCI_Refusal'Image (Why) &
                        (if Why = AX.Firmware_Refused then " " & SR.Refusal'Image (Detail)
                           & (if Found.Read and then not Found.Result.Routed
                                and then Found.Result.Seen.GSI /= 0
                              then " (" & Route_Text (Found.Result.Seen) & ")" else "")
                         else ""));
         ignore := reply (From, (tag => (label => AX.Reply_Error, length => AX.SCI_Error_Words,
                                         protocol => 0, ipc => <>, reserved => 0),
                                 authorityTag => 0,
                                 words => [AX.Reason_Word => AX.SCI_Refusal'Pos (Why),
                                           AX.Detail_Word => SR.Refusal'Pos (Detail),
                                           others => 0], senderDomain => <>));
      end Refuse_SCI;
   begin
      if not Found.Read then
         Refuse_SCI (AX.Tables_Unreadable);
      elsif not Found.Result.Routed then
         Refuse_SCI (AX.Firmware_Refused, Found.Result.Why);
      elsif Line_Holders (Found.Result.Vector) = Driver_Line then
         Warnings.Warn ("devmgr: ACPI SCI line" & Natural'Image (Found.Result.Vector) &
                        " is routed to a driver");
         Refuse_SCI (AX.Line_Held_By_Driver);
      else
         Line_Holders (Found.Result.Vector) := ACPI_Line;
         declare
            V : constant LA.Line_Vector := Found.Result.Vector;
            R : constant SR.Line_Route := Found.Result.Route;
         begin
            if Answer_With
              (From,
               [AX.Vector_Word     => Unsigned_64 (V),
                AX.Route_Word      => LA.Route_Word (0, R.Trigger, R.Polarity),
                AX.GSI_Word        => Unsigned_64 (R.GSI),
                AX.Overridden_Word => (if R.Overridden then 1 else 0)],
               AX.SCI_Reply_Words,
               H.Narrowed (Root.Legacy_Interrupts, Read_Grant, Unsigned_64 (V), 1))
            then
               debugPrint ("devmgr: ACPI SCI is line" & Natural'Image (V) & ", " &
                           Route_Text (R) & LF);
            else
               Warnings.Warn ("devmgr: ACPI SCI line" & Natural'Image (V) & " not transferred");
            end if;
         end;
      end if;
   end Give_ACPI_SCI;



   ---------------------------------------------------------------------------
   -- Setup the NVMe driver of inventory entry I: PCI config, DMA,
   -- capabilities, for that controller alone.
   ---------------------------------------------------------------------------
   procedure setupNvme (I : Inventory_Index) is
      dev       : constant PCIDeviceInfo := inventory (I).location;
      child     : constant DL.Child := instances (I).Child;
      bar0Lo    : Unsigned_32;
      bar0Hi    : Unsigned_32;
      bar0Phys  : Unsigned_64;
      pciCmd    : Unsigned_16;
      dmaPhys   : Unsigned_64;

      DMA_ORDER : constant Unsigned_64 := 10;  --  1024 pages = 4 MiB
   begin
      if instances (I).PID = No_Process then
         return;
      end if;

      --  Read BAR0 (64-bit MMIO)
      bar0Lo := pciReadConfig32 (dev.bus, dev.slot, dev.func, PCI_BASEADDR_0);
      bar0Hi := pciReadConfig32 (dev.bus, dev.slot, dev.func, PCI_BASEADDR_1);
      bar0Phys := Shift_Left (Unsigned_64 (bar0Hi), 32) or
                  Unsigned_64 (bar0Lo and PCI_BAR_ADDRESS_MASK);

      --  Enable bus master + memory space
      pciCmd := pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND);
      pciWriteConfig16 (dev.bus, dev.slot, dev.func,
                        PCI_COMMAND, pciCmd or PCI_COMMAND_MEMORY_BUS_MASTER);

      --  Completion interrupts by MSI-X, programmed here and left masked
      --  until the driver has created its queues; otherwise it polls.
      Setup_Message_Interrupts (dev, child, "nvme.drv", instances (I).Interrupts);
      if instances (I).Interrupts.Mode = Polled then
         DL.Withhold (child, "completion");
      end if;

      --  Allocate DMA
      dmaPhys := allocDeviceDma (instances (I).PID, DMA_ORDER, DMA_VIRT_BASE, DL.Control (child),
                                 dev.bus, dev.slot, dev.func);
      if dmaPhys = reterr then
         debugPrint ("devmgr: NVMe DMA alloc failed" & LF);
         return;
      end if;

      --  Its register window (16 KiB of BAR0), as its manifest declares.
      Give_Registers (child, "nvme.drv", bar0Phys, NVME_REGISTER_BYTES, H.Read_Write);

      --  BAR0, the DMA region and the location, for the driver alone.
      DL.Set_Payload
        (child, LC.Encode (LC.Controller_Configuration'
           (Registers => bar0Phys, DMA => dmaPhys, Location => Routing_Of (dev)),
           LC.NVMe_Controller));

      debugPrint ("devmgr: NVMe setup complete for " & Location_Text (dev) & LF);
   end setupNvme;

   ---------------------------------------------------------------------------
   -- Setup ATA driver: grant IOPORT + IRQ capabilities
   ---------------------------------------------------------------------------
   procedure setupAta is
      IDE1_IRQ          : constant := 14;   --  the primary channel's ISA IRQ
      ATA_COMMAND_BLOCK : constant Unsigned_64 := 16#1F0#;
      ATA_COMMAND_PORTS : constant Unsigned_64 := 8;
      ATA_CONTROL       : constant Unsigned_64 := 16#3F6#;
   begin
      if ataPID = No_Process then
         return;
      end if;

      --  The primary channel's command block and control port, and its
      --  line (IDE1), as its manifest's platform resources declare.
      Give_Ports (ataChild, "command-block", ATA_COMMAND_BLOCK, ATA_COMMAND_PORTS);
      Give_Ports (ataChild, "control", ATA_CONTROL, 1);
      Give_ISA_Line (ataChild, "channel", IDE1_IRQ);

      debugPrint ("devmgr: ATA setup complete" & LF);
   end setupAta;

   ---------------------------------------------------------------------------
   --  findModernNet - the virtio-net device's modern (1.0) register layout,
   --  if it has one in a single memory BAR (virtio 1.0 4.1.4).
   ---------------------------------------------------------------------------
   netModernBar : Unsigned_64 := 0;

   procedure findModernNet (netDev : PCIDeviceInfo) is
      NONE : constant Unsigned_8 := 16#FF#;
      capPtr, capId, next, cfgType, barIndex : Unsigned_8;
      capOff : Unsigned_32;
      commonBar, notifyBar, deviceBar : Unsigned_8 := NONE;
      lo, hi : Unsigned_32;
      bar : Unsigned_8;
      size : Unsigned_64;
   begin
      netModern := False;
      capPtr := pciReadConfig8 (netDev.bus, netDev.slot, netDev.func, PCI_CAP_PTR) and 16#FC#;
      for hop in 1 .. 48 loop
         exit when capPtr < 16#40# or else capPtr > 16#F0#;
         capId := pciReadConfig8 (netDev.bus, netDev.slot, netDev.func, capPtr);
         next := pciReadConfig8 (netDev.bus, netDev.slot, netDev.func, capPtr + 1) and 16#FC#;
         if capId = PCI_CAP_ID_VENDOR_SPECIFIC then
            cfgType := pciReadConfig8 (netDev.bus, netDev.slot, netDev.func, capPtr + 3);
            barIndex := pciReadConfig8 (netDev.bus, netDev.slot, netDev.func, capPtr + 4);
            capOff := pciReadConfig32 (netDev.bus, netDev.slot, netDev.func, capPtr + 8);
            case cfgType is
               when VIRTIO_PCI_CAP_COMMON_CFG =>
                  commonBar := barIndex;
                  netCommonOff := Unsigned_64 (capOff);
               when VIRTIO_PCI_CAP_NOTIFY_CFG =>
                  notifyBar := barIndex;
                  netNotifyOff := Unsigned_64 (capOff);
                  netNotifyMult := Unsigned_64
                    (pciReadConfig32 (netDev.bus, netDev.slot, netDev.func, capPtr + 16));
               when VIRTIO_PCI_CAP_DEVICE_CFG =>
                  deviceBar := barIndex;
                  netDeviceOff := Unsigned_64 (capOff);
               when others =>
                  null;
            end case;
         end if;
         capPtr := next;
      end loop;
      if commonBar > 5 or else notifyBar /= commonBar or else deviceBar /= commonBar then
         return;   --  absent, or split across BARs (not supported)
      end if;
      bar := PCI_BASEADDR_0 + commonBar * 4;
      lo := pciReadConfig32 (netDev.bus, netDev.slot, netDev.func, bar);
      if (lo and 1) /= 0 or else (commonBar = 5 and then (lo and 6) = 4) then
         return;   --  an I/O BAR, or a 64-bit BAR with no high half
      end if;
      netModernBar := Unsigned_64 (lo and 16#FFFF_FFF0#);
      if (lo and 6) = 4 then
         hi := pciReadConfig32 (netDev.bus, netDev.slot, netDev.func, bar + 4);
         netModernBar := netModernBar or Shift_Left (Unsigned_64 (hi), 32);
      end if;
      size := probeMemoryBARSize (netDev, bar);
      if netModernBar = 0 or else size < 4096 or else netModernBar mod 4096 /= 0 then
         return;
      end if;
      netModernBytes := Unsigned_64'Min
        (size, CuBit.Virtio_Net_Control.Maximum_Modern_Bytes);
      netModernBytes := netModernBytes - netModernBytes mod 4096;
      netModern := True;
   end findModernNet;

   ---------------------------------------------------------------------------
   -- Setup the virtio-net driver of inventory entry I: PCI config, DMA,
   -- capabilities, for that function alone. Its transport (netModern and
   -- the offsets, netIOBase, netTransportReady) is left in the net* state
   -- for phase 3 to configure it with.
   ---------------------------------------------------------------------------
   procedure setupVirtioNet (I : Inventory_Index) is
      netDev         : constant PCIDeviceInfo := inventory (I).location;
      virtioNetChild : constant DL.Child := instances (I).Child;
      virtioNetPID   : constant Process_ID := instances (I).PID;
      netInterrupts  : Message_Function renames instances (I).Interrupts;
      bar0Raw   : Unsigned_32;
      bar0Base  : Unsigned_64;
      pciCmd    : Unsigned_16;
      dmaPhys   : Unsigned_64;
      ret       : Unsigned_64;

      --  Rings, a full queue of receive buffers and the transmit buffers
      --  (virtio-net's main.adb lays them out).
      DMA_ORDER : constant Unsigned_64 := 8;  --  256 pages = 1 MiB
      VIRTIO_NET_LEGACY_PORTS : constant Unsigned_64 := 32;
   begin
      netModern := False;
      netTransportReady := False;
      netIOBase := 0;
      if virtioNetPID = No_Process then
         return;
      end if;

      --  A modern device (virtio 1.0, as a cloud host may offer only)
      --  is preferred: common, notification and device configuration in
      --  one memory BAR. Otherwise the legacy I/O transport (BAR0).
      findModernNet (netDev);
      if not netModern then
         bar0Raw := pciReadConfig32 (netDev.bus, netDev.slot, netDev.func,
                                     PCI_BASEADDR_0);
         bar0Base := Unsigned_64 (bar0Raw and 16#FFFC#);

         if (bar0Raw and 1) = 0 or else bar0Base = 0 or else
            bar0Base > 16#FFE0#
         then
            debugPrint ("devmgr: virtio-net has neither modern nor legacy transport" & LF);
            return;
         end if;
      end if;

      --  Enable I/O + MMIO + bus master before Setup_Message_Interrupts so
      --  programming the MSI-X table in BAR memory actually decodes; disable
      --  legacy INTx output.
      pciCmd := pciReadConfig16 (netDev.bus, netDev.slot, netDev.func,
                                 PCI_COMMAND);
      pciWriteConfig16 (netDev.bus, netDev.slot, netDev.func,
                        PCI_COMMAND, pciCmd or 16#0407#);

      --  Do not trust the firmware's legacy interrupt-line byte as an APIC
      --  route. Use MSI-X on x86-64; allow polled fallback when legacy I/O
      --  ports / LAPIC MSI are absent (AArch64 QEMU virt).
      Setup_Message_Interrupts (netDev, virtioNetChild, "virtio-net.drv", netInterrupts);
      if netInterrupts.Mode /= MSIX_Mode and then Legacy_Ports_Present then
         debugPrint ("devmgr: virtio-net requires MSI-X" & LF);
         Close_Message_Interrupts (netInterrupts);
         return;
      elsif netInterrupts.Mode /= MSIX_Mode then
         DL.Withhold (virtioNetChild, "device");
      end if;

      --  Allocate DMA
      dmaPhys := allocDeviceDma (virtioNetPID, DMA_ORDER, DMA_VIRT_BASE, DL.Control (virtioNetChild),
                                 netDev.bus, netDev.slot, netDev.func);
      if dmaPhys = reterr then
         debugPrint ("devmgr: virtio-net DMA alloc failed" & LF);
         return;
      end if;

      if netModern then
         --  The register BAR, mapped where the driver expects it.
         ret := mapInto (virtioNetPID, netModernBar,
           CuBit.Virtio_Net_Control.Modern_Virtual_Address,
           netModernBytes / 4096, MAP_INTO_DEVICE, DL.Control (virtioNetChild),
           Devmgr_Authority.Device_Region (netModernBar, netModernBytes));
         if ret = reterr then
            Warnings.Warn ("devmgr: virtio-net register BAR map refused " &
              Hex (netModernBar) & " +" & Hex (netModernBytes));
            return;
         end if;
         debugPrint ("devmgr: virtio-net modern (virtio 1.0) transport" & LF);
         DL.Withhold (virtioNetChild, "registers");
      else
         --  Its legacy register ports (BAR0), as its manifest declares.
         Give_Ports (virtioNetChild, "registers", bar0Base, VIRTIO_NET_LEGACY_PORTS);
      end if;

      --  Its DMA region's device address and its location (which names its
      --  interface), for the driver alone.
      DL.Set_Payload
        (virtioNetChild, LC.Encode (LC.Network_Device_Configuration'
           (DMA => dmaPhys,
            Location => Routing_Of (netDev))));
      netIOBase := bar0Base;
      netTransportReady := True;

      debugPrint ("devmgr: virtio-net setup complete for " & Location_Text (netDev) & LF);
   end setupVirtioNet;

   ---------------------------------------------------------------------------
   -- Setup the HDA driver of inventory entry I: PCI config, DMA,
   -- capabilities. Follows the same pattern as setupNvme.
   ---------------------------------------------------------------------------
   procedure setupHDA (I : Inventory_Index) is
      dev       : constant PCIDeviceInfo := inventory (I).location;
      child     : constant DL.Child := instances (I).Child;
      bar0Lo    : Unsigned_32;
      bar0Hi    : Unsigned_32;
      bar0Phys  : Unsigned_64;
      irqLine   : Unsigned_8;
      irqVector : Unsigned_64;
      pciCmd    : Unsigned_16;
      dmaPhys   : Unsigned_64;
      msiReady  : Boolean := False;

      DMA_ORDER : constant Unsigned_64 := 5;   --  32 pages = 128KB
   begin
      if instances (I).PID = No_Process then
         return;
      end if;

      --  Read BAR0 (64-bit MMIO)
      bar0Lo := pciReadConfig32 (dev.bus, dev.slot, dev.func, PCI_BASEADDR_0);
      bar0Hi := pciReadConfig32 (dev.bus, dev.slot, dev.func, PCI_BASEADDR_1);
      bar0Phys := Shift_Left (Unsigned_64 (bar0Hi), 32) or
                  Unsigned_64 (bar0Lo and PCI_BAR_ADDRESS_MASK);

      --  Read IRQ line, compute vector (legacy PCI: vector = 32 + line)
      irqLine := pciReadConfig8 (dev.bus, dev.slot, dev.func, PCI_INTERRUPT_LINE);
      irqVector := LEGACY_VECTOR_BASE + Unsigned_64 (irqLine);

      --  Enable bus master + memory space
      pciCmd := pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND);
      pciWriteConfig16 (dev.bus, dev.slot, dev.func,
                        PCI_COMMAND, pciCmd or PCI_COMMAND_MEMORY_BUS_MASTER);

      --  Prefer an allocated MSI vector. Besides avoiding legacy PCI IRQ
      --  sharing, MSI is edge-triggered and therefore fits a userspace driver:
      --  the kernel may EOI immediately without a level line retriggering
      --  before HDA has cleared its stream status.
      Setup_Message_Interrupts (dev, child, "hda.drv", instances (I).Interrupts);
      msiReady := instances (I).Interrupts.Mode /= Polled;

      if not msiReady and then irqLine >= ISA_LINES then
         --  Only the ISA lines have a fixed vector. A higher I/O APIC input
         --  (or 16#FF#, unrouted) needs the ACPI _PRT routing, which devmgr
         --  does not have yet, so the interrupt binding stays unanswered.
         Warnings.Warn ("devmgr: HDA legacy INTx line" & Unsigned_8'Image (irqLine) &
                        " has no ISA vector; needs MSI or ACPI _PRT routing");
      elsif not msiReady then
         --  Compatibility fallback. The long-term legacy-INTx path needs a
         --  mask/ack/unmask protocol before it can offer the same latency.
         --  The line's capability answers the manifest's interrupt binding.
         Give_Line (child, "", irqVector);
         debugPrint ("devmgr: HDA using legacy INTx fallback" & LF);
      end if;

      --  Allocate DMA
      dmaPhys := allocDeviceDma (instances (I).PID, DMA_ORDER, DMA_VIRT_BASE, DL.Control (child),
                                 dev.bus, dev.slot, dev.func);
      if dmaPhys = reterr then
         debugPrint ("devmgr: HDA DMA alloc failed" & LF);
         return;
      end if;

      --  Its register window (16 KiB of BAR0), as its manifest declares.
      Give_Registers (child, "hda.drv", bar0Phys, HDA_REGISTER_BYTES, H.Read_Write);

      --  BAR0, the DMA region and the location, for the driver alone.
      DL.Set_Payload
        (child, LC.Encode (LC.Controller_Configuration'
           (Registers => bar0Phys, DMA => dmaPhys, Location => Routing_Of (dev)),
           LC.HDA_Controller));

      debugPrint ("devmgr: HDA setup complete for " & Location_Text (dev) & LF);
   end setupHDA;

   ---------------------------------------------------------------------------
   -- Setup VirtIO-GPU driver: parse modern PCI caps, DMA, capabilities
   ---------------------------------------------------------------------------
   procedure setupVirtioGpu is
      capPtr : Unsigned_8;
      capId  : Unsigned_8;
      next   : Unsigned_8;
      cfgType : Unsigned_8;
      barIndex : Unsigned_8;
      capOff : Unsigned_32;
      notifyMult : Unsigned_32 := 0;
      commonOff : Unsigned_32 := 0;
      notifyOff : Unsigned_32 := 0;
      isrOff : Unsigned_32 := 0;
      deviceOff : Unsigned_32 := 0;
      commonBar : Unsigned_8 := 16#FF#;
      notifyBar : Unsigned_8 := 16#FF#;
      isrBar : Unsigned_8 := 16#FF#;
      deviceBar : Unsigned_8 := 16#FF#;
      shmBar : Unsigned_8 := 16#FF#;
      shmOff : Unsigned_64 := 0;
      shmLen : Unsigned_64 := 0;
      shmPhys : Unsigned_64 := 0;
      shmBarBytes : Unsigned_64 := 0;
      shmRaw : Unsigned_32 := 0;
      shmId : Unsigned_8 := 0;
      venusDmaPhys : Unsigned_64 := 0;
      venusDmaBytes : Unsigned_64 := 0;
      barRaw : Unsigned_32;
      barPhys : Unsigned_64;
      barBytes : Unsigned_64;
      commonBytes, notifyBytes, isrBytes, deviceBytes : Unsigned_32 := 0;
      capBytes : Unsigned_8;
      capCount : Natural := 0;
      irqLine : Unsigned_8;
      irqVector : Unsigned_64;
      pciCmd : Unsigned_16;
      dmaPhys : Unsigned_64;

      -- Two independently owned banks, one per head, at most the
      -- allocator's largest block (Contiguous_Memory.Maximum_Order). A
      -- 32 MiB bank holds three fixed scanout buffers of up to 1920x1080
      -- (UI-020: the compositor composes into them, one on screen, one
      -- latching, one being written), so a mode change (a resized VM
      -- window) never reallocates; a machine without that much contiguous
      -- memory gets 16 MiB banks (up to 1280x1024), and virtio-gpu says so.
      -- Both banks have one size, which virtio-gpu reads from its launch
      -- configuration. A missing second bank must not prevent the boot output.
      secondDmaPhys : Unsigned_64;
      LARGE_DMA_ORDER : constant Unsigned_64 := 13;
      SMALL_DMA_ORDER : constant Unsigned_64 := 12;
      pragma Compile_Time_Error (LARGE_DMA_ORDER > Contiguous_Memory.Maximum_Order,
        "a GPU bank exceeds the largest contiguous block");
      --  64 MiB of large banks is a desktop VM's budget, not a small VM's:
      --  below this much RAM (the kernel's system facts) the banks are
      --  16 MiB, so small guests keep their memory.
      LARGE_BANK_MINIMUM_MEMORY : constant Unsigned_64 := 1024 * 1024 * 1024;
      DMA_ORDER : Unsigned_64 :=
        (if CuBit.System_Facts.Memory_Bytes >= LARGE_BANK_MINIMUM_MEMORY
         then LARGE_DMA_ORDER else SMALL_DMA_ORDER);
      DMA_SIZE  : Unsigned_64;
      function Fits (Offset, Bytes, Limit : Unsigned_64) return Boolean is
        (Bytes /= 0 and then Offset <= Limit and then Bytes <= Limit - Offset);

      function readCap32 (offset : Unsigned_8) return Unsigned_32 is
      begin
         return pciReadConfig32 (gpuDev.bus, gpuDev.slot, gpuDev.func,
                                 capPtr + offset);
      end readCap32;
   begin
      if not gpuDev.found or virtioGpuPID = No_Process then
         return;
      end if;

      capPtr := pciReadConfig8 (gpuDev.bus, gpuDev.slot, gpuDev.func,
                                PCI_CAP_PTR) and 16#FC#;
      while capPtr /= 0 loop
         -- Conventional PCI capability space is finite. Reject cycles and
         -- vendor headers whose fields would wrap the 8-bit config offset.
         if capPtr < 64 or else capCount = 48 then return; end if;
         capCount := capCount + 1;
         capId := pciReadConfig8 (gpuDev.bus, gpuDev.slot, gpuDev.func,
                                  capPtr);
         next := pciReadConfig8 (gpuDev.bus, gpuDev.slot, gpuDev.func,
                                 capPtr + 1) and 16#FC#;

         if capId = PCI_CAP_ID_VENDOR_SPECIFIC then
            if capPtr > 240 then return; end if;
            capBytes := pciReadConfig8
              (gpuDev.bus, gpuDev.slot, gpuDev.func, capPtr + 2);
            if capBytes < 16 or else Natural (capPtr) + Natural (capBytes) > 256
            then return; end if;
            cfgType := pciReadConfig8 (gpuDev.bus, gpuDev.slot, gpuDev.func,
                                       capPtr + 3);
            barIndex := pciReadConfig8 (gpuDev.bus, gpuDev.slot, gpuDev.func,
                                        capPtr + 4);
            capOff := readCap32 (8);

            case cfgType is
               when VIRTIO_PCI_CAP_COMMON_CFG =>
                  if commonBar /= 16#FF# then return; end if;
                  commonBar := barIndex;
                  commonOff := capOff;
                  commonBytes := readCap32 (12);
               when VIRTIO_PCI_CAP_NOTIFY_CFG =>
                  if notifyBar /= 16#FF# or else capBytes < 20 then return; end if;
                  notifyBar := barIndex;
                  notifyOff := capOff;
                  notifyBytes := readCap32 (12);
                  notifyMult := readCap32 (16);
               when VIRTIO_PCI_CAP_ISR_CFG =>
                  if isrBar /= 16#FF# then return; end if;
                  isrBar := barIndex;
                  isrOff := capOff;
                  isrBytes := readCap32 (12);
               when VIRTIO_PCI_CAP_DEVICE_CFG =>
                  if deviceBar /= 16#FF# then return; end if;
                  deviceBar := barIndex;
                  deviceOff := capOff;
                  deviceBytes := readCap32 (12);
               when VIRTIO_PCI_CAP_SHARED_MEMORY_CFG =>
                  shmId := pciReadConfig8 (gpuDev.bus, gpuDev.slot, gpuDev.func, capPtr + 5);
                  --  VIRTIO_GPU_SHM_ID_HOST_VISIBLE = 1 (0 is undefined).
                  if shmId = 1 and then shmBar = 16#FF# and then capBytes >= 24 then
                     shmBar := barIndex;
                     shmOff := Unsigned_64 (capOff)
                       or Shift_Left (Unsigned_64 (readCap32 (16)), 32);
                     shmLen := Unsigned_64 (readCap32 (12))
                       or Shift_Left (Unsigned_64 (readCap32 (20)), 32);
                  end if;
               when others =>
                  null;
            end case;
         end if;

         capPtr := next;
      end loop;

      if commonBar = 16#FF# or else notifyBar = 16#FF# or else
         isrBar = 16#FF#
      then
         debugPrint ("devmgr: virtio-gpu missing modern caps" & LF);
         return;
      end if;

      if commonBar /= notifyBar or else commonBar /= isrBar or else
         (deviceBar /= 16#FF# and then commonBar /= deviceBar)
      then
         debugPrint ("devmgr: virtio-gpu split BARs unsupported" & LF);
         return;
      end if;

      -- BEGIN VIRTIO GPU BAR DECODE (exact-source hosted regression).
      if commonBar > 5 then
         debugPrint ("devmgr: virtio-gpu invalid common BAR index" & LF);
         return;
      end if;
      barRaw := pciReadConfig32
        (gpuDev.bus, gpuDev.slot, gpuDev.func,
         PCI_BASEADDR_0 + commonBar * 4);
      if (barRaw and 1) /= 0 or else
        ((barRaw and 6) /= 0 and then (barRaw and 6) /= 4) or else
        (commonBar = 5 and then (barRaw and 6) = 4)
      then
         debugPrint ("devmgr: virtio-gpu unsupported common BAR encoding" & LF);
         return;
      end if;
      barPhys := Unsigned_64 (barRaw and 16#FFFF_FFF0#);
      if (barRaw and 6) = 4 then
         barPhys := barPhys or Shift_Left
           (Unsigned_64 (pciReadConfig32
              (gpuDev.bus, gpuDev.slot, gpuDev.func,
               PCI_BASEADDR_0 + commonBar * 4 + 4)), 32);
      end if;
      if barPhys = 0 then
         debugPrint ("devmgr: virtio-gpu unassigned common BAR" & LF);
         return;
      end if;
      -- END VIRTIO GPU BAR DECODE.

      barBytes := probeMemoryBARSize
        (gpuDev, PCI_BASEADDR_0 + commonBar * 4);
      if barBytes = 0 or else barPhys mod 4096 /= 0 or else
        barPhys > Unsigned_64'Last - barBytes or else
        commonBytes < 56 or else notifyBytes < 2 or else isrBytes < 1 or else
        commonOff mod 4 /= 0 or else notifyOff mod 2 /= 0 or else
        not Fits (Unsigned_64 (commonOff), Unsigned_64 (commonBytes), barBytes) or else
        not Fits (Unsigned_64 (notifyOff), Unsigned_64 (notifyBytes), barBytes) or else
        not Fits (Unsigned_64 (isrOff), Unsigned_64 (isrBytes), barBytes) or else
        (deviceBar /= 16#FF# and then
         not Fits (Unsigned_64 (deviceOff), Unsigned_64 (deviceBytes), barBytes))
      then
         debugPrint ("devmgr: virtio-gpu invalid MMIO extent" & LF);
         return;
      end if;

      pciCmd := pciReadConfig16 (gpuDev.bus, gpuDev.slot, gpuDev.func,
                                 PCI_COMMAND);
      pciWriteConfig16 (gpuDev.bus, gpuDev.slot, gpuDev.func,
                        PCI_COMMAND, pciCmd or 16#0006#);
      --  MSI-X entries for the queues and configuration changes. Opened
      --  at once: the device signals nothing until the driver sets its
      --  queue vectors, and the doorbell latches anything earlier.
      Setup_Message_Interrupts (gpuDev, virtioGpuChild, "virtio-gpu.drv", gpuInterrupts);
      if gpuInterrupts.Mode = MSIX_Mode then
         Open_Message_Interrupts (gpuInterrupts);
      elsif Legacy_Ports_Present then
         --  No MSI-X: the legacy line, acknowledged through the ISR register.
         Close_Message_Interrupts (gpuInterrupts);
         irqLine := pciReadConfig8 (gpuDev.bus, gpuDev.slot, gpuDev.func,
                                    PCI_INTERRUPT_LINE);
         irqVector := LEGACY_VECTOR_BASE + Unsigned_64 (irqLine);
         Give_Line (virtioGpuChild, "", irqVector);
      else
         Close_Message_Interrupts (gpuInterrupts);
         DL.Withhold (virtioGpuChild, "device");
      end if;

      dmaPhys := allocDeviceDma (virtioGpuPID, DMA_ORDER, DMA_VIRT_BASE, DL.Control (virtioGpuChild),
                                 gpuDev.bus, gpuDev.slot, gpuDev.func);
      if dmaPhys = reterr and then DMA_ORDER /= SMALL_DMA_ORDER then
         DMA_ORDER := SMALL_DMA_ORDER;
         dmaPhys := allocDeviceDma (virtioGpuPID, DMA_ORDER, DMA_VIRT_BASE, DL.Control (virtioGpuChild),
                                    gpuDev.bus, gpuDev.slot, gpuDev.func);
      end if;
      if dmaPhys = reterr then
         debugPrint ("devmgr: virtio-gpu DMA alloc failed" & LF);
         return;
      end if;
      DMA_SIZE := 2 ** Natural (DMA_ORDER) * 4096;

      secondDmaPhys := allocDeviceDma
        (virtioGpuPID, DMA_ORDER, DMA_VIRT_BASE + DMA_SIZE, DL.Control (virtioGpuChild),
         gpuDev.bus, gpuDev.slot, gpuDev.func);
      if secondDmaPhys = reterr then
         secondDmaPhys := 0;
         debugPrint ("devmgr: second GPU DMA bank unavailable" & LF);
      end if;

      --  Its modern MMIO BAR ("registers"), and the exact notification
      --  subregion ("notify", write only): inspection gives the driver the
      --  window without a new ABI, and it never widens the BAR authority.
      Give_Registers (virtioGpuChild, "virtio-gpu.drv", barPhys, barBytes, H.Read_Write,
                      Name => "registers");
      Give_Registers (virtioGpuChild, "virtio-gpu.drv",
                      barPhys + Unsigned_64 (notifyOff), Unsigned_64 (notifyBytes),
                      H.Write_Only, Name => "notify");

      --  Optional host-visible shared memory BAR (Venus / blob resources).
      Virtio_Venus_Enabled := False;
      Virtio_Venus_DMA_Phys := 0;
      Virtio_Venus_DMA_Bytes := 0;
      if shmBar <= 5 and then shmLen >= 4096 then
         shmRaw := pciReadConfig32
           (gpuDev.bus, gpuDev.slot, gpuDev.func, PCI_BASEADDR_0 + shmBar * 4);
         if (shmRaw and 1) = 0
           and then ((shmRaw and 6) = 0 or else ((shmRaw and 6) = 4 and then shmBar < 5))
         then
            shmPhys := Unsigned_64 (shmRaw and 16#FFFF_FFF0#);
            if (shmRaw and 6) = 4 then
               shmPhys := shmPhys or Shift_Left
                 (Unsigned_64 (pciReadConfig32
                    (gpuDev.bus, gpuDev.slot, gpuDev.func,
                     PCI_BASEADDR_0 + shmBar * 4 + 4)), 32);
            end if;
            shmBarBytes := probeMemoryBARSize
              (gpuDev, PCI_BASEADDR_0 + shmBar * 4, Limit => 16#4000_0000#);
            if shmPhys /= 0 and then shmPhys mod 4096 = 0
              and then shmOff mod 4096 = 0 and then shmLen mod 4096 = 0
              and then shmPhys <= Unsigned_64'Last - shmBarBytes
              and then Fits (shmOff, shmLen, shmBarBytes)
              and then Devmgr_Authority.Covered (shmPhys + shmOff, shmLen)
            then
               --  Allocate dedicated Venus guest-blob shmem DMA pool (8 MiB, fallback 4 MiB).
               venusDmaPhys := allocDeviceDma
                 (virtioGpuPID, 11, VIRTIO_VENUS_DMA_VIRT_BASE, DL.Control (virtioGpuChild),
                  gpuDev.bus, gpuDev.slot, gpuDev.func);
               if venusDmaPhys /= reterr then
                  venusDmaBytes := 2 ** 11 * 4096;
               else
                  venusDmaPhys := allocDeviceDma
                    (virtioGpuPID, 10, VIRTIO_VENUS_DMA_VIRT_BASE, DL.Control (virtioGpuChild),
                     gpuDev.bus, gpuDev.slot, gpuDev.func);
                  if venusDmaPhys /= reterr then
                     venusDmaBytes := 2 ** 10 * 4096;
                  else
                     venusDmaPhys := 0;
                     venusDmaBytes := 0;
                  end if;
               end if;
               if venusDmaPhys /= 0 then
                  Give_Registers
                    (virtioGpuChild, "virtio-gpu.drv", shmPhys + shmOff, shmLen,
                     (Read => True, Write => True, Grant => True, others => False),
                     Name => "hostmem");
                  DL.Give (virtioGpuChild, "render-control",
                    H.Badged (Root.Self_Grantable, H.Read_Write, Virtio_Ready_Tag));
                  Virtio_Mailbox := DL.Mailbox (virtioGpuChild);
                  Virtio_Broker := HC.Derive
                    (H.Badged (Virtio_Mailbox, H.Read_Write, Virtio_Broker_Tag));
                  Virtio_Venus_DMA_Phys := venusDmaPhys;
                  Virtio_Venus_DMA_Bytes := venusDmaBytes;
                  Virtio_Venus_Enabled := True;
                  debugPrint ("devmgr: virtio-gpu Venus hostmem=" & Hex (shmPhys + shmOff) &
                    " len=" & Hex (shmLen) & " dma=" & Hex (venusDmaPhys) & LF);
               end if;
            end if;
         end if;
      end if;
      if not Virtio_Venus_Enabled then
         DL.Withhold (virtioGpuChild, "hostmem");
         DL.Withhold (virtioGpuChild, "render-control");
      end if;

      --  The transport and its DMA banks, for the driver alone.
      DL.Set_Payload
        (virtioGpuChild, LC.Encode (LC.Virtio_GPU_Configuration'
           (Registers         => barPhys,
            DMA               => dmaPhys,
            Second_DMA        => secondDmaPhys,
            DMA_Bytes         => (if secondDmaPhys = 0 then DMA_SIZE else DMA_SIZE * 2),
            Common_Offset     => Unsigned_64 (commonOff),
            Notify_Offset     => Unsigned_64 (notifyOff),
            ISR_Offset        => Unsigned_64 (isrOff),
            Device_Offset     => Unsigned_64 (deviceOff),
            Notify_Multiplier => Unsigned_64 (notifyMult),
            Boot_Display      => gpuIsPrimary)));
      --  The boot-adapter handoff precedes starting its native driver: the
      --  kernel retires its firmware renderer now, and display.svc reads
      --  the handoff from the system facts publication.
      if gpuIsPrimary and then not CuBit.Handles.Devices.Publish
        (Root.Registration, System_Publications.Boot_Display_Native, 1)
      then
         debugPrint ("devmgr: boot display handoff refused" & LF);
      end if;

      debugPrint ("devmgr: virtio-gpu setup complete" & LF);
   end setupVirtioGpu;

   ---------------------------------------------------------------------------
   --  Setup the virtio-input driver (absolute pointers: QEMU virtio-tablet).
   --  Modern transport only (virtio-input has no legacy interface): the
   --  common, notify and device configuration in one memory BAR, mapped
   --  where the driver expects it; MSI-X entry 0 on an allocated vector
   --  (Setup_Message_Interrupts), masked until the driver's Configure reply.
   ---------------------------------------------------------------------------
   inputCommonOff, inputDeviceOff, inputNotifyOff, inputNotifyMult : Unsigned_64 := 0;
   inputModernBytes : Unsigned_64 := 0;
   inputTransportReady : Boolean := False;
   inputInterrupts : Message_Function;

   procedure setupVirtioInput is
      package VIC renames CuBit.Virtio_Input_Control;
      NONE : constant Unsigned_8 := 16#FF#;
      dev : constant PCIDeviceInfo := inputDev;
      capPtr, capId, next, cfgType, barIndex : Unsigned_8;
      capOff : Unsigned_32;
      commonBar, notifyBar, deviceBar : Unsigned_8 := NONE;
      lo, hi : Unsigned_32;
      bar : Unsigned_8;
      modernBar, size, dmaPhys, ret : Unsigned_64;
      pciCmd : Unsigned_16;
      MEMORY_SPACE : constant Unsigned_16 := 16#0002#;
      BUS_MASTER   : constant Unsigned_16 := 16#0004#;
      INTX_DISABLE : constant Unsigned_16 := 16#0400#;
      PCI_STATUS_CAPABILITIES : constant Unsigned_16 := 16#0010#;
   begin
      inputTransportReady := False;
      if not dev.found or else virtioInputPID = No_Process then
         return;
      end if;
      if (pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_STATUS) and
          PCI_STATUS_CAPABILITIES) = 0
      then
         debugPrint ("devmgr: virtio-input has no capability list" & LF);
         return;
      end if;
      capPtr := pciReadConfig8 (dev.bus, dev.slot, dev.func, PCI_CAP_PTR) and 16#FC#;
      for hop in 1 .. 48 loop
         exit when capPtr < 16#40# or else capPtr > 16#F0#;
         capId := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr);
         next := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr + 1) and 16#FC#;
         if capId = PCI_CAP_ID_VENDOR_SPECIFIC then
            cfgType := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr + 3);
            barIndex := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr + 4);
            capOff := pciReadConfig32 (dev.bus, dev.slot, dev.func, capPtr + 8);
            case cfgType is
               when VIRTIO_PCI_CAP_COMMON_CFG =>
                  commonBar := barIndex;
                  inputCommonOff := Unsigned_64 (capOff);
               when VIRTIO_PCI_CAP_NOTIFY_CFG =>
                  notifyBar := barIndex;
                  inputNotifyOff := Unsigned_64 (capOff);
                  inputNotifyMult := Unsigned_64
                    (pciReadConfig32 (dev.bus, dev.slot, dev.func, capPtr + 16));
               when VIRTIO_PCI_CAP_DEVICE_CFG =>
                  deviceBar := barIndex;
                  inputDeviceOff := Unsigned_64 (capOff);
               when others =>
                  null;
            end case;
         end if;
         capPtr := next;
      end loop;
      if commonBar > 5 or else notifyBar /= commonBar or else deviceBar /= commonBar then
         debugPrint ("devmgr: virtio-input lacks a single modern BAR" & LF);
         return;
      end if;

      --  The register BAR.
      bar := PCI_BASEADDR_0 + commonBar * 4;
      lo := pciReadConfig32 (dev.bus, dev.slot, dev.func, bar);
      if (lo and 1) /= 0 or else (commonBar = 5 and then (lo and 6) = 4) then
         return;   --  an I/O BAR, or a 64-bit BAR with no high half
      end if;
      modernBar := Unsigned_64 (lo and 16#FFFF_FFF0#);
      if (lo and 6) = 4 then
         hi := pciReadConfig32 (dev.bus, dev.slot, dev.func, bar + 4);
         modernBar := modernBar or Shift_Left (Unsigned_64 (hi), 32);
      end if;
      size := probeMemoryBARSize (dev, bar);
      if modernBar = 0 or else size < 4096 or else modernBar mod 4096 /= 0 then
         debugPrint ("devmgr: virtio-input register BAR unusable" & LF);
         return;
      end if;
      inputModernBytes := Unsigned_64'Min (size, VIC.Maximum_Modern_Bytes);
      inputModernBytes := inputModernBytes - inputModernBytes mod 4096;

      pciCmd := pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND);
      pciWriteConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND,
        pciCmd or MEMORY_SPACE or BUS_MASTER or INTX_DISABLE);

      --  MSI-X entry 0, masked until the driver has set its queue vector,
      --  or polled when no platform MSI controller is present.
      Setup_Message_Interrupts (dev, virtioInputChild, "virtio-input.drv", inputInterrupts);
      if inputInterrupts.Mode /= MSIX_Mode and then Legacy_Ports_Present then
         debugPrint ("devmgr: virtio-input requires MSI-X" & LF);
         Close_Message_Interrupts (inputInterrupts);
         return;
      elsif inputInterrupts.Mode /= MSIX_Mode then
         DL.Withhold (virtioInputChild, "device");
      end if;

      dmaPhys := allocDeviceDma (virtioInputPID, 0, DMA_VIRT_BASE, DL.Control (virtioInputChild),
                                 dev.bus, dev.slot, dev.func);
      if dmaPhys = reterr then
         debugPrint ("devmgr: virtio-input DMA alloc failed" & LF);
         return;
      end if;
      ret := mapInto (virtioInputPID, modernBar, VIC.Modern_Virtual_Address,
        inputModernBytes / 4096, MAP_INTO_DEVICE, DL.Control (virtioInputChild),
        Devmgr_Authority.Device_Region (modernBar, inputModernBytes));
      if ret = reterr then
         Warnings.Warn ("devmgr: virtio-input register BAR map refused " &
           Hex (modernBar) & " +" & Hex (inputModernBytes));
         return;
      end if;

      --  Its register BAR, as its manifest declares (CAP-001: device
      --  authority names device pages only); its publication to the
      --  registered mouse consumer is its manifest's notification. The
      --  interrupt capability is the kernel's, placed by allocation. Its DMA
      --  page's device address is in its launch configuration.
      DL.Set_Payload
        (virtioInputChild, LC.Encode (LC.Queue_Configuration'(DMA => dmaPhys), LC.Virtio_Input));
      Give_Registers (virtioInputChild, "virtio-input.drv", modernBar, inputModernBytes,
                      H.Read_Write);
      --  Its input urgency (SCHED-001), as it declares.
      if not Give_Declared_Scheduling (virtioInputChild) then
         debugPrint ("devmgr: virtio-input.drv declares no input urgency" & LF);
      end if;
      inputTransportReady := True;
      debugPrint ("devmgr: virtio-input setup complete" & LF);
   end setupVirtioInput;

   ---------------------------------------------------------------------------
   --  Setup the virtio-9p host folder sharing driver (@vmhost).
   --  Modern VirtIO 1.0+ PCI transport in one memory BAR, MSI-X entry 0,
   --  order-7 DMA region (512 KiB) for virtqueue 0 + 9P TX/RX buffers.
   ---------------------------------------------------------------------------
   ninePCommonOff, ninePDeviceOff, ninePNotifyOff, ninePNotifyMult : Unsigned_64 := 0;
   ninePModernBytes : Unsigned_64 := 0;
   ninePTransportReady : Boolean := False;
   ninePInterrupts : Message_Function;

   procedure setupVirtio9P is
      package V9C renames CuBit.Virtio_9P_Control;
      NONE : constant Unsigned_8 := 16#FF#;
      dev : constant PCIDeviceInfo := ninePDev;
      capPtr, capId, next, cfgType, barIndex : Unsigned_8;
      capOff : Unsigned_32;
      commonBar, notifyBar, deviceBar : Unsigned_8 := NONE;
      lo, hi : Unsigned_32;
      bar : Unsigned_8;
      modernBar, size, dmaPhys, ret : Unsigned_64;
      pciCmd : Unsigned_16;
      MEMORY_SPACE : constant Unsigned_16 := 16#0002#;
      BUS_MASTER   : constant Unsigned_16 := 16#0004#;
      INTX_DISABLE : constant Unsigned_16 := 16#0400#;
      PCI_STATUS_CAPABILITIES : constant Unsigned_16 := 16#0010#;
   begin
      ninePTransportReady := False;
      if not dev.found or else virtio9PPID = No_Process then
         return;
      end if;
      if (pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_STATUS) and
          PCI_STATUS_CAPABILITIES) = 0
      then
         debugPrint ("devmgr: virtio-9p has no capability list" & LF);
         return;
      end if;
      capPtr := pciReadConfig8 (dev.bus, dev.slot, dev.func, PCI_CAP_PTR) and 16#FC#;
      for hop in 1 .. 48 loop
         exit when capPtr < 16#40# or else capPtr > 16#F0#;
         capId := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr);
         next := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr + 1) and 16#FC#;
         if capId = PCI_CAP_ID_VENDOR_SPECIFIC then
            cfgType := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr + 3);
            barIndex := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr + 4);
            capOff := pciReadConfig32 (dev.bus, dev.slot, dev.func, capPtr + 8);
            case cfgType is
               when VIRTIO_PCI_CAP_COMMON_CFG =>
                  commonBar := barIndex;
                  ninePCommonOff := Unsigned_64 (capOff);
               when VIRTIO_PCI_CAP_NOTIFY_CFG =>
                  notifyBar := barIndex;
                  ninePNotifyOff := Unsigned_64 (capOff);
                  ninePNotifyMult := Unsigned_64
                    (pciReadConfig32 (dev.bus, dev.slot, dev.func, capPtr + 16));
               when VIRTIO_PCI_CAP_DEVICE_CFG =>
                  deviceBar := barIndex;
                  ninePDeviceOff := Unsigned_64 (capOff);
               when others =>
                  null;
            end case;
         end if;
         capPtr := next;
      end loop;
      if commonBar > 5 or else notifyBar /= commonBar or else deviceBar /= commonBar then
         debugPrint ("devmgr: virtio-9p lacks a single modern BAR" & LF);
         return;
      end if;

      bar := PCI_BASEADDR_0 + commonBar * 4;
      lo := pciReadConfig32 (dev.bus, dev.slot, dev.func, bar);
      if (lo and 1) /= 0 or else (commonBar = 5 and then (lo and 6) = 4) then
         return;
      end if;
      modernBar := Unsigned_64 (lo and 16#FFFF_FFF0#);
      if (lo and 6) = 4 then
         hi := pciReadConfig32 (dev.bus, dev.slot, dev.func, bar + 4);
         modernBar := modernBar or Shift_Left (Unsigned_64 (hi), 32);
      end if;
      size := probeMemoryBARSize (dev, bar);
      if modernBar = 0 or else size < 4096 or else modernBar mod 4096 /= 0 then
         debugPrint ("devmgr: virtio-9p register BAR unusable" & LF);
         return;
      end if;
      ninePModernBytes := Unsigned_64'Min (size, V9C.Maximum_Modern_Bytes);
      ninePModernBytes := ninePModernBytes - ninePModernBytes mod 4096;

      pciCmd := pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND);
      pciWriteConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND,
        pciCmd or MEMORY_SPACE or BUS_MASTER or INTX_DISABLE);

      Setup_Message_Interrupts (dev, virtio9PChild, "virtio-9p.drv", ninePInterrupts);
      if ninePInterrupts.Mode /= MSIX_Mode and then Legacy_Ports_Present then
         debugPrint ("devmgr: virtio-9p requires MSI-X" & LF);
         Close_Message_Interrupts (ninePInterrupts);
         return;
      elsif ninePInterrupts.Mode /= MSIX_Mode then
         DL.Withhold (virtio9PChild, "device");
      end if;

      dmaPhys := allocDeviceDma
        (virtio9PPID, V9C.DMA_Order, DMA_VIRT_BASE, DL.Control (virtio9PChild),
         dev.bus, dev.slot, dev.func);
      if dmaPhys = reterr then
         debugPrint ("devmgr: virtio-9p DMA alloc failed" & LF);
         Close_Message_Interrupts (ninePInterrupts);
         return;
      end if;
      ret := mapInto (virtio9PPID, modernBar, V9C.Modern_Virtual_Address,
        ninePModernBytes / 4096, MAP_INTO_DEVICE, DL.Control (virtio9PChild),
        Devmgr_Authority.Device_Region (modernBar, ninePModernBytes));
      if ret = reterr then
         Warnings.Warn ("devmgr: virtio-9p register BAR map refused " &
           Hex (modernBar) & " +" & Hex (ninePModernBytes));
         Close_Message_Interrupts (ninePInterrupts);
         return;
      end if;

      DL.Set_Payload
        (virtio9PChild, LC.Encode (LC.Queue_Configuration'(DMA => dmaPhys), LC.Virtio_9P));
      Give_Registers (virtio9PChild, "virtio-9p.drv", modernBar, ninePModernBytes,
                      H.Read_Write);
      ninePTransportReady := True;
      debugPrint ("devmgr: virtio-9p setup complete" & LF);
   end setupVirtio9P;

   ---------------------------------------------------------------------------
   --  Setup the virtio-serial multiport transport driver (VDAgent & QGA).
   ---------------------------------------------------------------------------
   serialCommonOff, serialDeviceOff, serialNotifyOff, serialNotifyMult : Unsigned_64 := 0;
   serialModernBytes : Unsigned_64 := 0;
   serialTransportReady : Boolean := False;
   serialInterrupts : Message_Function;

   procedure setupVirtioSerial is
      package VSC renames CuBit.Virtio_Serial_Control;
      NONE : constant Unsigned_8 := 16#FF#;
      dev : constant PCIDeviceInfo := serialDev;
      capPtr, capId, next, cfgType, barIndex : Unsigned_8;
      capOff : Unsigned_32;
      commonBar, notifyBar, deviceBar : Unsigned_8 := NONE;
      lo, hi : Unsigned_32;
      bar : Unsigned_8;
      modernBar, size, dmaPhys, ret : Unsigned_64;
      pciCmd : Unsigned_16;
      MEMORY_SPACE : constant Unsigned_16 := 16#0002#;
      BUS_MASTER   : constant Unsigned_16 := 16#0004#;
      INTX_DISABLE : constant Unsigned_16 := 16#0400#;
      PCI_STATUS_CAPABILITIES : constant Unsigned_16 := 16#0010#;
   begin
      serialTransportReady := False;
      if not dev.found or else virtioSerialPID = No_Process then
         return;
      end if;
      if (pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_STATUS) and
          PCI_STATUS_CAPABILITIES) = 0
      then
         debugPrint ("devmgr: virtio-serial has no capability list" & LF);
         return;
      end if;
      capPtr := pciReadConfig8 (dev.bus, dev.slot, dev.func, PCI_CAP_PTR) and 16#FC#;
      for hop in 1 .. 48 loop
         exit when capPtr < 16#40# or else capPtr > 16#F0#;
         capId := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr);
         next := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr + 1) and 16#FC#;
         if capId = PCI_CAP_ID_VENDOR_SPECIFIC then
            cfgType := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr + 3);
            barIndex := pciReadConfig8 (dev.bus, dev.slot, dev.func, capPtr + 4);
            capOff := pciReadConfig32 (dev.bus, dev.slot, dev.func, capPtr + 8);
            case cfgType is
               when VIRTIO_PCI_CAP_COMMON_CFG =>
                  commonBar := barIndex;
                  serialCommonOff := Unsigned_64 (capOff);
               when VIRTIO_PCI_CAP_NOTIFY_CFG =>
                  notifyBar := barIndex;
                  serialNotifyOff := Unsigned_64 (capOff);
                  serialNotifyMult := Unsigned_64
                    (pciReadConfig32 (dev.bus, dev.slot, dev.func, capPtr + 16));
               when VIRTIO_PCI_CAP_DEVICE_CFG =>
                  deviceBar := barIndex;
                  serialDeviceOff := Unsigned_64 (capOff);
               when others =>
                  null;
            end case;
         end if;
         capPtr := next;
      end loop;
      if commonBar > 5 or else notifyBar /= commonBar or else deviceBar /= commonBar then
         debugPrint ("devmgr: virtio-serial lacks a single modern BAR" & LF);
         return;
      end if;

      bar := PCI_BASEADDR_0 + commonBar * 4;
      lo := pciReadConfig32 (dev.bus, dev.slot, dev.func, bar);
      if (lo and 1) /= 0 or else (commonBar = 5 and then (lo and 6) = 4) then
         return;
      end if;
      modernBar := Unsigned_64 (lo and 16#FFFF_FFF0#);
      if (lo and 6) = 4 then
         hi := pciReadConfig32 (dev.bus, dev.slot, dev.func, bar + 4);
         modernBar := modernBar or Shift_Left (Unsigned_64 (hi), 32);
      end if;
      size := probeMemoryBARSize (dev, bar);
      if modernBar = 0 or else size < 4096 or else modernBar mod 4096 /= 0 then
         debugPrint ("devmgr: virtio-serial register BAR unusable" & LF);
         return;
      end if;
      serialModernBytes := Unsigned_64'Min (size, VSC.Maximum_Modern_Bytes);
      serialModernBytes := serialModernBytes - serialModernBytes mod 4096;

      pciCmd := pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND);
      pciWriteConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND,
        pciCmd or MEMORY_SPACE or BUS_MASTER or INTX_DISABLE);

      Setup_Message_Interrupts (dev, virtioSerialChild, "virtio-serial.drv", serialInterrupts);
      if serialInterrupts.Mode /= MSIX_Mode and then Legacy_Ports_Present then
         debugPrint ("devmgr: virtio-serial requires MSI-X" & LF);
         Close_Message_Interrupts (serialInterrupts);
         return;
      elsif serialInterrupts.Mode /= MSIX_Mode then
         DL.Withhold (virtioSerialChild, "device");
      end if;

      dmaPhys := allocDeviceDma
        (virtioSerialPID, VSC.DMA_Order, DMA_VIRT_BASE, DL.Control (virtioSerialChild),
         dev.bus, dev.slot, dev.func);
      if dmaPhys = reterr then
         debugPrint ("devmgr: virtio-serial DMA alloc failed" & LF);
         Close_Message_Interrupts (serialInterrupts);
         return;
      end if;
      ret := mapInto (virtioSerialPID, modernBar, VSC.Modern_Virtual_Address,
        serialModernBytes / 4096, MAP_INTO_DEVICE, DL.Control (virtioSerialChild),
        Devmgr_Authority.Device_Region (modernBar, serialModernBytes));
      if ret = reterr then
         Warnings.Warn ("devmgr: virtio-serial register BAR map refused " &
           Hex (modernBar) & " +" & Hex (serialModernBytes));
         Close_Message_Interrupts (serialInterrupts);
         return;
      end if;

      DL.Set_Payload
        (virtioSerialChild, LC.Encode (LC.Queue_Configuration'(DMA => dmaPhys), LC.Virtio_Serial));
      Give_Registers (virtioSerialChild, "virtio-serial.drv", modernBar, serialModernBytes,
                      H.Read_Write);
      serialTransportReady := True;
      debugPrint ("devmgr: virtio-serial setup complete" & LF);
   end setupVirtioSerial;

   ---------------------------------------------------------------------------
   -- Setup PS/2 driver: grant IOPORT + IRQ capabilities
   ---------------------------------------------------------------------------
   procedure setupPS2 is
      PS2_DATA       : constant Unsigned_64 := 16#60#;
      PS2_COMMAND    : constant Unsigned_64 := 16#64#;
      KEYBOARD_IRQ    : constant := 1;    --  the i8042's ISA IRQs
      MOUSE_IRQ       : constant := 12;
   begin
      if ps2PID = No_Process then
         return;
      end if;
      --  Its data and command ports and both lines, as its manifest's
      --  platform resources declare. IRQ ownership is not publication
      --  authority: its keyboard and mouse notifications (publish only)
      --  come from its manifest too.
      Give_Ports (ps2Child, "data", PS2_DATA, 1);
      Give_Ports (ps2Child, "command", PS2_COMMAND, 1);
      Give_ISA_Line (ps2Child, "keyboard-line", KEYBOARD_IRQ);
      Give_ISA_Line (ps2Child, "mouse-line", MOUSE_IRQ);
      --  Its urgency for the input path (SCHED-001), if it declares one.
      if not Give_Declared_Scheduling (ps2Child) then
         debugPrint ("devmgr: ps2.drv declares no urgency" & LF);
      end if;
      debugPrint ("devmgr: PS/2 setup complete" & LF);
   end setupPS2;

   ---------------------------------------------------------------------------
   -- Probe a memory BAR's implemented size while its decode is disabled.
   -- Returns zero for an I/O BAR or a malformed/unsupported result.
   ---------------------------------------------------------------------------
   function probeMemoryBARSize
     (dev : PCIDeviceInfo; bar : Unsigned_8; Limit : Unsigned_64 := XHCI_BAR_LIMIT)
      return Unsigned_64
   is
      command : constant Unsigned_16 :=
        pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND);
      originalLo : constant Unsigned_32 :=
        pciReadConfig32 (dev.bus, dev.slot, dev.func, bar);
      originalHi : constant Unsigned_32 :=
        pciReadConfig32 (dev.bus, dev.slot, dev.func, bar + 4);
      probeLo : Unsigned_32;
      probeHi : Unsigned_32 := 0;
      barMask : Unsigned_64;
      size    : Unsigned_64;
      is64Bit : constant Boolean := (originalLo and 16#6#) = 16#4#;
   begin
      if (originalLo and 1) /= 0 then
         return 0;
      end if;

      pciWriteConfig16
        (dev.bus, dev.slot, dev.func, PCI_COMMAND,
         command and not Unsigned_16'(3));
      pciWriteConfig32
        (dev.bus, dev.slot, dev.func, bar, 16#FFFF_FFFF#);
      if is64Bit then
         pciWriteConfig32
           (dev.bus, dev.slot, dev.func, bar + 4, 16#FFFF_FFFF#);
      end if;

      probeLo := pciReadConfig32
        (dev.bus, dev.slot, dev.func, bar);
      if is64Bit then
         probeHi := pciReadConfig32
           (dev.bus, dev.slot, dev.func, bar + 4);
      end if;

      --  Restore the BAR before re-enabling memory decoding.
      if is64Bit then
         pciWriteConfig32
           (dev.bus, dev.slot, dev.func, bar + 4, originalHi);
      end if;
      pciWriteConfig32
        (dev.bus, dev.slot, dev.func, bar, originalLo);
      pciWriteConfig16
        (dev.bus, dev.slot, dev.func, PCI_COMMAND, command);

      if is64Bit then
         barMask := Shift_Left (Unsigned_64 (probeHi), 32) or
                    Unsigned_64 (probeLo and 16#FFFF_FFF0#);
         size := (not barMask) + 1;
      else
         barMask := Unsigned_64 (probeLo and 16#FFFF_FFF0#);
         size := Unsigned_64 ((not Unsigned_32 (barMask)) + 1);
      end if;

      if size < 4096 or else size > Limit or else
         (size and (size - 1)) /= 0
      then
         return 0;
      end if;
      return size;
   end probeMemoryBARSize;

   --  The function's PCI power state, read from its configuration space
   --  without writing it (Intel_GPU_PCI_Power decodes any type-0 header's
   --  PM capability; none present is "unavailable"). For diagnostics.
   function Power_Name (dev : PCIDeviceInfo) return String is
      Config : Intel_GPU_PCI_Power.Configuration;
   begin
      for Byte in Config'Range loop
         Config (Byte) := pciReadConfig8 (dev.bus, dev.slot, dev.func, Unsigned_8 (Byte));
      end loop;
      return Intel_GPU_PCI_Power.Name (Intel_GPU_PCI_Power.Decode (Config));
   end Power_Name;

   --  PCI functions whose driver was refused for an unassigned memory BAR,
   --  read again after ACPI's startup AML (touchpad bring-up: firmware's
   --  _PS3 on the LPSS I2C controllers enters D3 and clears BAR 0). A
   --  bounded diagnostic list; functions past its end are only logged once.
   MAXIMUM_REFUSED_BARS : constant := 8;
   subtype Refused_BAR_Count is Natural range 0 .. MAXIMUM_REFUSED_BARS;
   type Refused_BAR is record
      Location : PCIDeviceInfo;
      Register : Unsigned_8 := 0;
   end record;
   Refused_BARs : array (1 .. MAXIMUM_REFUSED_BARS) of Refused_BAR;
   Refused_BAR_Total : Refused_BAR_Count := 0;

   procedure Remember_Refused_BAR (dev : PCIDeviceInfo; Register : Unsigned_8) is
   begin
      if Refused_BAR_Total < MAXIMUM_REFUSED_BARS then
         Refused_BAR_Total := Refused_BAR_Total + 1;
         Refused_BARs (Refused_BAR_Total) := (Location => dev, Register => Register);
      end if;
   end Remember_Refused_BAR;

   --  PCI-BAR-001: bring any PCI function with a PM capability to D0 BEFORE
   --  reading/assigning BARs or enabling PCI_COMMAND, regardless of whether
   --  its BARs currently read 0 or non-zero. Leaving a function in D3hot with
   --  a populated BAR (e.g. IdeaPad LPSS I2C 00:15.1 on warm reboot) makes
   --  MMIO read 0xFFFFFFFF and fails driver reset; enabling PCI_COMMAND before
   --  D3hot -> D0 also loses PCI_COMMAND when No_Soft_Reset=0.
   procedure Ensure_Device_D0
     (dev            : PCIDeviceInfo;
      Name           : String;
      Power_Ready    : out Boolean;
      Defer_For_ACPI : out Boolean)
   is
      use type PCI_Power_Control.Power_Up_Decision;
      use type PCI_Power_Control.Power_State;
      Config   : PCI_Power_Control.Configuration;
      Offset   : PCI_Power_Control.PM_Offset;
      Before   : Unsigned_16;
      Decision : PCI_Power_Control.Power_Up_Decision;
   begin
      Power_Ready := True;
      Defer_For_ACPI := False;
      for Byte in Config'Range loop
         Config (Byte) := pciReadConfig8 (dev.bus, dev.slot, dev.func, Unsigned_8 (Byte));
      end loop;
      PCI_Power_Control.Decide_Power_Up (Config, Offset, Before, Decision);
      case Decision is
         when PCI_Power_Control.Already_D0 | PCI_Power_Control.No_PM_Capability =>
            return;
         when PCI_Power_Control.Malformed_PM_Chain =>
            Warnings.Warn
              ("devmgr: " & Name & " at " & Location_Text (dev)
               & " has malformed PCI PM capability chain; continuing without PMCSR write");
            return;
         when PCI_Power_Control.Transition_To_D0 =>
            declare
               PMCSR   : constant Unsigned_8 :=
                 Unsigned_8 (Offset + PCI_Power_Control.PMCSR_Offset_From_Capability);
               After   : Unsigned_16;
               Ignored : Unsigned_64;
            begin
               pciWriteConfig16 (dev.bus, dev.slot, dev.func, PMCSR, PCI_Power_Control.To_D0 (Before));
               Ignored := CuBit.Waits.Sleep_For (PCI_Power_Control.D3hot_Recovery_Ms);
               After := pciReadConfig16 (dev.bus, dev.slot, dev.func, PMCSR);
               Warnings.Inform
                 ("devmgr: " & Name & " at " & Location_Text (dev)
                  & " power " & PCI_Power_Control.Power_State'Image (PCI_Power_Control.State_Of (Before))
                  & " -> " & PCI_Power_Control.Power_State'Image (PCI_Power_Control.State_Of (After))
                  & " (pmcsr " & Hex (Unsigned_64 (Before)) & " -> " & Hex (Unsigned_64 (After)) & ")"
                  & (if PCI_Power_Control.Resets_On_D0 (Before) then " (function reset on D0)" else ""));
               if After = 16#FFFF# or else PCI_Power_Control.State_Of (After) /= PCI_Power_Control.D0 then
                  Power_Ready := False;
                  if not Devmgr_Host_Windows.Known then
                     Defer_For_ACPI := True;
                  end if;
               end if;
            end;
      end case;
   end Ensure_Device_D0;

   --  PCI-BAR-001: give a memory BAR the firmware left at 0 an address
   --  inside its host bridge's windows (Devmgr_Host_Windows, from acpi.svc's
   --  _CRS snapshot), as Linux's pci_assign_unassigned_resources does:
   --  - placed by PCI_BAR_Assignment (proved) only where a window meets
   --    devmgr's device memory, at or above 1 MiB, clear of every extent
   --    claimed for devices and every ACPI root;
   --  - checked once more against devmgr's device-memory authority (fail
   --    closed: a data envelope granted later is ACPI's);
   --  - claimed for devices;
   --  - written with the function's memory decode off, then read back.
   --  Waiting is True when no window has been published yet: the caller
   --  defers the launch, and devmgr retries it when the windows arrive.
   procedure Assign_Unassigned_BAR
     (dev : PCIDeviceInfo; Register : Unsigned_8; Name : String; Waiting : out Boolean)
   is
      package BA renames PCI_BAR_Assignment;
      package PL renames PCI_BAR_Placement;
      use type BA.Outcome;
      PCI_Segment : constant Unsigned_16 := 0;   --  devmgr's PCI view is segment 0 (MCFG)
      Low : constant Unsigned_32 := pciReadConfig32 (dev.bus, dev.slot, dev.func, Register);
      Wide : constant Boolean := BA.Is_64 (Low);
      High : constant Unsigned_32 :=
        (if Wide and then Register < PCI_BASEADDR_0 + 5 * PCI_BAR_BYTES
         then pciReadConfig32 (dev.bus, dev.slot, dev.func, Register + PCI_BAR_BYTES) else 0);
      Prefetch_Bit : constant Unsigned_32 := 16#8#;
   begin
      Waiting := False;
      if BA.Is_IO (Low) or else BA.Decoded (Low, High, Wide) /= 0 then
         return;
      end if;
      declare
         Size : constant Unsigned_64 :=
           probeMemoryBARSize (dev, Register, CCL.Resource_Sections.MAX_DEVICE_MEMORY_BYTES);
      begin
         if Size = 0 or else Size > BA.Largest_BAR_Bytes then
            return;
         end if;
         if not Devmgr_Host_Windows.Known then
            Waiting := True;
            Warnings.Inform ("devmgr: " & Name & " at " & Location_Text (dev) & " BAR at " &
                             Hex (Unsigned_64 (Register)) & " unassigned (" & Hex (Size) &
                             " bytes); waiting for the host bridge's windows (PCI-BAR-001)");
            return;
         end if;
         declare
            Count : constant Natural := Devmgr_Host_Windows.Count_For (PCI_Segment, dev.bus);
            Windows : PL.Span_Array (1 .. Natural'Max (Count, 1));
            Last : Natural;
            --  Where placing is legal at all: devmgr's device memory, the
            --  runs the kernel granted it (whole pages, ascending).
            Runs : constant Natural := Devmgr_Authority.Device_Root_Count;
            Allowed : PL.Span_Array (1 .. Natural'Max (Runs, 1)) := [others => (0, 0)];
            --  Taken: every BAR extent and bridge window claimed for devices,
            --  and every ACPI root (firmware windows, PCI configuration,
            --  firmware data), which device memory never covers.
            BAR_Count : constant Natural := BAR_Extent_Store.Length (BAR_Extents_Claimed);
            ACPI_Windows : constant Natural := Devmgr_Authority.ACPI_Window_Count;
            PCI_Roots : constant Natural := Devmgr_Authority.PCI_Root_Count;
            Data_Roots : constant Natural := Devmgr_Authority.Data_Root_Count;
            Taken : PL.Span_Array (1 .. Natural'Max (BAR_Count + ACPI_Windows + PCI_Roots + Data_Roots, 1)) :=
              [others => (0, 0)];
            Next_Taken : Natural := 0;
            A : BA.Assignment;

            --  The whole pages of [First, First + Bytes) (not Valid when none).
            function Inner_Pages (First, Bytes : Unsigned_64) return PL.Span is
              (if Bytes = 0 or else First > Unsigned_64'Last - Bytes
                 or else (First + Bytes) / BA.Page_Bytes > PL.Page_Limit
               then (0, 0)
               else ((First + BA.Page_Bytes - 1) / BA.Page_Bytes, (First + Bytes) / BA.Page_Bytes));
            --  Every page [First, First + Bytes) touches (to the limit).
            function Outer_Pages (First, Bytes : Unsigned_64) return PL.Span is
              (if Bytes = 0 or else Bytes > Unsigned_64'Last - (BA.Page_Bytes - 1)
                 or else First > Unsigned_64'Last - (BA.Page_Bytes - 1) - Bytes
                 or else First / BA.Page_Bytes >= PL.Page_Limit
               then (0, 0)
               else (First / BA.Page_Bytes,
                     Unsigned_64'Min ((First + Bytes + BA.Page_Bytes - 1) / BA.Page_Bytes, PL.Page_Limit)));
            procedure Take (S : PL.Span) is
            begin
               if PL.Valid (S) and then Next_Taken < Taken'Last then
                  Next_Taken := Next_Taken + 1;
                  Taken (Next_Taken) := S;
               end if;
            end Take;
         begin
            Devmgr_Host_Windows.Windows_For
              (PCI_Segment, dev.bus, High_First => Wide and then (Low and Prefetch_Bit) /= 0, Result => Windows,
               Last => Last);
            for K in 1 .. Runs loop
               declare
                  First, Bytes : Unsigned_64;
               begin
                  Devmgr_Authority.Device_Root_Extent (K, First, Bytes);
                  Allowed (K) := Inner_Pages (First, Bytes);
               end;
            end loop;
            for I in 1 .. BAR_Count loop
               declare
                  E : constant Devmgr_Data_Windows.Page_Range := BAR_Extent_Store.Element_At (BAR_Extents_Claimed, I);
               begin
                  Take ((E.First_Page, E.First_Page + E.Pages));
               end;
            end loop;
            for K in 1 .. ACPI_Windows loop
               declare
                  W : constant Devmgr_Authority.ACPI_Window := Devmgr_Authority.ACPI_Window_At (K);
               begin
                  Take (Outer_Pages (W.First, W.Bytes));
               end;
            end loop;
            for K in 1 .. PCI_Roots loop
               declare
                  W : constant Devmgr_Authority.ACPI_Window := Devmgr_Authority.PCI_Root_At (K);
               begin
                  Take (Outer_Pages (W.First, W.Bytes));
               end;
            end loop;
            for K in 1 .. Data_Roots loop
               declare
                  D : constant Devmgr_Authority.Data_Root := Devmgr_Authority.Data_Root_At (K);
               begin
                  Take (Outer_Pages (D.First, D.Bytes));
               end;
            end loop;
            BA.Assign (Low, High, Size, Windows (1 .. Last), Allowed (1 .. Runs), Taken (1 .. Next_Taken), A);
            if A.Result /= BA.Assigned then
               Warnings.Warn ("devmgr: " & Name & " at " & Location_Text (dev) & " BAR at " &
                              Hex (Unsigned_64 (Register)) & " (" & Hex (Size) & " bytes) not placed: " &
                              BA.Outcome'Image (A.Result) & " in" & Natural'Image (Last) & " window(s) and" &
                              Natural'Image (Runs) & " device-memory run(s), at or above " &
                              Hex (BA.Lowest_Placement_Bytes));
               return;
            end if;
            declare
               Base : constant Unsigned_64 := A.Where.First * BA.Page_Bytes;
               Bytes : constant Unsigned_64 := (A.Where.Past - A.Where.First) * BA.Page_Bytes;
               Claim : Devmgr_Memory_Claims.Claim_Result;
               Report : Devmgr_Authority.Capacity_Report;
               Room : BAR_Extent_Store.Capacity_Report;
               Command : constant Unsigned_16 := pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND);
               use type Devmgr_Memory_Claims.Claim_Result;
            begin
               if not Devmgr_Authority.Covered (Base, Bytes) then
                  Warnings.Warn ("devmgr: " & Name & " at " & Location_Text (dev) & " BAR place " & Hex (Base) &
                                 " +" & Hex (Bytes) & " is outside devmgr's device memory; not assigned");
                  return;
               end if;
               Devmgr_Authority.Claim_Device_Pages (A.Where.First, A.Where.Past, Claim, Report);
               if Claim /= Devmgr_Memory_Claims.Granted then
                  Warnings.Warn ("devmgr: " & Name & " at " & Location_Text (dev) & " BAR place " & Hex (Base) &
                                 " could not be claimed for devices: " &
                                 Devmgr_Memory_Claims.Claim_Result'Image (Claim));
                  return;
               end if;
               BAR_Extent_Store.Append
                 (BAR_Extents_Claimed, (First_Page => A.Where.First, Pages => A.Where.Past - A.Where.First), Room);
               --  Memory decode off while the BAR moves (PCI Local Bus 3.0,
               --  6.2.5.1), high word first, then back to what it was.
               pciWriteConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND, Command and not PCI_COMMAND_MEMORY);
               if Wide then
                  pciWriteConfig32 (dev.bus, dev.slot, dev.func, Register + PCI_BAR_BYTES, A.New_High);
               end if;
               pciWriteConfig32 (dev.bus, dev.slot, dev.func, Register, A.New_Low);
               pciWriteConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND, Command);
               declare
                  Read_Low : constant Unsigned_32 := pciReadConfig32 (dev.bus, dev.slot, dev.func, Register);
                  Read_High : constant Unsigned_32 :=
                    (if Wide then pciReadConfig32 (dev.bus, dev.slot, dev.func, Register + PCI_BAR_BYTES) else 0);
               begin
                  Warnings.Inform
                    ("devmgr: " & Name & " at " & Location_Text (dev) & " BAR at " & Hex (Unsigned_64 (Register)) &
                     " assigned " & Hex (Base) & " +" & Hex (Bytes) & " in its host bridge's window" &
                     (if BA.Decoded (Read_Low, Read_High, Wide) = Base then ""
                      else "; READ BACK " & Hex (BA.Decoded (Read_Low, Read_High, Wide)) & " (not taken)"));
               end;
            end;
         end;
      end;
   end Assign_Unassigned_BAR;

   procedure Report_Refused_BARs (Moment : String) is
   begin
      for I in 1 .. Refused_BAR_Total loop
         declare
            D : constant PCIDeviceInfo := Refused_BARs (I).Location;
            Register : constant Unsigned_8 := Refused_BARs (I).Register;
         begin
            Warnings.Inform ("devmgr: refused BAR at " & Location_Text (D) & " " & Moment & ": low="
                             & Hex (Unsigned_64 (pciReadConfig32 (D.bus, D.slot, D.func, Register)))
                             & " high=" & Hex (Unsigned_64 (pciReadConfig32 (D.bus, D.slot, D.func, Register + 4)))
                             & " command=" & Hex (Unsigned_64 (pciReadConfig16 (D.bus, D.slot, D.func, PCI_COMMAND)))
                             & " power=" & Power_Name (D));
         end;
      end loop;
   end Report_Refused_BARs;

   --  The bytes of the one DMA request Item's manifest declares: its named
   --  ceiling. 0 when it declares none.
   function Declared_DMA_Bytes (Item : DL.Child) return Unsigned_64 is
      use type CCL.Resource_Sections.Resource_Kind;
      Plan : constant CCL.Resource_Sections.Section_Plan := DL.Resources_Of (Item);
   begin
      for K in 1 .. Plan.Count loop
         if Plan.Entries (K).Kind = CCL.Resource_Sections.DMA then
            return Plan.Entries (K).Amount;
         end if;
      end loop;
      return 0;
   end Declared_DMA_Bytes;

   ---------------------------------------------------------------------------
   -- Setup xHCI: grant the driver only its precisely sized BAR and a bounded
   -- DMA arena, then send the physical configuration over a private endpoint.
   ---------------------------------------------------------------------------
   --  Linux's quirk_usb_handoff_xhci order (drivers/usb/host/pci-quirks.c,
   --  xHCI 1.2 section 4.22.1): take the controller from the firmware and
   --  halt it before devmgr's first DMA grant for it, which ends its
   --  pass-through in the kernel (Handoff_Contexts). Until then the
   --  firmware's legacy-USB DMA reaches its own memory; once the controller
   --  has its own domain the firmware no longer drives it. On the N150 the
   --  handoff, done later by xhci.drv behind a translating IOMMU, held the
   --  whole machine in SMM for ~10 s (image 34b, ms=9966).
   --  On a timeout, as Linux: BIOS ownership cleared, SMIs off, logged.
   XHCI_HANDOFF_WINDOW_BASE  : constant Unsigned_64 := 16#0000_6000_3000_0000#;
   XHCI_HANDOFF_WINDOW_BYTES : constant Unsigned_64 := 16#10_0000#;   -- 256 pages, the BAR ceiling
   XHCI_Handoff_Wait_Ms      : constant := 1_000;   -- Linux: 1 s for BIOS release
   XHCI_Ready_Wait_Ms        : constant := 1_000;   -- Linux: 1 s for CNR to clear
   XHCI_Halt_Wait_Ms         : constant := 16;      -- Linux: XHCI_MAX_HALT_USEC
   XHCI_CAPLENGTH_MASK       : constant Unsigned_32 := 16#FF#;
   XHCI_HCCPARAMS1_OFFSET    : constant Unsigned_64 := 16#10#;
   XHCI_USBCMD_OFFSET        : constant Unsigned_64 := 0;
   XHCI_USBSTS_OFFSET        : constant Unsigned_64 := 4;
   XHCI_CMD_RUN              : constant Unsigned_32 := 16#0000_0001#;
   XHCI_CMD_IRQS             : constant Unsigned_32 := 16#0000_040C#;   -- INTE, HSEE, EWE
   XHCI_STS_HALTED           : constant Unsigned_32 := 16#0000_0001#;
   XHCI_STS_NOT_READY        : constant Unsigned_32 := 16#0000_0800#;
   XHCI_CAP_ID_MASK          : constant Unsigned_32 := 16#FF#;
   XHCI_ABSENT_REGISTER      : constant Unsigned_32 := 16#FFFF_FFFF#;

   procedure Early_XHCI_Handoff
     (I : Inventory_Index; Phys, Pages : Unsigned_64; Name : String)
   is
      Window : constant Unsigned_64 :=
        XHCI_HANDOFF_WINDOW_BASE + Unsigned_64 (I - Inventory_Index'First) * XHCI_HANDOFF_WINDOW_BYTES;
      Mapped : constant Unsigned_64 := Pages * PAGE_BYTES;
      Started : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Mapping : Unsigned_64;

      function Read32 (Offset : Unsigned_64) return Unsigned_32 is
      begin
         return CuBit.Barriers.MMIO_Read32
           (To_Address (Integer_Address (Window + Offset)));
      end Read32;

      procedure Write32 (Offset : Unsigned_64; Value : Unsigned_32) is
      begin
         CuBit.Barriers.MMIO_Write32
           (To_Address (Integer_Address (Window + Offset)), Value);
      end Write32;

      --  Until (Read32 (Offset) and Mask) = Expected, at most Limit_Ms.
      function Wait_For (Offset : Unsigned_64; Mask, Expected : Unsigned_32;
                         Limit_Ms : Unsigned_64; Waited : out Unsigned_64) return Boolean
      is
         Begun : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      begin
         loop
            Waited := CuBit.Monotonic.Milliseconds - Begun;
            if (Read32 (Offset) and Mask) = Expected then
               return True;
            elsif Waited >= Limit_Ms then
               return False;
            end if;
            CuBit.Waits.Sleep_For (1);
         end loop;
      end Wait_For;

      HCC, Header, Before : Unsigned_32 := 0;
      Offset, Distance, Released_Ms, Ready_Ms, Halt_Ms : Unsigned_64 := 0;
      Op : Unsigned_64;
      Legacy : Unsigned_64 := 0;   --  the USBLEGSUP offset, 0: none
      Firmware_Owned, Released, Ready, Halted : Boolean := False;
   begin
      if Pages = 0 or else Mapped > XHCI_HANDOFF_WINDOW_BYTES then
         return;
      end if;
      Mapping := mapInto (myPID, Phys, Window, Pages, MAP_INTO_DEVICE,
                          Root.Process_Root, Devmgr_Authority.Device_Region (Phys, Mapped));
      if Mapping = reterr then
         Warnings.Warn ("devmgr: " & Name & " firmware handoff skipped: register map refused");
         return;
      end if;
      HCC := Read32 (XHCI_HCCPARAMS1_OFFSET);
      Op := Unsigned_64 (Read32 (0) and XHCI_CAPLENGTH_MASK);
      Offset := XHCI_Legacy.First_Offset (HCC);
      for Entry_Number in 1 .. Natural (Mapped / 4) loop
         exit when Offset = 0 or else not XHCI_Legacy.Fits (Offset, 8, Mapped);
         Header := Read32 (Offset);
         exit when Header = XHCI_ABSENT_REGISTER or else (Header and XHCI_CAP_ID_MASK) = 0;
         if (Header and XHCI_CAP_ID_MASK) = XHCI_Legacy.LEGACY_ID then
            Legacy := Offset;
            exit;
         end if;
         Distance := XHCI_Legacy.Next_Distance (Header);
         Offset := (if Distance = 0 then 0 else Offset + Distance);
      end loop;
      if Legacy /= 0 then
         Before := Read32 (Legacy);
         Firmware_Owned := (Before and XHCI_Legacy.BIOS_OWNED) /= 0;
         if Firmware_Owned then
            Write32 (Legacy, Before or XHCI_Legacy.OS_OWNED);
            Released := Wait_For (Legacy, XHCI_Legacy.BIOS_OWNED, 0,
                                  XHCI_Handoff_Wait_Ms, Released_Ms);
            if not Released then
               --  Linux: "xHCI BIOS handoff failed (BIOS bug ?)"; take it.
               Write32 (Legacy, (Read32 (Legacy) and not XHCI_Legacy.BIOS_OWNED)
                                or XHCI_Legacy.OS_OWNED);
            end if;
         end if;
         Write32 (Legacy + 4, XHCI_Legacy.Disable_SMIs (Read32 (Legacy + 4)));
      end if;
      --  Halted, so no schedule of the firmware's runs once the domain is
      --  the controller's own.
      if XHCI_Legacy.Fits (Op, 8, Mapped) then
         Ready := Wait_For (Op + XHCI_USBSTS_OFFSET, XHCI_STS_NOT_READY, 0,
                            XHCI_Ready_Wait_Ms, Ready_Ms);
         Write32 (Op + XHCI_USBCMD_OFFSET,
                  Read32 (Op + XHCI_USBCMD_OFFSET) and not (XHCI_CMD_RUN or XHCI_CMD_IRQS));
         Halted := Wait_For (Op + XHCI_USBSTS_OFFSET, XHCI_STS_HALTED, XHCI_STS_HALTED,
                             XHCI_Halt_Wait_Ms, Halt_Ms);
      end if;
      Warnings.Inform
        ("devmgr: " & Name & " firmware handoff " &
         (if Legacy = 0 then "legacy=absent"
          elsif not Firmware_Owned then "legacy=os-owned"
          elsif Released then "legacy=released in" & Unsigned_64'Image (Released_Ms) & " ms"
          else "legacy=TIMEOUT after" & Unsigned_64'Image (Released_Ms) &
               " ms, firmware ownership cleared") &
         (if Legacy /= 0 then "; SMIs off" else "") &
         "; " & (if not Ready then "not ready after" & Unsigned_64'Image (Ready_Ms) & " ms"
                 elsif Halted then "halted in" & Unsigned_64'Image (Halt_Ms) & " ms"
                 else "did not halt in" & Unsigned_64'Image (Halt_Ms) & " ms") &
         "; took" & Unsigned_64'Image (CuBit.Monotonic.Milliseconds - Started) &
         " ms, before its first DMA grant");
   end Early_XHCI_Handoff;

   procedure setupXHCI (I : Inventory_Index) is
      dev       : constant PCIDeviceInfo := inventory (I).location;
      child     : constant DL.Child := instances (I).Child;
      type XHCI_Interrupt_Mode is
        (XHCI_INTERRUPT_POLLING,
         XHCI_INTERRUPT_MSI,
         XHCI_INTERRUPT_MSIX);
      for XHCI_Interrupt_Mode use
        (XHCI_INTERRUPT_POLLING => 0,
         XHCI_INTERRUPT_MSI     => 1,
         XHCI_INTERRUPT_MSIX    => 2);

      bar0Lo    : Unsigned_32;
      bar0Hi    : Unsigned_32;
      bar0Phys  : Unsigned_64;
      barSize   : Unsigned_64;
      barPages  : Unsigned_64;
      pciCmd    : Unsigned_16;
      dmaPhys   : Unsigned_64;
      cfgMsg    : Message;
      replyTag  : MessageTag;
      interruptMode : XHCI_Interrupt_Mode := XHCI_INTERRUPT_POLLING;
      irqRet    : Unsigned_64;

      scratchpads : XHCI_Capabilities.Scratchpad_Buffer_Count;
      reportedSlots : Natural;
      dmaLayout : XHCI_DMA_Layout.Allocation;
      --  Bootstrap-only, uncached capability-register mapping, one page per
      --  controller. devmgr already owns physical mapping authority; it
      --  never touches rings or payloads.
      CAPABILITY_PROBE_BASE : constant Unsigned_64 := 16#0000_6000_1000_0000#;
      probePage : constant Unsigned_64 :=
        CAPABILITY_PROBE_BASE + Unsigned_64 (I - Inventory_Index'First) * PAGE_BYTES;
      OP_XHCI_CONFIGURE : constant Unsigned_32 := 16#0220#;
      Name : constant String := Instance_Text (I, "xhci.drv");
      --  A ceiling on devmgr's wait for the answer, which needs only the
      --  message check (tests/xhci-bringup sees a few milliseconds).
      XHCI_Configure_Answer_Ms : constant := 1_000;
      Asked, Answered : Unsigned_64;
      isPlatform : constant Boolean := inventory (I).isPlatformMMIO;
   begin
      if instances (I).PID = No_Process then
         return;
      end if;

      if isPlatform then
         bar0Phys := inventory (I).platformPhys;
         barSize  := inventory (I).platformSize;
      else
         bar0Lo := pciReadConfig32
           (dev.bus, dev.slot, dev.func, PCI_BASEADDR_0);
         bar0Hi := pciReadConfig32
           (dev.bus, dev.slot, dev.func, PCI_BASEADDR_1);

         if (bar0Lo and 1) /= 0 then
            debugPrint ("devmgr: xHCI BAR0 is not MMIO" & LF);
            return;
         elsif (bar0Lo and 16#6#) = 16#4# then
            bar0Phys := Shift_Left (Unsigned_64 (bar0Hi), 32) or
                        Unsigned_64 (bar0Lo and 16#FFFF_FFF0#);
         else
            bar0Phys := Unsigned_64 (bar0Lo and 16#FFFF_FFF0#);
         end if;

         barSize := probeMemoryBARSize (dev, PCI_BASEADDR_0);
      end if;

      if bar0Phys = 0 or else bar0Phys mod 4096 /= 0 or else
         barSize < 4096 or else barSize > 256 * 4096 then
         debugPrint ("devmgr: xHCI BAR probe failed" & LF);
         return;
      end if;
      barPages := (barSize + 4095) / 4096;

      if not isPlatform then
         pciCmd := pciReadConfig16
           (dev.bus, dev.slot, dev.func, PCI_COMMAND);
         pciWriteConfig16
           (dev.bus, dev.slot, dev.func,
            PCI_COMMAND, pciCmd or PCI_COMMAND_MEMORY_BUS_MASTER);
      end if;

      --  xHCI is a latency-sensitive producer: an allocated vector lets its
      --  driver block on event-ring changes instead of polling on the
      --  millisecond tick. MSI-X (QEMU's controller) stays masked until the
      --  driver has enabled its interrupter.
      steerInterrupts (child, "xhci.drv");
      if not isPlatform then
         Setup_Message_Interrupts (dev, child, Name, instances (I).Interrupts);
         interruptMode :=
           (case instances (I).Interrupts.Mode is
               when MSIX_Mode => XHCI_INTERRUPT_MSIX,
               when MSI_Mode  => XHCI_INTERRUPT_MSI,
               when Polled    => XHCI_INTERRUPT_POLLING);
      else
         DL.Withhold (child, "events");
         interruptMode := XHCI_INTERRUPT_POLLING;
      end if;

      if interruptMode = XHCI_INTERRUPT_POLLING then
         debugPrint ("devmgr: xHCI using queued polling fallback" & LF);
      end if;

      irqRet := mapInto (myPID, bar0Phys, probePage, 1, MAP_INTO_DEVICE,
                         Root.Process_Root, Devmgr_Authority.Device_Region (bar0Phys, PAGE_BYTES));
      if irqRet = reterr then
         Warnings.Warn ("devmgr: xHCI capability page map refused " &
           Hex (bar0Phys) & " +" & Hex (PAGE_BYTES));
         return;
      end if;
      declare
         structural : constant Unsigned_32 :=
           CuBit.Barriers.MMIO_Read32 (To_Address (Integer_Address (probePage + 4)));
         parameters : constant Unsigned_32 :=
           CuBit.Barriers.MMIO_Read32 (To_Address (Integer_Address (probePage + 8)));
         HCSPARAMS1_SLOTS_MASK : constant Unsigned_32 := 16#FF#;
      begin
         scratchpads := XHCI_Capabilities.Scratchpad_Count (parameters);
         reportedSlots := Natural (structural and HCSPARAMS1_SLOTS_MASK);
      end;
      if reportedSlots = 0 then
         Warnings.Warn ("devmgr: " & Name & " reports no device slots (HCSPARAMS1 MaxSlots=0)");
         return;
      end if;
      --  One device area per slot the controller reports, within the DMA
      --  ceiling its manifest declares (LIM-001: sized from the hardware).
      declare
         Ceiling : constant Unsigned_64 := Declared_DMA_Bytes (child);
         Fitting : constant Natural :=
           XHCI_DMA_Layout.Slots_Within (scratchpads, reportedSlots, Ceiling);
      begin
         if Fitting = 0 then
            Warnings.Warn ("devmgr: " & Name & " CAPACITY xhci-dma-ceiling limit=" &
              Unsigned_64'Image (Ceiling) & " demand=" &
              Unsigned_64'Image (XHCI_DMA_Layout.Bytes (XHCI_DMA_Layout.Plan (scratchpads, 1))) &
              " bytes (one slot)");
            return;
         elsif Fitting < reportedSlots then
            Warnings.Warn ("devmgr: " & Name & " CAPACITY xhci-dma-ceiling limit=" &
              Unsigned_64'Image (Ceiling) & " demand=" &
              Unsigned_64'Image (XHCI_DMA_Layout.Bytes (XHCI_DMA_Layout.Plan (scratchpads, reportedSlots))) &
              " bytes; slots" & Natural'Image (Fitting) & " of" & Natural'Image (reportedSlots));
         end if;
         dmaLayout := XHCI_DMA_Layout.Plan (scratchpads, Fitting);
      end;
      --  Before the first grant: the grant ends the controller's
      --  pass-through (Early_XHCI_Handoff).
      Early_XHCI_Handoff (I, bar0Phys, barPages, Name);
      if isPlatform then
         declare
            DMA_Mode : constant Unsigned_64 :=
              (if inventory (I).dmaNonCoherent
               then DMA_Allocation_ABI.Mode_Ordinary or DMA_Allocation_ABI.Non_Coherent_Flag
               else DMA_Allocation_ABI.Mode_Ordinary);
         begin
            dmaPhys := HC.Allocate_DMA
              (instances (I).PID, DL.Control (child), Unsigned_64 (dmaLayout.Order),
               DMA_VIRT_BASE, DMA_Mode, 0);
         end;
      else
         dmaPhys := allocDeviceDma (instances (I).PID, Unsigned_64 (dmaLayout.Order), DMA_VIRT_BASE,
                                    DL.Control (child), dev.bus, dev.slot, dev.func);
      end if;
      if dmaPhys = reterr then
         debugPrint ("devmgr: xHCI DMA allocation failed" & LF);
         return;
      end if;

      --  Its register BAR, as its manifest declares; its mouse and
      --  keyboard publication (to the registered consumers only; never
      --  registering or replacing them) and its endpoint to devmgr come
      --  from its manifest too.
      Give_Registers (child, "xhci.drv", bar0Phys, barPages * PAGE_BYTES, H.Read_Write);
      --  Its keyboards' and mice's urgency (SCHED-001), as it declares.
      if not Give_Declared_Scheduling (child) then
         Warnings.Inform ("devmgr: " & Name & " declares no input urgency");
      end if;
      --  Its lines (logstore tells instances apart by their process).
      Give_Logstore (child, Next_Log_Issuance);
      --  Its location, which names it in its log lines; the registers and
      --  DMA region come in the configure message, which it checks.
      DL.Set_Payload
        (child, LC.Encode (LC.Controller_Configuration'
           (Registers => bar0Phys, DMA => dmaPhys, Location => Routing_Of (dev)),
           LC.XHCI_Controller));
      if not DL.Start (child) then
         Close_Message_Interrupts (instances (I).Interrupts);
         instances (I).PID := No_Process;
         return;
      end if;

      cfgMsg :=
        (tag => (label => OP_XHCI_CONFIGURE,
                 length => 4, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words =>
           [0 => bar0Phys,
            --  BAR pages, the allocation's scratchpad count and its device
            --  slots (XHCI_DMA_Layout.Configuration_Word). The driver checks
            --  them against fresh HCSPARAMS reads before accessing DMA; this
            --  does not grant arbitrary allocation size.
            1 => XHCI_DMA_Layout.Configuration_Word
              (Unsigned_32 (barPages), dmaLayout, scratchpads),
            2 => dmaPhys,
            --  The interrupt mode devmgr programmed, and the controller's
            --  PCI identity for its log lines and quirk table.
            3 => XHCI_Controller_Identity.Encode
              (Unsigned_8 (XHCI_Interrupt_Mode'Enum_Rep (interruptMode)),
               (Vendor   => inventory (I).vendorID,
                Device   => inventory (I).deviceID,
                Revision => (if isPlatform then 0
                             else pciReadConfig8 (dev.bus, dev.slot, dev.func, PCI_REVISION_ID))))], senderDomain => <>);
      --  The driver answers once it has checked the message; its bring-up
      --  follows, and its outcome is its report (XHCI_Report). devmgr never
      --  waits on the hardware: the driver's threads call devmgr (its
      --  report, its logstore introduction), so a call spanning the
      --  bring-up held devmgr, and every driver calling it, for the
      --  controller's whole enumeration (IPC DAG).
      Asked := CuBit.Monotonic.Milliseconds;
      replyTag := capCall (DL.Mailbox (child), cfgMsg,
                           CuBit.Messages.Deadline_After (XHCI_Configure_Answer_Ms));
      Answered := CuBit.Monotonic.Milliseconds;
      --  How long devmgr itself waited on this driver, named by its
      --  location: the boot regression (tests/xhci-bringup) bounds it.
      Warnings.Inform ("devmgr: " & Name & " configure answered in" &
        Unsigned_64'Image (Answered - Asked) & " ms");
      if replyTag.label = REPLY_OK then
         instances (I).Bring_Up_Pending := True;
         instances (I).Configured_At := Asked;
      else
         Warnings.Inform ("devmgr: " & Name & " rejected setup (no device or a fault; " &
                          "see its lines)");
         Close_Message_Interrupts (instances (I).Interrupts);
         instances (I).PID := No_Process;
      end if;
   end setupXHCI;

   function XHCI_Report (From : Process_ID; Msg : Message) return Boolean is
      package R renames XHCI_Bring_Up_Report;
      I : constant Natural := Instance_Of (From, "xhci.drv");
      Ignore : Unsigned_64;
   begin
      if I = 0 or else not instances (I).Bring_Up_Pending
        or else Msg.tag.label not in R.Ready_Label | R.Failed_Label
      then
         return False;
      end if;
      instances (I).Bring_Up_Pending := False;
      --  Answered first: the driver then serves its devices, and the
      --  filesystem's mount below reads through it.
      Ignore := reply (From, NULL_MESSAGE);
      declare
         Name : constant String := Instance_Text (I, "xhci.drv");
         Took : constant Unsigned_64 := CuBit.Monotonic.Milliseconds - instances (I).Configured_At;
         Devices : constant Unsigned_64 := Msg.words (R.Devices_Word);
      begin
         if Msg.tag.label = R.Ready_Label and then Msg.tag.length >= R.Report_Words then
            --  The interrupter is enabled: unmask the entry and the function.
            Open_Message_Interrupts (instances (I).Interrupts);
            --  What this controller enumerated, named by its location, and
            --  how long its bring-up took from devmgr's configuration.
            Warnings.Inform ("devmgr: " & Name & " started; root ports" &
              Unsigned_64'Image (Msg.words (R.Ports_Word)) & ", connected" &
              Unsigned_64'Image (Msg.words (R.Connected_Word)) & "; devices keyboard=" &
              (if R.Has (Devices, R.Keyboard_Bit) then "1" else "0") & " mouse=" &
              (if R.Has (Devices, R.Mouse_Bit) then "1" else "0") & " storage=" &
              (if R.Has (Devices, R.Storage_Bit) then "1" else "0") & "; bring-up" &
              Unsigned_64'Image (Took) & " ms");
            --  Read-only optical block endpoint; no raw controller authority.
            --  The filesystem has one optical volume (@cd:0): the first
            --  controller whose USB storage holds the boot medium (ISO 9660)
            --  serves it.
            if filesystemPID /= No_Process and then not Optical_Storage_Ready and then
              R.Has (Devices, R.Storage_Bit)
            then
               Optical_Storage_Ready :=
                 Attach_Storage (Fs_Attachments.Optical_Device, instances (I).Child,
                                 Ordinal_Of (I, "xhci.drv"));
            end if;
            --  USB disks (never the boot medium) are not in this report:
            --  the driver reports each as it comes and goes, at boot too,
            --  after this one (Note_Disk_Report, FS-034).
         else
            Warnings.Inform ("devmgr: " & Name & " rejected setup (no device or a fault; " &
                             "see its lines); result" &
                             Unsigned_64'Image (Msg.words (R.Failure_Word)) &
                             " (XHCI.Init_Result position) after" & Unsigned_64'Image (Took) & " ms");
            Close_Message_Interrupts (instances (I).Interrupts);
            instances (I).PID := No_Process;
         end if;
      end;
      return True;
   end XHCI_Report;

   --  The first Await_XHCI_Bring_Ups after a controller was accepted logs
   --  devmgr's wait, also when every report came in before it (0 ms): one
   --  line per boot (tests/xhci-bringup).
   XHCI_Wait_Logged : Boolean := False;

   procedure Await_XHCI_Bring_Ups is
      Started : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Deadline : constant Unsigned_64 := CuBit.Messages.Deadline_After (XHCI_Bring_Up_Wait_Ms);
      Sender : Process_ID;
      Msg : Message;
      Received : Boolean;
   begin
      if not (for some I in 1 .. inventoryCount => instances (I).Bring_Up_Pending) then
         if not XHCI_Wait_Logged
           and then (for some I in 1 .. inventoryCount => instances (I).Configured_At /= 0)
         then
            XHCI_Wait_Logged := True;
            Warnings.Inform ("devmgr: xHCI bring-ups reported; devmgr waited 0 ms");
         end if;
         return;
      end if;
      --  Each report taken (XHCI_Report) clears its controller's pending
      --  mark, so the wait ends with the last report: Deadline matters only
      --  when a controller never reports.
      while (for some I in 1 .. inventoryCount => instances (I).Bring_Up_Pending) loop
         FRT.Receive_Request_Until (Fnd.Milliseconds (Deadline), Sender, Msg, Received);
         if Received then
            if Sender /= No_Process then
               Answer_Startup_Message (Sender, Msg);
            end if;
         elsif CuBit.Monotonic.Milliseconds >= Deadline then
            Warnings.Warn ("devmgr: an xHCI bring-up was not reported within" &
              Natural'Image (XHCI_Bring_Up_Wait_Ms) & " ms; boot goes on, and its devices " &
              "attach when it reports");
            return;
         end if;
         --  Otherwise woken with nothing to take before Deadline: wait on.
      end loop;
      --  How long devmgr's boot waited on the bring-ups (tests/xhci-bringup).
      if not XHCI_Wait_Logged then
         XHCI_Wait_Logged := True;
         Warnings.Inform ("devmgr: xHCI bring-ups reported; devmgr waited" &
           Unsigned_64'Image (CuBit.Monotonic.Milliseconds - Started) & " ms");
      end if;
   end Await_XHCI_Bring_Ups;

   ---------------------------------------------------------------------------
   --  The generic PCI launch (HW-002, docs/device-matching.md "Generic PCI
   --  launch"): a driver bound by its declared match that devmgr has no
   --  dedicated setup for. Everything it gets comes from its manifest: one
   --  window per device-memory request (at most its BAR and its max_bytes),
   --  its MSI or MSI-X interrupt, its one DMA region and its endpoint to
   --  devmgr. Where they are reaches it as a Generic_PCI launch
   --  configuration; MSI-X stays masked until it reports ready.
   ---------------------------------------------------------------------------
   --  One definition of the largest DMA region (LIM-001): the kernel's
   --  buddy order (Contiguous_Memory), which the manifest compiler's
   --  ceiling must equal, so every declared DMA request is allocatable.
   pragma Compile_Time_Error
     (CCL.Resource_Sections.MAX_DMA_BYTES /= Contiguous_Memory.Maximum_Bytes,
      "the manifest DMA ceiling is not the kernel's largest contiguous block");
   pragma Compile_Time_Error
     (CCL.Resource_Sections.PAGE_BYTES /= Contiguous_Memory.Page_Bytes,
      "the manifest and the kernel disagree on the page size");
   pragma Compile_Time_Error
     (2 ** XHCI_DMA_Layout.Allocation_Order'Last > Contiguous_Memory.Maximum_Pages,
      "the largest xHCI allocation exceeds the kernel's largest contiguous block");
   --  Generic drivers launched, awaiting or past their readiness report:
   --  at most one per inventory entry.
   Generic_Capacity : constant := CuBit.Devices.MAX_PCI_DEVICES;
   type Generic_Child is record
      PID        : Process_ID := No_Process;
      Launched   : DL.Child := DL.No_Child;
      Interrupts : Message_Function;
      Device     : Inventory_Device;
      Name       : String (1 .. 64) := [others => ' '];
      Name_Len   : Natural range 0 .. 64 := 0;
      Waiting    : Boolean := False;
      --  It reported OP_READY: it serves its device on its endpoint.
      Serving    : Boolean := False;
   end record;
   Generic_Children : array (1 .. Generic_Capacity) of Generic_Child;
   Generic_Total : Natural range 0 .. Generic_Capacity := 0;
   Generic_Started : array (Inventory_Index) of Boolean := [others => False];
   --  PCI-BAR-001: the last Launch_Generic_PCI stopped only because a BAR
   --  waits for the host bridge's windows. The caller marks the device so
   --  that it is launched again once they are published.
   Launch_Deferred : Boolean := False;
   Waiting_For_Windows : array (Inventory_Index) of Boolean := [others => False];

   procedure Launch_Generic_PCI_Ex
     (Item       : Inventory_Device;
      Name       : String;
      Use_ELF    : Boolean;
      ELF_Addr   : System.Address;
      ELF_Size   : Unsigned_64;
      Reuse_Slot : Natural;
      Launched   : out Boolean)
   is
      package RS renames CCL.Resource_Sections;
      use type RS.Resource_Kind;
      use type RS.Basis_Kind;
      use type RS.Rights_Kind;
      dev : constant PCIDeviceInfo := Item.location;
      Child : DL.Child;
      PID : Process_ID;
      Plan : RS.Section_Plan;
      Config : LC.Generic_PCI_Configuration;
      Interrupts : Message_Function;
      Window : LC.Window_Count := 0;
      DMA_Requests : Natural := 0;
      Failed : Boolean := False;

      procedure Refuse (Why : String) is
      begin
         Warnings.Warn ("devmgr: " & Name & " at " & Location_Text (dev) & " not started: " & Why);
         Failed := True;
      end Refuse;
   begin
      Launched := False;
      Launch_Deferred := False;
      if Use_ELF then
         Child := DL.Spawn (Name, ELF_Addr, ELF_Size);
         if Child /= DL.No_Child then
            declare
               Driver : constant CCL.Device_Index.Driver_Count :=
                 Devmgr_Bindings.Driver_Named (Name);
               Own : constant CCL.Device_Sections.Match_Table := DL.Devices_Of (Child);
            begin
               if (if Driver = 0 then Own.Count > 0
                   else not Devmgr_Bindings.Agrees (Driver, Own))
               then
                  Warnings.Warn ("devmgr: hot-swap " & Name & " .cubit.devices mismatch; refused");
                  DL.Abandon (Child);
                  DL.Release (Child);
                  return;
               end if;
            end;
            Sources.Started (DL.PID (Child), "", Name);
         end if;
      else
         Child := spawnFromBootStorage (Name);
      end if;
      if Child = DL.No_Child then
         Warnings.Warn ("devmgr: " & Name & " bound to " & Location_Text (dev) & " but not spawned");
         return;
      end if;
      PID := DL.PID (Child);
      Plan := DL.Resources_Of (Child);
      if Plan.Basis.Kind /= RS.PCI_Basis and then Plan.Count > 0 then
         Refuse ("its resources are not relative to a PCI function");
      end if;
      --  Step 1 (unconditional): bring the PCI function to D0 BEFORE reading
      --  or assigning BARs or enabling PCI_COMMAND.
      if not Failed then
         declare
            Power_Ready, Defer_For_ACPI : Boolean;
         begin
            Ensure_Device_D0 (dev, Name, Power_Ready, Defer_For_ACPI);
            if Defer_For_ACPI then
               Launch_Deferred := True;
               Refuse ("did not enter D0 before ACPI; waiting for host bridge/ACPI startup");
            elsif not Power_Ready then
               Refuse ("function did not enter D0 (power=" & Power_Name (dev) & ")");
            end if;
         end;
      end if;
      Config.Location := Routing_Of (dev);
      Config.Vendor := Unsigned_64 (Item.vendorID);
      Config.Device := Unsigned_64 (Item.deviceID);
      Config.Revision := Unsigned_64 (pciReadConfig8 (dev.bus, dev.slot, dev.func, 8));
      Config.Class_Code := Shift_Left (Unsigned_64 (Item.classCode), 8) or Unsigned_64 (Item.progIf);
      steerInterrupts (Child, Name);
      if H.Valid (Logstore_Endpoint) then
         DL.Give_Service (Child, Unsigned_32 (DRIVER_LOGSTORE),
           H.Badged (Logstore_Endpoint, H.Read_Write,
             CuBit.Log_Protocol.Publisher_Tag
               (Driver_Log_Budget, Next_Log_Issuance)));
      end if;
      --  A network driver's (service "network-stack" ...) request: netstack's
      --  endpoint badged as the network driver's authority, as virtio-net
      --  gets it (docs/net-link.md); only requests for that role are answered.
      if netstackPID /= No_Process then
         DL.Give_Service (Child, Unsigned_32 (DRIVER_NETSTACK),
           H.Badged (DL.Mailbox (netstackChild), H.Read_Write,
                     CuBit.Network_Authority.Driver_Authority_Tag));
      end if;

      for I in 1 .. Plan.Count loop
         exit when Failed;
         declare
            R : constant RS.Resource := Plan.Entries (I);
         begin
            case R.Kind is
               when RS.Device_Memory =>
                  if Window = LC.Maximum_Windows then
                     Refuse ("more device-memory requests than PCI BARs");
                  else
                     declare
                        Waiting : Boolean;
                     begin
                        Assign_Unassigned_BAR (dev, PCI_BASEADDR_0 + Unsigned_8 (R.Index) * PCI_BAR_BYTES, Name, Waiting);
                        if Waiting then
                           Launch_Deferred := True;
                        end if;
                     end;
                     declare
                        Offset : constant Unsigned_8 := PCI_BASEADDR_0 + Unsigned_8 (R.Index) * PCI_BAR_BYTES;
                        Low : constant Unsigned_32 := pciReadConfig32 (dev.bus, dev.slot, dev.func, Offset);
                        High : constant Unsigned_32 :=
                          (if (Low and PCI_BAR_TYPE_MASK) = PCI_BAR_TYPE_64 and then R.Index < 5
                           then pciReadConfig32 (dev.bus, dev.slot, dev.func, Offset + PCI_BAR_BYTES) else 0);
                        Base : constant Unsigned_64 :=
                          Shift_Left (Unsigned_64 (High), 32) or Unsigned_64 (Low and PCI_BAR_ADDRESS_MASK);
                        Size : constant Unsigned_64 :=
                          probeMemoryBARSize (dev, Offset, RS.MAX_DEVICE_MEMORY_BYTES);
                        --  Never more than the BAR decodes (Devmgr_Windows).
                        Grant : constant Devmgr_Windows.Window_Grant :=
                          Devmgr_Windows.Window (R.Amount, Size);
                        Bytes : constant Unsigned_64 := Grant.Bytes;
                     begin
                        if Launch_Deferred and then Base = 0 then
                           Refuse ("BAR" & Unsigned_32'Image (R.Index) &
                                   " waits for the host bridge's windows; started when they are published");
                        elsif (Low and PCI_BAR_IO) /= 0 or else Base = 0 or else Size = 0 then
                           --  The raw evidence (touchpad bring-up, image 27): the
                           --  BAR words as found, the decoded size, the command
                           --  register and the PCI power state, so an unassigned
                           --  BAR can be told from one a D3 entry cleared.
                           Refuse ("BAR" & Unsigned_32'Image (R.Index) & " is not an assigned memory BAR (low="
                                   & Hex (Unsigned_64 (Low)) & " high=" & Hex (Unsigned_64 (High))
                                   & " size=" & Hex (Size) & " command="
                                   & Hex (Unsigned_64 (pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND)))
                                   & " power=" & Power_Name (dev) & ")");
                           Remember_Refused_BAR (dev, Offset);
                        elsif not Devmgr_Authority.Covered (Base, Bytes) then
                           Refuse ("BAR" & Unsigned_32'Image (R.Index) & " outside device memory");
                        else
                           if Grant.Clamped then
                              Warnings.Inform
                                ("devmgr: " & Name & " BAR" & Unsigned_32'Image (R.Index) &
                                 " request of" & Unsigned_64'Image (R.Amount) &
                                 " bytes clamped to the BAR's" & Unsigned_64'Image (Size));
                           end if;
                           Window := Window + 1;
                           Config.Windows (Window) := (First => Base, Bytes => Bytes);
                           if not DL.Give_Nth (Child, ST.Device_Memory, Window,
                             Devmgr_Authority.Device_Copy
                               (Base, Bytes, (if R.Rights = RS.Read_Only then H.Read_Only else H.Read_Write)))
                           then
                              Refuse ("its manifest has no device-memory binding" & Natural'Image (Window));
                           end if;
                        end if;
                     end;
                  end if;
               when RS.DMA =>
                  DMA_Requests := DMA_Requests + 1;
                  if DMA_Requests > 1 then
                     Refuse ("more than one dma request");
                  else
                     declare
                        Pages : constant Unsigned_64 := (R.Amount + PAGE_BYTES - 1) / PAGE_BYTES;
                        Order : Unsigned_64 := 0;
                        Physical : Unsigned_64;
                     begin
                        --  The compiler admits 1 .. MAX_DMA_BYTES (checked above to
                        --  be the kernel's largest block); refuse anything else
                        --  by name rather than allocate a smaller region.
                        if Pages not in 1 .. Contiguous_Memory.Maximum_Pages then
                           Refuse ("CAPACITY dma-region limit=" &
                             Unsigned_64'Image (Unsigned_64 (Contiguous_Memory.Maximum_Bytes)) &
                             " demand=" & Unsigned_64'Image (R.Amount) & " bytes");
                           Physical := reterr;
                        else
                           Order := Unsigned_64 (Contiguous_Memory.Order_For (Natural (Pages)));
                           Physical := allocDeviceDma (PID, Order, DMA_VIRT_BASE, DL.Control (Child),
                                                       dev.bus, dev.slot, dev.func);
                        end if;
                        if Failed then
                           null;
                        elsif Physical = reterr then
                           Refuse ("DMA allocation of" & Unsigned_64'Image (R.Amount) & " bytes failed");
                        else
                           Config.DMA := (First => Physical,
                                          Bytes => Shift_Left (Unsigned_64'(1), Natural (Order)) * PAGE_BYTES);
                           Config.DMA_Virtual := DMA_VIRT_BASE;
                        end if;
                     end;
                  end if;
               when RS.IO_Ports =>
                  Refuse ("I/O port BARs are not given by the generic launch");
               when RS.Interrupt =>
                  null;
               when RS.Scheduling =>
                  --  Real-time CPU, exactly as its manifest declares
                  --  (budget, period); the kernel's admission caps the total.
                  if not DL.Give_First
                    (Child, ST.Scheduling,
                     H.Narrowed (Root.Scheduling_Root, Budget => R.Amount, Period => R.Extra))
                  then
                     Refuse ("its scheduling request has no binding");
                  end if;
            end case;
         end;
      end loop;
      Config.Window_Total := Window;

      if not Failed then
         --  Step 3: enable Memory Space and Bus Master only AFTER D0 is
         --  confirmed and BARs are assigned, so a D3hot -> D0 function reset
         --  (No_Soft_Reset=0) or BAR reassignment can never clear PCI_COMMAND.
         pciWriteConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND,
           pciReadConfig16 (dev.bus, dev.slot, dev.func, PCI_COMMAND) or PCI_COMMAND_MEMORY_BUS_MASTER);
         Setup_Message_Interrupts (dev, Child, Name, Interrupts);
         case Interrupts.Mode is
            when Polled    => Config.Delivery := LC.Polled; Config.Vectors := 0;
            when MSI_Mode  => Config.Delivery := LC.MSI;    Config.Vectors := 1;
            when MSIX_Mode =>
               Config.Delivery := LC.MSI_X;
               Config.Vectors := Unsigned_64 (Interrupts.Vectors.Count);
         end case;
         DL.Set_Payload (Child, LC.Encode (Config));
      end if;

      if Failed or else not DL.Start (Child) then
         if not Failed then
            Close_Message_Interrupts (Interrupts);
         end if;
         DL.Abandon (Child);
         DL.Release (Child);
         return;
      end if;
      --  It reports OP_READY or OP_NOT_PRESENT to the service loop
      --  (Generic_Report), which then unmasks or releases its vectors.
      declare
         Slot : Natural := Reuse_Slot;
         N_Len : constant Natural := Natural'Min (Name'Length, 64);
      begin
         if Slot not in 1 .. Generic_Total then
            if Generic_Total < Generic_Capacity then
               Generic_Total := Generic_Total + 1;
               Slot := Generic_Total;
            else
               Slot := 0;
            end if;
         end if;
         if Slot in 1 .. Generic_Capacity then
            Generic_Children (Slot) :=
              (PID => PID, Launched => Child, Interrupts => Interrupts, Device => Item,
               Name => [others => ' '], Name_Len => N_Len,
               Waiting => True, Serving => False);
            Generic_Children (Slot).Name (1 .. N_Len) :=
              Name (Name'First .. Name'First + N_Len - 1);
         end if;
      end;
      Launched := True;
      Warnings.Inform ("devmgr: " & Name & " launched for " & Device_Text (Item) &
                       (if Reuse_Slot /= 0 then " (hot-swap)" else " (generic launch)"));
   end Launch_Generic_PCI_Ex;

   procedure Launch_Generic_PCI (Item : Inventory_Device; Name : String) is
      Ignore_Launched : Boolean;
   begin
      Launch_Generic_PCI_Ex
        (Item => Item, Name => Name, Use_ELF => False,
         ELF_Addr => System.Null_Address, ELF_Size => 0,
         Reuse_Slot => 0, Launched => Ignore_Launched);
      pragma Unreferenced (Ignore_Launched);
   end Launch_Generic_PCI;

   --  Generic child I's place among the storage controllers' drivers (the
   --  disk ordinal Open_Disk and @ufs:N name).
   function Storage_Ordinal (I : Positive) return Natural is
      Count : Natural := 0;
   begin
      for J in 1 .. I - 1 loop
         if Generic_Children (J).Device.kind = CuBit.Devices.Storage_Controller
           and then Generic_Children (J).Launched /= DL.No_Child
         then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Storage_Ordinal;

   --  A disk ready: the filesystem names its root partition @ufs:N,
   --  read-only unless system.ccl declares it the system volume.
   procedure Attach_Disk (I : Positive) is
      Disk : constant Natural := Storage_Ordinal (I);
      Writable : constant Boolean := System_Disk_Writable and then Disk = 0;
      Driver : H.Endpoint;
   begin
      if Generic_Children (I).Launched = DL.No_Child then
         return;
      end if;
      Driver := DL.Mailbox (Generic_Children (I).Launched);
      if Attach_Storage_With
        (Fs_Attachments.UFS_Device, Fs_Attachments.Device_Ordinal (Disk),
         (if Writable
          then H.Badged (Driver, Read_Write_Grant, CuBit.Block_Devices.Write_Authority_Tag)
          else H.Copy (Driver, Read_Write_Grant)),
         System_Disk => Writable)
      then
         if Writable then
            UFS_Storage_Ready := True;
         end if;
         Warnings.Inform ("devmgr: disk" & Natural'Image (Disk) & " attached as @ufs:" &
                          Natural'Image (Disk) (2 .. Natural'Image (Disk)'Last) &
                          (if Writable then " (writable)" else " (read-only)"));
      end if;
   end Attach_Disk;

   --  An installed system's disk (storage.system-volume): its driver starts
   --  before procmgr, so the programs and data on the disk are there from
   --  the first launch. Its bring-up lines then reach only the serial log.
   procedure Launch_System_Disk is
   begin
      for I in 1 .. inventoryCount loop
         if deviceBindings (I).Kind = DI.Bound and then not Generic_Started (I)
           and then inventory (I).kind = CuBit.Devices.Storage_Controller
         then
            declare
               Name : constant String := Devmgr_Bindings.Name_Of (deviceBindings (I).Driver);
               Before : constant Natural := Generic_Total;
            begin
               if not Has_Driver_Setup (Name) then
                  Generic_Started (I) := True;
                  Launch_Generic_PCI (inventory (I), Name);
                  if Launch_Deferred then
                     Generic_Started (I) := False;
                     Waiting_For_Windows (I) := True;
                  end if;
                  if Generic_Total > Before and then waitReady (Generic_Children (Generic_Total).PID) then
                     Generic_Children (Generic_Total).Waiting := False;
                     Generic_Children (Generic_Total).Serving := True;
                     Open_Message_Interrupts (Generic_Children (Generic_Total).Interrupts);
                     Attach_Disk (Generic_Total);
                  elsif Generic_Total > Before then
                     Generic_Children (Generic_Total).Waiting := False;
                     Close_Message_Interrupts (Generic_Children (Generic_Total).Interrupts);
                  end if;
               end if;
            end;
         end if;
      end loop;
   end Launch_System_Disk;

   --  A generic driver's readiness report, in the service loop: True when
   --  From is one and the message was its report (answered here).
   function Generic_Report (From : Process_ID; Msg : Message) return Boolean is
      Ignore : Unsigned_64;
   begin
      for I in 1 .. Generic_Total loop
         if Generic_Children (I).Waiting and then Generic_Children (I).PID = From
           and then Msg.tag.label in OP_READY | OP_NOT_PRESENT
         then
            Generic_Children (I).Waiting := False;
            if Msg.tag.label = OP_READY then
               Generic_Children (I).Serving := True;
               Open_Message_Interrupts (Generic_Children (I).Interrupts);
               if Generic_Children (I).Device.kind = CuBit.Devices.Storage_Controller then
                  Ignore := reply (From, NULL_MESSAGE);
                  Attach_Disk (I);
                  return True;
               end if;
               Warnings.Inform ("devmgr: generic driver ready for " &
                                Device_Text (Generic_Children (I).Device));
            else
               Close_Message_Interrupts (Generic_Children (I).Interrupts);
               Warnings.Inform ("devmgr: generic driver declined " &
                                Device_Text (Generic_Children (I).Device));
            end if;
            Ignore := reply (From, NULL_MESSAGE);
            return True;
         end if;
      end loop;
      return False;
   end Generic_Report;

   --  The installer's Open_Disk (CuBit.Disk_Install), in the service loop.
   --  Installable internal disks are the ready generic storage drivers
   --  (e.g. UFS) in launch order, followed by ready NVMe controllers in PCI
   --  location order. Only a request through the disk-install badge is
   --  answered with a capability: Read_Only gives the driver's endpoint as
   --  it is, Read_Write one badged with the block write grant. Every grant
   --  is logged.
   procedure Open_Install_Disk (From : Process_ID; Msg : Message) is
      package DI renames CuBit.Disk_Install;
      Request : DI.Open_Request;
      Valid : Boolean;
      Seen : Natural := 0;
      Found_Generic : Natural := 0;
      Found_NVMe : Natural := 0;
   begin
      pragma Compile_Time_Error
        (Unsigned_64 (FAP.Badge_Disk_Install) /= DI.Authority_Tag,
         "CuBit.Disk_Install.Authority_Tag must match Authority_Policy.Badge_Disk_Install");
      if Fnd.Authority_Badge (Msg.authorityTag) /= FAP.Badge_Disk_Install then
         Warnings.Warn ("devmgr: disk open refused: no disk-install authority");
         Refuse (From, Answered => False);
         return;
      end if;
      DI.Decode ([Msg.words (DI.Ordinal_Word), Msg.words (DI.Access_Word)], Request, Valid);
      if Valid then
         for I in 1 .. Generic_Total loop
            if Generic_Children (I).Serving
              and then Generic_Children (I).Launched /= DL.No_Child
              and then Generic_Children (I).Device.kind = CuBit.Devices.Storage_Controller
            then
               if Seen = Natural (Request.Disk) then
                  Found_Generic := I;
                  exit;
               end if;
               Seen := Seen + 1;
            end if;
         end loop;
         if Found_Generic = 0 then
            --  Expose NVMe drives when running from a live RAM root
            --  (ramdiskPID /= No_Process), or for secondary NVMe drives
            --  (Ordinal > 0). Never expose the running @nvme:0 boot/system
            --  root disk as an install target.
            for I in 1 .. inventoryCount loop
               if Bound_To (I, "nvme.drv")
                 and then instances (I).PID /= No_Process
                 and then instances (I).Child /= DL.No_Child
                 and then (ramdiskPID /= No_Process or else Ordinal_Of (I, "nvme.drv") > 0)
               then
                  if Seen = Natural (Request.Disk) then
                     Found_NVMe := I;
                     exit;
                  end if;
                  Seen := Seen + 1;
               end if;
            end loop;
         end if;
      end if;
      if Found_Generic = 0 and then Found_NVMe = 0 then
         Warnings.Inform ("devmgr: disk open refused: no such disk");
         Refuse (From, Answered => False);
         return;
      end if;
      declare
         Driver : constant H.Endpoint :=
           (if Found_Generic /= 0
            then DL.Mailbox (Generic_Children (Found_Generic).Launched)
            else DL.Mailbox (instances (Found_NVMe).Child));
         Label : constant String :=
           (if Found_Generic /= 0
            then Device_Text (Generic_Children (Found_Generic).Device)
            else Device_Text (inventory (Found_NVMe)));
         Disk_Words : constant MessageWords := [Unsigned_64 (Request.Disk), 0, 0, 0];
         Given : constant Boolean :=
           Answer_With
             (From, Disk_Words, 1,
              (case Request.Mode is
                 when DI.Read_Only => H.Copy (Driver, H.Read_Write),
                 when DI.Read_Write =>
                   H.Badged (Driver, H.Read_Write, CuBit.Block_Devices.Write_Authority_Tag)));
      begin
         if Given then
            Warnings.Inform
              ("devmgr: disk" & DI.Disk_Ordinal'Image (Request.Disk) & " (" &
               Label & ") opened " &
               (case Request.Mode is
                  when DI.Read_Only => "read-only",
                  when DI.Read_Write => "read-write") & " for install");
         end if;
      end;
   end Open_Install_Disk;

   ---------------------------------------------------------------------------
   --  Table-named firmware data (CuBit.Firmware_Data_Exchange): one
   --  envelope at a time, for a program procmgr started approved with
   --  (acpi-firmware-data approve-declared), through the endpoint badge only
   --  procmgr mints for it. Devmgr_Data_Windows decides; this does the
   --  rest: gathers what devmgr knows (its roots, the MCFG's ECAM
   --  allocations, its claim ledger: every PCI BAR's whole extent and
   --  bridge window from enumeration, every driver's window), claims a
   --  granted envelope for ACPI for the rest of the boot, derives one
   --  capability per answered request and keeps it, and answers a repeated
   --  request id from the record, never deriving again.
   ---------------------------------------------------------------------------
   package FDX renames CuBit.Firmware_Data_Exchange;
   package DW renames Devmgr_Data_Windows;
   use type FDX.Disposition;

   type Data_Answer is record
      Owner      : Unsigned_64 := 0;      --  the requester's process identity
      Request    : Unsigned_64 := 0;      --  its request id
      Answer     : FDX.Disposition := FDX.Malformed;
      First_Page : Unsigned_64 := 0;
      Pages      : Unsigned_64 := 0;
      Grant      : H.Device_Memory := H.No_Device_Memory;  --  devmgr's copy
   end record;
   package Answer_Store is new Devmgr_Growable
     (Data_Answer, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   package Root_Store is new Devmgr_Growable
     (DW.Root, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   package Range_Store is new Devmgr_Growable
     (DW.Page_Range, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   use type Answer_Store.Growth_Status;
   use type Root_Store.Growth_Status;
   use type Range_Store.Growth_Status;

   Data_Answers  : Answer_Store.Store;
   Data_Roots    : Root_Store.Store;     --  every firmware root, by kind
   Device_Ranges : Range_Store.Store;    --  every device-memory root
   ECAM_Ranges   : Range_Store.Store;    --  every MCFG allocation
   Data_Facts_Read : Boolean := False;
   Data_Facts_Whole : Boolean := True;   --  False: a store could not grow

   --  As a Capacity_Report, for Warn_Capacity.
   function Report_Of (Status : Unsigned_64; Demand, Limit, Requested : Unsigned_64)
     return Ledgers.Capacity_Report is
     ((Status    => Ledgers.Port_Store.Growth_Status'Val (Status),
       Demand    => Demand, Limit => Limit, Requested => Requested));

   procedure Note_Growth (What : String; Report : Range_Store.Capacity_Report) is
   begin
      if Report.Status /= Range_Store.Grown then
         Data_Facts_Whole := False;
         Warn_Capacity (What, Report_Of (Range_Store.Growth_Status'Pos (Report.Status),
                                         Report.Demand, Report.Limit, Report.Requested));
      end if;
   end Note_Growth;

   -- Complete checked MCFG, including entries beyond the first copy chunk.
   procedure Read_ECAM is
      procedure Record_Exclusion (First, Bytes : Unsigned_64; Accepted : out Boolean) is
         Item : constant DW.Page_Range := (First_Page => First / PAGE_BYTES, Pages => Bytes / PAGE_BYTES);
         Report : Range_Store.Capacity_Report;
      begin
         Accepted := False;
         if First mod PAGE_BYTES /= 0 or else Bytes mod PAGE_BYTES /= 0 or else not DW.Valid_Range (Item) then return; end if;
         Range_Store.Append (ECAM_Ranges, Item, Report);
         Note_Growth ("firmware-data facts (ECAM)", Report);
         Accepted := Report.Status = Range_Store.Grown;
      end Record_Exclusion;
      procedure Read is new Devmgr_PCI_Broker.Read_Exclusions (Record_Exclusion);
      Status : Devmgr_PCI_Broker.Exclusion_Status;
   begin
      Read (Root.Firmware_Snapshot_Root, Status);
      if Status not in Devmgr_PCI_Broker.Collected | Devmgr_PCI_Broker.No_MCFG then
         Data_Facts_Whole := False;
         Warnings.Warn ("devmgr: stage ecam-facts fail " & Devmgr_PCI_Broker.Name (Status));
      end if;
   end Read_ECAM;

   --  What devmgr knows that does not change after boot: its roots and the
   --  MCFG. Read at the first request.
   procedure Read_Data_Facts is
      package AMC renames CuBit.ACPI_Memory_Classes;
      Report : Range_Store.Capacity_Report;
      Grown : Root_Store.Capacity_Report;
   begin
      Data_Facts_Read := True;
      for K in 1 .. Devmgr_Authority.ACPI_Window_Count loop
         declare
            W : constant Devmgr_Authority.ACPI_Window := Devmgr_Authority.ACPI_Window_At (K);
         begin
            Root_Store.Append
              (Data_Roots,
               (Pages => (First_Page => W.First / PAGE_BYTES, Pages => W.Bytes / PAGE_BYTES),
                Kind  => (case W.Kind is
                            when AMC.ACPI_NVS         => DW.NVS_Root,
                            when AMC.Firmware_Control => DW.Control_Root,
                            when AMC.PCI_Config       => DW.PCI_Config_Root)),
               Grown);
            Data_Facts_Whole := Data_Facts_Whole and then Grown.Status = Root_Store.Grown;
         end;
      end loop;
      for K in 1 .. Devmgr_Authority.Data_Root_Count loop
         declare
            R : constant Devmgr_Authority.Data_Root := Devmgr_Authority.Data_Root_At (K);
         begin
            Root_Store.Append
              (Data_Roots,
               (Pages => (First_Page => R.First / PAGE_BYTES, Pages => R.Bytes / PAGE_BYTES),
                Kind  => DW.Data_Root),
               Grown);
            Data_Facts_Whole := Data_Facts_Whole and then Grown.Status = Root_Store.Grown;
         end;
      end loop;
      for K in 1 .. Devmgr_Authority.PCI_Root_Count loop
         declare
            W : constant Devmgr_Authority.ACPI_Window := Devmgr_Authority.PCI_Root_At (K);
         begin
            Root_Store.Append
              (Data_Roots,
               (Pages => (First_Page => W.First / PAGE_BYTES, Pages => W.Bytes / PAGE_BYTES),
                Kind => DW.PCI_Config_Root), Grown);
            Data_Facts_Whole := Data_Facts_Whole and then Grown.Status = Root_Store.Grown;
         end;
      end loop;
      for K in 1 .. Devmgr_Authority.Device_Root_Count loop
         declare
            First, Bytes : Unsigned_64;
            Item : DW.Page_Range;
         begin
            Devmgr_Authority.Device_Root_Extent (K, First, Bytes);
            Item := (First_Page => First / PAGE_BYTES, Pages => Bytes / PAGE_BYTES);
            if DW.Valid_Range (Item) then
               Range_Store.Append (Device_Ranges, Item, Report);
               Note_Growth ("firmware-data facts (device roots)", Report);
            end if;
         end;
      end loop;
      Read_ECAM;
   end Read_Data_Facts;

   --  The answer to (Owner, Request) given before, or 0.
   function Answered_Before (Owner, Request : Unsigned_64) return Natural is
   begin
      for K in 1 .. Answer_Store.Length (Data_Answers) loop
         declare
            A : constant Data_Answer := Answer_Store.Element_At (Data_Answers, K);
         begin
            if A.Owner = Owner and then A.Request = Request then
               return K;
            end if;
         end;
      end loop;
      return 0;
   end Answered_Before;

   procedure Reply_Data (From : Process_ID; A : Data_Answer) is
      Words : constant MessageWords :=
        [FDX.Reply_Request_Word    => A.Request,
         FDX.Disposition_Word      => FDX.Disposition'Enum_Rep (A.Answer),
         FDX.Reply_First_Page_Word => (if FDX.Granted (A.Answer) then A.First_Page else 0),
         FDX.Reply_Page_Count_Word => (if FDX.Granted (A.Answer) then A.Pages else 0)];
      Msg : constant Message :=
        (tag => (label => FDX.Data_Window_Request, length => FDX.Reply_Words,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => Words, senderDomain => <>);
      ignore : Unsigned_64;
   begin
      if FDX.Granted (A.Answer) and then H.Valid (A.Grant) then
         declare
            Result : constant IPC.Reply_Result :=
              IPC.Reply_With (From, Msg, [IPC.Copied (H.Copy (A.Grant, H.Read_Write))]);
         begin
            case Result.Outcome is
               when IPC.Transferred => null;
               when IPC.Delivered_Refused =>
                  Warnings.Warn ("devmgr: firmware data grant refused by the requester's table: " &
                                 H.Refusal'Image (Result.Why));
               when IPC.Refused =>
                  ignore := reply (From, Msg);
            end case;
         end;
      else
         ignore := reply (From, Msg);
      end if;
   end Reply_Data;

   ---------------------------------------------------------------------------
   --  The platform-register pool (ACPI-POOL-001), devmgr's part of the flow
   --  (the whole flow is in the kernel's Platform_Pool spec):
   --    1. Build_Platform_Pool, right after the PCI scan and before any ACPI
   --       program starts (ACPI's _INI methods touch these registers):
   --       devmgr's own discovery (MCHBAR, the PMC, and the sideband
   --       subsystem's window and GPIO community ranges) is ADDED to the
   --       pool. devmgr maps none of it; the pool only permits mapping.
   --    2. Serve_Pool hands the ACPI backend its copy; it maps what AML
   --       touches.
   --    3. After _INI the ACPI service's _CRS report arrives (future work,
   --       marked "ACPI-POOL-001 step 3" below).
   --    4. Drivers devmgr binds claim their memory: chipset blocks are
   --       shared with firmware, device BARs revoked from it (kernel).
   --
   --  Build_Platform_Pool (Devmgr_Platform_Pool):
   --  what devmgr itself found of the chipset's register blocks and the
   --  firmware-reserved spans, added to the kernel's pool once after the
   --  PCI scan. devmgr first collects every member (with its typed kind),
   --  then declares the pool's sizes from what it found (members, and a
   --  claim per member and per device BAR extent), then installs them. The
   --  kernel keeps a bound driver's device BARs out (its claims) and shares
   --  the chipset blocks; devmgr never names a range it did not discover.
   ---------------------------------------------------------------------------
   Pool_Members : Natural := 0;

   --  The platform as observed at the pool build, for the quirk table.
   Platform : Platform_Quirks.Observed_Platform;

   --  The members installed (pages), for the GPIO bootstrap admission's
   --  Overlaps_Pool_Member.
   Pool_Ranges : Range_Store.Store;
   Pool_Ranges_Whole : Boolean := True;
   --  Room kept for the GPIO bootstrap admission's spans (step 1b): the
   --  quirk table's community count when the P2SB could not be read. It is
   --  declared as the pool's late room: the kernel admits Chipset_Shared
   --  members into it even after the pool is in use.
   Bootstrap_Room : Natural := 0;

   --  The QEMU edu device's BAR0 is 1 MiB (QEMU docs/specs/edu.rst).
   QEMU_Edu_BAR0_Bytes : constant := Devmgr_Platform_Pool.Edu_BAR0_Bytes;
   PCI_Vendor_Offset   : constant := 16#00#;
   PCI_Device_Offset   : constant := 16#02#;
   PCI_BAR0_Offset     : constant := 16#10#;
   PCI_Memory_BAR_Mask : constant Unsigned_32 := 16#FFFF_FFF0#;

   --  The sideband subsystem: the only code that touches the P2SB.
   package Sideband is new Platform_Quirks.Sideband
     (Read_Config_16 => pciReadConfig16, Read_Config_32 => pciReadConfig32,
      Write_Config_32 => pciWriteConfig32, Inform => Warnings.Inform, Warn => Warnings.Warn,
      Hex => Hex);

   --  Who a member is, for its log line (Detail: a port or a counter).
   type Member_Owner is
     (Host_Bridge_MCHBAR, PMC_PWRMBASE, LPC_LGMR, AMD_FCH_MMIO, GPIO_Community, Sideband_Window,
      Firmware_Reserved, Test_MCHBAR, Test_Community, Test_Window);

   type Pool_Candidate is record
      First, Bytes : Unsigned_64 := 0;
      Kind   : Platform_Pool_ABI.Pool_Member_Kind := Platform_Pool_ABI.Device_BAR;
      Owner  : Member_Owner := Firmware_Reserved;
      Detail : Unsigned_64 := 0;
   end record;
   package Candidate_Store is new Devmgr_Growable
     (Pool_Candidate, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   use type Candidate_Store.Growth_Status;
   Pool_Candidates : Candidate_Store.Store;
   Candidates_Short : Natural := 0;   --  members the list itself had no room for

   function Owner_Name (C : Pool_Candidate) return String is
     (case C.Owner is
        when Host_Bridge_MCHBAR => "host-bridge MCHBAR",
        when PMC_PWRMBASE       => "PMC PWRMBASE (LPIT residency counter " & Hex (C.Detail) & ")",
        when LPC_LGMR           => "LPC/eSPI generic memory range (LGMR " & Hex (C.Detail) & ")",
        when AMD_FCH_MMIO       => "AMD FCH ACPI MMIO (0xFED80000)",
        when GPIO_Community     => "P2SB GPIO community port " & Hex (C.Detail),
        when Sideband_Window    => "P2SB sideband window",
        when Firmware_Reserved  => "firmware-reserved span",
        when Test_MCHBAR        => "test profile: QEMU edu BAR0 for MCHBAR",
        when Test_Community     => "test profile: edu BAR0 for a GPIO community",
        when Test_Window        => "test profile: edu BAR0 for the sideband window");

   procedure Propose
     (Owner : Member_Owner; Kind : Platform_Pool_ABI.Pool_Member_Kind; First, Bytes : Unsigned_64;
      Detail : Unsigned_64 := 0)
   is
      Room : Candidate_Store.Capacity_Report;
   begin
      Candidate_Store.Append
        (Pool_Candidates,
         (First => First, Bytes => Bytes, Kind => Kind, Owner => Owner, Detail => Detail), Room);
      if Room.Status /= Candidate_Store.Grown then
         Candidates_Short := Candidates_Short + 1;
      end if;
   end Propose;

   procedure Add_Pool_Member (C : Pool_Candidate) is
      Pool   : constant H.Device_Memory := Devmgr_Authority.Platform_Pool_Root;
      Source : constant H.Device_Memory := Devmgr_Authority.Covering_Root (C.First, C.Bytes);
      Answer : Unsigned_64;
   begin
      if not H.Valid (Source) then
         Warnings.Warn ("devmgr: platform pool: " & Owner_Name (C) & " " & Hex (C.First) & " +" &
                        Hex (C.Bytes) & " is not device memory devmgr holds; left out");
         return;
      end if;
      Answer := CuBit.Handles.Platform_Pools.Insert (Pool, Source, C.First, C.Bytes, C.Kind);
      if Answer = 0 then
         Pool_Members := Pool_Members + 1;
         declare
            Room : Range_Store.Capacity_Report;
         begin
            Range_Store.Append
              (Pool_Ranges,
               (First_Page => C.First / Devmgr_Platform_Pool.Page_Bytes,
                Pages => C.Bytes / Devmgr_Platform_Pool.Page_Bytes), Room);
            if Room.Status /= Range_Store.Grown then
               Pool_Ranges_Whole := False;
            end if;
         end;
         Warnings.Inform ("devmgr: platform pool member " & Hex (C.First) & " +" & Hex (C.Bytes) &
                          " " & Platform_Pool_ABI.Member_Kind_Name (C.Kind) &
                          " owner=" & Owner_Name (C));
      else
         Warnings.Warn ("devmgr: platform pool: " & Owner_Name (C) & " " & Hex (C.First) & " +" &
                        Hex (C.Bytes) & " refused by the kernel (" & Unsigned_64'Image (Answer) & ")");
      end if;
   end Add_Pool_Member;

   --  Ranges left out of a span, in whole pages (Devmgr_Platform_Pool.Span).
   type Span_List is array (Positive range <>) of Devmgr_Platform_Pool.Span;

   --  A firmware-reserved piece is shared with firmware unless a PCI
   --  device's BAR devmgr claimed overlaps it: then the bound driver owns
   --  it (Device_BAR).
   function Piece_Kind (Owner : Member_Owner; Kind : Platform_Pool_ABI.Pool_Member_Kind;
                        S : Devmgr_Platform_Pool.Span) return Platform_Pool_ABI.Pool_Member_Kind is
     (if Owner /= Firmware_Reserved then Kind
      elsif Devmgr_Authority.Clear_Of_Devices (S.First, S.Bytes) then Platform_Pool_ABI.Chipset_Shared
      else Platform_Pool_ABI.Device_BAR);

   --  Propose what of S lies outside every exclusion I and up (each a
   --  valid span or empty), each piece one member of Owner.
   procedure Add_Outside
     (Owner : Member_Owner; Kind : Platform_Pool_ABI.Pool_Member_Kind;
      S : Devmgr_Platform_Pool.Span; Exclusions : Span_List; I : Positive)
   is
      package PP renames Devmgr_Platform_Pool;
      Low, High : PP.Span;
   begin
      if I > Exclusions'Last then
         Propose (Owner, Piece_Kind (Owner, Kind, S), S.First, S.Bytes);
      elsif not PP.Valid (Exclusions (I)) then
         Add_Outside (Owner, Kind, S, Exclusions, I + 1);
      else
         PP.Outside (S, Exclusions (I), Low, High);
         if Low.Bytes /= 0 then
            Add_Outside (Owner, Kind, Low, Exclusions, I + 1);
         end if;
         if High.Bytes /= 0 then
            Add_Outside (Owner, Kind, High, Exclusions, I + 1);
         end if;
      end if;
   end Add_Outside;

   --  The first enabled SystemMemory residency counter of the firmware's
   --  LPIT (Devmgr_Platform_Pool.LPIT_Memory_Counter), 0 without one.
   function LPIT_Counter return Unsigned_64 is
      package FS renames CuBit.Firmware_Snapshot;
      package PP renames Devmgr_Platform_Pool;
      use type FS.Outcome, FS.Byte_Count;
      Tables : constant FS.Authority := FS.Held (Root.Firmware_Snapshot_Root);
      Catalog : FS.Catalog_Info;
      D : FS.Table_Description;
      Status : FS.Outcome;
   begin
      FS.Info (Tables, Catalog, Status);
      if Status /= FS.Ok then
         return 0;
      end if;
      for T in 1 .. FS.Table_ID (Catalog.Table_Count) loop
         FS.Describe (Tables, T, D, Status);
         if Status = FS.Ok
           and then (for all I in FS.Signature_Index =>
                       D.Signature (I) =
                         Character'Pos (PP.LPIT_Signature (PP.LPIT_Signature'First + I - 1)))
         then
            declare
               Wanted : constant Natural := Natural (FS.Byte_Count'Min (D.Extent, FS.Chunk_Max));
               Bytes : FS.Byte_Array (1 .. Wanted);
               Copied : FS.Byte_Count;
            begin
               FS.Copy_Part (Tables, T, 0, Bytes, Copied, Status);
               if Status = FS.Ok and then Copied > 0 then
                  declare
                     Table : PP.Byte_Array (0 .. Natural (Copied) - 1);
                  begin
                     for K in Table'Range loop
                        Table (K) := Bytes (K + 1);
                     end loop;
                     return PP.LPIT_Memory_Counter (Table);
                  end;
               end if;
            end;
            return 0;
         end if;
      end loop;
      return 0;
   end LPIT_Counter;

   --  The firmware's identity (Platform_Identity): the sealed FADT's
   --  header, read once; No_Identity without an FADT.
   function Firmware_Identity return Platform_Identity.Identity is
      package FS renames CuBit.Firmware_Snapshot;
      package PI renames Platform_Identity;
      use type FS.Outcome, FS.Byte_Count;
      Tables : constant FS.Authority := FS.Held (Root.Firmware_Snapshot_Root);
      Catalog : FS.Catalog_Info;
      D : FS.Table_Description;
      Status : FS.Outcome;
   begin
      FS.Info (Tables, Catalog, Status);
      if Status /= FS.Ok then
         return PI.No_Identity;
      end if;
      for T in 1 .. FS.Table_ID (Catalog.Table_Count) loop
         FS.Describe (Tables, T, D, Status);
         if Status = FS.Ok
           and then D.Extent >= PI.Header_Bytes
           and then (for all I in FS.Signature_Index =>
                       D.Signature (I) =
                         Character'Pos (PI.FADT_Signature (PI.FADT_Signature'First + I - 1)))
         then
            declare
               Bytes : FS.Byte_Array (1 .. PI.Header_Bytes);
               Copied : FS.Byte_Count;
            begin
               FS.Copy_Part (Tables, T, 0, Bytes, Copied, Status);
               if Status = FS.Ok and then Copied = PI.Header_Bytes then
                  declare
                     Header : PI.Byte_Array (0 .. PI.Header_Bytes - 1);
                  begin
                     for K in Header'Range loop
                        Header (K) := Bytes (K + 1);
                     end loop;
                     return PI.From_Header (Header);
                  end;
               end if;
            end;
            return PI.No_Identity;
         end if;
      end loop;
      return PI.No_Identity;
   end Firmware_Identity;

   procedure Build_Platform_Pool is
      package PP renames Devmgr_Platform_Pool;
      package PA renames Platform_Pool_ABI;
      use type PP.Bridge_Kind;
      use type PP.Block_Status;
      Vendor : constant Unsigned_16 := pciReadConfig16 (0, 0, 0, PCI_Vendor_Offset);
      Device : constant Unsigned_16 := pciReadConfig16 (0, 0, 0, PCI_Device_Offset);
      --  The test profile: QEMU's q35 bridge with QEMU's edu device present.
      Edu : Natural := 0;
      Kind : PP.Bridge_Kind;
      Block : PP.Block;
      Edu_Base : Unsigned_64 := 0;
      --  What devmgr found, each excluded from the firmware-reserved spans
      --  below: the register block, the PMC, the sideband window (whole),
      --  then each community.
      Max_Found : constant := 4;
      Found : Span_List (1 .. Max_Found) := [others => (First => 0, Bytes => 0)];
      Found_Count : Natural := 0;
      Window : PP.Block := (Status => PP.No_Source, Base => 0, Bytes => 0);
      Test : Boolean;
      --  The quirk table's answer for this platform (Platform_Quirks).
      Sideband_Source : Platform_Quirks.Sideband_Source;
      use type Platform_Quirks.Sideband_Source;
      use type Platform_Quirks.GPIO_Controller;
      use type Platform_Quirks.Community_Layout;

      procedure Note (B : PP.Block) is
      begin
         if B.Status = PP.Found and then Found_Count < Max_Found then
            Found_Count := Found_Count + 1;
            Found (Found_Count) := (First => B.Base, Bytes => B.Bytes);
         end if;
      end Note;

      function Status_Name (S : PP.Block_Status) return String is
        (case S is
           when PP.Disabled => "disabled",
           when PP.Not_Placed => "not placed",
           when PP.Beyond_Limit => "beyond the physical limit",
           when PP.No_Source => "no firmware source",
           when PP.Unknown_Host_Bridge => "unknown host bridge",
           when PP.Found => "found");
   begin
      if not H.Valid (Devmgr_Authority.Platform_Pool_Root) then
         Warnings.Warn ("devmgr: platform pool: the kernel gave no pool root");
         return;
      end if;
      for K in 1 .. inventoryCount loop
         if inventory (K).vendorID = PP.QEMU_Edu_Vendor
           and then inventory (K).deviceID = PP.QEMU_Edu_Device
         then
            Edu := K;
            exit;
         end if;
      end loop;
      Kind := PP.Bridge_Of (Vendor, Device, Test_Profile => Edu /= 0);
      Test := Kind = PP.QEMU_Q35_Test;
      Platform := (Bridge => Kind, Firmware => Firmware_Identity);
      Sideband_Source := Platform_Quirks.Sideband_Of (Platform);
      if Test then
         Edu_Base := Unsigned_64 (pciReadConfig32
           (inventory (Edu).location.bus, inventory (Edu).location.slot,
            inventory (Edu).location.func, PCI_BAR0_Offset) and PCI_Memory_BAR_Mask);
      end if;
      Block := PP.Discover
        (Kind,
         (if Kind = PP.Alder_Lake_N then pciReadConfig32 (0, 0, 0, PP.MCHBAR_Low_Offset) else 0),
         (if Kind = PP.Alder_Lake_N then pciReadConfig32 (0, 0, 0, PP.MCHBAR_High_Offset) else 0),
         Edu_Base, QEMU_Edu_BAR0_Bytes);
      case Block.Status is
         when PP.Found =>
            --  edu's BAR0 is a device's BAR: the bound driver owns it.
            Propose ((if Test then Test_MCHBAR else Host_Bridge_MCHBAR),
                     (if Test then PA.Device_BAR else PA.Chipset_Shared), Block.Base, Block.Bytes);
            Note (Block);
         when PP.Unknown_Host_Bridge =>
            Warnings.Warn ("devmgr: platform pool: host bridge " & Hex (Unsigned_64 (Vendor)) & ":" &
                           Hex (Unsigned_64 (Device)) &
                           " unknown; no register blocks read from it");
         when PP.No_Source =>
            if Kind = PP.AMD_AM5 then
               Warnings.Inform ("devmgr: platform pool: AMD AM5 host bridge " &
                                Hex (Unsigned_64 (Vendor)) & ":" & Hex (Unsigned_64 (Device)) &
                                " recognized (SMN-only, no MCHBAR window)");
            else
               Warnings.Warn ("devmgr: platform pool: host bridge register block not usable (" &
                              Status_Name (Block.Status) & ")");
            end if;
         when others =>
            Warnings.Warn ("devmgr: platform pool: host bridge register block not usable (" &
                           Status_Name (Block.Status) & ")");
      end case;

      --  The PMC (Alder Lake-N).
      if Kind = PP.Alder_Lake_N then
         declare
            Counter : constant Unsigned_64 := LPIT_Counter;
            PMC : constant PP.Block := PP.PWRM_Block (Counter);
         begin
            if PMC.Status = PP.Found then
               Propose (PMC_PWRMBASE, PA.Chipset_Shared, PMC.Base, PMC.Bytes, Counter);
               Note (PMC);
            else
               Warnings.Warn ("devmgr: platform pool: PMC PWRMBASE " & Status_Name (PMC.Status) &
                              " (LPIT counter " & Hex (Counter) & "); left out");
            end if;
         end;
      end if;
      --  The LPC/eSPI bridge's generic memory range (Alder Lake-N): the
      --  window firmware routes to the embedded controller. Read only.
      if Kind = PP.Alder_Lake_N then
         declare
            LPC_Vendor : constant Unsigned_16 :=
              pciReadConfig16 (0, PP.LPC_Bridge_Slot, PP.LPC_Bridge_Function, PCI_Vendor_Offset);
            LPC_Class : constant Unsigned_16 :=
              pciReadConfig16 (0, PP.LPC_Bridge_Slot, PP.LPC_Bridge_Function, PP.PCI_Class_Offset);
         begin
            if LPC_Vendor /= PP.Intel_Vendor or else LPC_Class /= PP.LPC_Bridge_Class then
               Warnings.Warn ("devmgr: platform pool: 00:1F.0 is " & Hex (Unsigned_64 (LPC_Vendor)) &
                              " class " & Hex (Unsigned_64 (LPC_Class)) &
                              ", not an Intel LPC/eSPI bridge; LGMR not read");
            else
               declare
                  Raw : constant Unsigned_32 :=
                    pciReadConfig32 (0, PP.LPC_Bridge_Slot, PP.LPC_Bridge_Function, PP.LGMR_Offset);
                  LGMR : constant PP.Block := PP.LGMR_Block (Raw);
               begin
                  Warnings.Inform ("devmgr: platform pool: LPC LGMR raw " & Hex (Unsigned_64 (Raw)) &
                                   " (" & Status_Name (LGMR.Status) & ")");
                  if LGMR.Status = PP.Found then
                     Propose (LPC_LGMR, PA.Chipset_Shared, LGMR.Base, LGMR.Bytes, Unsigned_64 (Raw));
                     Note (LGMR);
                  end if;
               end;
            end if;
         end;
      end if;
      --  AMD FCH ACPI MMIO block (AM5 / Granite Ridge / Raphael, 00:14.3).
      if Kind = PP.AMD_AM5 then
         declare
            FCH_Vendor : constant Unsigned_16 :=
              pciReadConfig16 (0, PP.AMD_FCH_LPC_Slot, PP.AMD_FCH_LPC_Function, PCI_Vendor_Offset);
            FCH_Class  : constant Unsigned_16 :=
              pciReadConfig16 (0, PP.AMD_FCH_LPC_Slot, PP.AMD_FCH_LPC_Function, PP.PCI_Class_Offset);
            FCH        : constant PP.Block := PP.AMD_FCH_MMIO_Block (FCH_Vendor, FCH_Class);
         begin
            if FCH.Status = PP.Found then
               Propose (AMD_FCH_MMIO, PA.Chipset_Shared, FCH.Base, FCH.Bytes);
               Note (FCH);
            else
               Warnings.Warn ("devmgr: platform pool: 00:14.3 is " &
                              Hex (Unsigned_64 (FCH_Vendor)) & " class " &
                              Hex (Unsigned_64 (FCH_Class)) &
                              ", not an AMD FCH LPC bridge; FCH MMIO left out");
            end if;
         end;
      end if;
      --  The sideband window: where the quirk table says it comes from.
      case Sideband_Source is
         when Platform_Quirks.P2SB_SBREG =>
            Sideband.Discover_Before_ACPI;
         when Platform_Quirks.Test_Stand_In =>
            if Block.Status = PP.Found then
               Sideband.Adopt_Test_Window (Edu_Base);
            end if;
         when Platform_Quirks.No_Sideband =>
            null;
      end case;
      Window := Sideband.Window;
      --  Step 1b: a P2SB discovery that ran and did not find leaves room
      --  for the GPIO bootstrap admission's spans, when the quirk table
      --  names a controller to take them from.
      if Sideband.Discovery.Ran and then Window.Status /= PP.Found
        and then Platform_Quirks.Controller_Of (Platform) /= Platform_Quirks.No_Controller
        and then Platform_Quirks.Communities_Of (Platform) = Platform_Quirks.ADL_N_Communities
      then
         Bootstrap_Room := Platform_Quirks.Intel_GPIO_Communities.ADL_N_GPIO_Communities;
         Warnings.Inform ("devmgr: platform pool: room for" & Natural'Image (Bootstrap_Room) &
                          " GPIO bootstrap spans (" &
                          Platform_Quirks.Citation (Platform_Quirks.Intel_ADL_N_GPIO_Bootstrap) & ")");
      end if;
      if Sideband_Source = Platform_Quirks.P2SB_SBREG and then Window.Status /= PP.Found then
         Warnings.Warn ("devmgr: platform pool: sideband window " &
                        Status_Name (Window.Status) & "; GPIO communities left out");
      end if;
      if Window.Status = PP.Found then
         Note (Window);
         declare
            Communities : Span_List (1 .. Natural'Max (1, Sideband.Community_Range_Count)) :=
              [others => (First => 0, Bytes => 0)];
         begin
            for C in 1 .. Sideband.Community_Range_Count loop
               declare
                  B : constant PP.Block := Sideband.Community_Range (C);
               begin
                  Communities (C) := (First => B.Base, Bytes => B.Bytes);
                  --  A GPIO community is the chipset's, shared with
                  --  firmware even in the test profile (its claim test).
                  Propose ((if Test then Test_Community else GPIO_Community), PA.Chipset_Shared,
                           B.Base, B.Bytes,
                           (if Test then 0
                            else Platform_Quirks.Intel_GPIO_Communities.ADL_N_GPIO_Ports
                                   (Platform_Quirks.Intel_GPIO_Communities.ADL_N_GPIO_Ports'First
                                    + C - 1)));
               end;
            end loop;
            --  The rest of the window, between the communities.
            Add_Outside ((if Test then Test_Window else Sideband_Window),
                         (if Test then PA.Device_BAR else PA.Chipset_Shared),
                         (First => Window.Base, Bytes => Window.Bytes), Communities, 1);
         end;
      end if;

      --  Firmware-reserved spans (the kernel's firmware-data roots), less
      --  every MCFG allocation (PCI configuration space stays devmgr's:
      --  ECAM is firmware-reserved too) and every block found above.
      if not Data_Facts_Read then
         Read_Data_Facts;
      end if;
      if not Data_Facts_Whole then
         Warnings.Warn ("devmgr: platform pool: MCFG facts incomplete; firmware-reserved spans left out");
      else
         declare
            ECAM : constant DW.Range_Array (1 .. Range_Store.Length (ECAM_Ranges))
            with Import, Address => Range_Store.Block (ECAM_Ranges);
            Exclusions : Span_List (1 .. Found_Count + ECAM'Length);
         begin
            for K in 1 .. Found_Count loop
               Exclusions (K) := Found (K);
            end loop;
            for K in ECAM'Range loop
               Exclusions (Found_Count + K) :=
                 (First => ECAM (K).First_Page * PP.Page_Bytes,
                  Bytes => ECAM (K).Pages * PP.Page_Bytes);
            end loop;
            for K in 1 .. Devmgr_Authority.Data_Root_Count loop
               declare
                  R : constant Devmgr_Authority.Data_Root := Devmgr_Authority.Data_Root_At (K);
                  Span : constant PP.Span := (First => R.First, Bytes => R.Bytes);
               begin
                  if PP.Valid (Span) then
                     Add_Outside (Firmware_Reserved, PA.Chipset_Shared, Span, Exclusions, 1);
                  end if;
               end;
            end loop;
         end;
      end if;
      if Candidates_Short /= 0 then
         Warnings.Warn ("devmgr: platform pool:" & Natural'Image (Candidates_Short) &
                        " members left out (the list could not grow)");
      end if;

      --  Declare the sizes from what was found, then install.
      if Candidate_Store.Length (Pool_Candidates) + Bootstrap_Room /= 0 then
         declare
            Members : constant Unsigned_64 :=
              PP.Member_Room (Candidate_Store.Length (Pool_Candidates) + Bootstrap_Room);
            Claims  : constant Unsigned_64 :=
              PP.Claim_Room (Candidate_Store.Length (Pool_Candidates) + Bootstrap_Room,
                             PCI_Extents_Claimed);
            --  The bootstrap room is the pool's late room: the kernel keeps
            --  it for late Chipset_Shared inserts only (step 1b).
            Answer  : constant Unsigned_64 := CuBit.Handles.Platform_Pools.Declare_Pool
              (Devmgr_Authority.Platform_Pool_Root, Members, Claims, Unsigned_64 (Bootstrap_Room));
         begin
            if Answer /= 0 then
               Warnings.Warn ("devmgr: platform pool: the kernel refused its sizes (" &
                              Unsigned_64'Image (Answer) & "); no members");
            else
               Warnings.Inform ("devmgr: platform pool declared:" & Unsigned_64'Image (Members) &
                                " members," & Unsigned_64'Image (Claims) & " claims (" &
                                Natural'Image (PCI_Extents_Claimed) & " device BAR extents)");
               for K in 1 .. Candidate_Store.Length (Pool_Candidates) loop
                  Add_Pool_Member (Candidate_Store.Element_At (Pool_Candidates, K));
               end loop;
            end if;
         end;
      end if;
      Candidate_Store.Clear (Pool_Candidates);
      Warnings.Inform ("devmgr: platform pool:" & Natural'Image (Pool_Members) & " members");
   end Build_Platform_Pool;

   --  CuBit.Platform_Pool_Exchange: a copy of the pool, read-write without
   --  grant, only through the firmware-data badge.
   procedure Serve_Pool (From : Process_ID; Msg : Message) is
      package PX renames CuBit.Platform_Pool_Exchange;
      use type PX.Disposition;
      Request : constant Unsigned_64 := Msg.words (PX.Request_Word);
      Answer  : PX.Disposition := PX.Granted;

      function Reply_Message (D : PX.Disposition) return Message is
        (tag => (label => PX.Pool_Request, length => PX.Reply_Words,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [PX.Reply_Request_Word => Request,
                   PX.Disposition_Word   => PX.Disposition'Enum_Rep (D),
                   PX.Members_Word       => Unsigned_64 (Pool_Members),
                   others => 0], senderDomain => <>);
      ignore : Unsigned_64;
   begin
      if Msg.authorityTag /= FDX.Authority_Tag then
         Answer := PX.Not_Approved;
         Warnings.Warn ("devmgr: platform pool refused: no acpi-firmware-data approval");
      elsif Request = 0 then
         Answer := PX.Malformed;
      elsif not H.Valid (Devmgr_Authority.Platform_Pool_Root) then
         Answer := PX.No_Pool;
      end if;
      if Answer = PX.Granted then
         declare
            Result : constant IPC.Reply_Result :=
              IPC.Reply_With (From, Reply_Message (PX.Granted),
                              [IPC.Copied (H.Copy (Devmgr_Authority.Platform_Pool_Root, H.Read_Write))]);
         begin
            case Result.Outcome is
               when IPC.Transferred =>
                  debugPrint ("devmgr: platform pool given to " & Hex (To_Word (From)) & LF);
               when IPC.Delivered_Refused =>
                  Warnings.Warn ("devmgr: platform pool copy refused by the requester's table");
               when IPC.Refused =>
                  ignore := reply (From, Reply_Message (PX.Refused));
            end case;
            return;
         end;
      end if;
      ignore := reply (From, Reply_Message (Answer));
   end Serve_Pool;

   --  procmgr asks for the platform-register pool (ACPI-POOL-001) at launch
   --  for a program approved with acpi-firmware-data: read-write with Grant
   --  so procmgr installs a read-write copy without Grant into acpi.svc's
   --  launch grant (acpi.svc never calls devmgr mid-AML for the pool).
   procedure Give_ACPI_Pool (From : Process_ID) is
      package AX renames CuBit.ACPI_Window_Exchange;
   begin
      if not H.Valid (Devmgr_Authority.Platform_Pool_Root) then
         Refuse (From, Answered => False);
      elsif not Answer_With
        (From, [AX.Pool_Members_Word => Unsigned_64 (Pool_Members), others => 0],
         AX.Pool_Reply_Words,
         H.Copy (Devmgr_Authority.Platform_Pool_Root, Read_Write_Grant))
      then
         Warnings.Warn ("devmgr: ACPI platform-register pool not transferred");
      else
         debugPrint ("devmgr: ACPI platform-register pool granted (members=" &
                     Natural'Image (Pool_Members) & ")" & LF);
      end if;
   end Give_ACPI_Pool;

   ---------------------------------------------------------------------------
   --  ACPI-POOL-001 step 1b: the GPIO bootstrap admission
   --  (CuBit.GPIO_Bootstrap_Exchange). When this boot's P2SB discovery ran
   --  and failed (Sideband.Discovery), acpi.svc's one pre-_INI observation
   --  of the GPIO controller the quirk table names supplies its _CRS spans;
   --  devmgr copies the payload, decodes it (GPIO_Bootstrap_Payload),
   --  decides (Platform_Quirks.GPIO_Bootstrap_Admission, pure and proved)
   --  and inserts the spans as Chipset_Shared pool members, logging the
   --  provenance. Once admitted, never again this boot. The kernel refuses
   --  inserts once the pool is in use (the first mapping or delegation):
   --  then the answer is Pool_Sealed.
   ---------------------------------------------------------------------------
   type Bootstrap_Answer is record
      Owner, Request : Unsigned_64 := 0;
      Answer  : CuBit.GPIO_Bootstrap_Exchange.Disposition :=
        CuBit.GPIO_Bootstrap_Exchange.Malformed;
      Detail  : Unsigned_64 := 0;
   end record;
   package Bootstrap_Answer_Store is new Devmgr_Growable
     (Bootstrap_Answer, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   Bootstrap_Answers : Bootstrap_Answer_Store.Store;
   GPIO_Bootstrap_Admitted : Boolean := False;

   --  The ACPI devices devmgr verified for use (today the GPIO controller
   --  of a GPIO bootstrap observation: its spans admitted, or exactly the
   --  P2SB-derived community members already in the pool), with what
   --  acpi.svc observed of them. Only these records launch drivers (and,
   --  later, offer HIDs). Each gets one launch of the driver whose manifest
   --  matches its _HID, deferred until acpi.svc reports that device
   --  initialization is over (CuBit.Consumer_Initialization_Exchange: a
   --  GPIO driver parks pins, which must not overlap _INI methods touching
   --  GPIO), then made from the service loop (Launch_Pending_ACPI), never
   --  inside a request (docs/device-matching.md "ACPI launch").
   type ACPI_Launch_State is
     (Awaiting_Initialization,  --  verified; no launch before Consumer_Initialization_Complete
      Launch_Pending,           --  released; the service loop launches its driver
      Driver_Launched,          --  its driver runs (awaiting or past its report)
      Not_Launched);            --  no driver matched, or its launch was refused (logged)
   --  How the record was verified.
   type ACPI_Verification is
     (Spans_Admitted,        --  a GPIO bootstrap admission inserted its spans
      P2SB_Communities);     --  its spans are exactly the P2SB communities in the pool
   type ACPI_Device is record
      Sender   : Process_ID := No_Process;  --  who reported it (acpi.svc)
      Observed : GPIO_Bootstrap_Payload.Request;
      Spans    : Devmgr_ACPI_Windows.Admitted;
      Verified : ACPI_Verification := Spans_Admitted;
      State    : ACPI_Launch_State := Awaiting_Initialization;
      PID      : Process_ID := No_Process;
      Launched : DL.Child := DL.No_Child;   --  its launch record (its endpoint)
      Waiting  : Boolean := False;          --  no OP_READY / OP_NOT_PRESENT yet
      Ready    : Boolean := False;          --  it reported OP_READY (it registered)
   end record;
   package ACPI_Device_Store is new Devmgr_Growable
     (ACPI_Device, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   ACPI_Devices : ACPI_Device_Store.Store;
   pragma Compile_Time_Error
     (GPIO_Bootstrap_Payload.Max_Spans /= Devmgr_ACPI_Windows.Max_Spans
      or else GPIO_Bootstrap_Payload.Max_Spans /= LC.Maximum_ACPI_Windows
      or else GPIO_Bootstrap_Payload.Max_Path_Segments /= LC.Maximum_ACPI_Segments,
      "the GPIO bootstrap payload, the manifest's ACPI spans and Generic_ACPI disagree");

   --  "\_SB_.GPI0": the device's namespace path, as ACPI writes it.
   function ACPI_Path_Text (R : GPIO_Bootstrap_Payload.Request) return String is
      Result : String (1 .. 1 + GPIO_Bootstrap_Payload.Max_Path_Segments *
                                (GPIO_Bootstrap_Payload.Name_Segment_Bytes + 1)) :=
        [others => ' '];
      Length : Natural := 1;
   begin
      Result (1) := '\';
      for K in 1 .. R.Segments loop
         if K > 1 then
            Length := Length + 1;
            Result (Length) := '.';
         end if;
         Result (Length + 1 .. Length + GPIO_Bootstrap_Payload.Name_Segment_Bytes) := R.Path (K);
         Length := Length + GPIO_Bootstrap_Payload.Name_Segment_Bytes;
      end loop;
      return Result (1 .. Length);
   end ACPI_Path_Text;

   --  The _HID without its NUL padding.
   function HID_Text (R : GPIO_Bootstrap_Payload.Request) return String is
      Length : Natural := 0;
   begin
      for C of R.HID loop
         exit when C = ASCII.NUL;
         Length := Length + 1;
      end loop;
      return R.HID (1 .. Length);
   end HID_Text;

   --  Record a controller verified for use; its launch waits for
   --  Consumer_Initialization_Complete. One record per controller: a
   --  second observation of a recorded path is not recorded again.
   procedure Record_ACPI_Device
     (From : Process_ID; R : GPIO_Bootstrap_Payload.Request; How : ACPI_Verification)
   is
      Item : ACPI_Device := (Sender => From, Observed => R, Verified => How, others => <>);
      Room : ACPI_Device_Store.Capacity_Report;
      use type ACPI_Device_Store.Growth_Status;
      Why : constant String :=
        (case How is
           when Spans_Admitted   => "admitted",
           when P2SB_Communities => "verified (its spans are the P2SB's community members)");
   begin
      --  Epoch 0 is no ACPI epoch: no Consumer_Initialization_Complete can
      --  name it (Devmgr_Phase_Declarations), so such a record could never
      --  launch. Not recorded.
      if R.Epoch = Devmgr_Phase_Declarations.No_Epoch then
         Warnings.Warn ("devmgr: acpi device " & HID_Text (R) & " " & ACPI_Path_Text (R) &
                        " observed in epoch 0 (no ACPI epoch); not recorded, no driver launched");
         return;
      end if;
      for K in 1 .. ACPI_Device_Store.Length (ACPI_Devices) loop
         if ACPI_Path_Text (ACPI_Device_Store.Element_At (ACPI_Devices, K).Observed) = ACPI_Path_Text (R) then
            Warnings.Warn ("devmgr: acpi device " & HID_Text (R) & " " & ACPI_Path_Text (R) &
                           " is recorded already; not recorded again");
            return;
         end if;
      end loop;
      Item.Spans.Count := R.Spans;
      for K in 1 .. R.Spans loop
         Item.Spans.Items (K) := (Base => R.Items (K).Base, Length => R.Items (K).Length,
                                  Writable => R.Items (K).Writable);
      end loop;
      ACPI_Device_Store.Append (ACPI_Devices, Item, Room);
      if Room.Status /= ACPI_Device_Store.Grown then
         Warnings.Warn ("devmgr: acpi device " & HID_Text (R) & " " & ACPI_Path_Text (R) & " " & Why &
                        " but not recorded (the device list could not grow); no driver is launched for it");
      else
         Warnings.Inform ("devmgr: acpi device " & HID_Text (R) & " " & ACPI_Path_Text (R) & " " & Why &
                          " with" & Natural'Image (R.Spans) & " spans (epoch" & Unsigned_64'Image (R.Epoch) &
                          "); its driver launch waits for consumer initialization to complete");
      end if;
      Report_Refused_BARs ("after ACPI device admission");
   end Record_ACPI_Device;

   --  acpi.svc's GPIO controller, as devmgr pulled it (Pump_ACPI): Bytes
   --  is the encoded request (GPIO_Bootstrap_Payload), read from acpi.svc
   --  into devmgr's own page; Result is devmgr's decision.
   procedure Admit_GPIO_Pulled
     (From : Process_ID; Request : Unsigned_64; Bytes : GPIO_Bootstrap_Payload.Byte_Array;
      Result : out CuBit.GPIO_Bootstrap_Exchange.Disposition)
   is
      package GX renames CuBit.GPIO_Bootstrap_Exchange;
      package GP renames GPIO_Bootstrap_Payload;
      package GA renames Platform_Quirks.GPIO_Bootstrap_Admission;
      use type GX.Disposition;
      use type GP.Decode_Status;
      Owner   : constant Unsigned_64 := To_Word (From);
      A : Bootstrap_Answer := (Owner => Owner, Request => Request, others => <>);

      procedure Answer (Item : Bootstrap_Answer) is
      begin
         Result := Item.Answer;
      end Answer;

      procedure Settle (Item : Bootstrap_Answer; Line : String) is
         Room : Bootstrap_Answer_Store.Capacity_Report;
         use type Bootstrap_Answer_Store.Growth_Status;
      begin
         Bootstrap_Answer_Store.Append (Bootstrap_Answers, Item, Room);
         if Room.Status /= Bootstrap_Answer_Store.Grown then
            Warnings.Warn ("devmgr: gpio bootstrap: answer list could not grow; a repeat of request" &
                           Unsigned_64'Image (Item.Request) & " is decided again");
         end if;
         if Item.Answer = GX.Admitted then
            Warnings.Inform (Line);
         else
            Warnings.Warn (Line);
         end if;
         Answer (Item);
      end Settle;

      function Gate_Line (Item : Bootstrap_Answer) return String is
        ("devmgr: gpio bootstrap: request" & Unsigned_64'Image (Item.Request) & " from " &
         Hex (Owner) & " " & GX.Name (Item.Answer) & " detail=" & Hex (Item.Detail) &
         " p2sb=" & (if Sideband.Discovery.Ran
                     then Platform_Quirks.Intel_P2SB.Outcome_Name (Sideband.Discovery.Outcome)
                     else "NOT_RUN"));
      --  acpi.svc's initializer history at the observation (payload v2):
      --  diagnostic provenance only, never admission authority.
      function History_Note (Item : GP.Request) return String is
        (" initializers=" & Unsigned_32'Image (Item.Initializer_Invocations) &
         " history=" & Hex (Item.Initializer_Ordered_Digest));
   begin
      Result := GX.Malformed;
      --  A repeated request id: the original answer, never a second admission.
      for K in 1 .. Bootstrap_Answer_Store.Length (Bootstrap_Answers) loop
         declare
            Before : constant Bootstrap_Answer := Bootstrap_Answer_Store.Element_At (Bootstrap_Answers, K);
         begin
            if Before.Owner = Owner and then Before.Request = Request then
               Answer (Before);
               return;
            end if;
         end;
      end loop;
      declare
         R : GP.Request;
         Decoded : GP.Decode_Result;
         D : GA.Decision;
      begin
         GP.Decode (Bytes, R, Decoded);
         if Decoded.Status /= GP.Decoded then
            A.Answer := GX.Malformed;
            A.Detail := Unsigned_64 (Decoded.Offset);
            Settle (A, Gate_Line (A) & " (payload byte " & Hex (A.Detail) & ")");
            return;
         end if;
         if not Data_Facts_Read then
            Read_Data_Facts;
         end if;
         if not (Data_Facts_Whole and then BAR_Extents_Whole and then Pool_Ranges_Whole) then
            A.Answer := GX.Capacity;
            Settle (A, Gate_Line (A) & " (devmgr's memory facts are incomplete)");
            return;
         end if;
         declare
            Devices : constant DW.Range_Array (1 .. Range_Store.Length (Device_Ranges))
            with Import, Address => Range_Store.Block (Device_Ranges);
            ECAM : constant DW.Range_Array (1 .. Range_Store.Length (ECAM_Ranges))
            with Import, Address => Range_Store.Block (ECAM_Ranges);
            BARs : constant DW.Range_Array (1 .. BAR_Extent_Store.Length (BAR_Extents_Claimed))
            with Import, Address => BAR_Extent_Store.Block (BAR_Extents_Claimed);
            Members : constant DW.Range_Array (1 .. Range_Store.Length (Pool_Ranges))
            with Import, Address => Range_Store.Block (Pool_Ranges);
            --  devmgr holds no RAM map: the device-memory roots never
            --  contain RAM (GPIO_Bootstrap_Admission's description).
            View : constant GA.Memory_View :=
              (Devices => Devices'Length, RAM => 0, BARs => BARs'Length,
               ECAM => ECAM'Length, Pool => Members'Length,
               Device_Roots => Devices, RAM_Ranges => [], BAR_Extents => BARs,
               ECAM_Ranges => ECAM, Pool_Members => Members);
         begin
            if not GA.View_Valid (View) then
               A.Answer := GX.Capacity;
               Settle (A, Gate_Line (A) & " (a memory fact is not a valid page range)");
               return;
            end if;
            D := GA.Decide
              ((Discovery_Ran   => Sideband.Discovery.Ran,
                Discovery_Found => Sideband.Discovery.Outcome in Platform_Quirks.Intel_P2SB.Found_Outcome,
                Admitted_Before => GPIO_Bootstrap_Admitted),
               Platform_Quirks.Controller_Of (Platform), R, View);
         end;
         A.Answer := D.Answer;
         A.Detail := (if D.Answer = GX.Malformed then GX.Span_Detail_Base + Unsigned_64 (D.Span)
                      else Unsigned_64 (D.Span));
         if D.Answer /= GX.Admitted then
            Settle (A, Gate_Line (A) & " hid=" & R.HID & " table=" & R.Table & ":" & R.Table_ID &
                    History_Note (R));
            --  The P2SB path: devmgr inserted the communities itself. The
            --  controller is verified for use only when its spans are
            --  exactly those members; P2SB_AVAILABLE alone records nothing.
            if D.Answer = GX.P2SB_Available
              and then Sideband."=" (Sideband.Source, Sideband.P2SB_BAR)
              and then Pool_Ranges_Whole
            then
               declare
                  Communities : DW.Range_Array (1 .. Sideband.Community_Range_Count);
                  Members : constant DW.Range_Array (1 .. Range_Store.Length (Pool_Ranges))
                  with Import, Address => Range_Store.Block (Pool_Ranges);
               begin
                  for K in Communities'Range loop
                     Communities (K) :=
                       (First_Page => Sideband.Community_Range (K).Base / Devmgr_Platform_Pool.Page_Bytes,
                        Pages => Sideband.Community_Range (K).Bytes / Devmgr_Platform_Pool.Page_Bytes);
                  end loop;
                  if GA.Matches_Communities (Platform_Quirks.Controller_Of (Platform), R,
                                             Communities, Members)
                  then
                     Record_ACPI_Device (From, R, P2SB_Communities);
                  else
                     Warnings.Inform ("devmgr: gpio bootstrap: " & HID_Text (R) & " " & ACPI_Path_Text (R) &
                                      " spans are not exactly the P2SB communities in the pool;" &
                                      " not recorded, no driver launched");
                  end if;
               end;
            end if;
            return;
         end if;
         if Natural (R.Spans) > Bootstrap_Room then
            A.Answer := GX.Capacity;
            A.Detail := 0;
            Settle (A, Gate_Line (A) & " (late room" & Natural'Image (Bootstrap_Room) &
                    " is smaller than the" & Natural'Image (R.Spans) & " spans)");
            return;
         end if;
         --  Admitted: insert each span in _CRS order, with its provenance.
         for K in 1 .. R.Spans loop
            declare
               Span : constant GP.Span := R.Items (K);
               Pool : constant H.Device_Memory := Devmgr_Authority.Platform_Pool_Root;
               Source : constant H.Device_Memory := Devmgr_Authority.Covering_Root (Span.Base, Span.Length);
               Kernel : Unsigned_64;
               Room : Range_Store.Capacity_Report;
            begin
               if not H.Valid (Source) then
                  A.Answer := GX.Not_Chipset_MMIO;
                  A.Detail := Unsigned_64 (K);
               else
                  Kernel := CuBit.Handles.Platform_Pools.Insert
                    (Pool, Source, Span.Base, Span.Length, Platform_Pool_ABI.Chipset_Shared);
                  if Kernel = Capability_ABI.Refusal_Word (Capability_ABI.Sealed) then
                     A.Answer := GX.Pool_Sealed;
                     A.Detail := Unsigned_64 (K);
                  elsif Kernel = Capability_ABI.Refusal_Word (Capability_ABI.Table_Full) then
                     A.Answer := GX.Capacity;
                     A.Detail := Unsigned_64 (K);
                  elsif Kernel /= 0 then
                     A.Answer := GX.Kernel_Refused;
                     A.Detail := Unsigned_64 (K);
                  end if;
               end if;
               if A.Answer /= GX.Admitted then
                  Settle (A, Gate_Line (A) & " (insert of span" & Natural'Image (K) & " " &
                          Hex (Span.Base) & " +" & Hex (Span.Length) & "; " &
                          Natural'Image (K - 1) & " inserted before it)");
                  if K > 1 then
                     GPIO_Bootstrap_Admitted := True;   --  some spans are members: never again
                  end if;
                  return;
               end if;
               Pool_Members := Pool_Members + 1;
               Range_Store.Append
                 (Pool_Ranges, (First_Page => Span.Base / Devmgr_Platform_Pool.Page_Bytes,
                                Pages => Span.Length / Devmgr_Platform_Pool.Page_Bytes), Room);
               if Room.Status /= Range_Store.Grown then
                  Pool_Ranges_Whole := False;
               end if;
               Warnings.Inform ("devmgr: platform pool member " & Hex (Span.Base) & " +" &
                                Hex (Span.Length) & " CHIPSET_SHARED owner=GPIO bootstrap " &
                                R.HID & " span" & Natural'Image (K) & " (_CRS before GPIO-consumer initialization, " &
                                R.Table & ":" & R.Table_ID & " epoch" & Unsigned_64'Image (R.Epoch) & ")");
            end;
         end loop;
         GPIO_Bootstrap_Admitted := True;
         A.Detail := Unsigned_64 (R.Spans);
         Settle (A, Gate_Line (A) & " hid=" & R.HID & " path=" & R.Path (1) &
                 (if R.Segments >= 2 then "." & R.Path (2) else "") &
                 " table=" & R.Table & ":" & R.Table_ID &
                 " irq=" & (if R.IRQ.Present then Unsigned_32'Image (R.IRQ.GSI) else " none") &
                 History_Note (R) & " (facts only; no interrupt route)");
         --  Remember the controller; its driver launch waits for acpi.svc's
         --  device setup to complete (Note_Consumer_Initialization).
         Record_ACPI_Device (From, R, Spans_Admitted);
      end;
   end Admit_GPIO_Pulled;

   --  CuBit.Consumer_Initialization_Exchange: how acpi.svc's startup AML
   --  ended. The first declaration per (sender, epoch) is recorded; only a
   --  first Completed releases every controller that sender reported and
   --  devmgr verified for use to the deferred launch path
   --  (Launch_Pending_ACPI, from the service loop). This handler only marks
   --  them and replies. A repeated (sender, request id) gets the recorded
   --  receipt; another status for a recorded (sender, epoch) is Conflicting.
   type Completion_Receipt is record
      Owner, Request : Unsigned_64 := 0;
      Answer : CuBit.Consumer_Initialization_Exchange.Receipt :=
        CuBit.Consumer_Initialization_Exchange.Malformed;
      Released : Natural := 0;   --  driver launches this declaration released
   end record;
   package Completion_Store is new Devmgr_Growable
     (Completion_Receipt, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   Completions : Completion_Store.Store;
   --  The first declared status per (sender, epoch).
   package Declaration_Store is new Devmgr_Growable
     (Devmgr_Phase_Declarations.Declaration, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   Phase_Declarations : Declaration_Store.Store;

   --  acpi.svc's device setup ended (devmgr read Setup_Status's phase,
   --  Pump_ACPI): Status is the phase status (CX.Phase_Status), Epoch the
   --  epoch of acpi.svc's facts. The first Completed for (From, Epoch)
   --  releases the drivers waiting for it.
   procedure Note_Consumer_Initialization (From : Process_ID; Request, Epoch, Status : Unsigned_64) is
      package CX renames CuBit.Consumer_Initialization_Exchange;
      package PD renames Devmgr_Phase_Declarations;
      use type CX.Receipt;
      Owner   : constant Unsigned_64 := To_Word (From);
      A : Completion_Receipt := (Owner => Owner, Request => Request, others => <>);
      V : PD.Verdict;
      Released : Natural := 0;

      procedure Answer (Item : Completion_Receipt) is null;
   begin
      for K in 1 .. Completion_Store.Length (Completions) loop
         declare
            Before : constant Completion_Receipt := Completion_Store.Element_At (Completions, K);
         begin
            if Before.Owner = Owner and then Before.Request = Request then
               Answer (Before);
               return;
            end if;
         end;
      end loop;
      declare
         Known : constant PD.Declaration_Array (1 .. Declaration_Store.Length (Phase_Declarations))
         with Import, Address => Declaration_Store.Block (Phase_Declarations);
      begin
         V := PD.Decide (Known, True, Owner, Request, Epoch, Status);   --  pulled under the Devices badge
      end;
      A.Answer := V.Answer;
      if V.Record_It then
         declare
            Room : Declaration_Store.Capacity_Report;
            use type Declaration_Store.Growth_Status;
         begin
            Declaration_Store.Append
              (Phase_Declarations, (Owner => Owner, Epoch => Epoch, Status => V.Status), Room);
            if Room.Status /= Declaration_Store.Grown then
               A.Answer := CX.Capacity;
            end if;
         end;
      end if;
      --  Only a first Completed releases, and only that sender's records
      --  observed in exactly this epoch.
      if V.Release and then A.Answer = CX.Received then
         for K in 1 .. ACPI_Device_Store.Length (ACPI_Devices) loop
            declare
               Item : ACPI_Device := ACPI_Device_Store.Element_At (ACPI_Devices, K);
            begin
               if Item.State = Awaiting_Initialization
                 and then PD.Releases (To_Word (Item.Sender), Item.Observed.Epoch, Owner, Epoch)
               then
                  Item.State := Launch_Pending;
                  ACPI_Device_Store.Set_At (ACPI_Devices, K, Item);
                  Released := Released + 1;
                  Warnings.Inform ("devmgr: acpi device " & HID_Text (Item.Observed) & " " &
                                   ACPI_Path_Text (Item.Observed) & ": its driver launch is queued " &
                                   "(observed in epoch" & Unsigned_64'Image (Item.Observed.Epoch) & ")");
               end if;
            end;
         end loop;
      end if;
      A.Released := Released;
      declare
         Room : Completion_Store.Capacity_Report;
         use type Completion_Store.Growth_Status;
      begin
         Completion_Store.Append (Completions, A, Room);
         if Room.Status /= Completion_Store.Grown then
            Warnings.Warn ("devmgr: consumer initialization: receipt list could not grow; a repeat of request" &
                           Unsigned_64'Image (Request) & " is decided again (nothing is launched twice)");
         end if;
      end;
      declare
         Line : constant String :=
           "devmgr: consumer initialization complete: request" & Unsigned_64'Image (Request) & " from " &
           Hex (Owner) & " " & CX.Name (A.Answer) & " epoch" & Unsigned_64'Image (Epoch) &
           " status" & Unsigned_64'Image (Status) &
           (if CX.Valid_Status (Status) then " " & CX.Name (V.Status) else "") &
           (if V.Conflict then " (declared " & CX.Name (V.Earlier) & ")" else "") &
           ";" & Natural'Image (Released) & " driver launches queued";
      begin
         if A.Answer = CX.Received then
            Warnings.Inform (Line);
            Report_Refused_BARs ("after consumer initialization");
         else
            Warnings.Warn (Line);
         end if;
      end;
      Answer (A);
   end Note_Consumer_Initialization;

   ---------------------------------------------------------------------------
   --  ACPI-POOL-001 step 3 (future work: the ACPI service and devmgr): the
   --  hand-off point for the ACPI service's report of the platform devices'
   --  _CRS resources after _INI (who uses what: GPIO controller ranges and
   --  interrupts, I2C controllers, the touchpad's I2C address and GpioInt
   --  pin). The report will arrive on this same firmware-data endpoint, as
   --  a new CuBit.Platform_Pool_Exchange label served next to Serve_Pool.
   --  On it devmgr will (a) cross-check Sideband.Community_Range against
   --  the GPIO controller's _CRS ranges, logging any mismatch, and (b) bind
   --  drivers from it, Windows-style. Its claims then follow step 4. No
   --  label exists yet: TODO(ACPI-POOL-001).
   ---------------------------------------------------------------------------

   procedure Serve_Data_Window (From : Process_ID; Msg : Message) is
      First_Page : constant Unsigned_64 := Msg.words (FDX.First_Page_Word);
      Pages      : constant Unsigned_64 := Msg.words (FDX.Page_Count_Word);
      Request    : constant Unsigned_64 := Msg.words (FDX.Request_Word);
      Owner      : constant Unsigned_64 := To_Word (From);
      A : Data_Answer := (Owner => Owner, Request => Request, First_Page => First_Page,
                          Pages => Pages, others => <>);
      Previous : Natural;
      Room : Answer_Store.Capacity_Report;
   begin
      if Msg.authorityTag /= FDX.Authority_Tag then
         A.Answer := FDX.Not_Approved;
         Warnings.Warn ("devmgr: firmware data refused: no acpi-firmware-data approval");
         Reply_Data (From, A);
         return;
      elsif not FDX.Well_Formed (First_Page, Pages, Request) then
         A.Answer := FDX.Malformed;
         Reply_Data (From, A);
         return;
      end if;
      Previous := Answered_Before (Owner, Request);
      if Previous /= 0 then
         --  A repeated request id: the original answer, the same grant.
         Reply_Data (From, Answer_Store.Element_At (Data_Answers, Previous));
         debugPrint ("devmgr: firmware data request" & Unsigned_64'Image (Request) &
                     " reconciled" & LF);
         return;
      end if;
      if not Data_Facts_Read then
         Read_Data_Facts;
      end if;
      --  Room for this answer first: a grant is never made that a repeated
      --  request could not find.
      Answer_Store.Reserve (Data_Answers, Answer_Store.Length (Data_Answers) + 1, Room);
      if Room.Status /= Answer_Store.Grown or else not Data_Facts_Whole
        or else PCI_Extents_Short
      then
         A.Answer := FDX.Capacity;
         if Room.Status /= Answer_Store.Grown then
            Warn_Capacity ("firmware-data answers",
                           Report_Of (Answer_Store.Growth_Status'Pos (Room.Status),
                                      Room.Demand, Room.Limit, Room.Requested));
         end if;
         Reply_Data (From, A);
         return;
      end if;
      declare
         Envelope : constant DW.Page_Range := (First_Page => First_Page, Pages => Pages);
         Physical : constant Unsigned_64 := First_Page * PAGE_BYTES;
         Bytes : constant Unsigned_64 := Pages * PAGE_BYTES;
         Decision : DW.Decision;
      begin
         declare
            Firmware : constant DW.Root_Array (1 .. Root_Store.Length (Data_Roots))
            with Import, Address => Root_Store.Block (Data_Roots);
            Devices : constant DW.Range_Array (1 .. Range_Store.Length (Device_Ranges))
            with Import, Address => Range_Store.Block (Device_Ranges);
            ECAM : constant DW.Range_Array (1 .. Range_Store.Length (ECAM_Ranges))
            with Import, Address => Range_Store.Block (ECAM_Ranges);
         begin
            --  A BAR extent over an ACPI window went unrecorded: any page
            --  may be a device's.
            Decision := DW.Decide
              (Envelope, Firmware, Devices, ECAM,
               Device_Claimed => PCI_Extents_Conflicting > 0
                                 or else not Devmgr_Authority.Clear_Of_Devices (Physical, Bytes));
            A.Answer := Decision.Answer;
            if Decision.Answer = FDX.Granted_Data then
               declare
                  Claimed : Devmgr_Memory_Claims.Claim_Result;
                  Report : Ledgers.Capacity_Report;
                  use type Devmgr_Memory_Claims.Claim_Result;
                  R : constant Devmgr_Authority.Data_Root :=
                    Devmgr_Authority.Data_Root_At
                      (Decision.Root - Devmgr_Authority.ACPI_Window_Count);
               begin
                  --  ACPI's for the rest of the boot, then the one narrowed
                  --  capability this request ever gets.
                  Devmgr_Authority.Claim_Data (Physical, Bytes, Claimed, Report);
                  case Claimed is
                     when Devmgr_Memory_Claims.Granted =>
                        A.Grant := CuBit.Handles.Control.Derive
                          (H.Narrowed (R.Memory, Read_Write_Grant, Physical, Bytes));
                        if not H.Valid (A.Grant) then
                           A.Answer := FDX.No_Root;
                        end if;
                     when Devmgr_Memory_Claims.Overlaps_Device =>
                        A.Answer := FDX.Overlaps_Device;
                     when Devmgr_Memory_Claims.Needs_Room =>
                        A.Answer := FDX.Capacity;
                        Warn_Capacity ("memory claims (firmware data)", Report);
                     when others =>
                        A.Answer := FDX.No_Root;
                  end case;
               end;
            elsif Decision.Answer = FDX.Reused_NVS then
               declare
                  W : constant Devmgr_Authority.ACPI_Window :=
                    Devmgr_Authority.ACPI_Window_At (Decision.Root);
               begin
                  --  The NVS root's own tag and cache mode, never an
                  --  uncached alias; already ACPI's.
                  A.Grant := CuBit.Handles.Control.Derive
                    (H.Narrowed (W.Memory, Read_Write_Grant, Physical, Bytes));
                  if not H.Valid (A.Grant) then
                     A.Answer := FDX.No_Root;
                  end if;
               end;
            end if;
         end;
      end;
      --  Recorded whatever the answer (room was reserved): a repeated
      --  request id gets it again.
      Answer_Store.Append (Data_Answers, A, Room);
      Reply_Data (From, A);
      Warnings.Inform ("devmgr: firmware data " & Hex (First_Page * PAGE_BYTES) & " +" &
                       Hex (Pages * PAGE_BYTES) & ": " & FDX.Name (A.Answer));
   end Serve_Data_Window;

   --  Generic drivers start once logstore runs, so their bring-up lines
   --  reach it from their first one (the bring-up logging convention): a
   --  (service "logstore" ...) request is answered with a publisher
   --  endpoint badged for that driver.
   procedure Launch_Pending_Generic is
   begin
      for I in 1 .. inventoryCount loop
         if deviceBindings (I).Kind = DI.Bound and then not Generic_Started (I)
           and then (not Waiting_For_Windows (I) or else Devmgr_Host_Windows.Known)
         then
            declare
               Name : constant String := Devmgr_Bindings.Name_Of (deviceBindings (I).Driver);
            begin
               if not Has_Driver_Setup (Name) then
                  Generic_Started (I) := True;
                  Launch_Generic_PCI (inventory (I), Name);
                  if Launch_Deferred then
                     Generic_Started (I) := False;
                     Waiting_For_Windows (I) := True;
                  end if;
               end if;
            end;
         end if;
      end loop;
   end Launch_Pending_Generic;

   --  PCI-BAR-001: the host bridges' windows were published (or replaced);
   --  launches that waited for a BAR's place are tried again.
   procedure Host_Windows_Published is
   begin
      if (for some W of Waiting_For_Windows => W) then
         Launch_Pending_Generic;
      end if;
   end Host_Windows_Published;

   ---------------------------------------------------------------------------
   --  The ACPI launch (docs/device-matching.md "ACPI launch"): the driver
   --  whose manifest declares an admitted ACPI device's _HID
   --  ((Device_Match.ACPI_ID "...")) is launched from that manifest and the
   --  admission record alone. Its K-th device-memory request names an
   --  admitted span by index, in _CRS order, and gets a capability narrowed
   --  to exactly that span (at most its max_bytes); every request is met or
   --  the launch is refused whole, with the reason logged
   --  (Devmgr_ACPI_Windows.Plan). Where the windows are, and who the device
   --  is, reach it as a Generic_ACPI launch configuration. Like a generic
   --  PCI driver it gets its "device-manager" endpoint and a logstore
   --  publisher, and reports OP_READY or OP_NOT_PRESENT to the service loop
   --  (ACPI_Report); devmgr never waits for it.
   ---------------------------------------------------------------------------

   procedure Launch_Generic_ACPI (Device : in out ACPI_Device; Ordinal : Positive) is
      pragma Unreferenced (Ordinal);
      package AW renames Devmgr_ACPI_Windows;
      use type AW.Outcome;
      R : GPIO_Bootstrap_Payload.Request renames Device.Observed;
      Who : constant String := HID_Text (R) & " " & ACPI_Path_Text (R);
      B : DI.Binding;
      Child : DL.Child;
      Plan : AW.Plan_Result;
      Config : LC.Generic_ACPI_Configuration;
   begin
      Device.State := Not_Launched;
      Devmgr_Bindings.Bind_ACPI (R.HID, B);
      case B.Kind is
         when DI.Unbound =>
            Warnings.Inform ("devmgr: match acpi " & Who & " -> unmatched");
            return;
         when DI.Ambiguous =>
            Warnings.Warn ("devmgr: match acpi " & Who & " -> ambiguous: " &
                           Devmgr_Bindings.Name_Of (B.Driver) & " and " &
                           Devmgr_Bindings.Name_Of (B.Rival) & " match equally; neither started");
            return;
         when DI.Bound =>
            null;
      end case;
      declare
         Name : constant String := Devmgr_Bindings.Name_Of (B.Driver);
         procedure Refuse (Why : String) is
         begin
            Warnings.Warn ("devmgr: " & Name & " for acpi " & Who & " not started: " & Why);
         end Refuse;
      begin
         Warnings.Inform ("devmgr: match acpi " & Who & " -> " & Name & " (" &
                          Devmgr_Bindings.Image (Devmgr_Bindings.Index.Drivers (B.Driver).Matches.Entries
                                                   (B.At_Entry)) & ")");
         if Has_Driver_Setup (Name) then
            Refuse ("devmgr has a dedicated setup for it, not an ACPI launch");
            return;
         end if;
         Child := spawnFromBootStorage (Name);
         if Child = DL.No_Child then
            Refuse ("not spawned");
            return;
         end if;
         --  Every device-memory request met from the admission record, or none.
         Plan := AW.Plan (Device.Spans, DL.Resources_Of (Child));
         if Plan.Status /= AW.Granted then
            Refuse (AW.Outcome_Name (Plan.Status) &
                    (if Plan.Request /= 0 then " (resource request" & Natural'Image (Plan.Request) & ")"
                     else "") & "; admitted spans:" & Natural'Image (Device.Spans.Count));
            DL.Abandon (Child);
            return;
         end if;
         for K in 1 .. Plan.Total loop
            declare
               W : constant AW.Window := Plan.Windows (K);
            begin
               if not DL.Give_Nth (Child, ST.Device_Memory, K,
                                   Devmgr_Authority.Device_Copy
                                     (W.First, W.Bytes, (if W.Read_Only then H.Read_Only else H.Read_Write)))
               then
                  Refuse ("its device-memory request" & Natural'Image (K) &
                          " could not be given span" & Natural'Image (W.From_Span) & " " &
                          Hex (W.First) & " +" & Hex (W.Bytes));
                  DL.Abandon (Child);
                  return;
               end if;
               Config.Windows (K) := (First => W.First, Bytes => W.Bytes);
               Warnings.Inform ("devmgr: " & Name & " window" & Natural'Image (K) & " = span" &
                                Natural'Image (W.From_Span) & " " & Hex (W.First) & " +" & Hex (W.Bytes) &
                                (if W.Read_Only then " read-only" else " read-write"));
            end;
         end loop;
         Config.Window_Total := Plan.Total;
         --  The parent line (a GPIO controller's): routed when the manifest
         --  asks it and the observation names a legacy line; otherwise the
         --  binding stays empty and the driver serves without events.
         if Plan.Parent_Line then
            declare
               IRQ : GPIO_Bootstrap_Payload.Interrupt renames R.IRQ;
               use type GPIO_Bootstrap_Payload.Trigger;
               use type GPIO_Bootstrap_Payload.Polarity;
               use type GPIO_Bootstrap_Payload.Sharing;
               use type LA.Trigger_Mode, LA.Pin_Polarity;
               Trigger  : constant LA.Trigger_Mode :=
                 (if IRQ.Mode = GPIO_Bootstrap_Payload.Level then LA.Level else LA.Edge);
               Polarity : constant LA.Pin_Polarity :=
                 (if IRQ.Level_Of = GPIO_Bootstrap_Payload.Active_Low then LA.Active_Low
                  else LA.Active_High);
               Routed : Boolean := False;
            begin
               if not IRQ.Present then
                  Warnings.Warn ("devmgr: " & Name & " parent line not routed: _CRS has no interrupt");
               elsif IRQ.GSI not in LA.First_Input .. LA.Last_Input then
                  Warnings.Warn ("devmgr: " & Name & " parent line not routed: GSI" &
                                 Unsigned_32'Image (IRQ.GSI) & " is not a legacy line");
               else
                  Give_Line (Child, "", Unsigned_64 (LA.Vector_Of (Natural (IRQ.GSI))),
                             Trigger, Polarity, Routed);
               end if;
               if Routed then
                  Config.Line :=
                    (Present  => True,
                     Vector   => LA.Vector_Of (Natural (IRQ.GSI)),
                     Trigger  => Trigger,
                     Polarity => Polarity,
                     Shared   => IRQ.Share = GPIO_Bootstrap_Payload.Shared,
                     GSI      => IRQ.GSI);
                  Warnings.Inform ("devmgr: " & Name & " parent line routed GSI" &
                                   Unsigned_32'Image (IRQ.GSI) & " vector" &
                                   Natural'Image (Config.Line.Vector) & " " &
                                   (if Trigger = LA.Level then "level" else "edge") & "/" &
                                   (if Polarity = LA.Active_Low then "active-low" else "active-high") &
                                   (if Config.Line.Shared then " shared" else " exclusive"));
               end if;
            end;
         end if;
         Config.HID := R.HID;
         Config.UID_Type :=
           (case R.UID_Type is
              when GPIO_Bootstrap_Payload.No_UID      => LC.No_UID,
              when GPIO_Bootstrap_Payload.Integer_UID => LC.Integer_UID,
              when GPIO_Bootstrap_Payload.String_UID  => LC.String_UID);
         Config.UID := R.UID;
         Config.Epoch := R.Epoch;
         Config.Segments := R.Segments;
         for K in 1 .. R.Segments loop
            Config.Path (K) := R.Path (K);
         end loop;
         if not LC.Valid_Generic_ACPI (Config) then
            Refuse ("its identity does not fit a Generic_ACPI configuration");
            DL.Abandon (Child);
            return;
         end if;
         steerInterrupts (Child, Name);
         if H.Valid (Logstore_Endpoint) then
            DL.Give_Service (Child, Unsigned_32 (DRIVER_LOGSTORE),
              H.Badged (Logstore_Endpoint, H.Read_Write,
                CuBit.Log_Protocol.Publisher_Tag
                  (Driver_Log_Budget, Next_Log_Issuance)));
         end if;
         --  The real-time or urgency share its manifest declares, if any
         --  (hid-i2c.drv's input urgency, SCHED-001).
         if Give_Declared_Scheduling (Child) then
            Warnings.Inform ("devmgr: " & Name & " given its declared scheduling share");
         end if;
         DL.Set_Payload (Child, LC.Encode (Config));
         --  PWR-003: a driver of a device acpi.svc reported serves its AML
         --  (a GPIO controller's region): the root stop's Power_Tail, which a
         --  power-off keeps until the firmware's last step. A fact devmgr
         --  states at launch.
         DL.Set_Power_Tail (Child);
         if not DL.Start (Child) then
            Refuse ("not started");
            DL.Abandon (Child);
            return;
         end if;
         Device.State := Driver_Launched;
         Device.PID := DL.PID (Child);
         Device.Launched := Child;
         Device.Waiting := True;
         Warnings.Inform ("devmgr: " & Name & " launched for acpi " & Who & " with" &
                          Natural'Image (Plan.Total) & " of" & Natural'Image (Device.Spans.Count) &
                          " admitted spans (ACPI launch)");
      end;
   end Launch_Generic_ACPI;

   --  Launch the driver of every admitted ACPI device still pending, once
   --  logstore runs (as the generic PCI drivers): from the service loop,
   --  never inside the request that admitted the device.
   procedure Launch_Pending_ACPI is
   begin
      if not H.Valid (Logstore_Endpoint) then
         return;
      end if;
      for K in 1 .. ACPI_Device_Store.Length (ACPI_Devices) loop
         declare
            Item : ACPI_Device := ACPI_Device_Store.Element_At (ACPI_Devices, K);
         begin
            if Item.State = Launch_Pending then
               Launch_Generic_ACPI (Item, K);
               ACPI_Device_Store.Set_At (ACPI_Devices, K, Item);
            end if;
         end;
      end loop;
   end Launch_Pending_ACPI;

   --  An ACPI driver's OP_READY or OP_NOT_PRESENT.
   function ACPI_Report (From : Process_ID; Msg : Message) return Boolean is
      Ignore : Unsigned_64;
   begin
      for K in 1 .. ACPI_Device_Store.Length (ACPI_Devices) loop
         declare
            Item : ACPI_Device := ACPI_Device_Store.Element_At (ACPI_Devices, K);
         begin
            if Item.Waiting and then Item.PID = From
              and then Msg.tag.label in OP_READY | OP_NOT_PRESENT
            then
               Item.Waiting := False;
               Item.Ready := Msg.tag.label = OP_READY;
               ACPI_Device_Store.Set_At (ACPI_Devices, K, Item);
               Warnings.Inform ("devmgr: acpi driver " &
                                (if Msg.tag.label = OP_READY then "ready for " else "declined ") &
                                HID_Text (Item.Observed) & " " & ACPI_Path_Text (Item.Observed));
               Ignore := reply (From, NULL_MESSAGE);
               return True;
            end if;
         end;
      end loop;
      return False;
   end ACPI_Report;

   ---------------------------------------------------------------------------
   --  HID offers: acpi.svc observes each HID-over-I2C candidate (_CID
   --  PNP0C50) after device initialization; devmgr pulls each from its
   --  Devices role (Pump_ACPI) into its own page. Take_HID_Offer copies it
   --  once and decodes it; only then is the receipt key (sender, epoch,
   --  request id) known. A new key is decided by Devmgr_HID_Offers.Decide
   --  on devmgr's own facts: its PCI inventory and drivers for the I2C
   --  controller, the GPIO controllers it verified for use (ACPI_Devices)
   --  for the GpioInt, the offers it queued for duplicates. The answer is
   --  recorded before the offer is queued.
   --  The handler launches nothing and waits for nothing: the service loop
   --  (Launch_Pending_HID) takes each queued offer on once the GPIO
   --  controller's driver and the I2C controller's driver have registered.
   ---------------------------------------------------------------------------
   package HO renames Devmgr_HID_Offers;

   --  Where a queued offer stands on the deferred launch path.
   type HID_Offer_State is
     (Offer_Waiting,       --  queued; its drivers have not both registered
      Offer_Unsupported,   --  both registered; no driver, or two, declare PNP0C50 (logged)
      Offer_Abandoned,     --  a driver it needs declined (logged); nothing launched
      Offer_Starting,      --  Start_Child submitted to procmgr; its receipt not in yet
      Offer_Releasing,     --  held; its GPIO sink admitted (or not); Release submitted
      Offer_Started,       --  procmgr started the HID driver, supervised by devmgr
      Offer_Refused);      --  procmgr refused the start, or it could not be asked (logged)
   type HID_Offer is record
      Owner, Epoch, Request : Unsigned_64 := 0;
      Offer      : HID_Offer_Payload.Request;
      Controller : Natural := 0;   --  inventory index of its I2C controller
      GPIO       : Natural := 0;   --  ACPI_Devices index of its GPIO controller
      I2C_Badge, GPIO_Badge : Unsigned_64 := 0;
      State      : HID_Offer_State := Offer_Waiting;
      Step       : HO.Launch_Step := HO.Await_GPIO_Driver;   --  the last step logged
      Token      : Unsigned_64 := 0;            --  its Start_Child's completion token
      Driver     : Process_ID := No_Process;    --  the HID driver procmgr started
      Admitted   : Boolean := False;            --  its GPIO sink admitted: Release Run, else Withdraw
      Waiting    : Boolean := False;            --  no OP_READY / OP_NOT_PRESENT from it yet
      Restarts   : Natural := 0;                --  automatic restarts after unexpected exit
   end record;
   HID_Max_Restarts : constant := 5;
   package HID_Receipt_Store is new Devmgr_Growable
     (HO.Receipt, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   package HID_Queued_Store is new Devmgr_Growable
     (HO.Queued_Offer, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   package HID_Offer_Store is new Devmgr_Growable
     (HID_Offer, Devmgr_Heap.Allocate, Devmgr_Heap.Release);
   HID_Receipts : HID_Receipt_Store.Store;
   --  The queue: HID_Queued (Duplicate_Device's facts) and HID_Offers stay
   --  index for index.
   HID_Queued : HID_Queued_Store.Store;
   HID_Offers : HID_Offer_Store.Store;

   --  "\_SB_.PC00.I2C1.TPD0".
   function Canonical_Path_Text (P : HID_Offer_Payload.Canonical_Path) return String is
      Result : String (1 .. 1 + HID_Offer_Payload.Max_Path_Segments *
                                (HID_Offer_Payload.Name_Segment_Bytes + 1)) := [others => ' '];
      Length : Natural := 1;
   begin
      Result (1) := '\';
      for K in 1 .. P.Count loop
         if K > 1 then
            Length := Length + 1;
            Result (Length) := '.';
         end if;
         Result (Length + 1 .. Length + HID_Offer_Payload.Name_Segment_Bytes) := P.Names (K);
         Length := Length + HID_Offer_Payload.Name_Segment_Bytes;
      end loop;
      return Result (1 .. Length);
   end Canonical_Path_Text;

   function Retire_GPIO_Sink
     (Item : HID_Offer; Old_Driver : Process_ID; Who : String) return Boolean;
   function GPIO_Provider (K : Natural) return Unsigned_64;

   procedure HID_Driver_Exited (Child : Process_ID) is
   begin
      if Child = No_Process then
         return;
      end if;
      for K in 1 .. HID_Offer_Store.Length (HID_Offers) loop
         declare
            Item : HID_Offer := HID_Offer_Store.Element_At (HID_Offers, K);
            Who : constant String := "devmgr: hid offer " & Canonical_Path_Text (Item.Offer.Device_Path) &
                                     " (request" & Unsigned_64'Image (Item.Request) & ")";
            Retired : Boolean := True;
         begin
            if Item.State = Offer_Started and then Item.Driver = Child then
               if Item.Admitted then
                  Retired := Retire_GPIO_Sink (Item, Child, Who);
               end if;
               Item.Driver := No_Process;
               Item.Waiting := False;
               Item.Admitted := False;
               if Item.Restarts < HID_Max_Restarts
                 and then (Retired or else GPIO_Provider (Item.GPIO) = HO.No_Process_Word)
               then
                  Item.State := Offer_Waiting;
                  Item.Step := HO.Await_GPIO_Driver;
                  Item.Restarts := Item.Restarts + 1;
                  Warnings.Warn ("devmgr: hid driver for " &
                                 Canonical_Path_Text (Item.Offer.Device_Path) &
                                 " exited; scheduling restart" & Natural'Image (Item.Restarts) &
                                 "/" & Natural'Image (HID_Max_Restarts));
               elsif Item.Restarts >= HID_Max_Restarts then
                  Item.State := Offer_Refused;
                  Warnings.Warn ("devmgr: hid driver for " &
                                 Canonical_Path_Text (Item.Offer.Device_Path) &
                                 " exceeded restart limit; leaving stopped");
               else
                  Item.State := Offer_Refused;
                  Warnings.Warn ("devmgr: hid driver for " &
                                 Canonical_Path_Text (Item.Offer.Device_Path) &
                                 " exited and GPIO sink retirement failed; leaving stopped");
               end if;
               HID_Offer_Store.Set_At (HID_Offers, K, Item);
            end if;
         end;
      end loop;
   end HID_Driver_Exited;

   --  A recorded GPIO controller as Decide compares it.
   function GPIO_Record_Of (Item : ACPI_Device) return HO.GPIO_Record is
      R : GPIO_Bootstrap_Payload.Request renames Item.Observed;
      Result : HO.GPIO_Record :=
        (Owner => To_Word (Item.Sender), Epoch => R.Epoch, HID => R.HID,
         UID_Kind => (case R.UID_Type is
                        when GPIO_Bootstrap_Payload.No_UID      => HID_Offer_Payload.No_UID,
                        when GPIO_Bootstrap_Payload.Integer_UID => HID_Offer_Payload.Integer_UID,
                        when GPIO_Bootstrap_Payload.String_UID  => HID_Offer_Payload.String_UID),
         UID => R.UID, Path => <>);
   begin
      Result.Path.Count := R.Segments;
      for K in 1 .. R.Segments loop
         Result.Path.Names (K) := R.Path (K);
      end loop;
      return Result;
   end GPIO_Record_Of;
   pragma Compile_Time_Error
     (GPIO_Bootstrap_Payload.Max_Path_Segments > HID_Offer_Payload.Max_Path_Segments,
      "a GPIO bootstrap path must fit a HID offer's canonical path");

   --  One of acpi.svc's HID-over-I2C offers, as devmgr pulled it
   --  (Pump_ACPI): Bytes is the encoded offer (HID_Offer_Payload), read
   --  from acpi.svc into devmgr's own page.
   procedure Take_HID_Offer (From : Process_ID; Request : Unsigned_64; Bytes : HID_Offer_Payload.Byte_Array) is
      package HX renames CuBit.HID_Offer_Exchange;
      package HP renames HID_Offer_Payload;
      use type HX.Disposition;
      use type HP.Decode_Status;
      Owner    : constant Unsigned_64 := To_Word (From);

      procedure Answer (Item : HO.Receipt) is null;

      function Line (Item : HO.Receipt; Note : String) return String is
        ("devmgr: hid offer: request" & Unsigned_64'Image (Item.Request) & " from " & Hex (Owner) &
         " " & HX.Disposition'Image (Item.Answer) & " detail" & Unsigned_64'Image (Item.Detail) &
         " epoch" & Unsigned_64'Image (Item.Epoch) & Note);

      --  An answer that decides nothing: not recorded.
      procedure Refuse (Answer_Is : HX.Disposition; Detail : Unsigned_64; Note : String) is
         A : constant HO.Receipt := (Owner => Owner, Epoch => 0, Request => Request,
                                     Answer => Answer_Is, Detail => Detail, Position => 0);
      begin
         Warnings.Warn (Line (A, Note & "; not recorded"));
         Answer (A);
      end Refuse;

   begin
      declare
         R : HP.Request;
         Decoded : HP.Decode_Result;
         Before : Natural;
         V : HO.Verdict;
         A : HO.Receipt;
      begin
         HP.Decode (Bytes, R, Decoded);
         if Decoded.Status /= HP.Decoded then
            Refuse (HX.Malformed, Unsigned_64 (Decoded.At_Byte), " (payload byte" &
                    Natural'Image (Decoded.At_Byte) & ")");
            return;
         end if;
         --  The receipt key: a repeat gets the recorded answer, never a
         --  second decision.
         declare
            Known : constant HO.Receipt_Array (1 .. HID_Receipt_Store.Length (HID_Receipts))
            with Import, Address => HID_Receipt_Store.Block (HID_Receipts);
         begin
            Before := HO.Find_Receipt (Known, Owner, R.Epoch, Request);
            if Before /= 0 then
               debugPrint ("devmgr: hid offer: repeated request" & Unsigned_64'Image (Request) &
                           ": the recorded " & HX.Disposition'Image (Known (Before).Answer) & LF);
               Answer (Known (Before));
               return;
            end if;
         end;
         --  Decide on devmgr's own facts.
         declare
            Inventory_Facts : HO.PCI_Function_Array (1 .. inventoryCount);
            GPIO_Facts : HO.GPIO_Record_Array (1 .. ACPI_Device_Store.Length (ACPI_Devices));
            Queued : constant HO.Queued_Offer_Array (1 .. HID_Queued_Store.Length (HID_Queued))
            with Import, Address => HID_Queued_Store.Block (HID_Queued);
         begin
            for I in Inventory_Facts'Range loop
               Inventory_Facts (I) :=
                 (Location => (Segment => 0, Bus => inventory (I).location.bus,
                               Device => HP.PCI_Device_Number (inventory (I).location.slot),
                               Func => HP.PCI_Function_Number (inventory (I).location.func)),
                  Driver_Bound => deviceBindings (I).Kind = DI.Bound);
            end loop;
            for K in GPIO_Facts'Range loop
               GPIO_Facts (K) := GPIO_Record_Of (ACPI_Device_Store.Element_At (ACPI_Devices, K));
            end loop;
            V := HO.Decide (R, Owner, Inventory_Facts, GPIO_Facts, Queued);
         end;
         A := (Owner => Owner, Epoch => R.Epoch, Request => Request, Answer => V.Answer,
               Detail => V.Detail, Position => 0);
         if V.Answer = HX.Malformed then
            Refuse (HX.Malformed, V.Detail, " (its I2C target or GPIO input is no channel)");
            return;
         end if;
         --  Room first: the receipt, and for a queued offer its queue
         --  entries, so a recorded Queued is always queued.
         declare
            Room : HID_Receipt_Store.Capacity_Report;
            Queue_Room : HID_Queued_Store.Capacity_Report;
            Offer_Room : HID_Offer_Store.Capacity_Report;
            use type HID_Receipt_Store.Growth_Status;
            use type HID_Queued_Store.Growth_Status;
            use type HID_Offer_Store.Growth_Status;
            Next : constant Natural := HID_Offer_Store.Length (HID_Offers) + 1;
         begin
            HID_Receipt_Store.Reserve (HID_Receipts, HID_Receipt_Store.Length (HID_Receipts) + 1, Room);
            if V.Answer = HX.Queued then
               HID_Queued_Store.Reserve (HID_Queued, Next, Queue_Room);
               HID_Offer_Store.Reserve (HID_Offers, Next, Offer_Room);
            end if;
            if Room.Status /= HID_Receipt_Store.Grown
              or else Queue_Room.Status /= HID_Queued_Store.Grown
              or else Offer_Room.Status /= HID_Offer_Store.Grown
            then
               Refuse (HX.Capacity, 0, " (the receipt or offer records could not grow; would be " &
                       HX.Disposition'Image (V.Answer) & ")");
               return;
            end if;
            if V.Answer = HX.Queued then
               A.Position := Unsigned_64 (Next);
            end if;
            --  Recorded, then queued.
            HID_Receipt_Store.Append (HID_Receipts, A, Room);
            if V.Answer = HX.Queued then
               HID_Queued_Store.Append
                 (HID_Queued, (Owner => Owner, Epoch => R.Epoch, Device_Path => R.Device_Path), Queue_Room);
               HID_Offer_Store.Append
                 (HID_Offers, (Owner => Owner, Epoch => R.Epoch, Request => Request, Offer => R,
                               Controller => V.Controller, GPIO => V.GPIO,
                               I2C_Badge => V.I2C_Badge, GPIO_Badge => V.GPIO_Badge, others => <>),
                  Offer_Room);
            end if;
         end;
         declare
            Facts : constant String :=
              " device " & Canonical_Path_Text (R.Device_Path) &
              " i2c " & Canonical_Path_Text (R.I2C_Path) & " pci " &
              (if HP.Fully_Resolved (R.PCI) and then HP.Valid_PCI (R.PCI)
               then Hex (R.PCI.SEG) & ":" & Hex (R.PCI.BBN) & ":" & Hex (R.PCI.ADR)
               else "unresolved") &
              (if V.Controller /= 0 then " (" & Device_Text (inventory (V.Controller)) & ")" else "") &
              " gpio " & R.GPIO_HID & " " & Canonical_Path_Text (R.GPIO_Path) &
              " pin" & Unsigned_16'Image (R.Pin) &
              (if V.Answer = HX.Queued then
                 " i2c-badge " & Hex (V.I2C_Badge) & " gpio-badge " & Hex (V.GPIO_Badge) &
                 " queue position" & Unsigned_64'Image (A.Position)
               else "");
         begin
            if V.Answer = HX.Queued then
               Warnings.Inform (Line (A, Facts));
            else
               Warnings.Warn (Line (A, Facts));
            end if;
         end;
         Answer (A);
      end;
   end Take_HID_Offer;

   --  Where the driver of a recorded GPIO controller stands.
   function GPIO_Driver_Report (Index : Natural) return HO.Driver_Report is
   begin
      if Index not in 1 .. ACPI_Device_Store.Length (ACPI_Devices) then
         return HO.Declined;
      end if;
      declare
         Item : constant ACPI_Device := ACPI_Device_Store.Element_At (ACPI_Devices, Index);
      begin
         return (case Item.State is
                   when Awaiting_Initialization | Launch_Pending => HO.Not_Started,
                   when Driver_Launched =>
                     (if Item.Waiting then HO.Starting
                      elsif Item.Ready then HO.Serving
                      else HO.Declined),
                   when Not_Launched => HO.Declined);
      end;
   end GPIO_Driver_Report;

   --  Where the generic driver of an I2C controller (inventory entry I)
   --  stands; the generic launch (Launch_Pending_Generic) starts it.
   function Controller_Driver_Report (I : Natural) return HO.Driver_Report is
   begin
      if I not in 1 .. inventoryCount or else deviceBindings (I).Kind /= DI.Bound
        or else Has_Driver_Setup (Devmgr_Bindings.Name_Of (deviceBindings (I).Driver))
      then
         return HO.Declined;
      end if;
      for J in 1 .. Generic_Total loop
         if Same_Location (Generic_Children (J).Device.location, inventory (I).location) then
            return (if Generic_Children (J).Waiting then HO.Starting
                    elsif Generic_Children (J).Serving then HO.Serving
                    else HO.Declined);
         end if;
      end loop;
      --  Started but not recorded: its launch was refused (logged).
      return (if Generic_Started (I) then HO.Declined else HO.Not_Started);
   end Controller_Driver_Report;

   ---------------------------------------------------------------------------
   --  The HID driver's start (SUP-001): devmgr is its supervisor, but
   --  procmgr is the only process creator. devmgr submits Start_Child
   --  (CuBit.Child_Starts) without waiting, since procmgr calls devmgr
   --  synchronously and the IPC graph must stay a DAG; procmgr's receipt
   --  comes back as a completion (HID_Start_Receipt). The spec names the
   --  class (PNP0C50), whose launch block in the startup plan gives the
   --  policy parameters; devmgr gives only the facts it read from the
   --  device's offer (the HID descriptor register) and the badges of the
   --  driver's "i2c" and "gpio" endpoints (the I2C target, the GPIO input).
   --  The child's exit reaches devmgr from the kernel (Log_Child_Exits).
   --
   --  Each binding names its provider (Provider_At): the I2C controller
   --  driver devmgr launched for THIS offer's controller (two controllers
   --  serve role i2c on the laptop), and the GPIO controller's driver.
   --
   --  The GPIO sink. gpio.drv admits an interrupt input only when its
   --  launcher (devmgr) offers, with OP_GPIO_ADMIT_SINK, a Write-only
   --  endpoint to the client badged as the input (it reads owner and badge
   --  with Describe). That endpoint is the HID driver's own, which only
   --  procmgr holds: so the driver is started Held, the receipt carries the
   --  sink (an endpoint to it, badged with the GPIO input), devmgr offers it
   --  to the GPIO driver, and only once the input is admitted does it
   --  release the driver (Release_Operation, also submitted, never waited
   --  on). hid-i2c's first GPIO request thus always finds its channel live;
   --  if the admission fails the driver is withdrawn before it ever runs.
   ---------------------------------------------------------------------------
   --  Completion tokens of HID starts: this base plus the offer's index
   --  (the GPU broker's are 16#4750_1000# .. 16#4750_1FFF#); releases use
   --  their own base.
   HID_Start_Token_Base : constant Unsigned_64 := 16#5354_4152_0000_0000#;
   HID_Release_Token_Base : constant Unsigned_64 := 16#5354_4152_0001_0000#;
   pragma Compile_Time_Error
     (HID_Release_Token_Base - HID_Start_Token_Base < 2 ** 16,
      "HID start and release tokens must not overlap");
   --  How long devmgr waits, in its one synchronous call to the GPIO
   --  driver, for the sink's admission: gpio.drv's own admission window
   --  (GPIO_Native_Policy timing.admission, 1000 ms) plus its 10 ms poll
   --  period, with margin. devmgr calls down to its own child (the IPC
   --  graph stays a DAG); the GPIO driver never calls devmgr after its
   --  readiness report.
   HID_Sink_Admission_Ms : constant := 1_500;
   --  The driver's graceful-stop window.
   HID_Stop_Grace_Ms : constant CuBit.Child_Specs.Grace_Ms := 5_000;
   --  The fact and binding names hid-i2c's manifest declares
   --  (HID_Parameters.descriptor_register; (service "i2c" "i2c"),
   --  (service "gpio" "gpio")).
   HID_Descriptor_Fact : constant String := "descriptor_register";
   HID_I2C_Binding     : constant String := "i2c";
   HID_GPIO_Binding    : constant String := "gpio";
   HID_Start_Outstanding : Boolean := False;
   --  A report (OP_READY / OP_NOT_PRESENT) from a process devmgr does not
   --  know yet, while a HID start is outstanding: the child may run and
   --  report before procmgr's receipt reaches devmgr. Acknowledged at once
   --  (it grants nothing) and matched by identity when the receipt comes.
   HID_Early_Reporter : Process_ID := No_Process;

   --  The class an offer names: its compatible ID without the NUL padding.
   function HID_Class return String is
      Text : constant String := HID_Offer_Payload.Compatible_ID;
   begin
      for K in Text'Range loop
         if Text (K) = ASCII.NUL then
            return Text (Text'First .. K - 1);
         end if;
      end loop;
      return Text;
   end HID_Class;

   --  The launch records of the generic PCI drivers, as Provider_At reads
   --  them.
   function Generic_Drivers return HO.Launched_Driver_Array is
      Result : HO.Launched_Driver_Array (1 .. Generic_Total);
   begin
      for J in Result'Range loop
         Result (J) :=
           (Process  => (if Generic_Children (J).Launched /= DL.No_Child then To_Word (Generic_Children (J).PID)
                         else HO.No_Process_Word),
            Location => (Segment => 0, Bus => Generic_Children (J).Device.location.bus,
                         Device => HID_Offer_Payload.PCI_Device_Number (Generic_Children (J).Device.location.slot),
                         Func => HID_Offer_Payload.PCI_Function_Number (Generic_Children (J).Device.location.func)),
            Serving  => Generic_Children (J).Serving);
      end loop;
      return Result;
   end Generic_Drivers;

   --  The driver serving inventory entry I (its PCI function), or none.
   function Controller_Provider (I : Natural) return Unsigned_64 is
     (if I not in 1 .. inventoryCount then HO.No_Process_Word
      else HO.Provider_At
             (Generic_Drivers,
              (Segment => 0, Bus => inventory (I).location.bus,
               Device => HID_Offer_Payload.PCI_Device_Number (inventory (I).location.slot),
               Func => HID_Offer_Payload.PCI_Function_Number (inventory (I).location.func))));

   --  The driver of recorded GPIO controller K, if it serves.
   function GPIO_Provider (K : Natural) return Unsigned_64 is
   begin
      if K not in 1 .. ACPI_Device_Store.Length (ACPI_Devices) then
         return HO.No_Process_Word;
      end if;
      declare
         Item : constant ACPI_Device := ACPI_Device_Store.Element_At (ACPI_Devices, K);
      begin
         return (if Item.State = Driver_Launched and then Item.Ready and then Item.Launched /= DL.No_Child
                 then To_Word (Item.PID) else HO.No_Process_Word);
      end;
   end GPIO_Provider;

   --  devmgr's endpoint to a driver it launched that serves its device
   --  (a generic PCI driver or an ACPI driver that reported ready): what
   --  procmgr asks for to badge a binding's provider. Nothing else.
   function Provider_Mailbox (Process : Process_ID) return H.Endpoint is
   begin
      if Process = No_Process then
         return H.No_Endpoint;
      end if;
      for J in 1 .. Generic_Total loop
         if Generic_Children (J).Serving and then Generic_Children (J).Launched /= DL.No_Child
           and then Generic_Children (J).PID = Process
         then
            return DL.Mailbox (Generic_Children (J).Launched);
         end if;
      end loop;
      for K in 1 .. ACPI_Device_Store.Length (ACPI_Devices) loop
         declare
            Item : constant ACPI_Device := ACPI_Device_Store.Element_At (ACPI_Devices, K);
         begin
            if Item.State = Driver_Launched and then Item.Ready and then Item.Launched /= DL.No_Child
              and then Item.PID = Process
            then
               return DL.Mailbox (Item.Launched);
            end if;
         end;
      end loop;
      return H.No_Endpoint;
   end Provider_Mailbox;

   function Procmgr_Endpoint return H.Endpoint is
     (if procmgrPID /= No_Process then DL.Mailbox (procmgrChild) else H.No_Endpoint);

   procedure Start_HID_Driver (Item : in out HID_Offer; K : Positive; Name : String; Who : String) is
      package CST renames CuBit.Child_Starts;
      Spec : CuBit.Child_Specs.Spec :=
        CST.Child (Name, CuBit.Child_Specs.Temporary, HID_Stop_Grace_Ms);
      Sent : Boolean := False;
      I2C_Provider : constant Unsigned_64 := Controller_Provider (Item.Controller);
      GPIO_Driver : constant Unsigned_64 := GPIO_Provider (Item.GPIO);
   begin
      if I2C_Provider = HO.No_Process_Word or else GPIO_Driver = HO.No_Process_Word then
         Item.State := Offer_Refused;
         Warnings.Warn (Who & ": " & Name & " not started: no single serving " &
                        (if I2C_Provider = HO.No_Process_Word
                         then "I2C controller driver at " & Device_Text (inventory (Item.Controller))
                         else "GPIO controller driver"));
         return;
      end if;
      --  SHUTDOWN STAGE (merge point for the shutdown work): the one place
      --  devmgr builds a Start_Child spec for a driver of a device acpi.svc
      --  reported. When CuBit.Child_Specs gains Stop_Stage, set it to
      --  Power_Tail here, so shutdown keeps the driver up past _PTS.
      CST.Give_Class (Spec, HID_Class);
      CST.Add_Fact (Spec, HID_Descriptor_Fact, Integer_64 (Item.Offer.Descriptor_Register));
      CST.Add_Binding (Spec, HID_I2C_Binding, Item.I2C_Badge, I2C_Provider);
      CST.Add_Binding (Spec, HID_GPIO_Binding, Item.GPIO_Badge, GPIO_Driver);
      --  Held, with its sink in the receipt: the GPIO input is admitted
      --  before the driver's first instruction.
      CST.Hold (Spec);
      CST.Want_Sink (Spec, Item.GPIO_Badge);
      Item.Token := HID_Start_Token_Base + Unsigned_64 (K);
      declare
         Grant_Word, Spec_Bytes : Unsigned_64 := 0;
      begin
         if H.Valid (Procmgr_Endpoint) and then Pending_HID_Kind = 0 then
            CST.Encode_Request
              (CST.Using_Endpoint (Procmgr_Endpoint), Spec, Grant_Word, Spec_Bytes, Sent);
         end if;
         if Sent then
            Pending_HID_Kind := CuBit.Child_Specs.Action_Start;
            Pending_HID_Word1 := Grant_Word;
            Pending_HID_Word2 := Spec_Bytes;
            Pending_HID_Token := Item.Token;
            Pending_HID_Taken := False;
            Ring_Procmgr_Actions;
         end if;
      end;
      if Sent then
         Item.State := Offer_Starting;
         HID_Start_Outstanding := True;
         Warnings.Inform (Who & ": starting " & Name & " held through procmgr's Start_Child (class " & HID_Class &
                          ", fact " & HID_Descriptor_Fact & " =" &
                          Unsigned_64'Image (Unsigned_64 (Item.Offer.Descriptor_Register)) &
                          ", " & HID_I2C_Binding & " on pid " & Hex (I2C_Provider) & " at " &
                          Device_Text (inventory (Item.Controller)) &
                          ", " & HID_GPIO_Binding & " on pid " & Hex (GPIO_Driver) & ", with its GPIO sink)");
      else
         Item.State := Offer_Refused;
         Warnings.Warn (Who & ": " & Name & " not started: Start_Child could not be sent to procmgr" &
                        (if not CuBit.Child_Specs.Valid (Spec) then " (the spec is not valid)" else ""));
      end if;
   end Start_HID_Driver;

   --  Offer the held HID driver's sink to the GPIO controller's driver
   --  (OP_GPIO_ADMIT_SINK: zero words, one Write-only endpoint). True when
   --  it answered Completed: the input is live, bound to the driver.
   function Admit_GPIO_Sink
     (Item : HID_Offer; Sink : H.Endpoint; Who : String) return Boolean
   is
      package GA renames GPIO_Admin_Wire;
      use type GA.Decode_Status;
      use type GPIO_Control_Wire.Completion_Status;
      GPIO_Driver : constant Process_ID := From_Word (GPIO_Provider (Item.GPIO));
      Target : constant H.Endpoint := Provider_Mailbox (GPIO_Driver);
      Request : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if not H.Valid (Target) or else not H.Valid (Sink) then
         Warnings.Warn (Who & ": GPIO sink not admitted: " &
                        (if H.Valid (Sink) then "the GPIO driver no longer serves" else "procmgr gave no sink"));
         return False;
      end if;
      Request.tag := (label => GA.OP_GPIO_ADMIT_SINK, length => 0,
                      protocol => Protocol_Flags (GA.Protocol_Version), ipc => <>, reserved => 0);
      Tag := IPC.Call_With
        (Target, Request, Now + HID_Sink_Admission_Ms,
         [IPC.Copied (H.Copy (Sink, H.Write_Only))], 0).Tag;
      declare
         Words : GPIO_Control_Wire.Message_Words (0 .. Natural (Tag.length) - 1);
      begin
         for K in Words'Range loop
            Words (K) := Request.words (K);
         end loop;
         declare
            Reply : constant GA.Reply_Decoding :=
              GA.Decode_Reply (Tag.label, Unsigned_64 (Tag.protocol), Words);
         begin
            if Reply.Status = GA.Decoded and then Reply.Value = GPIO_Control_Wire.Completed then
               Warnings.Inform (Who & ": GPIO input " & Hex (Item.GPIO_Badge) & " admitted at the GPIO driver (pid " &
                                Hex (To_Word (GPIO_Driver)) & ")");
               return True;
            end if;
            Warnings.Warn (Who & ": GPIO sink not admitted: " &
                           (if Reply.Status = GA.Decoded
                            then GPIO_Control_Wire.Completion_Status'Image (Reply.Value)
                            else "reply " & GA.Decode_Status'Image (Reply.Status) &
                                 " label " & Hex (Unsigned_64 (Tag.label))));
            return False;
         end;
      end;
   end Admit_GPIO_Sink;

   --  Retire a previously admitted HID driver's GPIO sink at the GPIO driver
   --  (OP_GPIO_RETIRE_SINK: [badge, owner], zero offered capabilities) so the
   --  pin is masked/parked and the slot is freed before any restart.
   function Retire_GPIO_Sink
     (Item : HID_Offer; Old_Driver : Process_ID; Who : String) return Boolean
   is
      package GA renames GPIO_Admin_Wire;
      use type GA.Decode_Status;
      use type GPIO_Control_Wire.Completion_Status;
      GPIO_Driver : constant Process_ID := From_Word (GPIO_Provider (Item.GPIO));
      Target : constant H.Endpoint := Provider_Mailbox (GPIO_Driver);
      Request : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if Old_Driver = No_Process then
         return True;
      end if;
      if not H.Valid (Target) then
         Warnings.Warn (Who & ": GPIO sink not retired: the GPIO driver no longer serves");
         return False;
      end if;
      Request.tag := (label => GA.OP_GPIO_RETIRE_SINK, length => GA.Retire_Word_Count,
                      protocol => Protocol_Flags (GA.Protocol_Version), ipc => <>, reserved => 0);
      Request.words (0) := Item.GPIO_Badge;
      Request.words (1) := To_Word (Old_Driver);
      Tag := IPC.Call (Target, Request, Now + HID_Sink_Admission_Ms);
      if Natural (Tag.length) > Request.words'Length then
         Warnings.Warn (Who & ": GPIO sink not retired: reply length" &
                        Natural'Image (Natural (Tag.length)) &
                        " label " & Hex (Unsigned_64 (Tag.label)));
         return False;
      end if;
      declare
         Words : GPIO_Control_Wire.Message_Words (0 .. Natural (Tag.length) - 1);
      begin
         for K in Words'Range loop
            Words (K) := Request.words (K);
         end loop;
         declare
            Reply : constant GA.Reply_Decoding :=
              GA.Decode_Reply (Tag.label, Unsigned_64 (Tag.protocol), Words);
         begin
            if Reply.Status = GA.Decoded and then Reply.Value = GPIO_Control_Wire.Completed then
               Warnings.Inform (Who & ": GPIO input " & Hex (Item.GPIO_Badge) &
                                " retired for pid " & Hex (To_Word (Old_Driver)) &
                                " at the GPIO driver (pid " & Hex (To_Word (GPIO_Driver)) & ")");
               return True;
            elsif Reply.Status = GA.Decoded and then Reply.Value = GPIO_Control_Wire.Invalid_Channel then
               Warnings.Inform (Who & ": GPIO input " & Hex (Item.GPIO_Badge) &
                                " for pid " & Hex (To_Word (Old_Driver)) &
                                " was not bound at the GPIO driver");
               return True;
            end if;
            Warnings.Warn (Who & ": GPIO sink not retired: " &
                           (if Reply.Status = GA.Decoded
                            then GPIO_Control_Wire.Completion_Status'Image (Reply.Value)
                            else "reply " & GA.Decode_Status'Image (Reply.Status) &
                                 " label " & Hex (Unsigned_64 (Tag.label))));
            return False;
         end;
      end;
   end Retire_GPIO_Sink;

   --  procmgr's receipt for a HID start or release (delivered via inverted pull).
   procedure HID_Start_Receipt
     (Token : Unsigned_64; Label : Unsigned_32; Word0, Word1 : Unsigned_64;
      Sink : H.Endpoint)
   is
      package CST renames CuBit.Child_Starts;
      procedure Drop_Sink is
         Ignore : IPC.Close_Result;
         pragma Unreferenced (Ignore);
      begin
         if H.Valid (Sink) then
            Ignore := IPC.Close (Sink);
         end if;
      end Drop_Sink;
   begin
      if Token > HID_Release_Token_Base
        and then Token - HID_Release_Token_Base <= Unsigned_64 (HID_Offer_Store.Length (HID_Offers))
      then
         Drop_Sink;
         declare
            K : constant Positive := Positive (Token - HID_Release_Token_Base);
            Item : HID_Offer := HID_Offer_Store.Element_At (HID_Offers, K);
            Answer : constant CST.Release_Receipt := CST.Decode_Release_Receipt (Label, Word0);
            Who : constant String := "devmgr: hid offer " & Canonical_Path_Text (Item.Offer.Device_Path) &
                                     " (request" & Unsigned_64'Image (Item.Request) & ")";
            use type CST.Release_Kind;
         begin
            if Item.State /= Offer_Releasing then
               return;   --  ours, but stale
            end if;
            HID_Start_Outstanding := False;
            if Answer.Kind = CST.Released and then Item.Admitted then
               Item.State := Offer_Started;
               Warnings.Inform (Who & ": hid driver pid " & Hex (To_Word (Item.Driver)) &
                                " released by procmgr; it runs with its GPIO input live");
            else
               declare
                  Was_Admitted : constant Boolean := Item.Admitted;
               begin
                  if Was_Admitted then
                     declare
                        Retired : constant Boolean := Retire_GPIO_Sink (Item, Item.Driver, Who);
                        pragma Unreferenced (Retired);
                     begin
                        null;
                     end;
                     Item.Admitted := False;
                  end if;
                  Item.State := Offer_Refused;
                  Item.Waiting := False;
                  Warnings.Warn (Who & ": hid driver pid " & Hex (To_Word (Item.Driver)) &
                                 (if Was_Admitted then " not released: " & CST.Image (Answer)
                                  else " withdrawn (" & CST.Image (Answer) & ")"));
               end;
            end if;
            HID_Offer_Store.Set_At (HID_Offers, K, Item);
            return;
         end;
      end if;
      if Token <= HID_Start_Token_Base
        or else Token - HID_Start_Token_Base > Unsigned_64 (HID_Offer_Store.Length (HID_Offers))
      then
         Drop_Sink;
         return;
      end if;
      declare
         K : constant Positive := Positive (Token - HID_Start_Token_Base);
         Item : HID_Offer := HID_Offer_Store.Element_At (HID_Offers, K);
         Answer : constant CST.Receipt := CST.Decode_Receipt (Label, Word0, Word1, Sink);
         Who : constant String := "devmgr: hid offer " & Canonical_Path_Text (Item.Offer.Device_Path) &
                                  " (request" & Unsigned_64'Image (Item.Request) & ")";
         B : DI.Binding;
         use type CST.Receipt_Kind;
      begin
         if Item.State /= Offer_Starting or else Item.Token /= Token then
            if H.Valid (Answer.Sink) then
               declare
                  Ignore : constant IPC.Close_Result := IPC.Close (Answer.Sink);
                  pragma Unreferenced (Ignore);
               begin
                  null;
               end;
            end if;
            return;   --  ours, but stale: nothing waits for it
         end if;
         Devmgr_Bindings.Bind_ACPI (HID_Offer_Payload.Compatible_ID, B);
         declare
            Name : constant String :=
              (if B.Kind = DI.Bound then Devmgr_Bindings.Name_Of (B.Driver) else "the HID driver");
            Sent : Boolean := False;
         begin
            if Answer.Kind = CST.Started then
               Item.Driver := Answer.Child;
               Devmgr_Children.Remember (Answer.Child, Name);
               Sources.Started (Answer.Child, "", Name);
               Warnings.Inform (Who & ": " & Name & " " & CST.Image (Answer) &
                                " (Start_Child, held), supervised by devmgr");
               --  The sink first, then the release; the receipt's sink is
               --  devmgr's to close once the GPIO driver holds its copy.
               Item.Admitted := Admit_GPIO_Sink (Item, Answer.Sink, Who);
               if H.Valid (Answer.Sink) then
                  declare
                     Ignore : constant IPC.Close_Result := IPC.Close (Answer.Sink);
                     pragma Unreferenced (Ignore);
                  begin
                     null;
                  end;
               end if;
               if H.Valid (Procmgr_Endpoint) and then Pending_HID_Kind = 0 then
                  Pending_HID_Kind := CuBit.Child_Specs.Action_Release;
                  Pending_HID_Word1 := To_Word (Answer.Child);
                  Pending_HID_Word2 := CuBit.Child_Specs.Release_Decision'Enum_Rep
                    (if Item.Admitted then CuBit.Child_Specs.Run else CuBit.Child_Specs.Withdraw);
                  Pending_HID_Token := HID_Release_Token_Base + Unsigned_64 (K);
                  Pending_HID_Taken := False;
                  Ring_Procmgr_Actions;
                  Sent := True;
               end if;
               if Sent then
                  Item.State := Offer_Releasing;
                  --  Once released it may report before the release's
                  --  receipt reaches devmgr (HID_Report matches it).
                  Item.Waiting := Item.Admitted;
               else
                  if Item.Admitted then
                     declare
                        Retired : constant Boolean := Retire_GPIO_Sink (Item, Answer.Child, Who);
                        pragma Unreferenced (Retired);
                     begin
                        null;
                     end;
                     Item.Admitted := False;
                  end if;
                  HID_Start_Outstanding := False;
                  Item.State := Offer_Refused;
                  Warnings.Warn (Who & ": " & Name & " held, but its release could not be sent to procmgr");
               end if;
            else
               HID_Start_Outstanding := False;
               Item.State := Offer_Refused;
               Warnings.Warn (Who & ": " & Name & " not started: Start_Child " & CST.Image (Answer));
            end if;
         end;
         HID_Early_Reporter := No_Process;
         HID_Offer_Store.Set_At (HID_Offers, K, Item);
      end;
   end HID_Start_Receipt;

   --  A started HID driver's OP_READY or OP_NOT_PRESENT.
   function HID_Report (From : Process_ID; Msg : Message) return Boolean is
      Ignore : Unsigned_64;
   begin
      for K in 1 .. HID_Offer_Store.Length (HID_Offers) loop
         declare
            Item : HID_Offer := HID_Offer_Store.Element_At (HID_Offers, K);
         begin
            if Item.Waiting and then Item.Driver = From
              and then Msg.tag.label in OP_READY | OP_NOT_PRESENT
            then
               Item.Waiting := False;
               HID_Offer_Store.Set_At (HID_Offers, K, Item);
               Warnings.Inform ("devmgr: hid driver " &
                                (if Msg.tag.label = OP_READY then "ready for " else "declined ") &
                                Canonical_Path_Text (Item.Offer.Device_Path));
               Ignore := reply (From, NULL_MESSAGE);
               return True;
            end if;
         end;
      end loop;
      --  Perhaps the HID driver whose receipt has not arrived yet: one at a
      --  time, as there is one outstanding start.
      if HID_Start_Outstanding and then HID_Early_Reporter = No_Process
        and then From /= No_Process and then Msg.tag.label in OP_READY | OP_NOT_PRESENT
      then
         HID_Early_Reporter := From;
         Ignore := reply (From, NULL_MESSAGE);
         return True;
      end if;
      return False;
   end HID_Report;

   --  The deferred launch of each queued HID offer, from the service loop:
   --  the GPIO controller's driver registers first (its pins parked), then
   --  the I2C controller's driver; then the HID driver would launch with
   --  the I2C-target badge on the controller driver's endpoint and the
   --  GPIO-input badge on the GPIO driver's. Each step is logged once.
   procedure Launch_Pending_HID is
      package HP renames HID_Offer_Payload;
      use type HO.Launch_Step;
      use type HO.Driver_Report;
   begin
      for K in 1 .. HID_Offer_Store.Length (HID_Offers) loop
         declare
            Item : HID_Offer := HID_Offer_Store.Element_At (HID_Offers, K);
            Step : HO.Launch_Step;
            Who : constant String := "devmgr: hid offer " & Canonical_Path_Text (Item.Offer.Device_Path) &
                                     " (request" & Unsigned_64'Image (Item.Request) & ")";
         begin
            if Item.State = Offer_Waiting then
               Step := HO.Next_Step (GPIO_Driver_Report (Item.GPIO), Controller_Driver_Report (Item.Controller));
               --  One Start_Child at a time (its spec travels in one lent
               --  buffer): a second offer waits for the first's receipt.
               if Step = HO.Launch_HID and then HID_Start_Outstanding then
                  null;
               elsif Step /= Item.Step or else Step in HO.Launch_HID | HO.Abandon then
                  case Step is
                     when HO.Await_GPIO_Driver =>
                        null;   --  the initial step
                     when HO.Await_Controller_Driver =>
                        Warnings.Inform (Who & ": the GPIO driver for " &
                                         Canonical_Path_Text (Item.Offer.GPIO_Path) &
                                         " registered; waiting for the I2C controller's driver at " &
                                         Device_Text (inventory (Item.Controller)));
                     when HO.Abandon =>
                        Item.State := Offer_Abandoned;
                        Warnings.Warn (Who & ": the " &
                                       (if GPIO_Driver_Report (Item.GPIO) = HO.Declined then "GPIO"
                                        else "I2C controller") &
                                       " driver declined or was not launched; nothing launched for it");
                     when HO.Launch_HID =>
                        declare
                           B : DI.Binding;
                        begin
                           Devmgr_Bindings.Bind_ACPI (HP.Compatible_ID, B);
                           Warnings.Inform
                             (Who & ": the GPIO driver and the I2C controller's driver (" &
                              Devmgr_Bindings.Name_Of (deviceBindings (Item.Controller).Driver) &
                              " at " & Device_Text (inventory (Item.Controller)) & ") registered;" &
                              " i2c-target badge " & Hex (Item.I2C_Badge) &
                              " gpio-input badge " & Hex (Item.GPIO_Badge) &
                              " descriptor register " & Hex (Unsigned_64 (Item.Offer.Descriptor_Register)) &
                              (case B.Kind is
                                 when DI.Unbound => "; no driver declares ACPI_ID PNP0C50: nothing launched",
                                 when DI.Ambiguous => "; ACPI_ID PNP0C50 is ambiguous: nothing launched",
                                 when DI.Bound => ""));
                           if B.Kind = DI.Bound then
                              Start_HID_Driver (Item, K, Devmgr_Bindings.Name_Of (B.Driver), Who);
                           else
                              Item.State := Offer_Unsupported;
                           end if;
                        end;
                  end case;
                  Item.Step := Step;
                  HID_Offer_Store.Set_At (HID_Offers, K, Item);
               end if;
            end if;
         end;
      end loop;
   end Launch_Pending_HID;


   ---------------------------------------------------------------------------
   --  acpi.svc's startup facts, pulled (CuBit.ACPI_Devices): acpi.svc is a
   --  leaf server and never calls devmgr. procmgr offers devmgr acpi.svc's
   --  endpoint badged for the Devices role; devmgr gives acpi.svc a waker
   --  on a leaf notification of its own (Subscribe) and, each turn the leaf
   --  is set, reads Setup_Status and pulls what is new into its own lent
   --  page: the GPIO controller (then Release_GPIO, before acpi.svc runs any
   --  device _INI), each host-bridge root, each HID-over-I2C offer, and,
   --  when setup is Complete, the consumer-initialization release.
   ---------------------------------------------------------------------------

   package DV renames CuBit.ACPI_Devices;
   use type DV.Status;
   use type DV.Phase;
   use type DV.GPIO_State;

   --  devmgr's view of acpi.svc's setup, as Setup_Status last answered.
   type ACPI_View is record
      Phase : DV.Phase := DV.Starting;
      GPIO : DV.GPIO_State := DV.None;
      Offers, Roots : Natural := 0;
      Generation : Unsigned_64 := 0;
   end record;

   ACPI_Endpoint   : H.Endpoint := H.No_Endpoint;
   ACPI_Leaf       : CuBit.Handles.Notifications.Waitable;
   ACPI_Subscribed : Boolean := False;
   ACPI_Check      : Boolean := False;   --  Setup_Status is due (a wake, or none read yet)
   ACPI_Seen       : ACPI_View;
   ACPI_Call_Id    : Unsigned_64 := 0;
   ACPI_Page       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   ACPI_Not_Before : Unsigned_64 := 0;   --  after a failed call: no call before this
   ACPI_GPIO_Done, ACPI_GPIO_Released, ACPI_Complete_Done : Boolean := False;
   ACPI_Next_Root, ACPI_Next_Offer : Positive := 1;
   --  One call a loop turn, each at most ACPI_Call_Ms: acpi.svc is a leaf
   --  that answers between AML steps, so a slow answer means it is busy;
   --  devmgr's loop serves others meanwhile and asks again after the backoff.
   ACPI_Call_Ms    : constant := 100;
   ACPI_Backoff_Ms : constant := 250;
   ACPI_Page_Count : constant := 4;   --  DV.Max_Bridge_Bytes
   ACPI_Max_Facts  : constant := 64;
   --  The leaf's badge: its own bit, apart from the thread root's (2 ** 0
   --  .. 2 ** 5, CuBit.Handles.Notifications).
   ACPI_Leaf_Badge : constant Unsigned_64 := 2 ** 16;
   --  The request ids devmgr's decisions are recorded under: fixed per fact
   --  (and per acpi.svc, the record's owner), so a retry after a lost answer
   --  gets the recorded decision, never a second one.
   ACPI_GPIO_Request       : constant Unsigned_64 := 1;
   ACPI_Completion_Request : constant Unsigned_64 := 2;
   ACPI_Offer_Request_Base : constant Unsigned_64 := 16#100#;

   --  acpi.svc's process (the endpoint's owner), or No_Process if it is gone.
   function ACPI_Process return Process_ID is
      D : constant IPC.Description := IPC.Describe (ACPI_Endpoint);
   begin
      return (if D.Current then From_Word (D.Object) else No_Process);
   end ACPI_Process;

   function ACPI_Message (Label : Unsigned_32; Length : Natural; Second : Unsigned_64 := 0) return Message is
   begin
      ACPI_Call_Id := ACPI_Call_Id + 1;
      return (tag => (label => Label, length => Unsigned_8 (Length), protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0,
              words => [DV.Request_Word => ACPI_Call_Id, DV.Index_Word => Second, others => 0],
              senderDomain => <>);
   end ACPI_Message;

   procedure ACPI_Failed (What : String) is
   begin
      ACPI_Not_Before := CuBit.Monotonic.Milliseconds + ACPI_Backoff_Ms;
      debugPrint ("devmgr: acpi: " & What & " not answered; asked again later" & LF);
   end ACPI_Failed;

   function Answered_OK (Request, Reply : Message) return Boolean is
     (Reply.tag.label = Request.tag.label and then Reply.words (DV.Reply_Request_Word) = Request.words (0)
      and then Reply.words (DV.Status_Word) = Unsigned_64 (DV.Status'Enum_Rep (DV.OK)));

   --  A call without a loan; OK when answered with Status OK.
   procedure ACPI_Call (Request : Message; Reply : out Message; OK : out Boolean) is
   begin
      Reply := Request;
      Reply.tag := IPC.Call (ACPI_Endpoint, Reply, CuBit.Monotonic.Milliseconds + ACPI_Call_Ms);
      OK := Answered_OK (Request, Reply);
   end ACPI_Call;

   --  A Read_* call lending devmgr's page; Length: the bytes acpi.svc wrote.
   procedure ACPI_Read (Request : Message; Length : out Natural; OK : out Boolean) is
      Reply : Message;
      Answered : Boolean;
   begin
      Length := 0;
      OK := False;
      if not CuBit.Memory_Loans.Ready (ACPI_Page) then
         CuBit.Memory_Loans.Create_Mapped (ACPI_Page_Count, ACPI_Page, Answered);
         if not Answered then
            Warnings.Warn ("devmgr: acpi: no page to read acpi.svc's facts into");
            return;
         end if;
      end if;
      CuBit.Memory_Loans.Call_Lending
        (ACPI_Endpoint, ACPI_Page, Writable => True, Request => Request, Reply => Reply, OK => Answered,
         Deadline => CuBit.Monotonic.Milliseconds + ACPI_Call_Ms);
      --  acpi.svc's copy of the loan ends with the call: revoked either way.
      CuBit.Memory_Loans.Revoke_Peers (ACPI_Page);
      if Answered and then Answered_OK (Request, Reply)
        and then Reply.words (DV.Length_Word) <= CuBit.Memory_Loans.Byte_Length (ACPI_Page)
      then
         Length := Natural (Reply.words (DV.Length_Word));
         OK := True;
      end if;
   end ACPI_Read;

   procedure Subscribe_ACPI is
      package N renames CuBit.Handles.Notifications;
      Waker : N.Waker := N.No_Waker;
      Request : Message := ACPI_Message (DV.Subscribe, DV.Request_Words);
      Sent : constant Message := Request;
      Result : IPC.Call_Result;
      Ignore : Boolean;
      use type N.ABI.Outcome;
   begin
      if not N.Valid (ACPI_Leaf) then
         if N.Create (N.Own_Process, ACPI_Leaf) /= N.ABI.Ok
           or else N.Bind_Leaf_To_Thread (ACPI_Leaf, ACPI_Leaf_Badge) /= N.ABI.Ok
         then
            Warnings.Warn ("devmgr: acpi: no notification for acpi.svc's wakes");
            ACPI_Failed ("Subscribe");
            return;
         end if;
      end if;
      if N.Mint_Waker (ACPI_Leaf, ACPI_Leaf_Badge, Grant => False, Result => Waker) /= N.ABI.Ok then
         ACPI_Failed ("Subscribe");
         return;
      end if;
      Result := IPC.Call_With (ACPI_Endpoint, Request, CuBit.Monotonic.Milliseconds + ACPI_Call_Ms,
                               [1 => IPC.Moved (Waker)], Capacity => 0);
      if not Result.Sent_Taken then
         Ignore := N.Close (Waker);
      end if;
      Request.tag := Result.Tag;
      ACPI_Subscribed := Result.Answered and then Answered_OK (Sent, Request);
      if ACPI_Subscribed then
         ACPI_Check := True;
         Warnings.Inform ("devmgr: acpi: subscribed to acpi.svc's setup state (Devices role)");
      else
         ACPI_Failed ("Subscribe");
      end if;
   end Subscribe_ACPI;

   procedure Read_Setup_Status is
      Request : constant Message := ACPI_Message (DV.Setup_Status, DV.Request_Words);
      Reply : Message;
      OK : Boolean;
   begin
      ACPI_Call (Request, Reply, OK);
      if not OK or else not DV.Valid_Phase (DV.Phase_Of (Reply.words (DV.State_Word)))
        or else not DV.Valid_GPIO (DV.GPIO_Of (Reply.words (DV.State_Word)))
      then
         ACPI_Failed ("Setup_Status");
         return;
      end if;
      declare
         State : constant Unsigned_64 := Reply.words (DV.State_Word);
      begin
         ACPI_Seen := (Phase => DV.Phase'Enum_Val (DV.Phase_Of (State)),
                       GPIO => DV.GPIO_State'Enum_Val (DV.GPIO_Of (State)),
                       Offers => DV.Offers_Of (State), Roots => DV.Roots_Of (State),
                       Generation => Reply.words (DV.Generation_Word));
         if ACPI_Seen.Offers > ACPI_Max_Facts or else ACPI_Seen.Roots > ACPI_Max_Facts then
            Warnings.Warn ("devmgr: acpi: more than" & Natural'Image (ACPI_Max_Facts) &
                           " offers or roots; the first" & Natural'Image (ACPI_Max_Facts) & " are read");
         end if;
      end;
      ACPI_Check := False;   --  read: until the next wake
   end Read_Setup_Status;

   --  The GPIO controller: read and decided once (its decision recorded
   --  under ACPI_GPIO_Request), then released while acpi.svc still waits.
   procedure Pull_GPIO is
      Length : Natural;
      OK : Boolean;
      Answer : CuBit.GPIO_Bootstrap_Exchange.Disposition;
      Reply : Message;
      Process : constant Process_ID := ACPI_Process;
      use type CuBit.GPIO_Bootstrap_Exchange.Disposition;
   begin
      if not ACPI_GPIO_Done then
         ACPI_Read (ACPI_Message (DV.Read_GPIO, DV.Request_Words), Length, OK);
         if not OK or else Length not in 1 .. GPIO_Bootstrap_Payload.Max_Payload_Bytes or else Process = No_Process
         then
            ACPI_Failed ("Read_GPIO");
            return;
         end if;
         declare
            --  SEC-025: single-read acpi.svc's write into devmgr's own loan, copied once and not read again.
            Shared : constant GPIO_Bootstrap_Payload.Byte_Array (0 .. Length - 1)
            with Import, Address => ACPI_Page.Base, Volatile;
            Bytes : constant GPIO_Bootstrap_Payload.Byte_Array (0 .. Length - 1) := Shared;
         begin
            Admit_GPIO_Pulled (Process, ACPI_GPIO_Request, Bytes, Answer);
         end;
         ACPI_GPIO_Done := True;
         ACPI_GPIO_Released := ACPI_Seen.GPIO /= DV.Described;   --  acpi.svc went on already
         if ACPI_GPIO_Released then
            Warnings.Warn ("devmgr: acpi: the GPIO controller was read after acpi.svc's wait ran out");
         end if;
      end if;
      if not ACPI_GPIO_Released then
         Admit_GPIO_Pulled (Process, ACPI_GPIO_Request, [], Answer);   --  the recorded answer
         ACPI_Call (ACPI_Message (DV.Release_GPIO, DV.Indexed_Words,
                                  Unsigned_64 (DV.GPIO_Answer'Enum_Rep
                                    (if Answer = CuBit.GPIO_Bootstrap_Exchange.Admitted then DV.Admitted
                                     else DV.Refused))),
                    Reply, OK);
         --  Not_Ready: acpi.svc's wait ran out meanwhile; nothing to release.
         if OK or else Reply.words (DV.Status_Word) = Unsigned_64 (DV.Status'Enum_Rep (DV.Not_Ready)) then
            ACPI_GPIO_Released := True;
         else
            ACPI_Failed ("Release_GPIO");
         end if;
      end if;
   end Pull_GPIO;

   procedure Pull_Root is
      Length : Natural;
      OK, Accepted, Published : Boolean;
      I : constant Positive := ACPI_Next_Root;
   begin
      ACPI_Read (ACPI_Message (DV.Read_Host_Bridge, DV.Indexed_Words, Unsigned_64 (I)), Length, OK);
      if not OK or else Length = 0 then
         ACPI_Failed ("Read_Host_Bridge" & Natural'Image (I));
         return;
      end if;
      declare
         --  SEC-025: single-read acpi.svc's write into devmgr's own loan, copied once and not read again.
         Shared : constant ACPI_Host_Bridge_Snapshot.Bytes (1 .. Length)
         with Import, Address => ACPI_Page.Base, Volatile;
         Packet : constant ACPI_Host_Bridge_Snapshot.Bytes (1 .. Length) := Shared;
      begin
         Host_Bridge.Take (Unsigned_64 (I), Packet, Accepted, Published);
         if Published then
            Host_Windows_Published;
         end if;
      end;
      ACPI_Next_Root := I + 1;
      if ACPI_Next_Root > Natural'Min (ACPI_Seen.Roots, ACPI_Max_Facts) then
         Warnings.Inform ("devmgr: acpi: host-bridge roots pulled" & Natural'Image (ACPI_Seen.Roots));
      end if;
   end Pull_Root;

   procedure Pull_Offer is
      Length : Natural;
      OK : Boolean;
      I : constant Positive := ACPI_Next_Offer;
      Process : constant Process_ID := ACPI_Process;
   begin
      ACPI_Read (ACPI_Message (DV.Read_HID_Offer, DV.Indexed_Words, Unsigned_64 (I)), Length, OK);
      if not OK or else Length not in 1 .. HID_Offer_Payload.Max_Payload_Bytes or else Process = No_Process then
         ACPI_Failed ("Read_HID_Offer" & Natural'Image (I));
         return;
      end if;
      declare
         --  SEC-025: single-read acpi.svc's write into devmgr's own loan, copied once and not read again.
         Shared : constant HID_Offer_Payload.Byte_Array (0 .. Length - 1)
         with Import, Address => ACPI_Page.Base, Volatile;
         Bytes : constant HID_Offer_Payload.Byte_Array (0 .. Length - 1) := Shared;
      begin
         Take_HID_Offer (Process, ACPI_Offer_Request_Base + Unsigned_64 (I), Bytes);
      end;
      ACPI_Next_Offer := I + 1;
   end Pull_Offer;

   --  A new acpi.svc (its endpoint offered again): everything is read afresh.
   procedure Forget_ACPI is
   begin
      ACPI_Subscribed := False;
      ACPI_Check := False;
      ACPI_Seen := (others => <>);
      ACPI_Not_Before := 0;
      ACPI_GPIO_Done := False;
      ACPI_GPIO_Released := False;
      ACPI_Complete_Done := False;
      ACPI_Next_Root := 1;
      ACPI_Next_Offer := 1;
      Host_Bridge.Reset;
   end Forget_ACPI;

   --  Whether Pump_ACPI has another step ready right now (multi-step pull
   --  must not block in Wait_For_Activity_Until between steps).
   function ACPI_Has_Work (Now : Unsigned_64) return Boolean is
     (H.Valid (ACPI_Endpoint) and then Now >= ACPI_Not_Before
      and then ACPI_Process /= No_Process
      and then (not ACPI_Subscribed
                or else ACPI_Check
                or else (ACPI_Seen.GPIO /= DV.None
                         and then not (ACPI_GPIO_Done and then ACPI_GPIO_Released))
                or else ACPI_Next_Root <= Natural'Min (ACPI_Seen.Roots, ACPI_Max_Facts)
                or else (ACPI_Seen.Phase = DV.Complete
                         and then (ACPI_Next_Offer <= Natural'Min (ACPI_Seen.Offers, ACPI_Max_Facts)
                                   or else not ACPI_Complete_Done))));

   --  Deadline when a Pump_ACPI backoff expires (Wait_Forever when none).
   function ACPI_Next_Wake return Unsigned_64 is
     (if H.Valid (ACPI_Endpoint) and then ACPI_Not_Before /= 0 and then ACPI_Process /= No_Process
      then ACPI_Not_Before
      else Unsigned_64'Last);

   --  One step a loop turn: at most one call to acpi.svc.
   procedure Pump_ACPI is
      package N renames CuBit.Handles.Notifications;
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if not H.Valid (ACPI_Endpoint) then
         return;
      end if;
      if ACPI_Process = No_Process then
         Forget_ACPI;
         return;
      end if;
      if Now < ACPI_Not_Before then
         return;
      end if;
      ACPI_Not_Before := 0;
      if not ACPI_Subscribed then
         Subscribe_ACPI;
         return;
      end if;
      if N.Valid (ACPI_Leaf) then
         declare
            Pending : constant Unsigned_64 := N.Wait (ACPI_Leaf, N.Now);
         begin
            if Pending < Notification_ABI.Status_First and then (Pending and ACPI_Leaf_Badge) /= 0 then
               ACPI_Check := True;
            end if;
         end;
      end if;
      if ACPI_Check then
         Read_Setup_Status;
      elsif ACPI_Seen.GPIO /= DV.None and then not (ACPI_GPIO_Done and then ACPI_GPIO_Released) then
         Pull_GPIO;
      elsif ACPI_Next_Root <= Natural'Min (ACPI_Seen.Roots, ACPI_Max_Facts) then
         Pull_Root;
      elsif ACPI_Seen.Phase = DV.Complete and then ACPI_Next_Offer <= Natural'Min (ACPI_Seen.Offers, ACPI_Max_Facts)
      then
         Pull_Offer;
      elsif ACPI_Seen.Phase = DV.Complete and then not ACPI_Complete_Done and then ACPI_Process /= No_Process then
         Warnings.Inform ("devmgr: acpi: HID offers pulled" & Natural'Image (ACPI_Next_Offer - 1));
         Note_Consumer_Initialization
           (ACPI_Process, ACPI_Completion_Request, To_Word (ACPI_Process),
            CuBit.Consumer_Initialization_Exchange.Phase_Status'Enum_Rep
              (CuBit.Consumer_Initialization_Exchange.Completed));
         ACPI_Complete_Done := True;
      end if;
   end Pump_ACPI;


   --  Shared Intel GPU driver bring-up for both cold boot (Use_ELF = False) and
   --  live hot-swap (Use_ELF = True, spawning verified signed ELF from CAP_MEMORY).
   procedure Launch_Intel_Driver
     (Use_ELF  : Boolean;
      ELF_Addr : System.Address;
      ELF_Size : Unsigned_64;
      Hot_Swap : Boolean;
      Launched : out Boolean)
   is
      package H   renames CuBit.Handles;
      package HC  renames CuBit.Handles.Control;
      package IPC renames CuBit.Handles.IPC;
      --  GMADR, the graphics aperture (64-bit BAR at 18h/1Ch): logged
      --  with GTTMMADR, as above-4-GiB placements differ by machine.
      PCI_BAR2_Low  : constant Unsigned_8 := 16#18#;
      PCI_BAR2_High : constant Unsigned_8 := 16#1C#;
      Low : constant Unsigned_32 := pciReadConfig32
        (intelDev.bus, intelDev.slot, intelDev.func, 16#10#);
      High : constant Unsigned_32 := pciReadConfig32
        (intelDev.bus, intelDev.slot, intelDev.func, 16#14#);
      Command : constant Unsigned_16 := pciReadConfig16
        (intelDev.bus, intelDev.slot, intelDev.func, PCI_COMMAND);
      Plan : constant Intel_GPU_Resources.Mapping_Plan :=
        Intel_GPU_Resources.Plan_ADLN_Registers
          (Intel_GPU_Probe.Alder_Lake_N, Command, Low, High, 0, 16#20_0000#);
      Child : DL.Child := DL.No_Child;
      Child_PID : Process_ID;
      Request : Message := NULL_MESSAGE;
      Submitted : Boolean := False;
      use type Intel_GPU_Resources.Admission_Status;
      use type Intel_GPU_PCI_Power.Power_Status;
      Config : Intel_GPU_PCI_Power.Configuration;
      Power : Intel_GPU_PCI_Power.Power_Status;
      IRQ_State : Intel_GPU_PCI_Interrupts.Snapshot;
   begin
      Launched := False;
      if not intelDev.found then
         return;
      end if;
      for Byte in Config'Range loop
         Config (Byte) := pciReadConfig8
           (intelDev.bus, intelDev.slot, intelDev.func, Unsigned_8 (Byte));
      end loop;
      Power := Intel_GPU_PCI_Power.Decode (Config);
      IRQ_State := Intel_GPU_PCI_Interrupts.Decode (Config);
      Warnings.Inform ("devmgr: intel-gpu pci irq-snapshot valid=" &
        Boolean'Image (IRQ_State.Valid) & " intx-disabled=" &
        Boolean'Image (IRQ_State.INTx_Disabled));
      Warnings.Inform ("devmgr: intel-gpu pci msi present/enabled=" &
        Boolean'Image (IRQ_State.MSI_Present) & "/" &
        Boolean'Image (IRQ_State.MSI_Enabled) & " MSI-X present/enabled/masked=" &
        Boolean'Image (IRQ_State.MSIX_Present) & "/" &
        Boolean'Image (IRQ_State.MSIX_Enabled) & "/" &
        Boolean'Image (IRQ_State.MSIX_Masked));
      Warnings.Inform ("devmgr: intel-gpu pci power=" & Intel_GPU_PCI_Power.Name (Power) &
        " registers=" & Intel_GPU_Resources.Name (Plan.Status) &
        " bar0=" & Hex (Shift_Left (Unsigned_64 (High), 32) or Unsigned_64 (Low)) &
        " bar2=" & Hex (Shift_Left (Unsigned_64 (pciReadConfig32
           (intelDev.bus, intelDev.slot, intelDev.func, PCI_BAR2_High)), 32) or
           Unsigned_64 (pciReadConfig32
           (intelDev.bus, intelDev.slot, intelDev.func, PCI_BAR2_Low))) &
        " command=" & Hex (Unsigned_64 (Command)));
      if Plan.Status /= Intel_GPU_Resources.Admitted or else
        Power /= Intel_GPU_PCI_Power.D0
      then
         Warnings.Warn ("devmgr: Intel GPU " & Hex (Unsigned_64 (pciReadConfig32
           (intelDev.bus, intelDev.slot, intelDev.func, 0))) & " not launched: registers " &
           Intel_GPU_Resources.Name (Plan.Status) & ", power " &
           Intel_GPU_PCI_Power.Name (Power));
         return;
      end if;

      if Use_ELF then
         Child := DL.Spawn ("intel-gpu.drv", ELF_Addr, ELF_Size);
         if Child /= DL.No_Child then
            declare
               Driver : constant CCL.Device_Index.Driver_Count :=
                 Devmgr_Bindings.Driver_Named ("intel-gpu.drv");
               Own    : constant CCL.Device_Sections.Match_Table := DL.Devices_Of (Child);
            begin
               if (if Driver = 0 then Own.Count > 0
                   else not Devmgr_Bindings.Agrees (Driver, Own))
               then
                  Warnings.Warn ("devmgr: hot-swap intel-gpu.drv .cubit.devices mismatch; refused");
                  DL.Abandon (Child);
                  return;
               end if;
            end;
            Sources.Started (DL.PID (Child), "", "intel-gpu.drv");
         end if;
      else
         Child := spawnFromBootStorage ("intel-gpu.drv");
      end if;

      if Child = DL.No_Child then
         Warnings.Warn ("devmgr: intel-gpu.drv not spawned; software rendering");
         return;
      end if;

      Intel_Child := Child;
      Child_PID := DL.PID (Intel_Child);
      Intel_Inspection_PID := Child_PID;
      --  PWR-003: it scans out the visible screen, from buffers
      --  that end with it (and under the IOMMU its mappings go
      --  too), so a power-off keeps it to the firmware's last step:
      --  the screen holds its last frame until S5. A reboot or a
      --  halt stops it (it then touches no display register).
      DL.Set_Power_Tail (Intel_Child);
      Intel_Control := DL.Control (Intel_Child);
      Intel_Mailbox := DL.Mailbox (Intel_Child);
      --  devmgr's own endpoint to it, badged as the broker: the
      --  driver recognizes configuration and admission by it.
      Intel_Broker := HC.Derive
        (H.Badged (Intel_Mailbox, H.Read_Write, Intel_GPU_Boot.Broker_Tag));
      --  Its firmware may be on USB storage (the live images' @cd:0); on
      --  installed SSD boots @system is already mounted, so skip the USB wait.
      if not Installed_System_Storage_Ready then
         Await_XHCI_Bring_Ups;
      end if;
      Grant_Intel_Firmware (Intel_Child);
      --  The display executor registers as the GPU service so
      --  display.svc's (request-service gpu) reaches it, unless
      --  virtio-gpu already is. Never two GPU services. procmgr
      --  asks devmgr for the role's provider (Service_Exchange):
      --  intel-gpu's untagged endpoint, as virtio-gpu's.
      if virtioGpuPID /= No_Process then
         DL.Withhold (Intel_Child, "registration");
      else
         DL.Provide (Unsigned_32 (DRIVER_GPU), Intel_Mailbox);
      end if;
      --  Its endpoint to devmgr ("device-manager", read by
      --  Intel_GPU_Supervisor), badged so its runtime requests
      --  are recognized, and its register window (read only).
      DL.Give (Intel_Child, "device-manager",
        H.Badged (Root.Self_Grantable, H.Read_Write, Intel_Ready_Tag));
      Give_Registers (Intel_Child, "intel-gpu.drv", Plan.Physical_Base, Plan.Bytes,
                      H.Read_Only, Name => "registers");
      --  Its diagnostic lines, once procmgr offers logstore.
      Give_Logstore (Intel_Child, Intel_Log_Issuance);
      --  Optional boot diagnostic, created suspended on cold boot only.
      if not Hot_Swap then
         GPU_Viewer_Child := spawnFromBootStorage ("gpu-viewer.app");
         if GPU_Viewer_Child /= DL.No_Child then
            GPU_Viewer_PID := DL.PID (GPU_Viewer_Child);
            DL.Give (GPU_Viewer_Child, "gpu-probe",
              H.Badged (Intel_Mailbox, H.Read_Write, GP.Viewer_Tag));
            DL.Give (GPU_Viewer_Child, "device-manager",
              H.Badged (Root.Self_Grantable, H.Read_Write, GP.Viewer_Tag));
            GPU_Viewer_Ready := DL.Install (GPU_Viewer_Child);
            if not GPU_Viewer_Ready then
               DL.Abandon (GPU_Viewer_Child);
            end if;
         end if;
      end if;
      Request.tag := (label => Intel_GPU_Boot.Configure_Label, length => 4,
                      protocol => 0, ipc => <>, reserved => 0);
      Request.words (0) := Unsigned_64 (Low) or Shift_Left (Unsigned_64 (High), 32);
      Request.words (1) := Unsigned_64 (pciReadConfig32
        (intelDev.bus, intelDev.slot, intelDev.func, 0)) or
        Shift_Left (Unsigned_64 (pciReadConfig8
          (intelDev.bus, intelDev.slot, intelDev.func, 8)), 32) or
        Shift_Left (Unsigned_64'(3), 40);
      Request.words (2) := Unsigned_64 (Command) or 16#10000#;
      Request.words (3) := Intel_GPU_Boot.Protocol_Version or
        Shift_Left (Unsigned_64 (Intel_GPU_PCI_Interrupts.Pack (IRQ_State)), 32) or
        Shift_Left (Unsigned_64 (pciReadConfig16
          (intelDev.bus, intelDev.slot, intelDev.func, 16#50#)), 16);
      Intel_Claim_Base := Plan.Physical_Base;
      Intel_Claim_Identity := Unsigned_32 (Request.words (1) and 16#FFFF_FFFF#);
      --  One MSI vector for the whole device, GT and display alike
      --  (docs/msi-interrupts.md): address and data programmed
      --  now, while configuration writes are still allowed, with
      --  MSI Enable left clear. Enabling it is the next step
      --  (DISP-000-irq / GPU-001 step 6), once intel-gpu has its
      --  interrupt sources masked and a handler ready.
      Setup_Message_Interrupts
        (intelDev, Intel_Child, "intel-gpu.drv", intelInterrupts,
         Enable_MSI => False);
      Intel_Config_Frozen := True;
      if DL.Start (Intel_Child) then
         Submitted := IPC."=" (IPC.Send_One_Way (Intel_Broker, Request, Timeout => 5_000), IPC.Taken);
      else
         Submitted := False;
         DL.Abandon (Intel_Child);
         Intel_Child := DL.No_Child;
         Intel_Inspection_PID := No_Process;
      end if;
      if not Hot_Swap and then GPU_Viewer_Ready and then not Submitted then
         DL.Abandon (GPU_Viewer_Child);
         GPU_Viewer_Ready := False;
      end if;
      if Submitted then
         Launched := True;
         Warnings.Inform ("devmgr: intel-gpu.drv launched pid=" &
           Decimal (Natural (To_Word (Intel_Inspection_PID) and 16#FFFF_FFFF#)) &
           (if Use_ELF then " (live hot-swap)" else " (firmware display retained)"));
      elsif Intel_Inspection_PID = No_Process then
         Warnings.Warn ("devmgr: intel-gpu.drv not started; software rendering");
      else
         Warnings.Warn ("devmgr: intel-gpu.drv bootstrap submission failed");
      end if;
   end Launch_Intel_Driver;

   --  Shared Radeon GPU driver bring-up for both cold boot (Use_ELF = False) and
   --  live hot-swap (Use_ELF = True, spawning verified signed ELF from CAP_MEMORY).
   procedure Launch_Radeon_Driver
     (Use_ELF  : Boolean;
      ELF_Addr : System.Address;
      ELF_Size : Unsigned_64;
      Launched : out Boolean)
   is
      package H   renames CuBit.Handles;
      package HC  renames CuBit.Handles.Control;
      package IPC renames CuBit.Handles.IPC;
      package RB  renames Radeon_GPU_Boot;
      BAR0_Lo : constant Unsigned_32 :=
        pciReadConfig32 (radeonDev.bus, radeonDev.slot, radeonDev.func, 16#10#);
      BAR0_Hi : constant Unsigned_32 :=
        pciReadConfig32 (radeonDev.bus, radeonDev.slot, radeonDev.func, 16#14#);
      BAR2_Lo : constant Unsigned_32 :=
        pciReadConfig32 (radeonDev.bus, radeonDev.slot, radeonDev.func, 16#18#);
      BAR2_Hi : constant Unsigned_32 :=
        pciReadConfig32 (radeonDev.bus, radeonDev.slot, radeonDev.func, 16#1C#);
      BAR5_Lo : constant Unsigned_32 :=
        pciReadConfig32 (radeonDev.bus, radeonDev.slot, radeonDev.func, 16#24#);
      BAR0_Base : constant Unsigned_64 :=
        Unsigned_64 (BAR0_Lo and 16#FFFF_FFF0#) or Shift_Left (Unsigned_64 (BAR0_Hi), 32);
      BAR2_Base : constant Unsigned_64 :=
        Unsigned_64 (BAR2_Lo and 16#FFFF_FFF0#) or Shift_Left (Unsigned_64 (BAR2_Hi), 32);
      BAR5_Base : constant Unsigned_64 := Unsigned_64 (BAR5_Lo and 16#FFFF_FFF0#);
      Dev_ID    : constant Unsigned_16 :=
        pciReadConfig16 (radeonDev.bus, radeonDev.slot, radeonDev.func, PCI_DEVICE_ID);
      Rev_ID    : constant Unsigned_8 :=
        pciReadConfig8 (radeonDev.bus, radeonDev.slot, radeonDev.func, PCI_REVISION_ID);
      Command   : constant Unsigned_16 :=
        pciReadConfig16 (radeonDev.bus, radeonDev.slot, radeonDev.func, PCI_COMMAND);
      Child        : DL.Child := DL.No_Child;
      IH_DMA_Phys  : Unsigned_64 := 0;
      Request      : Message := NULL_MESSAGE;
      Cfg_Words    : RB.Config_Words;
      Submitted    : Boolean := False;
   begin
      Launched := False;
      if not radeonDev.found then
         return;
      end if;
      Warnings.Inform ("devmgr: radeon-gpu " & Location_Text (radeonDev) &
        " dev=1002:" & Hex (Unsigned_64 (Dev_ID)) & " rev=" & Hex (Unsigned_64 (Rev_ID)) &
        " cmd=" & Hex (Unsigned_64 (Command)) &
        " bar0=" & Hex (BAR0_Base) & " bar2=" & Hex (BAR2_Base) & " bar5=" & Hex (BAR5_Base));
      if BAR0_Base = 0 or else BAR5_Base = 0 then
         Warnings.Warn ("devmgr: Radeon GPU BAR0/BAR5 unassigned; not launched");
         return;
      end if;

      if Use_ELF then
         Child := DL.Spawn ("radeon-gpu.drv", ELF_Addr, ELF_Size);
         if Child /= DL.No_Child then
            declare
               Driver : constant CCL.Device_Index.Driver_Count :=
                 Devmgr_Bindings.Driver_Named ("radeon-gpu.drv");
               Own    : constant CCL.Device_Sections.Match_Table := DL.Devices_Of (Child);
            begin
               if (if Driver = 0 then Own.Count > 0
                   else not Devmgr_Bindings.Agrees (Driver, Own))
               then
                  Warnings.Warn ("devmgr: hot-swap radeon-gpu.drv .cubit.devices mismatch; refused");
                  DL.Abandon (Child);
                  return;
               end if;
            end;
            Sources.Started (DL.PID (Child), "", "radeon-gpu.drv");
         end if;
      else
         Child := spawnFromBootStorage ("radeon-gpu.drv");
      end if;

      if Child = DL.No_Child then
         Warnings.Warn ("devmgr: radeon-gpu.drv not spawned; UEFI GOP retained");
         return;
      end if;

      Radeon_Child   := Child;
      Radeon_PID     := DL.PID (Radeon_Child);
      DL.Set_Power_Tail (Radeon_Child);
      Radeon_Control := DL.Control (Radeon_Child);
      Radeon_Mailbox := DL.Mailbox (Radeon_Child);
      Radeon_Broker  := HC.Derive
        (H.Badged (Radeon_Mailbox, H.Read_Write, RB.Broker_Tag));
      if not Installed_System_Storage_Ready then
         Await_XHCI_Bring_Ups;
      end if;
      Grant_Radeon_Firmware (Radeon_Child);
      if virtioGpuPID /= No_Process or else Intel_Inspection_PID /= No_Process then
         DL.Withhold (Radeon_Child, "registration");
      else
         DL.Provide (Unsigned_32 (DRIVER_GPU), Radeon_Mailbox);
      end if;
      DL.Give (Radeon_Child, "device-manager",
        H.Badged (Root.Self_Grantable, H.Read_Write, RB.Ready_Tag));
      Give_Registers (Radeon_Child, "radeon-gpu.drv", BAR0_Base, RB.VRAM_Aperture_Bytes,
                      H.Read_Write, Name => "vram");
      if BAR2_Base /= 0 then
         Give_Registers (Radeon_Child, "radeon-gpu.drv", BAR2_Base, RB.Doorbell_BAR_Bytes,
                         H.Read_Write, Name => "doorbell");
      end if;
      Give_Registers (Radeon_Child, "radeon-gpu.drv", BAR5_Base, RB.MMIO_BAR_Bytes,
                      H.Read_Write, Name => "mmio");
      Give_Logstore (Radeon_Child, Radeon_Log_Issuance);
      --  Allocate 64 KiB retained DMA for the IH 5.2.1 interrupt ring.
      IH_DMA_Phys := HC.Allocate_DMA
        (Radeon_PID, Radeon_Control, RB.IH_DMA_Order,
         RB.IH_DMA_Virtual, DMA_Mode_Retained, RB.IH_DMA_Ceiling);
      if IH_DMA_Phys = reterr then
         IH_DMA_Phys := 0;
         Warnings.Warn ("devmgr: radeon-gpu.drv IH DMA allocation failed; poll fallback");
      end if;
      --  Prepare MSI vector (Enable_MSI => False until driver arms IH ring).
      Setup_Message_Interrupts
        (radeonDev, Radeon_Child, "radeon-gpu.drv", radeonInterrupts,
         Enable_MSI => False);
      Cfg_Words := RB.Encode_Config
        (BAR0_Base, BAR2_Base, BAR5_Base, IH_DMA_Phys, Dev_ID, Rev_ID);
      Request.tag := (label => RB.Configure_Label, length => 4,
                      protocol => 0, ipc => <>, reserved => 0);
      Request.words := [Cfg_Words (0), Cfg_Words (1), Cfg_Words (2), Cfg_Words (3)];
      if DL.Start (Radeon_Child) then
         Submitted := IPC."="
           (IPC.Send_One_Way (Radeon_Broker, Request, Timeout => 5_000), IPC.Taken);
      else
         Submitted := False;
         DL.Abandon (Radeon_Child);
         Radeon_Child := DL.No_Child;
         Radeon_PID := No_Process;
      end if;
      if Submitted then
         Launched := True;
         Warnings.Inform ("devmgr: radeon-gpu.drv launched pid=" &
           Decimal (Natural (To_Word (Radeon_PID) and 16#FFFF_FFFF#)) &
           " (ih_dma=" & Hex (IH_DMA_Phys) &
           (if Use_ELF then ", live hot-swap)" else ")"));
      else
         Warnings.Warn ("devmgr: radeon-gpu.drv launch/bootstrap failed; UEFI GOP retained");
      end if;
   end Launch_Radeon_Driver;

   ---------------------------------------------------------------------------
   -- Main entry point
   ---------------------------------------------------------------------------

   ---------------------------------------------------------------------------
   --  Init_Devmgr: root startup & Stage 1 driver / procmgr bring-up
   ---------------------------------------------------------------------------
   procedure Init_Devmgr (OK : out Boolean) is
      initrdSize   : Unsigned_64;
      initrdPages  : Unsigned_64;
      --  The boot-image pages wholly inside the writable seed (live-rw.ext2)
      --  once the RAM block driver holds its copy: [Seed_First, Seed_Limit).
      --  No one maps them again; their memory goes back to the kernel.
      Seed_First, Seed_Limit : Unsigned_64 := 0;
      ret          : Unsigned_64;
   begin
      OK := False;
      --  ABI-002: this process's debug text goes into its logstore ring, never
      --  the kernel console. It starts before logstore: the lines wait in the
      --  route's queue until logstore is known (Warnings binds it), and the
      --  registrar channel, opened first, names this process to logstore.
      CuBit.Console_Route.Route_Awaiting;
   Sources.Started (Own_Process, "com.cubit.devmgr", "devmgr.svc");
   debugPrint ("devmgr: starting" & LF);
   --  The handles the kernel placed before devmgr ran (its launch
   --  configuration); without them devmgr can do nothing.
   Devmgr_Authority.Initialize;
   if not Devmgr_Authority.Valid then
      debugPrint ("devmgr: launch configuration carries no handles, halting" & LF);
      ret := syscall (SYSCALL_EXIT);
      return;
   end if;
   Root := Devmgr_Authority.Roots;
   HC.Use_Self_Process (Root.Self_Process);
   CuBit.Handles.IPC.Use_Own_Endpoint (Root.Self_Recv);
   declare
      Report : Ledgers.Capacity_Report;
   begin
      Ledgers.Initialize (Port_Claims, Report);
      if Report.Status /= Ledgers.Port_Store.Grown then
         Warn_Capacity ("port claims", Report);
      end if;
   end;
   debugPrint ("devmgr: roots:" & Natural'Image (Root.Count) & " device," &
               Natural'Image (Root.Firmware_Count) & " firmware (" &
               Natural'Image (Devmgr_Authority.ACPI_Window_Count) & " ACPI windows," &
               Natural'Image (Devmgr_Authority.Data_Root_Count) & " firmware-data)" & LF);
   for K in 1 .. Devmgr_Authority.ACPI_Window_Count loop
      declare
         W : constant Devmgr_Authority.ACPI_Window := Devmgr_Authority.ACPI_Window_At (K);
      begin
         --  From here on no device-memory range touching it is covered.
         if Devmgr_Authority.Covered (W.First, W.Bytes) then
            Warnings.Warn ("devmgr: ACPI memory window " & Hex (W.First) &
                           " still open to device memory");
         else
            debugPrint ("devmgr: ACPI memory window " & Hex (W.First) & " +" & Hex (W.Bytes) &
                        " claimed, closed to device memory" & LF);
         end if;
      end;
   end loop;
   if Devmgr_Authority.ACPI_Windows_Refused > 0 then
      Warnings.Warn ("devmgr: firmware-memory roots not claimed for ACPI:" &
                     Natural'Image (Devmgr_Authority.ACPI_Windows_Refused));
   end if;
   DL.Configure (Root.Process_Root, Root.Notifications);
   declare
      Accepted : Boolean;
   begin
      Intel_Allocation_Growth.Configure
        (Intel_Allocations, Intel_Metadata_Quota, Intel_Record_Quota, Accepted);
      if not Accepted then
         debugPrint ("devmgr: Intel allocation metadata policy rejected" & LF);
      end if;
   end;

   --  The boot image the kernel mapped at INITRD_BASE, from the kernel's
   --  launch configuration for devmgr; the CPU count from the system facts.
   declare
      Configuration : LC.Device_Manager_Configuration;
      Configured : Boolean;
   begin
      CuBit.Launch_Configurations.Get (Configuration, Configured);
      initrdSize := (if Configured then Configuration.Boot_Image else 0);
      bootFramebuffer := (if Configured then Configuration.Framebuffer else (0, 0));
   end;
   numCPUs    := CuBit.System_Facts.Processor_Count;

   if initrdSize = 0 then
      debugPrint ("devmgr: no initrd found, halting" & LF);
      ret := syscall (SYSCALL_EXIT);
      return;
   end if;

   --  Parse CPIO archive from initrd
   Cpio.init (cpioArchive,
              To_Address (Integer_Address (INITRD_BASE)),
              initrdSize,
              cpioOk);

   if not cpioOk then
      debugPrint ("devmgr: failed to parse CPIO initrd" & LF);
      ret := syscall (SYSCALL_EXIT);
      return;
   end if;

   debugPrint ("devmgr: CPIO initrd parsed" & LF);

   --  Bootstrap endpoint authority is established before any child runs.
   declare
      Ignore : constant Unsigned_64 := registerDriver (DRIVER_DEVMGR, Root.Registration);
      pragma Unreferenced (Ignore);
   begin
      null;
   end;
   -- A second role on the same devmgr process, not another program.
   ret := registerDriver (ACPI_PCI_Window_Exchange.Service_Role, Root.Registration);
   myPID := Registered_Driver (DRIVER_DEVMGR);
   --  Its children's (service "device-manager" ...) requests resolve to
   --  devmgr's own endpoint (a copy with the rights they asked for).
   DL.Provide (Unsigned_32 (DRIVER_DEVMGR), Root.Self_Grantable);
   DL.Provide (Unsigned_32 (ACPI_PCI_Window_Exchange.Service_Role), Root.Self_Grantable);

   --  A writable live image is served by a separate Block.Device.V1 driver.
   --  It starts before FS, so FS never calls a not-yet-running provider.
   if Cpio.findFile (cpioArchive, "live-rw.ext2") < cpioArchive.count then
      ramdiskChild := spawnFromBootStorage ("ramdisk.drv");
      ramdiskPID := PID_Of (ramdiskChild);
      if ramdiskPID /= No_Process then
         initrdPages := (initrdSize + 4095) / 4096;
         declare
            Mapped : Unsigned_64 := 0;
            Count : Unsigned_64;
         begin
            while Mapped < initrdPages loop
               Count := Unsigned_64'Min
                 (MAX_MAP_INTO_PAGES_PER_CALL, initrdPages - Mapped);
               ret := mapInto
                 (ramdiskPID, Mapped * 4096,
                  INITRD_BASE + Mapped * 4096, Count, MAP_INTO_BOOT_IMAGE,
                  DL.Control (ramdiskChild), H.No_Device_Memory);
               exit when ret = reterr;
               Mapped := Mapped + Count;
            end loop;
            if Mapped /= initrdPages then
               debugPrint ("devmgr: RAM block-driver seed mapping failed" & LF);
               ret := syscall (SYSCALL_EXIT);
               return;
            end if;
         end;
         DL.Set_Payload
           (ramdiskChild, LC.Encode (LC.Boot_Image_Configuration'(Boot_Image => initrdSize)));
         Give_Logstore (ramdiskChild, Next_Log_Issuance);
         if not DL.Start (ramdiskChild) or else not waitReady (ramdiskPID) then
            ret := syscall (SYSCALL_EXIT);
            return;
         end if;
         --  The driver copied the seed and released its own view before
         --  reporting ready. Release devmgr's view of the seed's interior
         --  pages (those shared with neighbouring archive entries stay):
         --  with no mapping left, the kernel takes them back. The
         --  filesystem is mapped around them (it does not serve the seed).
         declare
            Page_Bytes : constant := 4096;
            Seed : constant Natural := Cpio.findFile (cpioArchive, "live-rw.ext2");
            Data_First : constant Unsigned_64 := cpioArchive.files (Seed).dataOff;
            Data_Limit : constant Unsigned_64 := Data_First + cpioArchive.files (Seed).dataSize;
            Done, Count : Unsigned_64;
            --  The RAM the kernel manages (system facts), before and after:
            --  it grows by exactly the pages that came back.
            Managed_Before : constant Unsigned_64 := CuBit.System_Facts.Memory_Bytes;
         begin
            Seed_First := (Data_First + Page_Bytes - 1) / Page_Bytes;
            Seed_Limit := Data_Limit / Page_Bytes;
            if Seed_Limit <= Seed_First then
               Seed_First := 0;
               Seed_Limit := 0;
            end if;
            Done := Seed_First;
            while Done < Seed_Limit loop
               Count := Unsigned_64'Min (MAX_MAP_INTO_PAGES_PER_CALL, Seed_Limit - Done);
               exit when syscall (SYSCALL_RELEASE_OWNED_REGION,
                                  INITRD_BASE + Done * Page_Bytes,
                                  Count * Page_Bytes) /= 0;
               Done := Done + Count;
            end loop;
            if Done /= Seed_Limit then
               Warnings.Warn ("devmgr: boot image seed pages not released");
            else
               debugPrint ("devmgr: boot image seed released (pages" &
                           Unsigned_64'Image (Seed_Limit - Seed_First) &
                           "; managed memory" & Unsigned_64'Image (Managed_Before / 1024) &
                           " ->" & Unsigned_64'Image (CuBit.System_Facts.Memory_Bytes / 1024) &
                           " KiB)" & LF);
            end if;
         end;
      else
         debugPrint ("devmgr: RAM block driver unavailable" & LF);
         ret := syscall (SYSCALL_EXIT);
         return;
      end if;
   end if;

   --  Discover PCI access mechanism (x86 I/O ports vs ACPI MCFG ECAM) and
   --  scan PCI bus for devices, then bind each to its driver.
   Initialize_Platform_PCI;
   scanPCI;
   Discover_ACPI_Platform_XHCI;
   Warnings.Inform ("devmgr: PCI memory claimed for devices:" & Natural'Image (PCI_Extents_Claimed) &
                    " BAR extents and bridge windows");
   Build_Platform_Pool;
   for K in 1 .. Failure_Store.Length (PCI_Extent_Failures) loop
      declare
         F : constant Extent_Failure := Failure_Store.Element_At (PCI_Extent_Failures, K);
         --  The last Count hex digits of Value, zero-padded.
         function Tail (Value : Unsigned_8; Count : Positive) return String is
            Digit_Chars : constant String := "0123456789ABCDEF";
            Hex_Base : constant := 16;
            Result : String (1 .. Count);
            V : Unsigned_8 := Value;
         begin
            for I in reverse Result'Range loop
               Result (I) := Digit_Chars (Digit_Chars'First + Natural (V mod Hex_Base));
               V := V / Hex_Base;
            end loop;
            return Result;
         end Tail;
      begin
         Warnings.Warn
           ("devmgr: firmware data refused: PCI " & Tail (F.Location.bus, 2) & ":" &
            Tail (F.Location.slot, 2) & "." & Tail (F.Location.func, 1) & " " &
            Extent_Name (F.Kind, F.Index) & " " & Hex (F.First_Page * PAGE_BYTES) & " +" &
            Hex ((F.End_Page - F.First_Page) * PAGE_BYTES) & " not recorded: " &
            (case F.Why is
               when Ledger_Full => "the claim ledger could not grow (heap)",
               when Over_ACPI   => "it overlaps an ACPI window"));
      end;
   end loop;
   if PCI_Failures_Unlisted > 0 then
      Warnings.Warn ("devmgr: firmware data refused: " & Natural'Image (PCI_Failures_Unlisted) &
                     " more PCI extents not recorded (no room to list them)");
   end if;
   Bind_Devices;

   -----------------------------------------------------------------------
   -- Phase 1: Spawn volume backends (extfs.svc, fat32.svc) then filesystem.svc
   -----------------------------------------------------------------------
   if cpioOk and then Cpio.findFile (cpioArchive, "extfs.svc") < cpioArchive.count then
      extfsChild := spawnFromBootStorage ("extfs.svc");
      extfsPID := PID_Of (extfsChild);
      if extfsPID /= No_Process then
         Give_Logstore (extfsChild, Next_Log_Issuance);
         if DL.Start (extfsChild) and then waitReady (extfsPID) then
            DL.Provide (Unsigned_32 (Fnd.Raw_Role (FAP.Provider_Extfs)), DL.Mailbox (extfsChild));
         else
            extfsPID := No_Process;
         end if;
      end if;
   end if;

   if cpioOk and then Cpio.findFile (cpioArchive, "fat32.svc") < cpioArchive.count then
      fat32Child := spawnFromBootStorage ("fat32.svc");
      fat32PID := PID_Of (fat32Child);
      if fat32PID /= No_Process then
         Give_Logstore (fat32Child, Next_Log_Issuance);
         if DL.Start (fat32Child) and then waitReady (fat32PID) then
            DL.Provide (Unsigned_32 (Fnd.Raw_Role (FAP.Provider_Fat32)), DL.Mailbox (fat32Child));
         else
            fat32PID := No_Process;
         end if;
      end if;
   end if;

   filesystemChild := spawnFromBootStorage ("filesystem.svc");
   filesystemPID := PID_Of (filesystemChild);
   if filesystemPID = No_Process then
      debugPrint ("devmgr: filesystem.svc spawn failed" & LF);
   end if;

   if filesystemPID /= No_Process then
      --  Map initrd into FS server for serving ramdisk files: the boot
      --  image by offset (the kernel knows where it is; we never do).
      initrdPages := (initrdSize + 4095) / 4096;

      --  MAP_INTO deliberately bounds each kernel entry.  A live image may
      --  be larger than one request (the Workbench alone pushes it beyond
      --  4 MiB), so map the complete archive in consecutive chunks.
      declare
         mappedPages : Unsigned_64 := 0;
         pageCount   : Unsigned_64;
      begin
         ret := 0;
         while mappedPages < initrdPages loop
            --  Never the released seed pages: around them.
            if mappedPages = Seed_First and then Seed_Limit > Seed_First then
               mappedPages := Seed_Limit;
               exit when mappedPages >= initrdPages;
            end if;
            pageCount := Unsigned_64'Min
              (MAX_MAP_INTO_PAGES_PER_CALL, initrdPages - mappedPages);
            if mappedPages < Seed_First then
               pageCount := Unsigned_64'Min (pageCount, Seed_First - mappedPages);
            end if;
            ret := mapInto
              (filesystemPID,
               mappedPages * 4096,
               INITRD_BASE + mappedPages * 4096,
               pageCount,
               MAP_INTO_BOOT_IMAGE,
               DL.Control (filesystemChild), H.No_Device_Memory);
            exit when ret = reterr;
            mappedPages := mappedPages + pageCount;
         end loop;
      end;
      if ret = reterr then
         Warnings.Warn ("devmgr: boot image map into the filesystem refused" &
           " (pages" & Unsigned_64'Image (initrdPages) & ")");
      end if;

      --  The boot image's size, for the filesystem alone (it is mapped at
      --  INITRD_BASE only when the mapping above succeeded).
      DL.Set_Payload
        (filesystemChild,
         LC.Encode (LC.Boot_Image_Configuration'
           (Boot_Image => (if ret = reterr then 0 else initrdSize))));

      --  The RAM block driver serving the writable live image.
      if ramdiskPID /= No_Process then
         DL.Give (filesystemChild, "ramdisk", H.Copy (DL.Mailbox (ramdiskChild), Read_Write_Grant));
      else
         DL.Withhold (filesystemChild, "ramdisk");
      end if;
      if extfsPID /= No_Process then
         DL.Give (filesystemChild, "extfs", H.Copy (DL.Mailbox (extfsChild), Read_Write_Grant));
      else
         DL.Withhold (filesystemChild, "extfs");
      end if;
      if fat32PID /= No_Process then
         DL.Give (filesystemChild, "fat32", H.Copy (DL.Mailbox (fat32Child), Read_Write_Grant));
      else
         DL.Withhold (filesystemChild, "fat32");
      end if;
      DL.Withhold (filesystemChild, "bcachefs");
      Give_Logstore (filesystemChild, DLI.Fixed (DLI.Filesystem));
      if DL.Start (filesystemChild) then
         debugPrint ("devmgr: filesystem server started" & LF);
         --  Wait for FS to signal ready; then devmgr's own endpoint to it
         --  (ACL management, boot images) is the one SPAWN gave it.
         if not waitReady (filesystemPID) then
            filesystemPID := No_Process;
         end if;
      else
         filesystemPID := No_Process;
      end if;

      if filesystemPID /= No_Process then
         Filesystem_Endpoint := DL.Mailbox (filesystemChild);
         DL.Provide (Unsigned_32 (DRIVER_FS), Filesystem_Endpoint);
      end if;
   end if;

   -----------------------------------------------------------------------
   -- Phase 2: Spawn and setup disk drivers
   -----------------------------------------------------------------------

   --  ATA driver, for a present primary channel it declares.
   if ataPrimaryPresent and then Platform_Bound ("ata.drv", CCL.Resource_Sections.ATA_Primary) then
      ataChild := spawnFromBootStorage ("ata.drv");
   end if;
   ataPID := PID_Of (ataChild);
   if ataPID /= No_Process then
      setupAta;
      steerInterrupts (ataChild, "ata.drv");
      Give_Logstore (ataChild, Next_Log_Issuance);
      if DL.Start (ataChild) then
         debugPrint ("devmgr: ATA driver started" & LF);
         if not waitReady (ataPID) then
            ataPID := No_Process;
         end if;
      else
         ataPID := No_Process;
      end if;

      --  Attach the ATA driver to the filesystem.
      if filesystemPID /= No_Process and ataPID /= No_Process then
         if Attach_Storage (Fs_Attachments.ATA_Device, ataChild) then
            ATA_Storage_Ready := True;
         else
            debugPrint ("devmgr: ATA not attached to the filesystem" & LF);
         end if;
      end if;
   end if;

   --  NVMe: one driver per controller bound to it, in PCI location order.
   --  The first to report ready registers the NVMe role; each is attached
   --  to the filesystem as @nvme:<its ordinal>.
   declare
      Role_Taken : Boolean := False;
   begin
      for I in 1 .. inventoryCount loop
         if Bound_To (I, "nvme.drv") then
            declare
               Name : constant String := Instance_Text (I, "nvme.drv");
               Ordinal : constant Natural := Ordinal_Of (I, "nvme.drv");
               child : DL.Child;
               PID : Process_ID;
            begin
               child := spawnFromBootStorage ("nvme.drv");
               instances (I).Child := child;
               instances (I).PID := PID_Of (child);
               PID := instances (I).PID;
               if PID /= No_Process then
                  --  Chosen first: its completion vectors are steered to that CPU.
                  steerInterrupts (child, "nvme.drv");
                  setupNvme (I);
                  if Role_Taken then
                     DL.Withhold (child, "registration");
                  end if;
                  Give_Logstore (child, Next_Log_Issuance);
                  if not DL.Start (child) then
                     Close_Message_Interrupts (instances (I).Interrupts);
                     PID := No_Process;
                  else
                     declare
                        use CuBit.NVMe_Control;
                        cfg : Message :=
                          (tag => (label => Operation'Enum_Rep
                                     (if instances (I).Interrupts.Mode /= Polled
                                      then Configure_Interrupts else Configure_Polled),
                                   length => 0, protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0, words => [others => 0], senderDomain => <>);
                        response : MessageTag;
                     begin
                        response := capCall (DL.Mailbox (child), cfg, CuBit.Messages.Wait_Forever);
                        if response.label = REPLY_OK then
                           --  The queues exist: unmask the entries and the function.
                           Open_Message_Interrupts (instances (I).Interrupts);
                           if instances (I).Interrupts.Mode /= Polled then
                              debugPrint ("devmgr: " & Name & " using " &
                                (if instances (I).Interrupts.Mode = MSIX_Mode
                                 then "MSI-X" else "MSI") & LF);
                           end if;
                        else
                           --  The driver polls: mask, disable and release the vectors.
                           Close_Message_Interrupts (instances (I).Interrupts);
                        end if;
                     end;
                     debugPrint ("devmgr: " & Name & " started" & LF);

                     if not waitReady (PID) then
                        PID := No_Process;
                     end if;
                  end if;
                  instances (I).PID := PID;

                  --  Attach it to the filesystem under its ordinal.
                  if filesystemPID /= No_Process and PID /= No_Process then
                     Role_Taken := True;
                     if Attach_Storage (Fs_Attachments.NVMe_Device, child, Ordinal) then
                        NVMe_Storage_Ready := True;
                        Warnings.Inform ("devmgr: " & Name & " attached as @nvme:" & Decimal (Ordinal));
                     else
                        Warnings.Warn ("devmgr: " & Name & " not attached to the filesystem");
                     end if;
                  elsif PID /= No_Process then
                     Role_Taken := True;
                  end if;
               end if;
            end;
         end if;
      end loop;
   end;

   -----------------------------------------------------------------------
   -- Phase 2b: Spawn PS/2 keyboard + mouse driver
   -----------------------------------------------------------------------
   if ps2Present and then Platform_Bound ("ps2.drv", CCL.Resource_Sections.PS2_Controller) then
      ps2Child := spawnFromBootStorage ("ps2.drv");
   end if;
   ps2PID := PID_Of (ps2Child);
   if ps2PID /= No_Process then
      setupPS2;
      steerInterrupts (ps2Child, "ps2.drv");
      Give_Logstore (ps2Child, DLI.Fixed (DLI.PS2));
      if DL.Start (ps2Child) then
         debugPrint ("devmgr: PS/2 driver started" & LF);
         if not waitReady (ps2PID) then
            ps2PID := No_Process;
         end if;
      else
         ps2PID := No_Process;
      end if;
   end if;

   -----------------------------------------------------------------------
   -- Phase 2b': Spawn the virtio-input driver for a virtio tablet.
   -----------------------------------------------------------------------
   if inputDev.found then
      virtioInputChild := spawnFromBootStorage ("virtio-input.drv");
      virtioInputPID := PID_Of (virtioInputChild);
      if virtioInputPID /= No_Process then
         --  Chosen first: its vector is steered to that CPU.
         steerInterrupts (virtioInputChild, "virtio-input.drv");
         setupVirtioInput;
         Give_Logstore (virtioInputChild, Next_Log_Issuance);
      end if;
      if virtioInputPID /= No_Process and then inputTransportReady
        and then DL.Start (virtioInputChild)
      then
         declare
            use CuBit.Virtio_Input_Control;
            cfg : Message :=
              (tag => (label => Operation'Enum_Rep (Configure),
                       length => 3, protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0,
               words => [0 => Pair (inputCommonOff, inputDeviceOff),
                         1 => Pair (inputNotifyOff, inputNotifyMult),
                         2 => Pair (inputModernBytes, 0),
                         others => 0], senderDomain => <>);
            response : MessageTag;
         begin
            response := capCall (DL.Mailbox (virtioInputChild), cfg, CuBit.Messages.Wait_Forever);
            if response.label = REPLY_OK then
               if inputInterrupts.Mode = MSIX_Mode then
                  --  The queue vector is set: unmask the entry and the function.
                  Open_Message_Interrupts (inputInterrupts);
                  debugPrint ("devmgr: virtio-input driver started (MSI-X)" & LF);
               else
                  debugPrint ("devmgr: virtio-input driver started (polled)" & LF);
               end if;
               if not waitReady (virtioInputPID) then
                  virtioInputPID := No_Process;
               end if;
            else
               --  The driver declined (not an absolute pointer) and exits.
               debugPrint ("devmgr: virtio-input driver declined the device" & LF);
               Close_Message_Interrupts (inputInterrupts);
               virtioInputPID := No_Process;
            end if;
         end;
      elsif virtioInputPID /= No_Process then
         debugPrint ("devmgr: virtio-input setup unavailable" & LF);
         Close_Message_Interrupts (inputInterrupts);
         DL.Abandon (virtioInputChild);
         virtioInputPID := No_Process;
      end if;
   end if;

   -----------------------------------------------------------------------
   -- Phase 2b'': Spawn the virtio-9p driver for host folder shares (@vmhost).
   -----------------------------------------------------------------------
   if ninePDev.found then
      virtio9PChild := spawnFromBootStorage ("virtio-9p.drv");
      virtio9PPID := PID_Of (virtio9PChild);
      if virtio9PPID /= No_Process then
         steerInterrupts (virtio9PChild, "virtio-9p.drv");
         setupVirtio9P;
         Give_Logstore (virtio9PChild, Next_Log_Issuance);
      end if;
      if virtio9PPID /= No_Process and then ninePTransportReady
        and then DL.Start (virtio9PChild)
      then
         declare
            use CuBit.Virtio_9P_Control;
            cfg : Message :=
              (tag => (label => Operation'Enum_Rep (Configure),
                       length => 3, protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0,
               words => [0 => Pair (ninePCommonOff, ninePDeviceOff),
                         1 => Pair (ninePNotifyOff, ninePNotifyMult),
                         2 => Pair (ninePModernBytes, 0),
                         others => 0], senderDomain => <>);
            response : MessageTag;
         begin
            response := capCall (DL.Mailbox (virtio9PChild), cfg, CuBit.Messages.Wait_Forever);
            if response.label = REPLY_OK then
               if ninePInterrupts.Mode = MSIX_Mode then
                  Open_Message_Interrupts (ninePInterrupts);
                  debugPrint ("devmgr: virtio-9p driver started (MSI-X)" & LF);
               else
                  debugPrint ("devmgr: virtio-9p driver started (polled)" & LF);
               end if;
               if waitReady (virtio9PPID) then
                  if filesystemPID /= No_Process then
                     if Attach_Storage (Fs_Attachments.Host_Share_Device, virtio9PChild, 0) then
                        debugPrint ("devmgr: @vmhost attached to filesystem.svc" & LF);
                     else
                        debugPrint ("devmgr: failed to attach @vmhost to filesystem.svc" & LF);
                     end if;
                  end if;
               else
                  virtio9PPID := No_Process;
               end if;
            else
               debugPrint ("devmgr: virtio-9p driver declined the device" & LF);
               Close_Message_Interrupts (ninePInterrupts);
               virtio9PPID := No_Process;
            end if;
         end;
      elsif virtio9PPID /= No_Process then
         debugPrint ("devmgr: virtio-9p setup unavailable" & LF);
         Close_Message_Interrupts (ninePInterrupts);
         DL.Abandon (virtio9PChild);
         virtio9PPID := No_Process;
      end if;
   end if;

   -----------------------------------------------------------------------
   -- Phase 2b''': Spawn virtio-serial.drv for guest-tools (VDAgent & QGA).
   -----------------------------------------------------------------------
   if serialDev.found then
      virtioSerialChild := spawnFromBootStorage ("virtio-serial.drv");
      virtioSerialPID := PID_Of (virtioSerialChild);
      if virtioSerialPID /= No_Process then
         steerInterrupts (virtioSerialChild, "virtio-serial.drv");
         setupVirtioSerial;
         Give_Logstore (virtioSerialChild, Next_Log_Issuance);
      end if;
      if virtioSerialPID /= No_Process and then serialTransportReady
        and then DL.Start (virtioSerialChild)
      then
         declare
            use CuBit.Virtio_Serial_Control;
            cfg : Message :=
              (tag => (label => Operation'Enum_Rep (Configure),
                       length => 3, protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0,
               words => [0 => Pair (serialCommonOff, serialDeviceOff),
                         1 => Pair (serialNotifyOff, serialNotifyMult),
                         2 => Pair (serialModernBytes, 0),
                         others => 0], senderDomain => <>);
            response : MessageTag;
         begin
            response := capCall (DL.Mailbox (virtioSerialChild), cfg, CuBit.Messages.Wait_Forever);
            if response.label = REPLY_OK then
               if serialInterrupts.Mode = MSIX_Mode then
                  Open_Message_Interrupts (serialInterrupts);
                  debugPrint ("devmgr: virtio-serial driver started (MSI-X)" & LF);
               else
                  debugPrint ("devmgr: virtio-serial driver started (polled)" & LF);
               end if;
               if not waitReady (virtioSerialPID) then
                  virtioSerialPID := No_Process;
                  virtioSerialChild := DL.No_Child;
               end if;
            else
               debugPrint ("devmgr: virtio-serial driver declined the device" & LF);
               Close_Message_Interrupts (serialInterrupts);
               virtioSerialPID := No_Process;
               virtioSerialChild := DL.No_Child;
            end if;
         end;
      elsif virtioSerialPID /= No_Process then
         debugPrint ("devmgr: virtio-serial setup unavailable" & LF);
         Close_Message_Interrupts (serialInterrupts);
         DL.Abandon (virtioSerialChild);
         virtioSerialPID := No_Process;
         virtioSerialChild := DL.No_Child;
      end if;
   end if;

   -----------------------------------------------------------------------
   -- Phase 2c: one xHCI driver per controller bound to it (the IdeaPad
   -- has two: 00:0d.0 TCSS for the USB-C ports, 00:14.0 PCH).
   -----------------------------------------------------------------------
   for I in 1 .. inventoryCount loop
      if Bound_To (I, "xhci.drv") then
         instances (I).Child := spawnFromBootStorage ("xhci.drv");
         instances (I).PID := PID_Of (instances (I).Child);
         if instances (I).PID /= No_Process then
            setupXHCI (I);
         end if;
      end if;
   end loop;

   -----------------------------------------------------------------------
   -- Phase 2d: Spawn config store service
   -----------------------------------------------------------------------
   configChild := spawnFromBootStorage ("config.svc");
   configPID := PID_Of (configChild);
   if configPID /= No_Process then
      Give_Logstore (configChild, DLI.Fixed (DLI.Config));
      if DL.Start (configChild) then
         debugPrint ("devmgr: config server started" & LF);
         if not waitReady (configPID) then
            configPID := No_Process;
         end if;
      else
         configPID := No_Process;
      end if;

      --  devmgr's own endpoint to config is the one SPAWN gave it.
      if configPID /= No_Process then
         Config_Endpoint := DL.Mailbox (configChild);
         DL.Provide (Unsigned_32 (DRIVER_CONFIG), Config_Endpoint);
      end if;

      --  Grant config ACL for devmgr itself (wildcard, so we can SET)
      if configPID /= No_Process then
         sendWildcardACLConfig (myPID);
      end if;

      --  Seed config from system.ccl in CPIO initrd
      if configPID /= No_Process then
         declare
            OP_CONFIG_SET  : constant Unsigned_32 := 16#0601#;
            CONFIG_REPLY_OK : constant Unsigned_32 := 16#F000#;
            Plan : CCL.Configurations.Compilation_Result;
            use type CCL.Configurations.Profile_Kind;
            confIdx    : Natural;
            confAddr   : Unsigned_64;
            confSize   : Unsigned_64;
            cfgOk      : Boolean;
            cfgMsg     : Message;
         begin
            confIdx := Cpio.findFile (cpioArchive, "system.ccl");
            if confIdx < cpioArchive.count then
               confAddr := INITRD_BASE +
                 cpioArchive.files (confIdx).dataOff;
               confSize := cpioArchive.files (confIdx).dataSize;

               if confSize not in 1 .. CCL.Declarations.MAX_SOURCE then
                  debugPrint ("devmgr: invalid system.ccl size; boot denied" & LF);
                  ret := syscall (SYSCALL_EXIT);
                  return;
               end if;
               declare
                  Source : String (1 .. Natural (confSize)) with Import,
                    Address => To_Address (Integer_Address (confAddr));
               begin
                  CCL.Configurations.Compile (Source, Plan);
               end;
               if not Plan.Success or else
                 Plan.Plan.Kind /= CCL.Configurations.System_Profile
               then
                  debugPrint ("devmgr: system.ccl rejected at" &
                              Plan.Position'Image & ": " &
                              CCL.Configurations.Diagnostic_Name (Plan.Diagnostic) &
                              " (expected system profile); boot denied" & LF);
                  ret := syscall (SYSCALL_EXIT);
                  return;
               end if;

               --  storage.system-volume: an installed system's root (SYS-001)
               --  is the volume the filesystem may write. Read here, before
               --  generic storage (UFS) attaches; absent, every UFS disk
               --  attaches read-only. "system" accepts whichever internal
               --  root attaches (@ufs:0 if a UFS controller is present, else
               --  @nvme:0 attached in Phase 2).
               for Item of Plan.Plan.Settings (1 .. Plan.Plan.Setting_Count) loop
                  if Item.Key.Data (1 .. Item.Key.Length) = System_Volume_Key then
                     declare
                        Val : constant String := Item.Value.Data (1 .. Item.Value.Length);
                     begin
                        if Val = System_Volume_UFS or else Val = System_Volume_Text then
                           Declared_Volume := Volume_UFS;
                           System_Disk_Writable := True;
                           Warnings.Inform ("devmgr: the system volume is @ufs:0 (writable)");
                        elsif Val = System_Volume_Any or else Val = System_Volume_Any_Text then
                           Declared_Volume := Volume_Any;
                           System_Disk_Writable := True;
                           Warnings.Inform ("devmgr: the system volume is @system (writable)");
                        elsif Val = System_Volume_NVMe or else Val = System_Volume_NVMe_Text then
                           Declared_Volume := Volume_NVMe;
                           Warnings.Inform ("devmgr: the system volume is @nvme:0 (writable)");
                        end if;
                     end;
                  end if;
               end loop;

               --  Allocate a 2-page CAP_MEMORY buffer to seed config.
               declare
                  Seed_Buf : CuBit.Memory_Loans.Buffer;
               begin
                  CuBit.Memory_Loans.Create_Mapped (2, Seed_Buf, cfgOk);

                  if cfgOk then
                     --  Only checked, owned entries reach the IPC adapter.
                     for Item of Plan.Plan.Settings (1 .. Plan.Plan.Setting_Count) loop
                        declare
                           Key_Length : constant Natural := Item.Key.Length;
                           Value_Length : constant Natural := Item.Value.Length;
                           Buffer : String (1 .. Key_Length + Value_Length)
                             with Import, Address => Seed_Buf.Base;
                        begin
                           Buffer (1 .. Key_Length) := Item.Key.Data (1 .. Key_Length);
                           Buffer (Key_Length + 1 .. Buffer'Last) :=
                             Item.Value.Data (1 .. Value_Length);
                           cfgMsg :=
                             (tag => (label => OP_CONFIG_SET, length => 4,
                                      protocol => 0, ipc => <>, reserved => 0),
                              authorityTag => 0,
                              words => [0 => 0,
                                        1 => 0,
                                        2 => Unsigned_64 (Key_Length),
                                        3 => Unsigned_64 (Value_Length)], senderDomain => <>);
                           cfgMsg.tag := CuBit.Memory_Loans.Call_Lending
                             (Config_Endpoint, cfgMsg, Seed_Buf, Writable => False);
                           if cfgMsg.tag.label /= CONFIG_REPLY_OK then
                              debugPrint ("devmgr: config seed failed; boot denied" & LF);
                              ret := syscall (SYSCALL_EXIT);
                              return;
                           end if;
                        end;
                     end loop;

                     debugPrint (
                       "devmgr: system.ccl seeded into config" & LF);

                     -- The CCL seed is authoritative; no implicit disk overlay.
                     -- Seed this boot's hardware time sample separately.
                     --  This namespace is writable only by Config admins.
                     declare
                        UTC, Mono : Unsigned_64;
                        Valid : Boolean;
                        Key : constant String := "clock.boot-sample";
                     begin
                        if Legacy_Ports_Present then
                           Boot_RTC.Read (Root.IO_Ports_Root, UTC, Mono, Valid, CMOS_History);
                        else
                           declare
                              PL031_Phys : constant Unsigned_64 := 16#0901_0000#;
                              PL031_Virt : constant Unsigned_64 := 16#0000_6000_4000_0000#;
                              Mem        : constant H.Device_Memory :=
                                Devmgr_Authority.Device_Region (PL031_Phys, PAGE_BYTES);
                              function PL32 (Off : Unsigned_64) return Unsigned_32 is
                                (CuBit.Barriers.MMIO_Read32
                                   (To_Address (Integer_Address (PL031_Virt + Off))));
                           begin
                              UTC := 0;
                              Mono := 0;
                              Valid := False;
                              if H.Valid (Mem) and then
                                mapInto (myPID, PL031_Phys, PL031_Virt, 1, MAP_INTO_DEVICE,
                                         Root.Process_Root, Mem) /= reterr
                              then
                                 if (PL32 (16#FE0#) and 16#FF#) = 16#31# and then
                                    (PL32 (16#FE4#) and 16#0F#) = 0 and then
                                    (PL32 (16#FF0#) and 16#FF#) = 16#0D# and then
                                    (PL32 (16#FF4#) and 16#FF#) = 16#F0# and then
                                    (PL32 (16#FF8#) and 16#FF#) = 16#05# and then
                                    (PL32 (16#FFC#) and 16#FF#) = 16#B1#
                                 then
                                    UTC := Unsigned_64 (PL32 (16#000#));
                                    Mono := CuBit.Monotonic.Milliseconds;
                                    Valid := UTC >= 1_700_000_000;
                                 end if;
                              end if;
                           end;
                        end if;
                        if CMOS_History.Selector_Completed and then CMOS_History.Legacy_Validated then
                           declare
                              Result : Devmgr_Port_Claims.CMOS_Handover_Result;
                              use type Devmgr_Port_Claims.CMOS_Handover_Result;
                           begin
                              Ledgers.Handover_CMOS (Port_Claims, Extended => False, Intel_Aliases => False, Result => Result);
                              CMOS_Claimed := Result in Devmgr_Port_Claims.Transferred | Devmgr_Port_Claims.Already_Held;
                              debugPrint ("devmgr: cmos ledger handover " & Result'Image &
                                " nmi-disabled=" & CMOS_History.NMI_Disabled'Image & LF);
                           end;
                        end if;
                        declare
                           Value : constant String :=
                             (if Valid then UTC'Image & Mono'Image else "unavailable");
                           Buffer : String (1 .. Key'Length + Value'Length)
                             with Import, Address => Seed_Buf.Base;
                        begin
                           Buffer := Key & Value;
                           cfgMsg :=
                             (tag => (label => OP_CONFIG_SET, length => 4,
                                      protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
                              words => [0, 0, Key'Length, Value'Length], senderDomain => <>);
                           cfgMsg.tag := CuBit.Memory_Loans.Call_Lending
                             (Config_Endpoint, cfgMsg, Seed_Buf, Writable => False);
                           if cfgMsg.tag.label /= CONFIG_REPLY_OK then
                              debugPrint ("devmgr: clock seed rejected; boot denied" & LF);
                              ret := syscall (SYSCALL_EXIT);
                              return;
                           end if;
                           debugPrint ("devmgr: RTC seed " & Value & LF);
                        end;
                     end;
                     CuBit.Memory_Loans.Close (Seed_Buf);
                  else
                     debugPrint ("devmgr: config seed grant failed; boot denied" & LF);
                     ret := syscall (SYSCALL_EXIT);
                     return;
                  end if;
               end;
            else
               debugPrint (
                 "devmgr: system.ccl not found in CPIO; boot denied" & LF);
               ret := syscall (SYSCALL_EXIT);
               return;
            end if;
         end;
      end if;
   end if;

   -----------------------------------------------------------------------
   -- Phase 2e: Attach installed generic storage (@ufs:0) before loading
   -- non-bootstrap drivers and services from @system (BOOT-003).
   -----------------------------------------------------------------------
   if System_Disk_Writable then
      Launch_System_Disk;
   end if;

   -----------------------------------------------------------------------
   -- Phase 2d: Spawn VirtIO-GPU driver when QEMU/hardware exposes it
   -----------------------------------------------------------------------
   --  Only for a device PCI discovery found: with nothing to give its
   --  required "registers", a launch would only be refused.
   if gpuDev.found then
      virtioGpuChild := spawnFromBootStorage ("virtio-gpu.drv");
   end if;
   virtioGpuPID := PID_Of (virtioGpuChild);
   if virtioGpuPID /= No_Process then
      --  Chosen first: its vector is steered to that CPU.
      steerInterrupts (virtioGpuChild, "virtio-gpu.drv");
      setupVirtioGpu;
      Give_Logstore (virtioGpuChild, DLI.Fixed (DLI.Virtio_GPU));
      if DL.Start (virtioGpuChild) then
         debugPrint ("devmgr: virtio-gpu driver started" & LF);
         if not waitReady (virtioGpuPID) then
            virtioGpuPID := No_Process;
            Virtio_Venus_Enabled := False;
         end if;
      else
         virtioGpuPID := No_Process;
         Virtio_Venus_Enabled := False;
      end if;
      if virtioGpuPID /= No_Process then
         DL.Provide (Unsigned_32 (DRIVER_GPU), DL.Mailbox (virtioGpuChild));
      end if;
   end if;

   -----------------------------------------------------------------------
   -- Phase 3: Spawn networking services
   -----------------------------------------------------------------------

   --  Netstack service. Drivers attach to it whenever they come up
   --  (docs/net-link.md); it holds no endpoint to any of them.
   netstackChild := spawnFromBootStorage ("netstack.svc");
   netstackPID := PID_Of (netstackChild);
   if netstackPID /= No_Process then
      Give_Logstore (netstackChild, DLI.Fixed (DLI.Netstack));
      if DL.Start (netstackChild) then
         debugPrint ("devmgr: netstack started" & LF);
         if not waitReady (netstackPID) then
            netstackPID := No_Process;
         end if;
      else
         netstackPID := No_Process;
      end if;
   end if;

   --  One virtio-net driver per function bound to it, in PCI location
   --  order; each names its interface by its location (docs/net-link.md).
   for I in 1 .. inventoryCount loop
      if netstackPID /= No_Process and then Bound_To (I, "virtio-net.drv") then
         declare
            Name : constant String := Instance_Text (I, "virtio-net.drv");
            virtioNetChild : DL.Child;
            virtioNetPID : Process_ID;
         begin
            virtioNetChild := spawnFromBootStorage ("virtio-net.drv");
            virtioNetPID := PID_Of (virtioNetChild);
            instances (I).Child := virtioNetChild;
            instances (I).PID := virtioNetPID;
            if virtioNetPID /= No_Process then
               --  Chosen first: its vector is steered to that CPU.
               steerInterrupts (virtioNetChild, "virtio-net.drv");
               setupVirtioNet (I);

               --  The driver reaches netstack through an endpoint badged as
               --  the network driver's authority.
               DL.Give (virtioNetChild, "netstack",
                 H.Badged (DL.Mailbox (netstackChild), H.Read_Write,
                           CuBit.Network_Authority.Driver_Authority_Tag));

               Give_Logstore (virtioNetChild, DLI.Fixed (DLI.Virtio_Net));
               if netTransportReady and then DL.Start (virtioNetChild) then
                  declare
                     use CuBit.Virtio_Net_Control;
                     cfg : Message :=
                       (if netModern then
                          (tag => (label => Operation'Enum_Rep (Configure_Modern),
                                   length => 3, protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0,
                           words => [0 => Pair (netCommonOff, netDeviceOff),
                                     1 => Pair (netNotifyOff, netNotifyMult),
                                     2 => Pair (netModernBytes, 0),
                                     others => 0], senderDomain => <>)
                        else
                          (tag => (label => Operation'Enum_Rep (Configure_MSIX),
                                   length => 1, protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0,
                           words => [0 => netIOBase, others => 0], senderDomain => <>));
                     response : MessageTag;
                  begin
                     response := capCall (DL.Mailbox (virtioNetChild), cfg, CuBit.Messages.Wait_Forever);
                     netTransportReady := response.label = REPLY_OK;
                     if netTransportReady then
                        if instances (I).Interrupts.Mode = MSIX_Mode then
                           --  Queue vectors are set: unmask the entry and the function.
                           Open_Message_Interrupts (instances (I).Interrupts);
                           debugPrint ("devmgr: virtio-net using MSI-X (" & Name & ")" & LF);
                        else
                           debugPrint ("devmgr: virtio-net using polled mode (" & Name & ")" & LF);
                        end if;
                     else
                        Close_Message_Interrupts (instances (I).Interrupts);
                     end if;
                  end;
                  Warnings.Inform ("devmgr: " & Name & " started");

                  if not netTransportReady or else not waitReady (virtioNetPID) then
                     virtioNetPID := No_Process;
                  end if;
               else
                  Warnings.Inform ("devmgr: " & Name & " interrupt setup unavailable");
                  Close_Message_Interrupts (instances (I).Interrupts);
                  DL.Abandon (virtioNetChild);
                  virtioNetPID := No_Process;
               end if;
            end if;
            instances (I).PID := virtioNetPID;
         end;
      end if;
   end loop;
   if netstackPID /= No_Process then
      DL.Provide (Unsigned_32 (DRIVER_NETSTACK), DL.Mailbox (netstackChild));
   end if;
   -----------------------------------------------------------------------
   -- Phase 3b: Spawn network manager service
   -----------------------------------------------------------------------
   netmgrChild := spawnFromBootStorage ("netmgr.svc");
   netmgrPID := PID_Of (netmgrChild);
   if netmgrPID /= No_Process then
      --  Its endpoint to netstack (configuration and raw UDP), badged as
      --  the network manager's authority; config comes from its manifest.
      if netstackPID /= No_Process then
         DL.Give (netmgrChild, "netstack",
           H.Badged (DL.Mailbox (netstackChild), H.Read_Write,
                     CuBit.Network_Authority.Manager_Authority_Tag));
      else
         DL.Withhold (netmgrChild, "netstack");
      end if;

      --  Its declared Config scope (net., read only).
      sendDeclaredConfigScopes (netmgrChild, "netmgr.svc");

      Give_Logstore (netmgrChild, Netmgr_Log_Issuance);
      if DL.Start (netmgrChild) then
         debugPrint ("devmgr: netmgr started" & LF);
         if waitReady (netmgrPID) then
            --  Its client endpoint (CuBit.Net_Manager_Control) for procmgr's
            --  launches that name "netmgr" (the Deskbar's network items).
            DL.Provide (Unsigned_32 (DRIVER_NETMGR), DL.Mailbox (netmgrChild));
         else
            netmgrPID := No_Process;
         end if;
      else
         netmgrPID := No_Process;
      end if;
   end if;

   -----------------------------------------------------------------------
   -- Phase 3c: Spawn the Wi-Fi connection manager (docs/wifi.md). Wi-Fi
   -- drivers (generic launch, later) attach to it; the console calls it.
   -- Passphrases are stored encrypted in secrets.svc (wifi/*, Tier_System),
   -- introduced via late introduction once secrets.svc registers.
   -----------------------------------------------------------------------
   wifiChild := spawnFromBootStorage ("wifi.svc");
   wifiPID := PID_Of (wifiChild);
   if wifiPID /= No_Process then
      Give_Logstore (wifiChild, Wifi_Log_Issuance);
      Give_Secrets (wifiChild);
      if DL.Start (wifiChild) then
         debugPrint ("devmgr: wifi started" & LF);
         if waitReady (wifiPID) then
            DL.Provide (Unsigned_32 (DRIVER_WIFI), DL.Mailbox (wifiChild));
         else
            wifiPID := No_Process;
         end if;
      else
         wifiPID := No_Process;
      end if;
   end if;

   -----------------------------------------------------------------------
   -- Phase 4: Spawn audio services (HDA driver + mixer)
   -----------------------------------------------------------------------

   if intelDev.found then
      declare
         Launched : Boolean;
      begin
         Launch_Intel_Driver (Use_ELF => False, ELF_Addr => System.Null_Address, ELF_Size => 0,
                              Hot_Swap => False, Launched => Launched);
         if not Launched then
            debugPrint ("devmgr: Intel GPU cold-boot launch skipped or failed" & LF);
         end if;
      end;
   end if;

   if radeonDev.found then
      declare
         Launched : Boolean;
      begin
         Launch_Radeon_Driver (Use_ELF => False, ELF_Addr => System.Null_Address, ELF_Size => 0,
                               Launched => Launched);
         if not Launched then
            debugPrint ("devmgr: Radeon GPU cold-boot launch skipped or failed" & LF);
         end if;
      end;
   end if;

   --  Mixer service
   mixerChild := spawnFromBootStorage ("mixer.svc");
   mixerPID := PID_Of (mixerChild);
   if mixerPID /= No_Process then
      --  hda.drv reaches the mixer through the mixer's role.
      DL.Provide (Unsigned_32 (DRIVER_MIXER), DL.Mailbox (mixerChild));
   end if;

   --  One HDA driver per controller bound to it, in PCI location order.
   --  The mixer plays to one: the first that reports ready, which alone
   --  registers the HDA role (the mixer knows its driver by it).
   declare
      Mixer_Output : Natural := 0;
   begin
      for I in 1 .. inventoryCount loop
         if Bound_To (I, "hda.drv") and then mixerPID /= No_Process then
            declare
               Name : constant String := Instance_Text (I, "hda.drv");
            begin
               instances (I).Child := spawnFromBootStorage ("hda.drv");
               instances (I).PID := PID_Of (instances (I).Child);
               if instances (I).PID /= No_Process then
                  --  Chosen first: its vector is steered to that CPU.
                  steerInterrupts (instances (I).Child, "hda.drv");
                  --  Each period interrupt is taken in real time.
                  if not Give_Declared_Scheduling (instances (I).Child) then
                     Warnings.Warn ("devmgr: " & Name & " declares no real-time reservation");
                  end if;
                  setupHDA (I);
                  if Mixer_Output /= 0 then
                     DL.Withhold (instances (I).Child, "registration");
                  end if;
                  Give_Logstore (instances (I).Child, Next_Log_Issuance);
                  if DL.Start (instances (I).Child) then
                     debugPrint ("devmgr: " & Name & " started" & LF);
                     if not waitReady (instances (I).PID) then
                        instances (I).PID := No_Process;
                     end if;
                  else
                     instances (I).PID := No_Process;
                  end if;
                  if instances (I).PID /= No_Process and then Mixer_Output = 0 then
                     Mixer_Output := I;
                     Warnings.Inform ("devmgr: " & Name & " is the mixer's output");
                  elsif instances (I).PID /= No_Process then
                     Warnings.Inform ("devmgr: " & Name & " started; the mixer plays to " &
                                      Location_Text (inventory (Mixer_Output).location));
                  end if;
               end if;
            end;
         end if;
      end loop;

      if mixerPID /= No_Process then
         if Mixer_Output /= 0 then
            --  The mixer reaches its HDA driver.
            DL.Give (mixerChild, "hda",
                     H.Copy (DL.Mailbox (instances (Mixer_Output).Child), H.Read_Write));
         else
            --  Mixer without HDA (no audio hardware found)
            DL.Withhold (mixerChild, "hda");
         end if;
      end if;
   end;

   if mixerPID /= No_Process then
      --  mixer.svc may reserve real-time CPU for one audio period.
      if not Give_Declared_Scheduling (mixerChild) then
         Warnings.Warn ("devmgr: mixer.svc declares no real-time reservation");
      end if;
      Give_Logstore (mixerChild, DLI.Fixed (DLI.Mixer));
      if DL.Start (mixerChild) then
         debugPrint ("devmgr: mixer started" & LF);
         if not waitReady (mixerPID) then
            mixerPID := No_Process;
         end if;
      else
         mixerPID := No_Process;
      end if;
   end if;

   -----------------------------------------------------------------------
   -- Phase 5: Spawn procmgr
   -- Disk drivers already waited in Phase 2 / 2e, no duplicate wait needed.
   -----------------------------------------------------------------------
   --  procmgr's programs may be on USB storage (the live images' @cd:0);
   --  on installed SSD boots @system is already mounted, so do not stall on
   --  slow xHCI hubs before starting procmgr and desktop.
   if not Installed_System_Storage_Ready then
      Await_XHCI_Bring_Ups;
   end if;
   procmgrChild := spawnFromBootStorage ("procmgr.svc");
   procmgrPID := PID_Of (procmgrChild);
   if procmgrPID /= No_Process then
      --  procmgr's handles (Launch_Configuration.Process_Manager_Handles),
      --  placed through its CSPACE before it runs: process authority over
      --  every process it launches, the service roles it hands its
      --  children (it narrows them per child), untagged endpoints with
      --  Grant to the services devmgr started (it badges copies per
      --  child), the network policy endpoint, devmgr's launcher endpoint
      --  (render admission, service exchange) and the boot framebuffer.
      declare
         C : constant DL.Child := procmgrChild;
         function Endpoint_Of (Child : DL.Child; Alive : Boolean) return Unsigned_64 is
           (if Alive then DL.Place (C, H.Copy (DL.Mailbox (Child), Read_Write_Grant)) else 0);
         Handles : constant LC.Process_Manager_Handles :=
           (Self           => HC.Table_Word (DL.Child_Self (C)),
            Self_Process   => HC.Table_Word (DL.Child_Self_Process (C)),
            Self_Recv      => HC.Table_Word (DL.Child_Self_Recv (C)),
            Self_Grantable => DL.Place (C, H.Copy (DL.Mailbox (C), Read_Write_Grant)),
            Process_Root   => DL.Place (C, H.Copy (Root.Process_Root,
                                (Read | Write | Execute | Grant => True, others => False))),
            Registration   => DL.Place (C, H.Narrowed (Root.Notifications, H.Write_Only,
                                                       DRIVER_PROCMGR, 1)),
            Notifications  => DL.Place (C, H.Copy (Root.Notifications, Read_Write_Grant)),
            Filesystem     => Endpoint_Of (filesystemChild, filesystemPID /= No_Process),
            Config         => Endpoint_Of (configChild, configPID /= No_Process),
            Netstack       => Endpoint_Of (netstackChild, netstackPID /= No_Process),
            Network_Policy =>
              (if netstackPID /= No_Process
               then DL.Place (C, H.Badged (DL.Mailbox (netstackChild), H.Read_Write,
                                          CuBit.Network_Authority.Policy_Authority_Tag))
               else 0),
            Mixer          => Endpoint_Of (mixerChild, mixerPID /= No_Process),
            Device_Manager => DL.Place (C, H.Badged (Root.Self_Grantable, H.Read_Write,
                                                     Intel_GPU_Broker_Request.Authority_Tag)),
            Ready          => DL.Place (C, H.Copy (Root.Self_Grantable, H.Read_Write)),
            Framebuffer    =>
              (if bootFramebuffer.Bytes /= 0
                 and then Devmgr_Authority.Covered (bootFramebuffer.First, bootFramebuffer.Bytes)
               --  With Grant: procmgr copies it, narrowed, to each
               --  requester (a copy needs Grant on its source).
               then DL.Place (C, Devmgr_Authority.Device_Copy
                                   (bootFramebuffer.First, bootFramebuffer.Bytes, Read_Write_Grant))
               else 0),
            --  Inventory queries ("device-manager" requests): untagged,
            --  with Grant so procmgr can hand narrowed copies on.
            Device_Inspection => DL.Place (C, H.Copy (Root.Self_Grantable, Read_Write_Grant)),
            --  The firmware snapshot reader, with Grant: procmgr installs a
            --  read-only copy only where the startup plan approves a
            --  declared request (Firmware_Snapshot_ABI).
            Firmware_Snapshot =>
              DL.Place (C, H.Copy (Root.Firmware_Snapshot_Root,
                                   (Read | Grant => True, others => False))),
            --  The platform power object, with Grant: procmgr installs a
            --  Write-only copy only where the startup plan approves a
            --  declared request (Platform_Power_ABI, KERN-004). devmgr
            --  never calls it.
            Platform_Power =>
              DL.Place (C, H.Copy (Root.Platform_Power_Root,
                                   (Write | Grant => True, others => False))),
            --  The kernel trace object, with Grant: procmgr installs a
            --  Write-only copy only where the startup plan approves a
            --  declared request (Trace_ABI, the benchmarks). devmgr never
            --  calls it.
            Trace =>
              DL.Place (C, H.Copy (Root.Trace_Root,
                                   (Write | Grant => True, others => False))),
            --  The process-list object (Process_List_ABI), Read only:
            --  procmgr is its only holder. devmgr never calls it.
            Process_List =>
              DL.Place (C, H.Copy (Root.Process_List_Root,
                                   (Read => True, others => False))),
            --  The test console object, with Grant: procmgr installs a
            --  Write-only copy only where the startup plan approves a
            --  declared request (Test_Console_ABI: test builds' logstore).
            --  devmgr never calls it.
            Test_Console =>
              DL.Place (C, H.Copy (Root.Test_Console_Root,
                                   (Write | Grant => True, others => False))),
            --  The VM creation authority, with Grant: procmgr, the root
            --  issuer of VM creation (VMM-001, docs/hypervisor.md),
            --  installs a Write-only copy only where the startup plan
            --  approves a declared request. devmgr never calls it.
            VM_Create =>
              DL.Place (C, H.Copy (Root.VM_Create_Root,
                                   (Write | Grant => True, others => False))),
            --  Real-time CPU for programs (SCHED-001, app audio threads):
            --  devmgr's root narrowed to the most one program's reservation
            --  may take, with Grant. procmgr installs a narrower copy where
            --  a manifest declares a (request-scheduling ...) within it;
            --  the kernel's admission still bounds the system total.
            Scheduling =>
              DL.Place (C, H.Narrowed (Root.Scheduling_Root, (Grant => True, others => False),
                                       Budget => Program_Realtime_Budget_Us,
                                       Period => Program_Realtime_Period_Us)),
            --  Trust Domain root control (CTX-001, Domain_ABI): procmgr is its
            --  sole policy-plane holder. devmgr never calls it.
            Domain_Root =>
              DL.Place (C, H.Copy (Root.Domain_Root, Read_Write_Grant)),
            --  Hot-swappable kernel upgrade authority (Kernel_Upgrade_ABI):
            --  procmgr holds it and delegates it to com.cubit.snapshots.
            Kernel_Upgrade =>
              DL.Place (C, H.Copy (Root.Kernel_Upgrade_Root, Read_Write_Grant)));
      begin
         if not LC.Process_Handles_Well_Formed (Handles) then
            debugPrint ("devmgr: procmgr handles incomplete; boot denied" & LF);
            DL.Abandon (C);
            procmgrPID := No_Process;
         else
            --  The boot framebuffer's pages and procmgr's handles.
            DL.Set_Payload
              (C, LC.Encode (LC.Process_Manager_Configuration'
                   (Framebuffer => bootFramebuffer, Handles => Handles)));
         end if;
      end;
   end if;
   if procmgrPID /= No_Process then
      sendWildcardACL (procmgrPID);
      sendWildcardACLConfig (procmgrPID);
      if DL.Start (procmgrChild) then
         debugPrint ("devmgr: procmgr started" & LF);
         CMOS_Bootstrap_Open := True;
         if not waitReady (procmgrPID) then
            procmgrPID := No_Process;
         end if;
         CMOS_Bootstrap_Open := False;
      else
         procmgrPID := No_Process;
      end if;
   end if;
   -- Do not expose the viewer's request to waitReady's startup-only handler.
   -- Its first call may now queue until the normal receive loop below.
   if GPU_Viewer_Ready and then not DL.Resume (GPU_Viewer_Child) then
      DL.Abandon (GPU_Viewer_Child);
      GPU_Viewer_Ready := False;
   end if;
   Report_GPU;
   debugPrint ("devmgr: startup complete, entering service loop" & LF);
   OK := True;
   end Init_Devmgr;

   procedure On_Devmgr_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean)
   is
      use type CuBit.Control_Events.Event_Kind;
      use type CuBit.Control_Events.Control_Kind;
   begin
      if Item.Kind = CuBit.Control_Events.Control
        and then Item.Control = CuBit.Control_Events.Stop
      then
         Done := True;
      end if;
   end On_Devmgr_Event;

   procedure Tick_Devmgr
     (Now  : Fnd.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
      Now_Ms : constant Unsigned_64 := Unsigned_64 (Now);
   begin
      -- One completion, one admission step and one request per iteration:
      -- incoming device traffic cannot starve pending GPU launch completion.
      Forward_Launch_Refusals;
      Warnings.Pump;
      Sources.Pump;
      --  PWR-003: the root stop's driver stage takes its children's exits
      --  itself (they are not logged twice), and nothing starts after it.
      Devmgr_Driver_Stops.Step (Now_Ms);
      if STP."=" (Devmgr_Driver_Stops.Phase, STP.Not_Asked) then
         Log_Child_Exits (Now_Ms);
         --  Admitted ACPI devices' drivers (Launch_Pending_ACPI): here, between
         --  requests, never inside the request that admitted the device.
         Launch_Pending_ACPI;
         --  Queued HID offers (Launch_Pending_HID): the same, never inside
         --  the offer's request.
         Launch_Pending_HID;
      end if;
      GPU_Launch.Step (GPU_Launches, Now_Ms);
      if GPU_Launch.Has_Pending_Command (GPU_Launches) then
         Ring_Intel_Control;
      end if;
      Pump_USB_Disks (Now_Ms);
      Intel_Allocation_Growth.Step (Intel_Allocations);
      --  acpi.svc's startup facts, when it woke devmgr (Pump_ACPI).
      Pump_ACPI;
   end Tick_Devmgr;

   procedure Before_Sleep_Devmgr
     (Skip_Sleep  : out Boolean;
      From        : out Process_ID;
      Request     : out Message;
      Got_Request : out Boolean;
      Done        : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      From        := No_Process;
      Request     := NULL_MESSAGE;
      Got_Request := False;
      Skip_Sleep  := GPU_Launch.Runnable (GPU_Launches)
        or else Intel_Allocation_Growth.Pending (Intel_Allocations)
        or else ACPI_Has_Work (CuBit.Monotonic.Milliseconds);
   end Before_Sleep_Devmgr;

   function Next_Devmgr_Deadline
     (Now : Fnd.Milliseconds) return Fnd.Milliseconds
   is
      Now_Ms    : constant Unsigned_64 := Unsigned_64 (Now);
      Stop_Wake : constant Unsigned_64 := Devmgr_Driver_Stops.Wake_At;
      Stop_Or_Max : constant Unsigned_64 :=
        (if Stop_Wake = 0 then Unsigned_64'Last else Stop_Wake);
      Warn_Wake : constant Unsigned_64 :=
        (if Warnings.Pending
            and then Now_Ms <= Unsigned_64'Last - Warnings.Pump_Interval_Ms
         then Now_Ms + Warnings.Pump_Interval_Ms
         else Unsigned_64'Last);
   begin
      return Fnd.Milliseconds
        (Unsigned_64'Min
           (ACPI_Next_Wake,
            Unsigned_64'Min
              (Devmgr_USB_Disks.Next_Wake (USB_Disks),
               Unsigned_64'Min
                 (Stop_Or_Max,
                  Unsigned_64'Min
                    (GPU_Launch.Next_Deadline (GPU_Launches), Warn_Wake)))));
   end Next_Devmgr_Deadline;

   procedure Quiesce_Devmgr is
   begin
      Devmgr_Driver_Stops.Step (Unsigned_64 (FRT.Now_Ms));
      Warnings.Pump;
      Sources.Pump;
      CuBit.Console_Route.Flush;
   end Quiesce_Devmgr;

   procedure Handle_Devmgr_Request
     (from : Process_ID;
      msg  : Message;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
      ret : Unsigned_64;
      pragma Unreferenced (ret);
   begin
      if Generic_Report (from, msg) then
         null;
      elsif XHCI_Report (from, msg) then
         null;
      elsif ACPI_Report (from, msg) then
         null;
      elsif HID_Report (from, msg) then
         null;
      elsif msg.tag.label = CuBit.Child_Specs.Watch_Actions_Operation
        and then procmgrPID /= No_Process and then from = procmgrPID
        and then msg.authorityTag = Intel_GPU_Broker_Request.Authority_Tag
      then
         declare
            package N renames CuBit.Handles.Notifications;
            Taken : constant IPC.Received_Handles := IPC.Take_Offered (from, 1);
            Accepted : IPC.Accepted_Waker;
            Ignore_Close : Boolean;
            Ignore_C : IPC.Close_Result;
            pragma Unreferenced (Ignore_Close, Ignore_C);
         begin
            if Taken.Count = 1 then
               Accepted := IPC.Accept_Waker (IPC.Carried_At (Taken, 1));
               if Accepted.OK then
                  if N.Valid (Procmgr_Action_Waker) then
                     Ignore_Close := N.Close (Procmgr_Action_Waker);
                  end if;
                  Procmgr_Action_Waker := Accepted.Value;
                  ret := reply (from, (tag => (label => REPLY_OK, length => 0,
                                               protocol => 0, ipc => <>, reserved => 0),
                                       authorityTag => 0, words => [others => 0], senderDomain => <>));
                  if Pending_HID_Kind /= 0 and then not Pending_HID_Taken then
                     Ring_Procmgr_Actions;
                  end if;
               else
                  Ignore_C := IPC.Close (IPC.Carried_At (Taken, 1));
                  ret := reply (from, (tag => (label => REPLY_ERR, length => 0,
                                               protocol => 0, ipc => <>, reserved => 0),
                                       authorityTag => 0, words => [others => 0], senderDomain => <>));
               end if;
            else
               for J in 1 .. Taken.Count loop
                  Ignore_C := IPC.Close (IPC.Carried_At (Taken, J));
               end loop;
               ret := reply (from, (tag => (label => REPLY_ERR, length => 0,
                                            protocol => 0, ipc => <>, reserved => 0),
                                    authorityTag => 0, words => [others => 0], senderDomain => <>));
            end if;
         end;
      elsif msg.tag.label = CuBit.Child_Specs.Take_Action_Operation
        and then procmgrPID /= No_Process and then from = procmgrPID
        and then msg.authorityTag = Intel_GPU_Broker_Request.Authority_Tag
      then
         if Pending_HID_Kind /= 0 and then not Pending_HID_Taken then
            Pending_HID_Taken := True;
            declare
               Rep : constant Message :=
                 (tag => (label => REPLY_OK, length => 4,
                          protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0,
                  words => [Pending_HID_Kind, Pending_HID_Word1,
                            Pending_HID_Word2, Pending_HID_Token], senderDomain => <>);
               Saved : IPC.Saved_Reply;
            begin
               if Pending_HID_Kind = CuBit.Child_Specs.Action_Start
                 and then CuBit.Handles.Memory_Objects.Valid (CuBit.Child_Starts.Request_Memory)
               then
                  Saved := IPC.Save_Reply;
                  if Saved.Saved then
                     declare
                        Rep_Res : constant IPC.Reply_Result := IPC.Reply_Saved_With
                          (Saved.Handle, Rep,
                           [1 => IPC.Copied
                             (CuBit.Handles.Memory_Objects.Copy
                                (CuBit.Child_Starts.Request_Memory, H.Read_Only))]);
                        pragma Unreferenced (Rep_Res);
                     begin
                        null;
                     end;
                  else
                     ret := reply (from, Rep);
                  end if;
               else
                  ret := reply (from, Rep);
               end if;
            end;
         else
            ret := reply (from, (tag => (label => REPLY_ERR, length => 0,
                                         protocol => 0, ipc => <>, reserved => 0),
                                 authorityTag => 0, words => [others => 0], senderDomain => <>));
         end if;
      elsif msg.tag.label = CuBit.Child_Specs.Action_Receipt_Operation
        and then procmgrPID /= No_Process and then from = procmgrPID
        and then msg.authorityTag = Intel_GPU_Broker_Request.Authority_Tag
      then
         declare
            Taken : constant IPC.Received_Handles := IPC.Take_Offered (from, 1);
            Sink : H.Endpoint := H.No_Endpoint;
            Ignore_C : IPC.Close_Result;
            pragma Unreferenced (Ignore_C);
         begin
            if Taken.Count = 1 then
               declare
                  Accepted : constant IPC.Accepted_Endpoint :=
                    IPC.Accept_Endpoint (IPC.Carried_At (Taken, 1));
               begin
                  if Accepted.OK then
                     Sink := Accepted.Value;
                  else
                     Ignore_C := IPC.Close (IPC.Carried_At (Taken, 1));
                  end if;
               end;
            else
               for J in 1 .. Taken.Count loop
                  Ignore_C := IPC.Close (IPC.Carried_At (Taken, J));
               end loop;
            end if;
            Pending_HID_Kind := 0;
            Pending_HID_Taken := False;
            HID_Start_Receipt
              (Token => msg.words (0),
               Label => Unsigned_32 (msg.words (1) and 16#FFFF_FFFF#),
               Word0 => msg.words (2),
               Word1 => msg.words (3),
               Sink  => Sink);
            ret := reply (from, (tag => (label => REPLY_OK, length => 0,
                                         protocol => 0, ipc => <>, reserved => 0),
                                 authorityTag => 0, words => [others => 0], senderDomain => <>));
         end;
      elsif msg.tag.label = Intel_GPU_Broker_Request.Watch_Control_Label
        and then Is_Render_Control_Driver (from, msg.authorityTag)
      then
         declare
            package N renames CuBit.Handles.Notifications;
            Taken : constant IPC.Received_Handles := IPC.Take_Offered (from, 1);
            Accepted : IPC.Accepted_Waker;
            Ignore_Close : Boolean;
            Ignore_C : IPC.Close_Result;
            pragma Unreferenced (Ignore_Close, Ignore_C);
         begin
            if Taken.Count = 1 then
               Accepted := IPC.Accept_Waker (IPC.Carried_At (Taken, 1));
               if Accepted.OK then
                  if N.Valid (Intel_Control_Waker) then
                     Ignore_Close := N.Close (Intel_Control_Waker);
                  end if;
                  Intel_Control_Waker := Accepted.Value;
                  ret := reply (from, (tag => (label => REPLY_OK, length => 0,
                                               protocol => 0, ipc => <>, reserved => 0),
                                       authorityTag => 0, words => [others => 0], senderDomain => <>));
                  if GPU_Launch.Has_Pending_Command (GPU_Launches) then
                     Ring_Intel_Control;
                  end if;
               else
                  Ignore_C := IPC.Close (IPC.Carried_At (Taken, 1));
                  ret := reply (from, (tag => (label => REPLY_ERR, length => 0,
                                               protocol => 0, ipc => <>, reserved => 0),
                                       authorityTag => 0, words => [others => 0], senderDomain => <>));
               end if;
            else
               for J in 1 .. Taken.Count loop
                  Ignore_C := IPC.Close (IPC.Carried_At (Taken, J));
               end loop;
               ret := reply (from, (tag => (label => REPLY_ERR, length => 0,
                                            protocol => 0, ipc => <>, reserved => 0),
                                    authorityTag => 0, words => [others => 0], senderDomain => <>));
            end if;
         end;
      elsif msg.tag.label = Intel_GPU_Broker_Request.Take_Control_Label
        and then Is_Render_Control_Driver (from, msg.authorityTag)
      then
         declare
            Cmd_Token : Unsigned_64 := 0;
            Cmd_Words : Intel_Render_Admission.Words := [others => 0];
            Found : Boolean := False;
            Slot : Protocol_Flags := 0;
         begin
            for Attempt in Natural range 0 .. Natural (Intel_Control_Slot_Count) - 1 loop
               declare
                  Candidate : constant Protocol_Flags :=
                    Protocol_Flags (((Natural (Intel_Control_Cursor) - 1 + Attempt)
                      mod Natural (Intel_Control_Slot_Count)) + 1);
               begin
                  if Intel_Control_Tokens (Candidate) = 0 then
                     Slot := Candidate;
                     Intel_Control_Cursor :=
                       Protocol_Flags ((Natural (Candidate) mod Natural (Intel_Control_Slot_Count)) + 1);
                     exit;
                  end if;
               end;
            end loop;
            if Slot /= 0 then
               GPU_Launch.Take_Command (GPU_Launches, Cmd_Token, Cmd_Words, Found);
            end if;
            if Found and then Slot /= 0 then
               Intel_Control_Tokens (Slot) := Cmd_Token;
               ret := reply (from,
                 (tag => (label => Intel_GPU_Broker_Request.Control_Label, length => 4,
                          protocol => Slot, ipc => <>, reserved => 0),
                  authorityTag => 0,
                  words => [Cmd_Words (0), Cmd_Words (1), Cmd_Words (2), Cmd_Words (3)], senderDomain => <>));
            else
               ret := reply (from, (tag => (label => REPLY_ERR, length => 0,
                                            protocol => 0, ipc => <>, reserved => 0),
                                    authorityTag => 0, words => [others => 0], senderDomain => <>));
            end if;
         end;
      elsif msg.tag.label = Intel_GPU_Broker_Request.Answer_Control_Label
        and then Is_Render_Control_Driver (from, msg.authorityTag)
      then
         declare
            Slot : constant Protocol_Flags := msg.tag.protocol;
            Tok : Unsigned_64 := 0;
            Consumed : Boolean := False;
         begin
            if Slot in Intel_Control_Tokens'Range and then Intel_Control_Tokens (Slot) /= 0 then
               Tok := Intel_Control_Tokens (Slot);
               Intel_Control_Tokens (Slot) := 0;
               GPU_Launch.Complete
                 (GPU_Launches, Tok, To_Word (from), True,
                  [msg.words (0), msg.words (1), msg.words (2), msg.words (3)],
                  CuBit.Monotonic.Milliseconds, Consumed);
               pragma Unreferenced (Consumed);
               ret := reply (from, (tag => (label => REPLY_OK, length => 0,
                                            protocol => 0, ipc => <>, reserved => 0),
                                    authorityTag => 0, words => [others => 0], senderDomain => <>));
            else
               ret := reply (from, (tag => (label => REPLY_ERR, length => 0,
                                            protocol => 0, ipc => <>, reserved => 0),
                                    authorityTag => 0, words => [others => 0], senderDomain => <>));
            end if;
         end;
      elsif msg.tag.label = Virtio_Venus_DMA_Query_Label
        and then Virtio_Venus_Enabled and then virtioGpuPID /= No_Process
        and then from = virtioGpuPID and then msg.authorityTag = Virtio_Ready_Tag
      then
         ret := reply (from,
           (tag => (label => REPLY_OK, length => 4,
                    protocol => 0, ipc => <>, reserved => 0),
            authorityTag => 0,
            words => [Virtio_Venus_DMA_Phys, Virtio_Venus_DMA_Bytes,
                      VIRTIO_VENUS_DMA_VIRT_BASE, 0],
            senderDomain => <>));
      elsif msg.tag.label = Intel_GPU_Broker_Request.Label then
         declare
            ID         : GPU_Launch.Ticket;
            Launch_Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
         begin
            GPU_Launch.Begin_Request
              (GPU_Launches, To_Word (procmgrPID), To_Word (from), msg.authorityTag, msg,
               Launch_Now,
               (if Launch_Now > Unsigned_64'Last - 5_000 then Launch_Now
                else Launch_Now + 5_000), ID);
            --  Why a render session (Desktop's GPU rendering) will be
            --  refused, for the bring-up photo; intel-gpu's own stage lines
            --  say why it refuses one when it runs.
            if (not intelDev.found and then not radeonDev.found and then not Virtio_Venus_Enabled)
              or else (Intel_Inspection_PID = No_Process and then Radeon_PID = No_Process
                       and then (not Virtio_Venus_Enabled or else virtioGpuPID = No_Process))
            then
               Warnings.Inform ("devmgr: render admission refused: " &
                 (if not intelDev.found and then not radeonDev.found and then not Virtio_Venus_Enabled
                  then "no supported GPU bound (software rendering)"
                  else "GPU driver not running (software rendering)"));
            elsif ID = 0 then
               Warnings.Inform ("devmgr: render admission refused: request not admissible");
            end if;
            if ID = 0 then
               ret := reply (from,
                 (tag => (label => Intel_GPU_Broker_Request.Label, length => 4,
                          protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0,
                  words => [Intel_GPU_Broker_Request.Version,
                            Intel_GPU_Broker_Request.Rejected,
                            msg.words (3), msg.words (1)], senderDomain => <>));
            end if;
         end;
      elsif msg.tag.label in STP.Driver_Stop_Operation | STP.Driver_Status_Operation
        and then procmgrPID /= No_Process and then from = procmgrPID
        and then msg.authorityTag = Intel_GPU_Broker_Request.Authority_Tag
      then
         --  PWR-003: procmgr's root stop asks devmgr to stop its drivers
         --  (answered at once), then polls how far it is.
         declare
            Answer : Message := NULL_MESSAGE;
            Asked : Natural := 0;
            Receipt : STP.Driver_Receipt := STP.Driver_Malformed;
         begin
            Answer.tag := (label => msg.tag.label, length => STP.Driver_Reply_Words,
                           protocol => 0, ipc => <>, reserved => 0);
            Answer.words (STP.Reply_Request_Word) := msg.words (STP.Request_Word);
            if msg.tag.label = STP.Driver_Stop_Operation then
               if msg.tag.length = STP.Driver_Request_Words
                 and then msg.words (STP.Request_Word) /= 0
                 and then STP.Valid_Grace (msg.words (STP.Driver_Grace_Word))
               then
                  Devmgr_Driver_Stops.Begin_Stop
                    (STP.Grace_Ms (msg.words (STP.Driver_Grace_Word)), procmgrPID,
                     msg.words (STP.Keep_Tail_Word) = STP.Keep_Tail,
                     CuBit.Monotonic.Milliseconds, Asked, Receipt);
               end if;
               debugPrint ("devmgr: shutdown: procmgr asks to stop the drivers: " &
                           STP.Driver_Receipt'Image (Receipt) & "," & Natural'Image (Asked) & " asked" & LF);
               Answer.words (STP.Receipt_Word) := STP.Driver_Receipt'Enum_Rep (Receipt);
               Answer.words (STP.Asked_Word) := Unsigned_64 (Asked);
            else
               Answer.words (STP.Phase_Word) := STP.Driver_Phase'Enum_Rep (Devmgr_Driver_Stops.Phase);
               Answer.words (STP.Driver_Counts_Word) := Devmgr_Driver_Stops.Counts_Word;
            end if;
            --  ABI-002: devmgr's stop lines reach logstore before procmgr
            --  hears the receipt or the phase, so procmgr's later lines
            --  (and the console mirror) follow them.
            CuBit.Console_Route.Flush;
            ret := reply (from, Answer);
         end;
      elsif msg.tag = (label => CuBit.Service_Exchange.Endpoint_Request, length => 1, protocol => 0, ipc => Accepting, reserved => 0)
        and then procmgrPID /= No_Process and then from = procmgrPID
        and then msg.authorityTag = Intel_GPU_Broker_Request.Authority_Tag
      then
         --  procmgr asks for the endpoint of a service devmgr started
         --  (an untagged copy with Grant, so it can badge copies for its
         --  children); only a running provider registered for the role.
         declare
            Role : constant Unsigned_64 := msg.words (0);
            Provider : constant H.Endpoint :=
              (if Role <= Unsigned_64 (Unsigned_32'Last)
                 and then Registered_Driver (Role) /= No_Process
               then DL.Service_Of (Unsigned_32 (Role)) else H.No_Endpoint);
         begin
            if not H.Valid (Provider) or else
              not Answer_With (from, [Role, 0, 0, 0], 1, H.Copy (Provider, Read_Write_Grant))
            then
               Refuse (from, Answered => H.Valid (Provider));
            end if;
         end;
      elsif msg.tag = (label => CuBit.Service_Exchange.Endpoint_Request,
                       length => CuBit.Service_Exchange.Provider_Request_Words, protocol => 0,
                       ipc => Accepting, reserved => 0)
        and then procmgrPID /= No_Process and then from = procmgrPID
        and then msg.authorityTag = Intel_GPU_Broker_Request.Authority_Tag
      then
         --  procmgr asks for one named provider's endpoint (a Start_Child
         --  binding devmgr gave, SUP-001): only a driver devmgr launched
         --  that serves its device (Provider_Mailbox).
         declare
            Role : constant Unsigned_64 := msg.words (CuBit.Service_Exchange.Role_Word);
            Provider : constant H.Endpoint :=
              Provider_Mailbox (From_Word (msg.words (CuBit.Service_Exchange.Provider_Word)));
         begin
            if not H.Valid (Provider) or else
              not Answer_With (from, [Role, 0, 0, 0], 1, H.Copy (Provider, Read_Write_Grant))
            then
               Warnings.Warn ("devmgr: procmgr asked for the endpoint of provider " &
                              Hex (msg.words (CuBit.Service_Exchange.Provider_Word)) & " (role" &
                              Unsigned_64'Image (Role) & "): " &
                              (if H.Valid (Provider) then "not given" else "no serving driver of devmgr's"));
               Refuse (from, Answered => H.Valid (Provider));
            end if;
         end;
      elsif msg.tag.label = ACPI_PCI_Window_Exchange.Request_Label then
         -- The broker checks the full header, kernel badge, opaque sender,
         -- copied MCFG and freshly inspected root before deriving anything.
         declare
            R : Devmgr_PCI_Broker.Observation;
         begin
            Devmgr_PCI_Broker.Serve (from, msg, Root.Firmware_Snapshot_Root, R);
            Warnings.Inform
              ("devmgr: stage pci-window " &
               (if R.Status = ACPI_PCI_Window_Exchange.Granted then "ok " else "fail ") &
               ACPI_PCI_Window_Exchange.Disposition'Image (R.Status) &
               " peer=" & Process_ID'Image (R.Reader) &
               " seg=" & ACPI_PCI_Window_Exchange.Segment_Number'Image (R.Request.Key.Segment) &
               " bus=" & ACPI_PCI_Window_Exchange.Bus_Number'Image (R.Request.Key.Bus) &
               " record=" & ACPI_PCI_Window_Exchange.Record_ID'Image (R.Record_Number) &
               " delivery=" & Devmgr_PCI_Broker.C.Delivery'Image (R.Delivery));
         end;
      elsif msg.tag = (label => CuBit.ACPI_Window_Exchange.Window_Request,
                       length => CuBit.ACPI_Window_Exchange.Request_Words, protocol => 0,
                       ipc => Accepting, reserved => 0)
        and then procmgrPID /= No_Process and then from = procmgrPID
        and then msg.authorityTag = Intel_GPU_Broker_Request.Authority_Tag
      then
         Give_ACPI_Window (from, msg);
      elsif msg.tag = (label => CuBit.ACPI_Window_Exchange.Memory_Window_Request,
                       length => CuBit.ACPI_Window_Exchange.Request_Words, protocol => 0,
                       ipc => Accepting, reserved => 0)
        and then procmgrPID /= No_Process and then from = procmgrPID
        and then msg.authorityTag = Intel_GPU_Broker_Request.Authority_Tag
      then
         Give_ACPI_Memory_Window (from, msg);
      elsif msg.tag = (label => CuBit.ACPI_Window_Exchange.SCI_Request,
                       length => CuBit.ACPI_Window_Exchange.SCI_Request_Words, protocol => 0,
                       ipc => Accepting, reserved => 0)
        and then procmgrPID /= No_Process and then from = procmgrPID
        and then msg.authorityTag = Intel_GPU_Broker_Request.Authority_Tag
      then
         Give_ACPI_SCI (from);
      elsif msg.tag = (label => CuBit.ACPI_Window_Exchange.Pool_Request,
                       length => CuBit.ACPI_Window_Exchange.Pool_Request_Words, protocol => 0,
                       ipc => Accepting, reserved => 0)
        and then procmgrPID /= No_Process and then from = procmgrPID
        and then msg.authorityTag = Intel_GPU_Broker_Request.Authority_Tag
      then
         Give_ACPI_Pool (from);
      elsif msg.tag = (label => FDX.Data_Window_Request,
                       length => FDX.Request_Words, protocol => 0,
                       ipc => Accepting, reserved => 0)
      then
         Serve_Data_Window (from, msg);
      elsif msg.tag = (label => CuBit.Platform_Pool_Exchange.Pool_Request,
                       length => CuBit.Platform_Pool_Exchange.Request_Words, protocol => 0,
                       ipc => Accepting, reserved => 0)
      then
         Serve_Pool (from, msg);
      elsif msg.tag = (label => CuBit.Disk_Install.Open_Disk,
                       length => CuBit.Disk_Install.Open_Words, protocol => 0,
                       ipc => Accepting, reserved => 0)
      then
         Open_Install_Disk (from, msg);
      elsif msg.tag.label = CuBit.Service_Exchange.Available
        and then msg.tag.length = 1
        and then procmgrPID /= No_Process and then from = procmgrPID
        and then msg.authorityTag = Intel_GPU_Broker_Request.Authority_Tag
      then
         --  procmgr offers the endpoint of a service it launched that devmgr
         --  uses: logstore (driver log publishers, its own warnings) and the
         --  desktop (the GPU viewer's binding). Others are not taken.
         declare
            Role : constant Unsigned_64 := msg.words (0);
            Taken : IPC.Carried;
            Offered : IPC.Accepted_Endpoint;
         begin
            if Role in DRIVER_LOGSTORE | DRIVER_DESKTOP | DRIVER_ACPI
                       | CuBit.Secrets_Protocol.Service_Role
              and then IPC.Offers (msg)
            then
               Taken := IPC.Carried_At (IPC.Take_Offered (from, 1), 1);
               Offered := IPC.Accept_Endpoint (Taken);
               if Offered.OK then
                  if Role = DRIVER_LOGSTORE then
                     if H.Valid (Logstore_Endpoint) then
                        Close_Quietly (Logstore_Endpoint);
                     end if;
                     Logstore_Endpoint := Offered.Value;
                  elsif Role = DRIVER_ACPI then
                     --  acpi.svc, badged for the Devices role: a new acpi.svc
                     --  is subscribed to and read afresh.
                     if H.Valid (ACPI_Endpoint) then
                        Close_Quietly (ACPI_Endpoint);
                     end if;
                     ACPI_Endpoint := Offered.Value;
                     Forget_ACPI;
                  elsif Role = CuBit.Secrets_Protocol.Service_Role then
                     if H.Valid (Secrets_Endpoint) then
                        Close_Quietly (Secrets_Endpoint);
                     end if;
                     Secrets_Endpoint := Offered.Value;
                  else
                     if H.Valid (Desktop_Endpoint) then
                        Close_Quietly (Desktop_Endpoint);
                     end if;
                     Desktop_Endpoint := Offered.Value;
                  end if;
               end if;
            end if;
            ret := reply (from, (tag => (label => REPLY_OK, length => 0,
                                         protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
                                 words => [others => 0], senderDomain => <>));
            --  After the reply: procmgr is not kept waiting while they spawn.
            if Role = DRIVER_LOGSTORE and then H.Valid (Logstore_Endpoint) then
               --  The children started before it, waiting to be introduced:
               --  after devmgr's registrar channel has told logstore who they
               --  are (and its own lines are bound), so their first records
               --  carry their names.
               Warnings.Pump;
               Sources.Pump;
               DL.Introduce (Unsigned_32 (DRIVER_LOGSTORE), Logstore_Endpoint);
               Launch_Pending_Generic;
            elsif Role = CuBit.Secrets_Protocol.Service_Role and then H.Valid (Secrets_Endpoint) then
               DL.Introduce (Unsigned_32 (CuBit.Secrets_Protocol.Service_Role), Secrets_Endpoint);
            end if;
         end;
      elsif msg.tag.label = CuBit.Late_Introduction.Await_Request
        and then msg.authorityTag = CuBit.Late_Introduction.Introducer_Tag
      then
         --  A child started before a service it declared optional asks to
         --  be introduced to it (CuBit.Late_Introduction).
         DL.Await (from, msg);
      elsif msg.tag.label = CuBit.Late_Introduction.Refresh_Wifi_Request
        and then msg.authorityTag = CuBit.Late_Introduction.Introducer_Tag
      then
         --  A Wi-Fi driver launched by devmgr asks for the current live
         --  wifi.svc endpoint after a live wifi.svc hot-swap.
         DL.Refresh_Wifi (from, msg);
      elsif msg.tag.label in CuBit.Channel_Protocol.OP_OPEN_PRODUCING | CuBit.Channel_Protocol.OP_OPEN_CONSUMING then
         --  devmgr accepts no channel (acpi.svc's host bridges are pulled,
         --  Pump_ACPI).
         ret := CuBit.Channels.Reply_Open (from, CuBit.Channels.Refusal_Reply (CuBit.Channel_Protocol.Not_Admitted));
      elsif msg.tag.label = CuBit.Channel_Protocol.OP_INTRODUCE then
         --  A driver asks to be introduced to the peer serving a channel
         --  contract (CuBit.Channels.Introduce). devmgr brokers one: input
         --  source rings (IPC-009). Only the input drivers devmgr launched
         --  get Desktop's endpoint, badged for input sources, the one badge
         --  Desktop admits a source ring through. devmgr maps nothing.
         declare
            use type CuBit.Channel_Contracts.Contract;
            --  A HID-over-I2C driver devmgr had procmgr start (its touchpad).
            function HID_Driver return Boolean is
            begin
               for K in 1 .. HID_Offer_Store.Length (HID_Offers) loop
                  declare
                     Item : constant HID_Offer := HID_Offer_Store.Element_At (HID_Offers, K);
                  begin
                     if Item.Driver = from and then Item.State in Offer_Releasing | Offer_Started then
                        return True;
                     end if;
                  end;
               end loop;
               return False;
            end HID_Driver;
            Input_Driver : constant Boolean :=
              from /= No_Process and then
              (from = ps2PID or else from = virtioInputPID or else Instance_Of (from, "xhci.drv") /= 0
               or else HID_Driver);
            Is_Introduce, Valid : Boolean;
            Wanted : CuBit.Channel_Contracts.Contract;
            Ignore_Connector : Unsigned_16;
            Why : CuBit.Channel_Protocol.Open_Refusal := CuBit.Channel_Protocol.Unknown_Type;
            Replied : Boolean := False;
         begin
            CuBit.Channels.Decode_Introduce (msg, Is_Introduce, Valid, Wanted, Ignore_Connector);
            if Valid and then Wanted = CuBit.Input_Rings.Contract and then msg.tag.ipc = Accepting then
               if not Input_Driver then
                  Why := CuBit.Channel_Protocol.Not_Admitted;
               elsif not H.Valid (Desktop_Endpoint) then
                  Why := CuBit.Channel_Protocol.No_Room;
               else
                  declare
                     Result : constant IPC.Reply_Result := IPC.Reply_With
                       (from, CuBit.Channels.Introduction_Reply,
                        [IPC.Copied (H.Badged (Desktop_Endpoint, Read_Write_Grant,
                                               CuBit.Input.Source_Ring_Tag))]);
                  begin
                     Replied := Result.Outcome /= IPC.Refused;
                  end;
               end if;
            end if;
            if not Replied then
               ret := reply (from, CuBit.Channels.Refusal_Reply (Why));
            end if;
         end;
      elsif msg.tag.label = GP.Desktop_Binding_Label then
         --  The GPU viewer asks for the desktop endpoint (accepting it in the
         --  reply): code 0 with the endpoint, 2 while there is no desktop.
         declare
            Code : Unsigned_64 := 1;
            Replied : Boolean := False;
         begin
            if GPU_Viewer_Ready and then from = GPU_Viewer_PID and then
              msg.authorityTag = GP.Viewer_Tag and then
              msg.tag = (label => GP.Desktop_Binding_Label, length => 4, protocol => 0, ipc => Accepting, reserved => 0) and then
              msg.words = [1, 0, 0, 0]
            then
               if GPU_Viewer_Desktop_Bound then Code := 0;
               elsif not H.Valid (Desktop_Endpoint) then Code := 2;
               else
                  declare
                     Result : constant IPC.Reply_Result := IPC.Reply_With
                       (from, (tag => (label => GP.Desktop_Binding_Label, length => 4,
                                       protocol => 0, ipc => <>, reserved => 0),
                               authorityTag => 0, words => [0, 1, 0, 0], senderDomain => <>),
                        [IPC.Copied (H.Copy (Desktop_Endpoint, H.Read_Write))]);
                  begin
                     Replied := Result.Outcome /= IPC.Refused;
                     GPU_Viewer_Desktop_Bound := Result.Outcome = IPC.Transferred;
                  end;
               end if;
            end if;
            if not Replied then
               ret := reply (from, (tag => (label => GP.Desktop_Binding_Label, length => 4,
                                            protocol => 0, ipc => <>, reserved => 0),
                 authorityTag => 0, words => [Code, 1, 0, 0], senderDomain => <>));
            end if;
         end;
      elsif msg.tag = (label => 16#022A#, length => 0, protocol => 0, ipc => Accepting, reserved => 0) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag and then msg.words = [0, 0, 0, 0]
      then
         --  One-page write authority for the GT forcewake request register.
         --  No PCI ports, GGTT, aperture, DMA or display ownership is granted.
         declare
            Config : Intel_GPU_PCI_Power.Configuration;
            Plan : Intel_GPU_Resources.Mapping_Plan;
            Answered : Boolean := False;
            use type Intel_GPU_Resources.Admission_Status;
            use type Intel_GPU_PCI_Power.Power_Status;
         begin
            if Intel_Config_Frozen and then intelDev.found and then
              Intel_Claim_Base /= 0 and then not Intel_Forcewake_Granted
            then
               for Byte in Config'Range loop
                  Config (Byte) := pciReadConfig8
                    (intelDev.bus, intelDev.slot, intelDev.func, Unsigned_8 (Byte));
               end loop;
               Plan := Intel_GPU_Resources.Plan_ADLN_Registers
                 (Intel_GPU_Probe.Alder_Lake_N,
                  pciReadConfig16 (intelDev.bus, intelDev.slot, intelDev.func, PCI_COMMAND),
                  pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 16#10#),
                  pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 16#14#),
                  16#A000#, 4096);
               if Intel_GPU_PCI_Power.Decode (Config) = Intel_GPU_PCI_Power.D0 and then
                 pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 0) =
                   Intel_Claim_Identity and then
                 Plan.Status = Intel_GPU_Resources.Admitted and then
                 Plan.Physical_Base >= Intel_Claim_Base and then
                 Plan.Physical_Base - Intel_Claim_Base = 16#A000#
               then
                  Answered := True;
                  if Devmgr_Authority.Covered (Plan.Physical_Base, PAGE_BYTES) and then
                    Answer_With (from, [others => 0], 0,
                      Devmgr_Authority.Device_Copy (Plan.Physical_Base, PAGE_BYTES, H.Read_Write))
                  then
                     Intel_Forcewake_Granted := True;
                     debugPrint ("devmgr: Intel forcewake page granted; PCI config frozen" & LF);
                  elsif not Devmgr_Authority.Covered (Plan.Physical_Base, PAGE_BYTES) then
                     Answered := False;
                  end if;
               end if;
            end if;
            Refuse (from, Answered);
         end;
      elsif msg.tag = (label => 16#022F#, length => 0, protocol => 0, ipc => <>, reserved => 0) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag and then msg.words = [0, 0, 0, 0]
      then
         declare
            Allowed, Valid : Boolean := False;
            Config : Intel_GPU_PCI_Power.Configuration;
            Plan : Intel_GPU_Resources.Mapping_Plan;
            use type Intel_GPU_Resources.Admission_Status;
            use type Intel_GPU_PCI_Power.Power_Status;
         begin
            if Intel_Config_Frozen and then intelDev.found and then
              Intel_GPU_ADLN_Devices.Supported_Identity (Intel_Claim_Identity) and then
              Intel_GPU_Display_Claim.Owner (Intel_Display_Ownership) = 0
            then
               for Byte in Config'Range loop
                  Config (Byte) := pciReadConfig8
                    (intelDev.bus, intelDev.slot, intelDev.func, Unsigned_8 (Byte));
               end loop;
               Plan := Intel_GPU_Resources.Plan_ADLN_Registers
                 (Intel_GPU_Probe.Alder_Lake_N,
                  pciReadConfig16 (intelDev.bus, intelDev.slot, intelDev.func, PCI_COMMAND),
                  pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 16#10#),
                  pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 16#14#),
                  0, 4096);
               Valid := Intel_GPU_PCI_Power.Decode (Config) = Intel_GPU_PCI_Power.D0 and then
                 pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 0) =
                   Intel_Claim_Identity and then Plan.Status = Intel_GPU_Resources.Admitted and then
                 Plan.Physical_Base = Intel_Claim_Base;
            end if;
            Intel_GPU_Display_Claim.Take
              (Intel_Display_Ownership, To_Word (Intel_Inspection_PID), To_Word (from),
               Badge_Valid => True, Device_Valid => Valid, Allowed => Allowed);
            -- Consume before replying, including lost replies. This designates
            -- the sole power-request manager; it grants NO writable MMIO and
            -- establishes NO hardware reference by itself. Any future power
            -- page grant must require this same retained owner.
            ret := reply (from,
              (tag => (label => (if Allowed then 16#F000# else 16#F001#),
                length => 0, protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
                words => [others => 0], senderDomain => <>));
         end;
      elsif msg.tag = (label => Intel_GPU_PCI_Interrupts.Disable_Request_Label, length => 0, protocol => 0, ipc => <>, reserved => 0) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag and then msg.words = [0, 0, 0, 0]
      then
         declare
            Status : Intel_IRQ_Disable.Result;
            use type Intel_IRQ_Disable.Result;
         begin
            Intel_IRQ_Active := Intel_Config_Frozen and then intelDev.found and then
              Intel_Reset_Authorized and then Intel_Forcewake_Granted and then
              Intel_GPU_Display_Claim.Owner (Intel_Display_Ownership) = To_Word (from);
            Intel_IRQ_Disable.Execute (Intel_IRQ_Active, Status);
            Intel_IRQ_Active := False;
            Intel_IRQ_Plan_Ready := False;
            declare
               Diff : constant Intel_IRQ_Disable.Byte_Diff :=
                 (if Status = Intel_IRQ_Disable.Complete
                  then Intel_IRQ_Disable.Last_Volatile
                  else Intel_IRQ_Disable.Last_Mismatch);
               Detail : constant String :=
                 (if Diff.Observed
                  then " offset=" & Hex (Unsigned_64 (Diff.Offset)) &
                       " expected=" & Hex (Unsigned_64 (Diff.Expected)) &
                       " actual=" & Hex (Unsigned_64 (Diff.Actual))
                  else "");
            begin
               if Status = Intel_IRQ_Disable.Complete then
                  if Diff.Observed then
                     Warnings.Inform ("devmgr: intel-gpu pci irq-disable complete (volatile change" &
                                      Detail & ")");
                  end if;
               else
                  Warnings.Warn ("devmgr: intel-gpu pci irq-disable failed status=" &
                                 Intel_IRQ_Disable.Result'Image (Status) & Detail);
               end if;
            end;
            -- Success is PCI control readback, NOT pending-vector drain.
            -- Repeated requests cannot replay a consumed executor after loss.
            ret := reply (from,
              (tag => (label => (if Status = Intel_IRQ_Disable.Complete then 16#F000# else 16#F001#),
                length => 0, protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
                words => [others => 0], senderDomain => <>));
         end;
      elsif msg.tag = (label => Intel_GPU_MSI_Enable.Request_Label, length => 1, protocol => 0, ipc => <>, reserved => 0) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag and then msg.words (1 .. 3) = [0, 0, 0]
      then
         --  DISP-000-irq / DISP-009: intel-gpu's MSI on, one allowlisted
         --  word write (Intel_GPU_MSI_Enable), once, after the PCI
         --  interrupt-disable executor and the driver's masked report.
         declare
            Data : Intel_GPU_PCI_Power.Configuration;
            Read_OK, Written : Boolean := False;
            Fresh : Intel_GPU_MSI_Enable.Plan := (Valid => False);
            Verdict : Intel_GPU_MSI_Enable.Decision;
            Owner : constant Boolean :=
              Intel_Config_Frozen and then intelDev.found and then Intel_Reset_Authorized and then
              Intel_GPU_Display_Claim.Owner (Intel_Display_Ownership) = To_Word (from);
            Attempted : constant Boolean := Intel_MSI_Enable_Attempted;
            use type Intel_IRQ_Disable.Phase;
            use type Intel_GPU_MSI_Enable.Decision;
         begin
            if Owner and then not Attempted then
               --  Consumed before any write: a lost reply cannot replay it.
               Intel_MSI_Enable_Attempted := True;
               Intel_IRQ_Active := True;
               Read_Intel_IRQ_Config (Data, Read_OK);
               Intel_IRQ_Active := False;
               Intel_IRQ_Plan_Ready := False;
               if Read_OK then
                  Fresh := Intel_GPU_MSI_Enable.Plan_Enable (Data);
               end if;
            end if;
            Verdict := Intel_GPU_MSI_Enable.Decide
              (Owner, Attempted, Intel_IRQ_Disable.State = Intel_IRQ_Disable.PCI_Disabled,
               msg.words (0), Fresh);
            if Verdict = Intel_GPU_MSI_Enable.Enable and then Fresh.Valid then
               if portOutp32 (Root.PCI_Ports, PCI_CONFIG_ADDR, Intel_Config_Address (Fresh.Offset)) = 0 and then
                 portOutp16 (Root.PCI_Ports, PCI_CONFIG_DATA + Unsigned_16 (Fresh.Offset mod 4), Fresh.After) = 0 and then
                 portOutp32 (Root.PCI_Ports, PCI_CONFIG_ADDR, Intel_Config_Address (Fresh.Offset)) = 0
               then
                  --  Read back: the control word holds exactly the plan.
                  Written := Unsigned_16 (Shift_Right
                    (portInp32 (Root.PCI_Ports, PCI_CONFIG_DATA), 8 * (Fresh.Offset mod 4)) and 16#FFFF#) =
                    Fresh.After;
               end if;
            end if;
            debugPrint ("devmgr: intel-gpu MSI enable " & Intel_GPU_MSI_Enable.Name (Verdict) &
              (if Verdict = Intel_GPU_MSI_Enable.Enable
               then (if Written then " (MSI control written and read back)" else " (write failed)")
               else "") & LF);
            ret := reply (from,
              (tag => (label => (if Written then 16#F000# else 16#F001#),
                length => 0, protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
                words => [others => 0], senderDomain => <>));
         end;
      elsif msg.tag = (label => Radeon_GPU_Boot.Enable_MSI_Label, length => 4,
                       protocol => 0, ipc => <>, reserved => 0)
        and then Radeon_PID /= No_Process and then from = Radeon_PID
        and then msg.authorityTag = Radeon_GPU_Boot.Ready_Tag
      then
         declare
            OK : Boolean := False;
         begin
            if radeonDev.found and then not Radeon_MSI_Enabled
              and then radeonInterrupts.Mode = MSI_Mode
              and then radeonInterrupts.Vectors.Valid
            then
               Radeon_MSI_Enabled := True;
               current := radeonInterrupts;
               Message_Functions.Program_MSI
                 (radeonInterrupts.Vectors.Head, radeonInterrupts.Vectors.Destination);
               Disable_INTx (radeonDev);
               OK := True;
               Warnings.Inform ("devmgr: radeon-gpu MSI enabled vector=" &
                 Integer'Image (radeonInterrupts.Vectors.Head));
            end if;
            ret := reply (from,
              (tag => (label => Radeon_GPU_Boot.Enable_MSI_Label, length => 4,
                       protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0,
               words => [(if OK then 0 else 1), 0, 0, 0],
               senderDomain => <>));
         end;
      elsif msg.tag = (label => Radeon_GPU_Boot.Alloc_Slab_Label, length => 4,
                       protocol => 0, ipc => <>, reserved => 0)
        and then Radeon_PID /= No_Process and then from = Radeon_PID
        and then msg.authorityTag = Radeon_GPU_Boot.Ready_Tag
      then
         declare
            Idx  : constant Unsigned_64 := msg.words (0);
            Phys : Unsigned_64 := 0;
            OK   : Boolean := False;
         begin
            if radeonDev.found and then Idx < Unsigned_64 (Radeon_GPU_Boot.Sysmem_Max_Slabs) then
               declare
                  Slot : constant Natural := Natural (Idx);
               begin
                  if Radeon_Slab_Phys (Slot) /= 0 then
                     Phys := Radeon_Slab_Phys (Slot);
                     OK   := True;
                  else
                     Phys := HC.Allocate_DMA
                       (Radeon_PID, Radeon_Control,
                        Radeon_GPU_Boot.Sysmem_Slab_Order,
                        Radeon_GPU_Boot.Sysmem_Arena_Virtual
                          + Idx * Radeon_GPU_Boot.Sysmem_Slab_Bytes,
                        DMA_Mode_Buffer,
                        Radeon_GPU_Boot.IH_DMA_Ceiling);
                     if Phys /= reterr and then Phys /= 0
                       and then Phys mod Radeon_GPU_Boot.Sysmem_Slab_Bytes = 0
                     then
                        Radeon_Slab_Phys (Slot) := Phys;
                        OK := True;
                     else
                        Phys := 0;
                     end if;
                  end if;
               end;
            end if;
            ret := reply (from,
              (tag => (label => Radeon_GPU_Boot.Alloc_Slab_Label, length => 4,
                       protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0,
               words => [(if OK then 0 else 1), Phys, 0, 0],
               senderDomain => <>));
         end;
      elsif msg.tag = (label => 16#022E#, length => 0, protocol => 0, ipc => <>, reserved => 0) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag and then msg.words = [0, 0, 0, 0]
      then
         declare
            Allowed : Boolean := False;
            Config : Intel_GPU_PCI_Power.Configuration;
            Plan : Intel_GPU_Resources.Mapping_Plan;
            use type Intel_GPU_Resources.Admission_Status;
            use type Intel_GPU_PCI_Power.Power_Status;
         begin
            if not Intel_Reset_Authorized and then Intel_Config_Frozen and then
              intelDev.found and then Intel_Forcewake_Granted and then
              Intel_GPU_ADLN_Devices.Supported_Identity (Intel_Claim_Identity) and then
              (for all Granted of Intel_Reset_Granted => Granted)
            then
               for Byte in Config'Range loop
                  Config (Byte) := pciReadConfig8
                    (intelDev.bus, intelDev.slot, intelDev.func, Unsigned_8 (Byte));
               end loop;
               Plan := Intel_GPU_Resources.Plan_ADLN_Registers
                 (Intel_GPU_Probe.Alder_Lake_N,
                  pciReadConfig16 (intelDev.bus, intelDev.slot, intelDev.func, PCI_COMMAND),
                  pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 16#10#),
                  pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 16#14#),
                  0, 4096);
               Allowed := Intel_GPU_PCI_Power.Decode (Config) = Intel_GPU_PCI_Power.D0 and then
                 pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 0) =
                   Intel_Claim_Identity and then Plan.Status = Intel_GPU_Resources.Admitted and then
                 Plan.Physical_Base = Intel_Claim_Base;
               if Allowed then Intel_Reset_Authorized := True; end if;
            end if;
            -- Consume permission before replying; no repeat after reply loss.
            ret := reply (from,
              (tag => (label => (if Allowed then 16#F000# else 16#F001#),
                length => 0, protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
                words => [others => 0], senderDomain => <>));
         end;
      elsif ((msg.tag = (label => 16#022D#, length => 1, protocol => 0, ipc => Accepting, reserved => 0) and then
              msg.words (0) <= Unsigned_64 (Intel_GPU_Reset_Pages.Page_Index'Last)) or else
             (msg.tag = (label => Intel_GPU_Display_Pages.Request_Label, length => 1, protocol => 0, ipc => Accepting, reserved => 0) and then
              msg.words (0) <= Unsigned_64 (Intel_GPU_Display_Pages.Page_Index'Last)) or else
             (msg.tag = (label => Intel_GPU_PHY_Pages.Request_Label, length => 1, protocol => 0, ipc => Accepting, reserved => 0) and then
              msg.words (0) <= Unsigned_64 (Intel_GPU_PHY_Pages.Page_Index'Last)) or else
             (msg.tag = (label => Intel_GPU_Pipe_Pages.Request_Label, length => 1, protocol => 0, ipc => Accepting, reserved => 0) and then
              msg.words (0) <= Unsigned_64 (Intel_GPU_Pipe_Pages.Page_Index'Last)) or else
             (msg.tag = (label => Intel_GPU_Modeset_Pages.Request_Label, length => 1, protocol => 0, ipc => Accepting, reserved => 0) and then
              msg.words (0) <= Intel_GPU_Modeset_Pages.Index (Intel_GPU_Modeset_Pages.Page'Last))) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag and then
        msg.words (1 .. 3) = [0, 0, 0]
      then
         declare
            Display_Page : constant Boolean := msg.tag.label = Intel_GPU_Display_Pages.Request_Label;
            PHY_Page : constant Boolean := msg.tag.label = Intel_GPU_PHY_Pages.Request_Label;
            --  One pipe's register page (cursor and primary plane), for the
            --  display executor (DISP-003, Intel_GPU_Pipe_Pages).
            Pipe_Page : constant Boolean := msg.tag.label = Intel_GPU_Pipe_Pages.Request_Label;
            --  GMBUS, transcoder and combo PLL pages for DDC/EDID reads and
            --  modesetting (DISP-004/006, Intel_GPU_Modeset_Pages).
            Modeset_Page : constant Boolean := msg.tag.label = Intel_GPU_Modeset_Pages.Request_Label;
            Index : constant Intel_GPU_Reset_Pages.Page_Index := Natural (msg.words (0));
            Modeset_Item : constant Intel_GPU_Modeset_Pages.Page :=
              (if Modeset_Page then Intel_GPU_Modeset_Pages.Page'Val (Index)
               else Intel_GPU_Modeset_Pages.Page'First);
            Offset : constant Unsigned_64 :=
              (if Display_Page then Intel_GPU_Display_Pages.Offset (Index)
               elsif PHY_Page then Intel_GPU_PHY_Pages.Offset (Index)
               elsif Pipe_Page then Intel_GPU_Pipe_Pages.Offset (Index)
               elsif Modeset_Page then Intel_GPU_Modeset_Pages.Offset (Modeset_Item)
               else Intel_GPU_Reset_Pages.Offset (Index));
            Config : Intel_GPU_PCI_Power.Configuration;
            Plan : Intel_GPU_Resources.Mapping_Plan;
            Answered, Granted : Boolean := False;
            use type Intel_GPU_Resources.Admission_Status;
            use type Intel_GPU_PCI_Power.Power_Status;
         begin
            -- Never caller-selected addresses, lengths, slots or PCI identity.
            -- Partial grants persist under the static claim; no retry/rebind.
            if Intel_Config_Frozen and then intelDev.found and then
              Intel_Forcewake_Granted and then Intel_Claim_Base /= 0 and then
              (if Display_Page then
                 Intel_GPU_Display_Claim.Owner (Intel_Display_Ownership) = To_Word (from) and then
                 not Intel_Display_Granted (Index)
               elsif PHY_Page then
                 Intel_GPU_Display_Claim.Owner (Intel_Display_Ownership) = To_Word (from) and then
                 not Intel_PHY_Granted (Index)
               elsif Pipe_Page then
                 Intel_GPU_Display_Claim.Owner (Intel_Display_Ownership) = To_Word (from) and then
                 not Intel_Pipe_Granted (Index)
               elsif Modeset_Page then
                 --  Includes South_Hotplug (0xC4000, DISP-009): the
                 --  display-claim owner, once per page.
                 Intel_GPU_MSI_Enable.Page_Allowed
                   (Intel_GPU_Display_Claim.Owner (Intel_Display_Ownership) = To_Word (from),
                    Intel_Modeset_Granted (Modeset_Item))
               else not Intel_Reset_Granted (Index))
            then
               for Byte in Config'Range loop
                  Config (Byte) := pciReadConfig8
                    (intelDev.bus, intelDev.slot, intelDev.func, Unsigned_8 (Byte));
               end loop;
               Plan := Intel_GPU_Resources.Plan_ADLN_Registers
                 (Intel_GPU_Probe.Alder_Lake_N,
                  pciReadConfig16 (intelDev.bus, intelDev.slot, intelDev.func, PCI_COMMAND),
                  pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 16#10#),
                  pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 16#14#),
                  Offset, 4096);
               if Intel_GPU_PCI_Power.Decode (Config) = Intel_GPU_PCI_Power.D0 and then
                 Intel_GPU_ADLN_Devices.Supported_Identity (Intel_Claim_Identity) and then
                 pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 0) =
                   Intel_Claim_Identity and then Plan.Status = Intel_GPU_Resources.Admitted and then
                 Plan.Physical_Base >= Intel_Claim_Base and then
                 Plan.Physical_Base - Intel_Claim_Base = Offset
               then
                  if Devmgr_Authority.Covered (Plan.Physical_Base, PAGE_BYTES) then
                     Answered := True;
                     Granted := Answer_With (from, [others => 0], 0,
                       Devmgr_Authority.Device_Copy (Plan.Physical_Base, PAGE_BYTES, H.Read_Write));
                  end if;
                  if Granted then
                     if Display_Page then Intel_Display_Granted (Index) := True;
                     elsif PHY_Page then Intel_PHY_Granted (Index) := True;
                     elsif Pipe_Page then Intel_Pipe_Granted (Index) := True;
                     elsif Modeset_Page then Intel_Modeset_Granted (Modeset_Item) := True;
                     else Intel_Reset_Granted (Index) := True;
                     end if;
                  end if;
               end if;
            end if;
            Refuse (from, Answered);
         end;
      elsif msg.tag = (label => Intel_GPU_GGTT_Access.Write_Request_Label, length => 0, protocol => 0, ipc => Accepting, reserved => 0) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag and then msg.words = [0, 0, 0, 0]
      then
         declare
            Config : Intel_GPU_PCI_Power.Configuration := [others => 255];
            Plan : Intel_GPU_GGTT_Access.Grant_Plan;
            Raw : Unsigned_64 := reterr;
            Snapshot_OK : Boolean := True;
            Answered : Boolean := False;
            use type Intel_IRQ_Disable.Phase;
         begin
            if not Intel_GGTT_Write_Attempted then
               -- Consume before inspection/mint; lost replies cannot replay.
               Intel_GGTT_Write_Attempted := True;
               if Intel_Config_Frozen and then intelDev.found and then
                 Intel_GPU_ADLN_Devices.Supported_Identity (Intel_Claim_Identity) and then
                 Intel_Reset_Authorized and then Intel_GGTT_Granted and then
                 Intel_GPU_Display_Claim.Owner (Intel_Display_Ownership) = To_Word (from) and then
                 Intel_IRQ_Disable.State = Intel_IRQ_Disable.PCI_Disabled
               then
                  -- A single fresh snapshot supplies identity, BAR, table size,
                  -- power and interrupt state. No client-selected range/slot.
                  for Index in 0 .. 63 loop
                     if portOutp32 (Root.PCI_Ports, PCI_CONFIG_ADDR, Intel_Config_Address (Index * 4)) /= 0 then
                        Snapshot_OK := False; exit;
                     end if;
                     Raw := portInp32 (Root.PCI_Ports, PCI_CONFIG_DATA);
                     if Raw = reterr then Snapshot_OK := False; exit; end if;
                     for Byte in 0 .. 3 loop
                        Config (Index * 4 + Byte) := Unsigned_8
                          (Shift_Right (Raw, Byte * 8) and 255);
                     end loop;
                  end loop;
                  if Snapshot_OK then
                     Plan := Intel_GPU_GGTT_Access.Plan_Write
                       (Config, Intel_GGTT_BAR, Intel_GGTT_Bytes, True, True);
                     if Plan.Valid and then
                       Devmgr_Authority.Covered (Plan.Physical, Plan.Bytes)
                     then
                        Answered := True;
                        if not Answer_With (from, [Plan.Physical, Plan.Bytes, 0, 0], 2,
                          Devmgr_Authority.Device_Copy (Plan.Physical, Plan.Bytes, H.Read_Write))
                        then
                           debugPrint ("devmgr: Intel GGTT write grant not delivered" & LF);
                        end if;
                     end if;
                  end if;
               end if;
            end if;
            Refuse (from, Answered);
         end;
      elsif msg.tag = (label => 16#022B#, length => 0, protocol => 0, ipc => Accepting, reserved => 0) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag and then msg.words = [0, 0, 0, 0]
      then
         declare
            Config : Intel_GPU_PCI_Power.Configuration;
            Plan : Intel_GPU_Resources.Mapping_Plan;
            Physical : Unsigned_64 := 0;
            Table_Bytes : Unsigned_64 := 0;
            Answered : Boolean := False;
            GGC : Unsigned_16;
            use type Intel_GPU_Resources.Admission_Status;
            use type Intel_GPU_PCI_Power.Power_Status;
         begin
            if not Intel_GGTT_Granted then
               if Intel_Config_Frozen and then intelDev.found then
                  for Byte in Config'Range loop
                     Config (Byte) := pciReadConfig8
                       (intelDev.bus, intelDev.slot, intelDev.func, Unsigned_8 (Byte));
                  end loop;
                  GGC := pciReadConfig16
                    (intelDev.bus, intelDev.slot, intelDev.func, 16#50#);
                  Plan := Intel_GPU_Resources.Plan_ADLN_Registers
                    (Intel_GPU_Probe.Alder_Lake_N,
                     pciReadConfig16 (intelDev.bus, intelDev.slot, intelDev.func, PCI_COMMAND),
                     pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 16#10#),
                     pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 16#14#),
                     0, 4096);
                  if Intel_GPU_PCI_Power.Decode (Config) = Intel_GPU_PCI_Power.D0 and then
                    Plan.Status = Intel_GPU_Resources.Admitted and then
                    Plan.Physical_Base = Intel_Claim_Base and then
                    pciReadConfig32 (intelDev.bus, intelDev.slot, intelDev.func, 0) =
                      Intel_Claim_Identity and then GGC /= Unsigned_16'Last and then
                    (Shift_Right (GGC, 6) and 3) /= 0
                  then
                     Physical := Plan.Physical_Base + 16#80_0000#;
                     Table_Bytes := 2 ** Natural (Shift_Right (GGC, 6) and 3) * 1024 * 1024;
                  end if;
               end if;
               if Physical /= 0 and then Devmgr_Authority.Covered (Physical, Table_Bytes) then
                  Answered := True;
                  Intel_GGTT_Granted := Answer_With (from, [Physical, Table_Bytes, 0, 0], 2,
                    Devmgr_Authority.Device_Copy (Physical, Table_Bytes, H.Read_Only));
                  if Intel_GGTT_Granted then
                     Intel_GGTT_BAR := Plan.Physical_Base;
                     Intel_GGTT_Bytes := Table_Bytes;
                     debugPrint ("devmgr: Intel GGTT inspection page granted read-only" & LF);
                  end if;
               end if;
            end if;
            Refuse (from, Answered);
         end;
      elsif msg.tag = (label => 16#022C#, length => 0, protocol => 0, ipc => <>, reserved => 0) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag and then msg.words = [0, 0, 0, 0]
      then
         -- Fixed supervisor-owned allocation policy, not caller-controlled
         -- addresses or sizes. Retain even if the driver subsequently dies.
         if not Intel_Buffer_Attempted then
            Intel_Buffer_Attempted := True;
            if Intel_GGTT_Granted then
               Intel_Buffer_Physical := HC.Allocate_DMA
                 (Intel_Inspection_PID, Intel_Control, Intel_Retained_Order,
                  Intel_Retained_Virtual, DMA_Mode_Retained, Intel_DMA_Ceiling);
               debugPrint ("devmgr: Intel retained buffer physical" &
                 Unsigned_64'Image (Intel_Buffer_Physical) & LF);
               if Intel_Buffer_Physical = reterr or else
                 Intel_Buffer_Physical = 0 or else
                 Intel_Buffer_Physical mod 4096 /= 0 or else
                 Intel_Buffer_Physical > 2 ** 32 - 1024 * 1024
               then Intel_Buffer_Physical := 0; end if;
            end if;
         end if;
         if Intel_Buffer_Physical /= 0 then
            ret := reply (from,
              (tag => (label => 16#F000#, length => 3,
                       protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
               words => [Intel_Buffer_Physical, Intel_Retained_Virtual, Intel_Retained_Bytes, 0], senderDomain => <>));
         else
            ret := reply (from,
              (tag => (label => 16#F001#, length => 0,
                       protocol => 0, ipc => <>, reserved => 0), authorityTag => 0, words => [others => 0], senderDomain => <>));
         end if;
      elsif Intel_GPU_Buffer_Backing.Valid_Allocation_Request
        (msg.tag.label, msg.tag.length, CuBit.Messages.Flag_Byte (msg.tag), msg.tag.reserved,
         msg.words (0), msg.words (1), msg.words (2), msg.words (3)) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag
      then
         declare
            Accepted : Boolean;
         begin
            Intel_Allocation_Growth.Begin_Request
              (Intel_Allocations, Intel_GPU_Buffer_Backing.Slot (msg.words (0)),
               Intel_GPU_Buffer_Backing.Page_Count (msg.words (1)),
               Unsigned_32 (msg.words (2)), Accepted);
            if Accepted then
               -- Begin_Request only saves the request; Step runs later.
               -- Do not reset the pending request's evidence on a rejection.
               Intel_Requested_Bytes := msg.words (1) * 4096;
               Buffer_Allocations.Reset_Allocation_Diagnostic (Intel_Buffer_Pool);
            else
               ret := reply (from,
                 (tag => (label => 16#F001#, length => 0,
                          protocol => 0, ipc => <>, reserved => 0), authorityTag => 0, words => [others => 0], senderDomain => <>));
            end if;
         end;
      elsif msg.tag.label = Intel_GPU_Buffer_Backing.Retire_Request_Label then
         declare
            Granted : Boolean := False;
         begin
            if Intel_GPU_Buffer_Backing.Retirement_Authorized
              (msg.tag.label, msg.tag.length, CuBit.Messages.Flag_Byte (msg.tag), msg.tag.reserved,
               [msg.words (0), msg.words (1), msg.words (2), msg.words (3)], To_Word (from),
               msg.authorityTag, To_Word (Intel_Inspection_PID), Intel_Buffer_Arena_Granted)
            then
               -- Only the trusted driver can certify hardware/CPU retirement.
               -- This releases an exact-generation arena slice, never DMA RAM.
               Buffer_Allocations.Retire_Buffer
                 (Intel_Buffer_Pool, To_Word (Intel_Inspection_PID),
                  Intel_GPU_Buffer_Backing.Slot (msg.words (0)),
                  Unsigned_32 (msg.words (1)), True, Granted);
            end if;
            if Granted then
               ret := reply (from,
                 (tag => (label => Intel_GPU_Buffer_Backing.Retire_Request_Label, length => 4,
                          protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0, words => [0,
                    Intel_GPU_Buffer_Backing.Allocation_Key
                      (Intel_GPU_Buffer_Backing.Slot (msg.words (0)), Unsigned_32 (msg.words (1))),
                    To_Word (Intel_Inspection_PID), 0], senderDomain => <>));
            else
               ret := reply (from,
                 (tag => (label => 16#F001#, length => 0,
                          protocol => 0, ipc => <>, reserved => 0), authorityTag => 0, words => [others => 0], senderDomain => <>));
            end if;
         end;
      elsif msg.tag = (label => Intel_GPU_Buffer_Backing.Budget_Request_Label, length => 4, protocol => 0, ipc => <>, reserved => 0) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag and then msg.words = [Intel_GPU_Buffer_Backing.Budget_Version, 0, 0, 0]
      then
         declare
            Usage : constant Buffer_Allocations.Budget :=
              Buffer_Allocations.Memory_Budget (Intel_Buffer_Pool);
            Data : constant Intel_GPU_Buffer_Backing.Budget_Words :=
              Intel_GPU_Buffer_Backing.Budget_Reply
                (Usage.Known, Usage.Capacity, Usage.Retained,
                 Intel_Allocation_Growth.Record_Budget
                   (Intel_Allocations, Buffer_Allocations.Record_Capacity (Intel_Buffer_Pool),
                    Usage.Unassigned_Slots));
         begin
            if Data (0) = Intel_GPU_Buffer_Backing.Budget_Version then
               ret := reply (from,
                 (tag => (label => Intel_GPU_Buffer_Backing.Budget_Request_Label, length => 4,
                          protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0, words => [Data (0), Data (1), Data (2), Data (3)], senderDomain => <>));
            else
               ret := reply (from,
                 (tag => (label => 16#F001#, length => 0,
                          protocol => 0, ipc => <>, reserved => 0), authorityTag => 0, words => [others => 0], senderDomain => <>));
            end if;
         end;
      elsif Intel_GPU_Buffer_Backing.Extent_Request_Authorized
        (msg.tag.label, msg.tag.length, CuBit.Messages.Flag_Byte (msg.tag), msg.tag.reserved,
         [msg.words (0), msg.words (1), msg.words (2), msg.words (3)], To_Word (from),
         msg.authorityTag, To_Word (Intel_Inspection_PID),
         Intel_GPU_Extent_Directory.Byte_Count (Buffer_Allocations.Snapshot (Intel_Buffer_Pool)),
         Intel_Buffer_Arena_Granted)
      then
         declare
            Map : Intel_GPU_Extent_Directory.Borrowed_View;
            Part : Intel_GPU_Physical_Extents.Span;
            Granted : Boolean;
            Offset : constant Unsigned_64 := msg.words (0) * Intel_GPU_Physical_Extents.Block_Bytes;
         begin
            Map := Buffer_Allocations.Snapshot (Intel_Buffer_Pool);
            Granted := Intel_GPU_Extent_Directory.Valid (Map);
            Part := Intel_GPU_Extent_Directory.Resolve
              (Map, Offset, Intel_GPU_Physical_Extents.Block_Bytes);
            if Granted and then Part.Valid then
               ret := reply (from,
                 (tag => (label => 16#F003#, length => 4,
                          protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
                  words => [msg.words (0), Part.Address,
                    Intel_GPU_Buffer_Backing.CPU_Base + Offset, To_Word (Intel_Inspection_PID)], senderDomain => <>));
            else
               ret := reply (from,
                 (tag => (label => 16#F001#, length => 0,
                          protocol => 0, ipc => <>, reserved => 0), authorityTag => 0, words => [others => 0], senderDomain => <>));
            end if;
         end;
      elsif msg.tag = (label => Intel_GPU_ADS_Backing.Request_Label, length => 0, protocol => 0, ipc => <>, reserved => 0) and then
        Intel_Inspection_PID /= No_Process and then from = Intel_Inspection_PID and then
        msg.authorityTag = Intel_Ready_Tag and then msg.words = [0, 0, 0, 0]
      then
         if not Intel_ADS_Attempted then
            Intel_ADS_Attempted := True;
            if Intel_Reset_Authorized and then Intel_Config_Frozen and then
              Intel_GGTT_Granted
            then
               Intel_ADS_Physical := HC.Allocate_DMA
                 (Intel_Inspection_PID, Intel_Control, Intel_GPU_ADS_Backing.Allocation_Order,
                  Intel_GPU_ADS_Backing.CPU_Address, DMA_Mode_Retained, Intel_DMA_Ceiling);
               if not Intel_GPU_ADS_Backing.Valid_Physical (Intel_ADS_Physical) then
                  Intel_ADS_Physical := 0;
               end if;
            end if;
         end if;
         if Intel_ADS_Physical /= 0 then
            ret := reply (from,
              (tag => (label => 16#F000#, length => 3,
                       protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
               words => [Intel_ADS_Physical, Intel_GPU_ADS_Backing.CPU_Address,
                         Intel_GPU_ADS_Backing.Capacity, 0], senderDomain => <>));
         else
            ret := reply (from,
              (tag => (label => 16#F001#, length => 0,
                       protocol => 0, ipc => <>, reserved => 0), authorityTag => 0, words => [others => 0], senderDomain => <>));
         end if;
      elsif CuBit.Graphics_Report.Is_Report_Label (msg.tag.label) then
         --  GPU-014: posts (sends: no reply), observers' reads, and
         --  procmgr's Gone notices.
         declare
            Result : Devmgr_Graphics_Report.Answer;
            Handled : Boolean;
         begin
            Devmgr_Graphics_Report.Handle
              (graphicsReport, graphicsHalves, msg.tag.label, Natural (msg.tag.length),
               [msg.words (0), msg.words (1), msg.words (2), msg.words (3)], msg.authorityTag,
               Devmgr_Graphics_Report.Poster_Id (CuBit.Process_IDs.To_Word (from)),
               procmgrPID /= No_Process and then from = procmgrPID, Result, Handled);
            if Handled and then Result.Reply then
               ret := reply (from,
                   (tag => (label => Result.Label, length => Unsigned_8 (Result.Length),
                            protocol => 0, ipc => <>, reserved => 0),
                    authorityTag => 0, words => MessageWords (Result.Values), senderDomain => <>));
            end if;
         end;
      elsif msg.tag.label = CuBit.Devices.OP_INVENTORY_COUNT then
         ret := reply
              (from,
               (tag => (label  => CuBit.Devices.REPLY_OK,
                        length => 2, protocol => 0, ipc => <>, reserved => 0),
                authorityTag => 0,
                words =>
                  [0 => Unsigned_64 (inventoryCount),
                   1 => (if inventoryOverflow then 1 else 0),
                   others => 0], senderDomain => <>));
      elsif msg.tag.label = CuBit.Devices.OP_INVENTORY_ITEM and then
            msg.tag.length >= 1 and then msg.words (0) >= 1 and then
            msg.words (0) <= Unsigned_64 (inventoryCount)
      then
         declare
            item : Inventory_Device renames
              inventory (Natural (msg.words (0)));
            driverPID : Process_ID := No_Process;
            state : CuBit.Devices.Driver_State := CuBit.Devices.Unclaimed;
            locationWord : Unsigned_64;
            identityWord : Unsigned_64;
         begin
            case item.kind is
               when CuBit.Devices.Storage_Controller =>
                  if instances (Natural (msg.words (0))).PID /= No_Process then
                     driverPID := instances (Natural (msg.words (0))).PID;
                  elsif Same_Location (item.location, ataDev) then
                     driverPID := ataPID;
                  end if;
               when CuBit.Devices.Network_Controller =>
                  if instances (Natural (msg.words (0))).PID /= No_Process then
                     driverPID := instances (Natural (msg.words (0))).PID;
                  end if;
               when CuBit.Devices.Display_Controller =>
                  if Same_Location (item.location, gpuDev) then
                     driverPID := virtioGpuPID;
                  elsif Same_Location (item.location, intelDev) then
                     driverPID := Intel_Inspection_PID;
                  elsif Same_Location (item.location, radeonDev) then
                     driverPID := Radeon_PID;
                  end if;
               when CuBit.Devices.Audio_Controller | CuBit.Devices.USB_Controller =>
                  driverPID := instances (Natural (msg.words (0))).PID;
               when CuBit.Devices.Other_Device =>
                  null;
            end case;
            if driverPID /= No_Process then
               state := CuBit.Devices.Driver_Active;
            end if;
            locationWord := Unsigned_64 (item.location.bus) or
              Shift_Left (Unsigned_64 (item.location.slot), 8) or
              Shift_Left (Unsigned_64 (item.location.func), 16) or
              Shift_Left
                (Unsigned_64 (CuBit.Devices.Device_Kind'Enum_Rep (item.kind)),
                 24) or
              Shift_Left
                (Unsigned_64 (CuBit.Devices.Driver_State'Enum_Rep (state)),
                 32);
            identityWord := Unsigned_64 (item.vendorID) or
              Shift_Left (Unsigned_64 (item.deviceID), 16) or
              Shift_Left (Unsigned_64 (item.classCode), 32) or
              Shift_Left (Unsigned_64 (item.progIf), 48);
            ret := reply
                 (from,
                  (tag => (label => CuBit.Devices.REPLY_OK,
                           length => 4, protocol => 0, ipc => <>, reserved => 0),
                   authorityTag => 0,
                   words =>
                     [0 => locationWord, 1 => identityWord,
                      2 => To_Word (driverPID), 3 => 1], senderDomain => <>));
         end;
      elsif msg.tag.label = CuBit.Devices.OP_INTERRUPT_VECTORS and then
            msg.tag.length >= 1 and then msg.words (0) >= 1 and then
            msg.words (0) <= Unsigned_64 (inventoryCount)
      then
         declare
            item : Inventory_Device renames
              inventory (Natural (msg.words (0)));
            F : constant Message_Function :=
              (if instances (Natural (msg.words (0))).Child /= DL.No_Child
               then instances (Natural (msg.words (0))).Interrupts
               elsif Same_Location (item.location, gpuDev) then gpuInterrupts
               elsif Same_Location (item.location, intelDev) then intelInterrupts
               elsif Same_Location (item.location, radeonDev) then radeonInterrupts
               elsif Same_Location (item.location, inputDev) then inputInterrupts
               elsif Same_Location (item.location, ninePDev) then ninePInterrupts
               elsif Same_Location (item.location, serialDev) then serialInterrupts
               else (others => <>));
            mode : constant CuBit.Devices.Interrupt_Mode :=
              (case F.Mode is
                  when MSIX_Mode => CuBit.Devices.Interrupt_MSIX,
                  when MSI_Mode  => CuBit.Devices.Interrupt_MSI,
                  when Polled    => CuBit.Devices.Interrupt_Polling);
            delivered : Unsigned_64 := 0;
            count : Unsigned_64;
         begin
            if F.Mode /= Polled then
               for V in F.Vectors.Head .. F.Vectors.Head + F.Vectors.Count - 1 loop
                  count := CuBit.Device_Interrupts.Read
                    (V, Device_Vector_ABI.Interrupt_Count, Root.Vector_Authority);
                  if count /= reterr then
                     delivered := delivered + count;
                  end if;
               end loop;
            end if;
            ret := reply
                 (from,
                  (tag => (label => CuBit.Devices.REPLY_OK,
                           length => 4, protocol => 0, ipc => <>, reserved => 0),
                   authorityTag => 0,
                   words =>
                     [0 => Unsigned_64 (CuBit.Devices.Interrupt_Mode'Enum_Rep (mode)),
                      1 => (if F.Mode = Polled then 0 else Unsigned_64 (F.Vectors.Head)),
                      2 => (if F.Mode = Polled then 0 else Unsigned_64 (F.Vectors.Count)),
                      3 => delivered], senderDomain => <>));
         end;
      elsif msg.tag.label = CuBit.Disk_Presence.Report_Label then
         Take_Disk_Report (from, msg);
      elsif msg.tag.label = CuBit.Devices.OP_PUBLISH_XHCI_STATS and then
            Instance_Of (from, "xhci.drv") /= 0 and then msg.tag.length >= 3
      then
         declare
            xhciDiagnostics : XHCI_Diagnostic_Snapshot renames
              main.xhciDiagnostics (Instance_Of (from, "xhci.drv"));
         begin
            xhciDiagnostics.valid := True;
            xhciDiagnostics.decodedReports :=
              msg.words (0) and 16#FFFF_FFFF#;
            xhciDiagnostics.motionReports := Shift_Right (msg.words (0), 32);
            xhciDiagnostics.buttonTransitions :=
              Unsigned_32 (msg.words (1) and 16#FFFF_FFFF#);
            xhciDiagnostics.completionErrors :=
              Unsigned_32 (Shift_Right (msg.words (1), 32));
            xhciDiagnostics.lastReport :=
              Unsigned_32 (msg.words (2) and 16#FFFF_FFFF#);
            xhciDiagnostics.lastLength :=
              Unsigned_8 (Shift_Right (msg.words (2), 32) and 16#FF#);
            xhciDiagnostics.lastCompletion :=
              Unsigned_8 (Shift_Right (msg.words (2), 40) and 16#FF#);
            case Shift_Right (msg.words (2), 48) and 16#FF# is
               when 1 =>
                  xhciDiagnostics.interruptMode :=
                    CuBit.Devices.Interrupt_MSI;
               when 2 =>
                  xhciDiagnostics.interruptMode :=
                    CuBit.Devices.Interrupt_MSIX;
               when others =>
                  xhciDiagnostics.interruptMode :=
                    CuBit.Devices.Interrupt_Polling;
            end case;
         end;
      elsif msg.tag.label = CuBit.Virtio_Serial_Protocol.Op_Devmgr_Get_Virtio_Serial then
         declare
            package VSP renames CuBit.Virtio_Serial_Protocol;
            Sent_OK : Boolean;
         begin
            if msg.senderDomain /= Domain_Identities.System_Domain
              or else Fnd.Authority_Badge (msg.authorityTag) /= FAP.Badge_Devmgr_Guest_Tools
            then
               ret := reply
                 (from,
                  (tag => (label => CuBit.Devices.REPLY_ERROR,
                           length => 1, protocol => 0, ipc => <>, reserved => 0),
                   authorityTag => 0,
                   words => [0 => VSP.Err_Unauthorized, others => 0],
                   senderDomain => <>));
            elsif virtioSerialPID /= No_Process and then virtioSerialChild /= DL.No_Child then
               Sent_OK := Answer_With
                 (from,
                  [0 => 1, others => 0],
                  1,
                  H.Copy (DL.Mailbox (virtioSerialChild), H.Read_Write));
               pragma Unreferenced (Sent_OK);
            else
               ret := reply
                 (from,
                  (tag => (label => REPLY_OK,
                           length => 1, protocol => 0, ipc => <>, reserved => 0),
                   authorityTag => 0,
                   words => [0 => 0, others => 0],
                   senderDomain => <>));
            end if;
         end;
      elsif msg.tag.label = CuBit.USB_BT_Protocol.Op_Devmgr_Get_USB_BT then
         declare
            Wanted     : constant Unsigned_64 := msg.words (0);
            Total_XHCI : Natural := 0;
            Picked     : Natural := 0;
            Sent_OK    : Boolean;
         begin
            if msg.senderDomain /= Domain_Identities.System_Domain
              or else msg.authorityTag /= CuBit.USB_BT_Protocol.Devmgr_BT_Caller_Tag
            then
               ret := reply
                    (from,
                     (tag => (label => CuBit.Devices.REPLY_ERROR,
                              length => 1, protocol => 0, ipc => <>, reserved => 0),
                      authorityTag => 0,
                      words => [0 => CuBit.USB_BT_Protocol.Err_Unauthorized, others => 0],
                      senderDomain => <>));
            else
               for I in 1 .. inventoryCount loop
                  if instances (I).Child /= DL.No_Child
                    and then Bound_To (I, "xhci.drv")
                  then
                     if Unsigned_64 (Total_XHCI) = Wanted then
                        Picked := I;
                     end if;
                     Total_XHCI := Total_XHCI + 1;
                  end if;
               end loop;
               if Picked /= 0 then
                  Sent_OK := Answer_With
                    (from,
                     [0 => Unsigned_64 (Total_XHCI), 1 => 1, others => 0],
                     2,
                     H.Badged
                       (DL.Mailbox (instances (Picked).Child),
                        H.Read_Write,
                        CuBit.USB_BT_Protocol.BT_Badge));
                  pragma Unreferenced (Sent_OK);
               else
                  ret := reply
                       (from,
                        (tag => (label => REPLY_OK,
                                 length => 2, protocol => 0, ipc => <>, reserved => 0),
                         authorityTag => 0,
                         words => [0 => Unsigned_64 (Total_XHCI), 1 => 0, others => 0],
                         senderDomain => <>));
               end if;
            end if;
         end;
      elsif msg.tag.label = USB_HID_Raw_Protocol.Op_Devmgr_Get_USB_HID_Power then
         declare
            Wanted     : constant Unsigned_64 := msg.words (0);
            Total_XHCI : Natural := 0;
            Picked     : Natural := 0;
            Sent_OK    : Boolean;
         begin
            if msg.senderDomain /= Domain_Identities.System_Domain then
               ret := reply
                    (from,
                     (tag => (label => CuBit.Devices.REPLY_ERROR,
                              length => 1, protocol => 0, ipc => <>, reserved => 0),
                      authorityTag => 0,
                      words => [0 => USB_HID_Raw_Protocol.Err_Unauthorized, others => 0],
                      senderDomain => <>));
            else
               for I in 1 .. inventoryCount loop
                  if instances (I).Child /= DL.No_Child
                    and then Bound_To (I, "xhci.drv")
                  then
                     if Unsigned_64 (Total_XHCI) = Wanted then
                        Picked := I;
                     end if;
                     Total_XHCI := Total_XHCI + 1;
                  end if;
               end loop;
               if Picked /= 0 then
                  Sent_OK := Answer_With
                    (from,
                     [0 => Unsigned_64 (Total_XHCI), 1 => 1, others => 0],
                     2,
                     H.Badged
                       (DL.Mailbox (instances (Picked).Child),
                        H.Read_Write,
                        USB_HID_Raw_Protocol.HID_Power_Badge));
                  pragma Unreferenced (Sent_OK);
               else
                  ret := reply
                       (from,
                        (tag => (label => REPLY_OK,
                                 length => 2, protocol => 0, ipc => <>, reserved => 0),
                         authorityTag => 0,
                         words => [0 => Unsigned_64 (Total_XHCI), 1 => 0, others => 0],
                         senderDomain => <>));
               end if;
            end if;
         end;
      elsif msg.tag.label = USB_Music_Protocol.Op_Devmgr_Get_USB_Music then
         declare
            Wanted     : constant Unsigned_64 := msg.words (0);
            Total_XHCI : Natural := 0;
            Picked     : Natural := 0;
            Sent_OK    : Boolean;
         begin
            if msg.senderDomain /= Domain_Identities.System_Domain then
               ret := reply
                    (from,
                     (tag => (label => CuBit.Devices.REPLY_ERROR,
                              length => 1, protocol => 0, ipc => <>, reserved => 0),
                      authorityTag => 0,
                      words => [0 => USB_Music_Protocol.Err_Unauthorized, others => 0],
                      senderDomain => <>));
            else
               for I in 1 .. inventoryCount loop
                  if instances (I).Child /= DL.No_Child
                    and then Bound_To (I, "xhci.drv")
                  then
                     if Unsigned_64 (Total_XHCI) = Wanted then
                        Picked := I;
                     end if;
                     Total_XHCI := Total_XHCI + 1;
                  end if;
               end loop;
               if Picked /= 0 then
                  Sent_OK := Answer_With
                    (from,
                     [0 => Unsigned_64 (Total_XHCI), 1 => 1, others => 0],
                     2,
                     H.Badged
                       (DL.Mailbox (instances (Picked).Child),
                        H.Read_Write,
                        USB_Music_Protocol.Music_Badge));
                  pragma Unreferenced (Sent_OK);
               else
                  ret := reply
                       (from,
                        (tag => (label => REPLY_OK,
                                 length => 2, protocol => 0, ipc => <>, reserved => 0),
                         authorityTag => 0,
                         words => [0 => Unsigned_64 (Total_XHCI), 1 => 0, others => 0],
                         senderDomain => <>));
               end if;
            end if;
         end;
      elsif msg.tag.label = CuBit.USB_Video_Protocol.Op_Devmgr_Get_USB_Video then
         declare
            Wanted     : constant Unsigned_64 := msg.words (0);
            Total_XHCI : Natural := 0;
            Picked     : Natural := 0;
            Sent_OK    : Boolean;
         begin
            if msg.senderDomain /= Domain_Identities.System_Domain
              or else msg.authorityTag /= CuBit.USB_Video_Protocol.Devmgr_Video_Caller_Tag
            then
               ret := reply
                    (from,
                     (tag => (label => CuBit.Devices.REPLY_ERROR,
                              length => 1, protocol => 0, ipc => <>, reserved => 0),
                      authorityTag => 0,
                      words => [0 => CuBit.USB_Video_Protocol.Err_Unauthorized, others => 0],
                      senderDomain => <>));
            else
               for I in 1 .. inventoryCount loop
                  if instances (I).Child /= DL.No_Child
                    and then Bound_To (I, "xhci.drv")
                  then
                     if Unsigned_64 (Total_XHCI) = Wanted then
                        Picked := I;
                     end if;
                     Total_XHCI := Total_XHCI + 1;
                  end if;
               end loop;
               if Picked /= 0 then
                  Sent_OK := Answer_With
                    (from,
                     [0 => Unsigned_64 (Total_XHCI), 1 => 1, others => 0],
                     2,
                     H.Badged
                       (DL.Mailbox (instances (Picked).Child),
                        H.Read_Write,
                        CuBit.USB_Video_Protocol.Video_Badge));
                  pragma Unreferenced (Sent_OK);
               else
                  ret := reply
                       (from,
                        (tag => (label => REPLY_OK,
                                 length => 2, protocol => 0, ipc => <>, reserved => 0),
                         authorityTag => 0,
                         words => [0 => Unsigned_64 (Total_XHCI), 1 => 0, others => 0],
                         senderDomain => <>));
               end if;
            end if;
         end;
      elsif msg.tag.label = USB_CCID_Protocol.Op_Devmgr_Get_CCID then
         declare
            Wanted     : constant Unsigned_64 := msg.words (0);
            Total_XHCI : Natural := 0;
            Picked     : Natural := 0;
            Sent_OK    : Boolean;
         begin
            if msg.senderDomain /= Domain_Identities.System_Domain then
               ret := reply
                    (from,
                     (tag => (label => CuBit.Devices.REPLY_ERROR,
                              length => 1, protocol => 0, ipc => <>, reserved => 0),
                      authorityTag => 0,
                      words => [0 => USB_CCID_Protocol.Err_Unauthorized, others => 0],
                      senderDomain => <>));
            else
               for I in 1 .. inventoryCount loop
                  if instances (I).Child /= DL.No_Child
                    and then Bound_To (I, "xhci.drv")
                  then
                     if Unsigned_64 (Total_XHCI) = Wanted then
                        Picked := I;
                     end if;
                     Total_XHCI := Total_XHCI + 1;
                  end if;
               end loop;
               if Picked /= 0 then
                  Sent_OK := Answer_With
                    (from,
                     [0 => Unsigned_64 (Total_XHCI), 1 => 1, others => 0],
                     2,
                     H.Badged
                       (DL.Mailbox (instances (Picked).Child),
                        H.Read_Write,
                        USB_CCID_Protocol.CCID_Badge));
                  pragma Unreferenced (Sent_OK);
               else
                  ret := reply
                       (from,
                        (tag => (label => REPLY_OK,
                                 length => 2, protocol => 0, ipc => <>, reserved => 0),
                         authorityTag => 0,
                         words => [0 => Unsigned_64 (Total_XHCI), 1 => 0, others => 0],
                         senderDomain => <>));
               end if;
            end if;
         end;
      elsif msg.tag.label = CuBit.TPM_Protocol.Op_Devmgr_Get_TPM_MMIO then
         if msg.senderDomain /= Domain_Identities.System_Domain
           or else from /= procmgrPID or else procmgrPID = No_Process
         then
            ret := reply
                 (from,
                  (tag => (label => CuBit.Devices.REPLY_ERROR,
                           length => 1, protocol => 0, ipc => <>, reserved => 0),
                   authorityTag => 0,
                   words => [0 => CuBit.TPM_Protocol.Err_Unauthorized, others => 0],
                   senderDomain => <>));
         elsif Devmgr_Authority.Covered
                 (CuBit.TPM_Protocol.TPM_MMIO_Base, CuBit.TPM_Protocol.TPM_MMIO_Bytes)
         then
            declare
               Sent_OK : constant Boolean := Answer_With
                 (from,
                  [0 => CuBit.TPM_Protocol.TPM_MMIO_Base,
                   1 => CuBit.TPM_Protocol.TPM_MMIO_Bytes, others => 0],
                  2,
                  Devmgr_Authority.Device_Copy
                    (CuBit.TPM_Protocol.TPM_MMIO_Base,
                     CuBit.TPM_Protocol.TPM_MMIO_Bytes,
                     Read_Write_Grant));
               pragma Unreferenced (Sent_OK);
            begin
               null;
            end;
         else
            ret := reply
                 (from,
                  (tag => (label => CuBit.Devices.REPLY_ERROR,
                           length => 1, protocol => 0, ipc => <>, reserved => 0),
                   authorityTag => 0,
                   words => [0 => CuBit.TPM_Protocol.Err_No_TPM, others => 0],
                   senderDomain => <>));
         end if;
      elsif msg.tag.label = CuBit.Service_Replacement.Handoff_Swap_NVMe_Operation then
         --  HOTSWAP-001.3: Live stateful NVMe block-driver hot-swap + zero-handle-loss
         --  filesystem.svc endpoint rebind (System-domain procmgr-only).
         declare
            package MO renames CuBit.Handles.Memory_Objects;
            package SHA renames Service_Handoff_ABI;
            use type Memory_Object_ABI.Outcome;

            Wanted_Ord    : constant Natural := Natural (Unsigned_64'Min (msg.words (0), 255));
            Saved_Rep     : constant IPC.Saved_Reply := IPC.Save_Reply;
            Slot_Idx      : Natural := 0;
            Old_Child     : DL.Child := DL.No_Child;
            Old_PID       : Process_ID := No_Process;
            New_Child     : DL.Child := DL.No_Child;
            New_PID       : Process_ID := No_Process;
            No_Handles    : constant IPC.Sent_Handles (1 .. 0) := [others => <>];
            Cap           : MO.Memory := MO.No_Memory;
            Cap_Bytes     : Unsigned_64 := 0;
            Cap_Adopted   : Boolean := False;
            Swapped_OK    : Boolean := False;
            Stage         : Unsigned_64 := 0;
            Ignore_MO     : Memory_Object_ABI.Outcome;
            Ignore_Close  : Boolean;
            Ignore_Sleep  : Unsigned_64;
         begin
            if procmgrPID /= No_Process and then from = procmgrPID
              and then msg.senderDomain = Domain_Identities.System_Domain
            then
               for I in 1 .. inventoryCount loop
                  if Bound_To (I, "nvme.drv")
                    and then Ordinal_Of (I, "nvme.drv") = Wanted_Ord
                    and then instances (I).PID /= No_Process
                  then
                     Slot_Idx := I;
                     exit;
                  end if;
               end loop;
            end if;

            if Slot_Idx /= 0 then
               Stage := 1;
               Old_Child := instances (Slot_Idx).Child;
               Old_PID   := instances (Slot_Idx).PID;

               --  1. Flush all dirty filesystem blocks before quiescing old nvme.drv.
               if Flush_Filesystem_Volumes then
                  Stage := 2;
                  --  2. Quiesce old nvme.drv and export FIPS 180-4 SHA-384 controller capsule.
                  declare
                     Exp_Req : Message :=
                       (tag => (label => SHA.Op_Handoff_Export, length => 1,
                                protocol => 0, ipc => <>, reserved => 0),
                        authorityTag => 0, words => [0 => 1, others => 0], senderDomain => <>);
                     Exp_Res : constant IPC.Call_Result :=
                       IPC.Call_With (DL.Mailbox (Old_Child), Exp_Req,
                                      CuBit.Monotonic.Milliseconds + 5_000, No_Handles, 1);
                  begin
                     if Exp_Res.Answered and then Exp_Res.Tag.label = REPLY_OK
                       and then Exp_Res.Received.Count = 1
                     then
                        Cap_Bytes := Exp_Req.words (0);
                        declare
                           Acc : constant IPC.Accepted_Memory :=
                             IPC.Accept_Memory (IPC.Carried_At (Exp_Res.Received, 1));
                        begin
                           if Acc.OK then
                              Cap := Acc.Value;
                              if MO.Adopt (Cap) = Memory_Object_ABI.Done then
                                 Cap_Adopted := True;
                              end if;
                           end if;
                        end;
                     end if;
                  end;

                  if Cap_Adopted then
                     Stage := 3;
                     --  3. Retire old nvme.drv cleanly so its PCI IOMMU domain,
                     --     DMA allocation, and MSI-X vectors release before successor starts.
                     Close_Message_Interrupts (instances (Slot_Idx).Interrupts);
                     declare
                        Com_Req : Message :=
                          (tag => (label => SHA.Op_Handoff_Commit, length => 0,
                                   protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0, words => [others => 0], senderDomain => <>);
                        Com_Tag : MessageTag;
                        pragma Unreferenced (Com_Tag);
                     begin
                        Com_Tag := capCall (DL.Mailbox (Old_Child), Com_Req, CuBit.Monotonic.Milliseconds + 5_000);
                     end;
                     for Wait_Try in 1 .. 200 loop
                        exit when Wanted_Ord = 0 and then Registered_Driver (DRIVER_NVME) /= Old_PID;
                        Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                     end loop;
                     Ignore_Sleep := CuBit.Waits.Sleep_For (50);

                     Stage := 4;
                     --  4. Spawn fresh successor nvme.drv (new PID, fresh DMA + IOMMU + MSI-X).
                     New_Child := spawnFromBootStorage ("nvme.drv");
                     New_PID := PID_Of (New_Child);
                     if New_PID /= No_Process then
                        instances (Slot_Idx).Child := New_Child;
                        instances (Slot_Idx).PID := New_PID;
                        steerInterrupts (New_Child, "nvme.drv");
                        setupNvme (Slot_Idx);
                        if Wanted_Ord /= 0 then
                           DL.Withhold (New_Child, "registration");
                        end if;
                        Give_Logstore (New_Child, Next_Log_Issuance);
                        if DL.Start (New_Child) then
                           Stage := 5;
                           declare
                              use CuBit.NVMe_Control;
                              Cfg : Message :=
                                (tag => (label => Operation'Enum_Rep
                                           (if instances (Slot_Idx).Interrupts.Mode /= Polled
                                            then Configure_Interrupts else Configure_Polled),
                                         length => 0, protocol => 0, ipc => <>, reserved => 0),
                                 authorityTag => 0, words => [others => 0], senderDomain => <>);
                              Resp : MessageTag;
                           begin
                              Resp := capCall (DL.Mailbox (New_Child), Cfg, CuBit.Monotonic.Milliseconds + 5_000);
                              if Resp.label = REPLY_OK then
                                 Open_Message_Interrupts (instances (Slot_Idx).Interrupts);
                              else
                                 Close_Message_Interrupts (instances (Slot_Idx).Interrupts);
                              end if;
                           end;

                           Stage := 6;
                           declare
                              Rdy_Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 3_000;
                              Rdy_OK       : Boolean := False;
                              Got_Msg      : Boolean := False;
                              R_Sender     : Process_ID;
                              R_Msg        : Message;
                              Ignore_R     : Unsigned_64;
                           begin
                              while CuBit.Monotonic.Milliseconds < Rdy_Deadline loop
                                 FRT.Poll_Request (R_Sender, R_Msg, Got_Msg);
                                 if Got_Msg then
                                    if R_Sender = New_PID
                                      and then not
                                        (R_Msg.tag.label = CuBit.Late_Introduction.Await_Request
                                         and then R_Msg.authorityTag = CuBit.Late_Introduction.Introducer_Tag)
                                    then
                                       Ignore_R := reply (R_Sender, NULL_MESSAGE);
                                       Rdy_OK := R_Msg.tag.label = OP_READY;
                                       exit;
                                    else
                                       Answer_Startup_Message (R_Sender, R_Msg);
                                    end if;
                                 else
                                    Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                                 end if;
                              end loop;

                              if Rdy_OK then
                                 Stage := 7;
                                 --  5. Hand adopted SHA-384 controller capsule to successor
                                 --     to verify hardware identity (BAR0, blocks, sector size, BDF).
                                 declare
                                    Adp_Req : Message :=
                                      (tag => (label => SHA.Op_Handoff_Adopt, length => 2,
                                               protocol => 0, ipc => <>, reserved => 0),
                                       authorityTag => 0,
                                       words => [0 => Cap_Bytes, 1 => 1, others => 0],
                                       senderDomain => <>);
                                    Adp_Res : constant IPC.Call_Result :=
                                      IPC.Call_With
                                        (DL.Mailbox (New_Child), Adp_Req,
                                         CuBit.Monotonic.Milliseconds + 5_000,
                                         [1 => IPC.Copied (MO.Copy (Cap, H.Read_Only))], 0);
                                 begin
                                    if Adp_Res.Answered and then Adp_Res.Tag.label = REPLY_OK then
                                       Stage := 8;
                                       --  6. Atomically rebind filesystem.svc onto successor nvme.drv
                                       --     with zero dropped open file handles!
                                       if Rebind_Storage (Fs_Attachments.NVMe_Device, New_Child,
                                                          Fs_Attachments.Device_Ordinal (Wanted_Ord))
                                       then
                                          Stage := 9;
                                          Swapped_OK := True;
                                          Warnings.Inform
                                            ("devmgr: LIVE NVMe hot-swap complete (old pid=" &
                                             Decimal (Natural (To_Word (Old_PID) and 16#FFFF_FFFF#)) &
                                             ", new pid=" &
                                             Decimal (Natural (To_Word (New_PID) and 16#FFFF_FFFF#)) &
                                             ", filesystem rebound with zero dropped handles)");
                                       end if;
                                    end if;
                                 end;
                              end if;
                           end;
                        end if;
                     end if;
                  end if;
               end if;
            end if;

            if MO.Valid (Cap) then
               if Cap_Adopted then
                  Ignore_MO := MO.Unadopt (Cap);
               end if;
               Ignore_Close := MO.Close (Cap);
            end if;

            declare
               Ans : constant Message :=
                 (tag => (label => (if Swapped_OK then REPLY_OK else CuBit.Devices.REPLY_ERROR),
                          length => 3, protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0,
                  words => [0 => To_Word (Old_PID), 1 => To_Word (New_PID), 2 => Stage, others => 0],
                  senderDomain => <>);
            begin
               if Saved_Rep.Saved then
                  declare
                     Answered_OK : constant Boolean := IPC.Answer (Saved_Rep.Handle, Ans);
                     pragma Unreferenced (Answered_OK);
                  begin
                     null;
                  end;
               else
                  ret := reply (from, Ans);
               end if;
            end;
         end;
      elsif msg.tag.label = CuBit.Service_Replacement.Handoff_Swap_Devmgr_Service_Operation then
         --  HOTSWAP-001.5 / 001.6: Universal live hot-swap & self-export verification
         --  for devmgr-managed services (System-domain procmgr-only):
         --    words(0) = 2 -> live netmgr.svc hot-swap (SHA-384 Net_Handoff_ABI capsule
         --                    export -> MO.Adopt -> commit -> respawn -> Op_Handoff_Adopt)
         --    words(0) = 3 -> devmgr.svc self-export SHA-384 Root_Handoff_ABI capsule
         --                    + SPARK-proved Devmgr_Bindings_Consistent verification
         declare
            package MO  renames CuBit.Handles.Memory_Objects;
            package SHA renames Service_Handoff_ABI;
            package RHA renames Root_Handoff_ABI;
            use type Memory_Object_ABI.Outcome, SHA.Decode_Status;

            Target_Id    : constant Unsigned_64 := msg.words (0);
            Saved_Rep    : constant IPC.Saved_Reply := IPC.Save_Reply;
            No_Handles   : constant IPC.Sent_Handles (1 .. 0) := [others => <>];
            OK_Res       : Boolean := False;
            W0           : Unsigned_64 := 0;
            W1           : Unsigned_64 := 0;
            Stage        : Unsigned_64 := 0;
            Ignore_MO    : Memory_Object_ABI.Outcome;
            Ignore_Close : Boolean;
            Ignore_Sleep : Unsigned_64;
         begin
            if procmgrPID /= No_Process and then from = procmgrPID
              and then msg.senderDomain = Domain_Identities.System_Domain
            then
               if Target_Id = 2 and then netmgrPID /= No_Process then
                  --  LIVE netmgr.svc HOT-SWAP
                  declare
                     Old_Child   : constant DL.Child := netmgrChild;
                     Old_PID     : constant Process_ID := netmgrPID;
                     New_Child   : DL.Child := DL.No_Child;
                     New_PID     : Process_ID := No_Process;
                     Cap         : MO.Memory := MO.No_Memory;
                     Cap_Bytes   : Unsigned_64 := 0;
                     Cap_Adopted : Boolean := False;
                  begin
                     W0 := To_Word (Old_PID);
                     Stage := 1;
                     --  1. Export SHA-384 Net_Handoff_ABI capsule from live netmgr.svc.
                     declare
                        Exp_Req : Message :=
                          (tag => (label => SHA.Op_Handoff_Export, length => 1,
                                   protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0, words => [0 => 1, others => 0], senderDomain => <>);
                        Exp_Res : constant IPC.Call_Result :=
                          IPC.Call_With (DL.Mailbox (Old_Child), Exp_Req,
                                         CuBit.Monotonic.Milliseconds + 5_000, No_Handles, 1);
                     begin
                        if Exp_Res.Answered and then Exp_Res.Tag.label = REPLY_OK
                          and then Exp_Res.Received.Count = 1
                        then
                           Cap_Bytes := Exp_Req.words (0);
                           declare
                              Acc : constant IPC.Accepted_Memory :=
                                IPC.Accept_Memory (IPC.Carried_At (Exp_Res.Received, 1));
                           begin
                              if Acc.OK then
                                 Cap := Acc.Value;
                                 if MO.Adopt (Cap) = Memory_Object_ABI.Done then
                                    Cap_Adopted := True;
                                 end if;
                              end if;
                           end;
                        end if;
                     end;

                     if Cap_Adopted then
                        Stage := 2;
                        --  2. Commit & retire old netmgr.svc cleanly (without revoking capsule).
                        declare
                           Com_Req : Message :=
                             (tag => (label => SHA.Op_Handoff_Commit, length => 0,
                                      protocol => 0, ipc => <>, reserved => 0),
                              authorityTag => 0, words => [others => 0], senderDomain => <>);
                           Com_Tag : MessageTag;
                           pragma Unreferenced (Com_Tag);
                        begin
                           Com_Tag := capCall (DL.Mailbox (Old_Child), Com_Req, CuBit.Monotonic.Milliseconds + 5_000);
                        end;
                        for Wait_Try in 1 .. 200 loop
                           exit when Registered_Driver (DRIVER_NETMGR) /= Old_PID;
                           Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                        end loop;
                        Ignore_Sleep := CuBit.Waits.Sleep_For (25);

                        Stage := 3;
                        --  3. Spawn fresh successor netmgr.svc with identical scopes & handles.
                        New_Child := spawnFromBootStorage ("netmgr.svc");
                        New_PID := PID_Of (New_Child);
                        W1 := To_Word (New_PID);
                        if New_PID /= No_Process then
                           if netstackPID /= No_Process then
                              DL.Give (New_Child, "netstack",
                                H.Badged (DL.Mailbox (netstackChild), H.Read_Write,
                                          CuBit.Network_Authority.Manager_Authority_Tag));
                           else
                              DL.Withhold (New_Child, "netstack");
                           end if;
                           sendDeclaredConfigScopes (New_Child, "netmgr.svc");
                           Give_Logstore (New_Child, Netmgr_Log_Issuance);
                           if DL.Start (New_Child) then
                              Stage := 4;
                              declare
                                 Rdy_Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 3_000;
                                 Rdy_OK       : Boolean := False;
                                 Got_Msg      : Boolean := False;
                                 R_Sender     : Process_ID;
                                 R_Msg        : Message;
                                 Ignore_R     : Unsigned_64;
                              begin
                                 while CuBit.Monotonic.Milliseconds < Rdy_Deadline loop
                                    FRT.Poll_Request (R_Sender, R_Msg, Got_Msg);
                                    if Got_Msg then
                                       if R_Sender = New_PID
                                         and then not
                                           (R_Msg.tag.label = CuBit.Late_Introduction.Await_Request
                                            and then R_Msg.authorityTag = CuBit.Late_Introduction.Introducer_Tag)
                                       then
                                          Ignore_R := reply (R_Sender, NULL_MESSAGE);
                                          Rdy_OK := R_Msg.tag.label = OP_READY;
                                          exit;
                                       else
                                          Answer_Startup_Message (R_Sender, R_Msg);
                                       end if;
                                    else
                                       Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                                    end if;
                                 end loop;

                                 if Rdy_OK then
                                    Stage := 5;
                                    DL.Provide (Unsigned_32 (DRIVER_NETMGR), DL.Mailbox (New_Child));
                                    netmgrChild := New_Child;
                                    netmgrPID := New_PID;
                                    --  4. Hand adopted SHA-384 Net_Handoff_ABI capsule to successor!
                                    declare
                                       Adp_Req : Message :=
                                         (tag => (label => SHA.Op_Handoff_Adopt, length => 1,
                                                  protocol => 0, ipc => <>, reserved => 0),
                                          authorityTag => 0,
                                          words => [0 => Cap_Bytes, others => 0],
                                          senderDomain => <>);
                                       Adp_Res : constant IPC.Call_Result :=
                                         IPC.Call_With
                                           (DL.Mailbox (New_Child), Adp_Req,
                                            CuBit.Monotonic.Milliseconds + 5_000,
                                            [1 => IPC.Copied (MO.Copy (Cap, H.Read_Only))], 0);
                                    begin
                                       if Adp_Res.Answered and then Adp_Res.Tag.label = REPLY_OK then
                                          Stage := 6;
                                          OK_Res := True;
                                          Warnings.Inform
                                            ("devmgr: LIVE netmgr.svc hot-swap complete (old pid=" &
                                             Decimal (Natural (To_Word (Old_PID) and 16#FFFF_FFFF#)) &
                                             ", new pid=" &
                                             Decimal (Natural (To_Word (New_PID) and 16#FFFF_FFFF#)) &
                                             ", SHA-384 Net_Handoff_ABI adopted=OK)");
                                       end if;
                                    end;
                                 end if;
                              end;
                           end if;
                        end if;
                     end if;

                     if MO.Valid (Cap) then
                        if Cap_Adopted then
                           Ignore_MO := MO.Unadopt (Cap);
                        end if;
                        Ignore_Close := MO.Close (Cap);
                     end if;
                  end;

               elsif Target_Id = 3 then
                  --  HOTSWAP-001.6: Self-export live devmgr PCI device bindings into a
                  --  FIPS 180-4 SHA-384 Root_Handoff_ABI capsule & prove consistency!
                  declare
                     Items : RHA.Binding_Array (1 .. RHA.Max_Bindings) := [others => <>];
                     B_Cnt : Natural := 0;
                     Cap   : MO.Memory := MO.No_Memory;
                     Map_A : System.Address := System.Null_Address;
                     MO_St : Memory_Object_ABI.Outcome;
                     Off_B : constant Natural := SHA.Header_Bytes + SHA.Section_Entry_Bytes;
                     B_Len : Natural := 0;
                     Tot_B : Natural := 0;
                     Pgs   : Memory_Object_ABI.Page_Count := 1;
                  begin
                     Stage := 1;
                     for I in 1 .. inventoryCount loop
                        exit when B_Cnt >= RHA.Max_Bindings;
                        if deviceBindings (I).Kind = DI.Bound
                          and then deviceBindings (I).Driver <= Devmgr_Bindings.Index.Count
                        then
                           declare
                              D_Name : constant String := Devmgr_Bindings.Name_Of (deviceBindings (I).Driver);
                              L      : constant Natural := Natural'Min (D_Name'Length, RHA.Max_Driver_Name);
                              Mode_B : constant Unsigned_8 :=
                                (case instances (I).Interrupts.Mode is
                                    when Polled    => 0,
                                    when MSI_Mode  => 1,
                                    when MSIX_Mode => 2);
                           begin
                              if L > 0 and then inventory (I).location.slot <= 31
                                and then inventory (I).location.func <= 7
                              then
                                 B_Cnt := B_Cnt + 1;
                                 Items (B_Cnt) :=
                                   (PCI_Bus        => inventory (I).location.bus,
                                    PCI_Slot       => inventory (I).location.slot,
                                    PCI_Func       => inventory (I).location.func,
                                    Interrupt_Mode => Mode_B,
                                    Ordinal        => Unsigned_16 (Ordinal_Of (I, D_Name)),
                                    Flags          => (if instances (I).PID /= No_Process then 1 else 0),
                                    Driver_PID     => To_Word (instances (I).PID),
                                    BAR0_Phys      => 0,
                                    Name_Length    => L,
                                    Driver_Name    => [others => ' ']);
                                 Items (B_Cnt).Driver_Name (1 .. L) :=
                                   D_Name (D_Name'First .. D_Name'First + L - 1);
                              end if;
                           end;
                        end if;
                     end loop;

                     B_Len := B_Cnt * RHA.Binding_Record_Bytes;
                     Tot_B := Off_B + ((B_Len + 7) / 8) * 8;
                     Pgs   := Memory_Object_ABI.Page_Count ((Tot_B + 4095) / 4096);
                     W0    := Unsigned_64 (B_Cnt);
                     W1    := Unsigned_64 (Tot_B);
                     Stage := 2;

                     MO_St := MO.Create (MO.Own_Process, Pgs, Writable => True, Item => Cap, Grant => True);
                     if MO_St = Memory_Object_ABI.Done then
                        MO_St := MO.Map (Cap, Writable => True, Address => Map_A);
                        if MO_St = Memory_Object_ABI.Done and then Map_A /= System.Null_Address then
                           Stage := 3;
                           declare
                              Buf  : SHA.Byte_Buffer (0 .. Tot_B - 1) with Import, Address => Map_A;
                              Hdr  : SHA.Capsule_Header :=
                                (Magic         => SHA.Capsule_Magic,
                                 ABI_Major_Ver => SHA.ABI_Major,
                                 ABI_Minor_Ver => SHA.ABI_Minor,
                                 Service_Kind  => SHA.Service_Devmgr,
                                 Digest_Alg    => SHA.Digest_Alg_SHA384,
                                 Flags         => 0,
                                 Generation    => 1,
                                 Total_Bytes   => Unsigned_64 (Tot_B),
                                 Section_Count => 1,
                                 Dir_Offset    => SHA.Header_Bytes,
                                 Source_PID    => To_Word (myPID),
                                 Timestamp_Ms  => CuBit.Monotonic.Milliseconds,
                                 Digest        => SHA.Zero_Digest);
                              Copy : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Tot_B - 1));
                              Dig  : SPARKTLSCrypto.Hashing.SHA384.Digest;
                              D_Hdr  : SHA.Capsule_Header;
                              D_Dir  : SHA.Section_Directory;
                              D_St   : SHA.Decode_Status;
                              D_Calc : SHA.Digest_Bytes;
                              D_It   : RHA.Binding_Array (1 .. RHA.Max_Bindings) := [others => <>];
                              D_N    : Natural := 0;
                              D_All  : Boolean := True;
                           begin
                              Buf := [others => 0];
                              SHA.Encode_Section_Entry
                                (Buf, 0, (Kind => RHA.Sec_Devmgr_Bindings, Version => RHA.Section_Version_V1, Flags => 0,
                                          Offset => Unsigned_64 (Off_B), Length => Unsigned_64 (B_Len)));
                              for I in 1 .. B_Cnt loop
                                 RHA.Encode_Device_Binding (Buf, Off_B + (I - 1) * RHA.Binding_Record_Bytes, Items (I));
                              end loop;
                              SHA.Encode_Header (Buf, Hdr);
                              for I in 0 .. Tot_B - 1 loop
                                 Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
                              end loop;
                              SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy);
                              for I in SHA.Digest_Index loop
                                 Hdr.Digest (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
                              end loop;
                              SHA.Encode_Header (Buf, Hdr);

                              Stage := 4;
                              SHA.Decode_Header (Buf, D_Hdr, D_St);
                              if D_St = SHA.Status_OK and then D_Hdr.Service_Kind = SHA.Service_Devmgr
                                and then D_Hdr.Total_Bytes = Unsigned_64 (Tot_B)
                              then
                                 for I in 0 .. Tot_B - 1 loop
                                    if I in SHA.Digest_Field_Offset .. SHA.Digest_Field_End then
                                       Copy (SPARKNaCl.N32 (I)) := 0;
                                    else
                                       Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
                                    end if;
                                 end loop;
                                 SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy);
                                 for I in SHA.Digest_Index loop
                                    D_Calc (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
                                 end loop;
                                 if SHA.Digests_Equal (D_Hdr.Digest, D_Calc) then
                                    SHA.Decode_And_Validate_Directory (Buf, D_Hdr, D_Dir, D_St);
                                    if D_St = SHA.Status_OK and then D_Hdr.Section_Count = 1 then
                                       D_N := Natural'Min
                                         (Natural (D_Dir (0).Length) / RHA.Binding_Record_Bytes, RHA.Max_Bindings);
                                       for I in 1 .. D_N loop
                                          declare
                                             OK_I : Boolean;
                                          begin
                                             RHA.Decode_Device_Binding
                                               (Buf, Natural (D_Dir (0).Offset) + (I - 1) * RHA.Binding_Record_Bytes,
                                                D_It (I), OK_I);
                                             if not OK_I then D_All := False; end if;
                                          end;
                                       end loop;
                                       if D_All and then RHA.Devmgr_Bindings_Consistent (D_It (1 .. D_N)) then
                                          Stage := 5;
                                          OK_Res := True;
                                          Warnings.Inform
                                            ("devmgr: HOTSWAP-001.6 self-export SHA-384 Root_Handoff_ABI verified (bindings=" &
                                             Decimal (D_N) & ", bytes=" & Decimal (Tot_B) & ")");
                                       end if;
                                    end if;
                                 end if;
                              end if;
                           end;
                           Ignore_MO := MO.Unmap (Cap);
                        end if;
                        Ignore_Close := MO.Close (Cap);
                     end if;
                  end;
               end if;
            end if;

            declare
               Ans : constant Message :=
                 (tag => (label => (if OK_Res then REPLY_OK else CuBit.Devices.REPLY_ERROR),
                          length => 3, protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0,
                  words => [0 => W0, 1 => W1, 2 => Stage, others => 0],
                  senderDomain => <>);
            begin
               if Saved_Rep.Saved then
                  declare
                     Answered_OK : constant Boolean := IPC.Answer (Saved_Rep.Handle, Ans);
                     pragma Unreferenced (Answered_OK);
                  begin
                     null;
                  end;
               else
                  ret := reply (from, Ans);
               end if;
            end;
         end;
      elsif msg.tag.label = CuBit.Service_Replacement.Handoff_Swap_Radeon_GPU_Operation then
         --  Live radeon-gpu.drv hot-swap (System-domain procmgr-only):
         --  words(0) = ELF byte length (0 => respawn boot storage binary for rollback);
         --  when words(0) > 0, carries 1 read-only CAP_MEMORY handle with the
         --  SIGN-001-verified candidate ELF64. Returns immediately after DL.Start +
         --  Configure so devmgr's main loop serves Enable_MSI / Alloc_Slab cleanly.
         declare
            package MO renames CuBit.Handles.Memory_Objects;
            use type Memory_Object_ABI.Outcome;
            ELF_Bytes    : constant Unsigned_64 := msg.words (0);
            Saved_Rep    : constant IPC.Saved_Reply := IPC.Save_Reply;
            Taken        : constant IPC.Received_Handles :=
              (if ELF_Bytes > 0 then IPC.Take_Offered (from, 1)
               else (Count => 0, others => <>));
            ELF_Mem      : MO.Memory := MO.No_Memory;
            ELF_Addr     : System.Address := System.Null_Address;
            ELF_Mapped   : Boolean := False;
            Launched     : Boolean := False;
            Old_PID      : constant Process_ID := Radeon_PID;
            Ignore_MO    : Memory_Object_ABI.Outcome;
            Ignore_Close : Boolean;
            Ignore_Sleep : Unsigned_64;
            pragma Unreferenced (Ignore_MO, Ignore_Close, Ignore_Sleep);
         begin
            if procmgrPID /= No_Process and then from = procmgrPID
              and then msg.senderDomain = Domain_Identities.System_Domain
              and then radeonDev.found
            then
               --  SYSCALL_SPAWN refuses addresses inside Memory_Object_Windows
               --  (Process.User_Memory.Admitted), so copy the lent ELF into
               --  devmgr's private Boot_Spawn_Base owned reservation first.
               if ELF_Bytes > 0 and then ELF_Bytes <= Boot_Buffer_Bytes and then Taken.Count = 1 then
                  declare
                     Acc    : constant IPC.Accepted_Memory :=
                       IPC.Accept_Memory (IPC.Carried_At (Taken, 1));
                     Needed : constant Unsigned_64 := CuBit.Owned_Reservations.Page_Round (ELF_Bytes);
                  begin
                     if Acc.OK and then Needed > 0 and then Needed <= Boot_Buffer_Bytes then
                        ELF_Mem := Acc.Value;
                        if MO.Map (ELF_Mem, Writable => False, Address => ELF_Addr) = Memory_Object_ABI.Done
                          and then ELF_Addr /= System.Null_Address
                        then
                           if Boot_Spawn_Base = 0 then
                              Boot_Spawn_Base := CuBit.Owned_Reservations.Reserve (Boot_Buffer_Bytes);
                           end if;
                           if Boot_Spawn_Base /= 0 then
                              if Needed <= Boot_Spawn_Committed
                                or else CuBit.Owned_Reservations.Change
                                  (Boot_Spawn_Base + Boot_Spawn_Committed,
                                   Needed - Boot_Spawn_Committed,
                                   CuBit.Owned_Reservations.Commit)
                              then
                                 if Needed > Boot_Spawn_Committed then
                                    Boot_Spawn_Committed := Needed;
                                 end if;
                                 declare
                                    type Byte_Buf is array (1 .. Natural (ELF_Bytes)) of Unsigned_8;
                                    Src : Byte_Buf with Import, Address => ELF_Addr;
                                    Dst : Byte_Buf with Import, Address => To_Address (Integer_Address (Boot_Spawn_Base));
                                 begin
                                    Dst := Src;
                                 end;
                                 ELF_Mapped := True;
                              end if;
                           end if;
                           Ignore_MO := MO.Unmap (ELF_Mem);
                        end if;
                        Ignore_Close := MO.Close (ELF_Mem);
                        ELF_Mem := MO.No_Memory;
                     end if;
                  end;
               end if;

               if ELF_Bytes = 0 or else ELF_Mapped then
                  --  1. Gracefully quiesce & retire the live radeon-gpu.drv instance.
                  if Old_PID /= No_Process and then H.Valid (Radeon_Broker) then
                     declare
                        Stop_Req : Message :=
                          (tag => (label => Radeon_GPU_Boot.Stop_Label, length => 0,
                                   protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0, words => [others => 0], senderDomain => <>);
                        Stop_Tag : MessageTag;
                        Reclaimed : Unsigned_64;
                     begin
                        Stop_Tag := capCall (Radeon_Broker, Stop_Req, CuBit.Monotonic.Milliseconds + 2_000);
                        for Wait_Try in 1 .. 150 loop
                           exit when Registered_Driver (DRIVER_GPU) /= Old_PID;
                           Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                        end loop;
                        if Stop_Tag /= NULL_TAG and then Registered_Driver (DRIVER_GPU) /= Old_PID
                          and then H.Valid (Radeon_Control)
                        then
                           Reclaimed := HC.Release_Quiesced_DMA (Old_PID, Radeon_Control);
                           if Reclaimed /= Unsigned_64'Last then
                              debugPrint ("devmgr: reclaimed" & Reclaimed'Image &
                                " quiesced radeon retained DMA block(s)" & LF);
                           end if;
                        end if;
                     end;
                  end if;
                  if H.Valid (Radeon_Broker) then
                     declare
                        Ignore_Ep : constant IPC.Close_Result := IPC.Close (Radeon_Broker);
                        pragma Unreferenced (Ignore_Ep);
                     begin
                        Radeon_Broker := H.No_Endpoint;
                     end;
                  end if;
                  if Radeon_Child /= DL.No_Child then
                     DL.Abandon (Radeon_Child);
                     Radeon_Child := DL.No_Child;
                  end if;
                  Close_Message_Interrupts (radeonInterrupts);
                  Radeon_PID := No_Process;
                  Radeon_Control := H.No_Process;
                  Radeon_Mailbox := H.No_Endpoint;
                  Radeon_MSI_Enabled := False;
                  Radeon_Slab_Phys := [others => 0];
                  if CuBit.Handles.Notifications.Valid (Intel_Control_Waker) then
                     declare
                        Ignore_W : constant Boolean :=
                          CuBit.Handles.Notifications.Close (Intel_Control_Waker);
                        pragma Unreferenced (Ignore_W);
                     begin
                        null;
                     end;
                     Intel_Control_Waker := CuBit.Handles.Notifications.No_Waker;
                  end if;
                  Intel_Control_Tokens := [others => 0];
                  Intel_Control_Cursor := 1;
                  Ignore_Sleep := CuBit.Waits.Sleep_For (25);

                  --  2. Spawn successor radeon-gpu.drv with identical PCI BAR/DMA/MSI grants.
                  Launch_Radeon_Driver
                    (Use_ELF  => ELF_Bytes > 0,
                     ELF_Addr => (if ELF_Bytes > 0 then To_Address (Integer_Address (Boot_Spawn_Base))
                                  else System.Null_Address),
                     ELF_Size => ELF_Bytes,
                     Launched => Launched);
               end if;
            end if;

            if MO.Valid (ELF_Mem) then
               Ignore_Close := MO.Close (ELF_Mem);
            end if;

            declare
               Ans : constant Message :=
                 (tag => (label => (if Launched then REPLY_OK else CuBit.Devices.REPLY_ERROR),
                          length => 2, protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0,
                  words => [0 => To_Word (Radeon_PID), 1 => To_Word (Old_PID), others => 0],
                  senderDomain => <>);
            begin
               if Saved_Rep.Saved then
                  declare
                     Answered_OK : constant Boolean := IPC.Answer (Saved_Rep.Handle, Ans);
                     pragma Unreferenced (Answered_OK);
                  begin
                     null;
                  end;
               else
                  ret := reply (from, Ans);
               end if;
            end;
         end;
      elsif msg.tag.label = CuBit.Service_Replacement.Handoff_Swap_Intel_GPU_Operation then
         --  Live intel-gpu.drv hot-swap (System-domain procmgr-only):
         --  words(0) = ELF byte length (0 => respawn boot storage binary for rollback);
         --  when words(0) > 0, carries 1 read-only CAP_MEMORY handle with the
         --  SIGN-001-verified candidate ELF64. Returns immediately after DL.Start +
         --  Configure so devmgr's main loop serves forcewake/display/GGTT/DMA/MSI cleanly.
         declare
            package MO renames CuBit.Handles.Memory_Objects;
            use type Memory_Object_ABI.Outcome;
            ELF_Bytes    : constant Unsigned_64 := msg.words (0);
            Saved_Rep    : constant IPC.Saved_Reply := IPC.Save_Reply;
            Taken        : constant IPC.Received_Handles :=
              (if ELF_Bytes > 0 then IPC.Take_Offered (from, 1)
               else (Count => 0, others => <>));
            ELF_Mem      : MO.Memory := MO.No_Memory;
            ELF_Addr     : System.Address := System.Null_Address;
            ELF_Mapped   : Boolean := False;
            Launched     : Boolean := False;
            Old_PID      : constant Process_ID := Intel_Inspection_PID;
            Rel_Ext_OK   : Boolean := False;
            Rel_Alloc_OK : Boolean := False;
            Cfg_OK       : Boolean := False;
            Ignore_MO    : Memory_Object_ABI.Outcome;
            Ignore_Close : Boolean;
            Ignore_Sleep : Unsigned_64;
            pragma Unreferenced (Ignore_MO, Ignore_Close, Ignore_Sleep);
         begin
            if procmgrPID /= No_Process and then from = procmgrPID
              and then msg.senderDomain = Domain_Identities.System_Domain
              and then intelDev.found
            then
               if ELF_Bytes > 0 and then ELF_Bytes <= Boot_Buffer_Bytes and then Taken.Count = 1 then
                  declare
                     Acc    : constant IPC.Accepted_Memory :=
                       IPC.Accept_Memory (IPC.Carried_At (Taken, 1));
                     Needed : constant Unsigned_64 := CuBit.Owned_Reservations.Page_Round (ELF_Bytes);
                  begin
                     if Acc.OK and then Needed > 0 and then Needed <= Boot_Buffer_Bytes then
                        ELF_Mem := Acc.Value;
                        if MO.Map (ELF_Mem, Writable => False, Address => ELF_Addr) = Memory_Object_ABI.Done
                          and then ELF_Addr /= System.Null_Address
                        then
                           if Boot_Spawn_Base = 0 then
                              Boot_Spawn_Base := CuBit.Owned_Reservations.Reserve (Boot_Buffer_Bytes);
                           end if;
                           if Boot_Spawn_Base /= 0 then
                              if Needed <= Boot_Spawn_Committed
                                or else CuBit.Owned_Reservations.Change
                                  (Boot_Spawn_Base + Boot_Spawn_Committed,
                                   Needed - Boot_Spawn_Committed,
                                   CuBit.Owned_Reservations.Commit)
                              then
                                 if Needed > Boot_Spawn_Committed then
                                    Boot_Spawn_Committed := Needed;
                                 end if;
                                 declare
                                    type Byte_Buf is array (1 .. Natural (ELF_Bytes)) of Unsigned_8;
                                    Src : Byte_Buf with Import, Address => ELF_Addr;
                                    Dst : Byte_Buf with Import, Address => To_Address (Integer_Address (Boot_Spawn_Base));
                                 begin
                                    Dst := Src;
                                 end;
                                 ELF_Mapped := True;
                              end if;
                           end if;
                           Ignore_MO := MO.Unmap (ELF_Mem);
                        end if;
                        Ignore_Close := MO.Close (ELF_Mem);
                        ELF_Mem := MO.No_Memory;
                     end if;
                  end;
               end if;

               if ELF_Bytes = 0 or else ELF_Mapped then
                  --  1. Gracefully quiesce & retire the live intel-gpu.drv instance.
                  if Old_PID /= No_Process and then H.Valid (Intel_Broker) then
                     declare
                        Stop_Req : Message :=
                          (tag => (label => Intel_GPU_Boot.Stop_Label, length => 0,
                                   protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0, words => [others => 0], senderDomain => <>);
                        Stop_Tag : MessageTag;
                        Reclaimed : Unsigned_64;
                     begin
                        Stop_Tag := capCall (Intel_Broker, Stop_Req, CuBit.Monotonic.Milliseconds + 2_500);
                        for Wait_Try in 1 .. 150 loop
                           exit when Registered_Driver (DRIVER_GPU) /= Old_PID;
                           Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                        end loop;
                        if Registered_Driver (DRIVER_GPU) = Old_PID and then H.Valid (Intel_Control) then
                           Ignore_Sleep := HC.Send_Control
                             (Old_PID,
                              CuBit.Control_Events.Control_Kind'Enum_Rep (CuBit.Control_Events.Stop),
                              Intel_Control);
                           for Wait_Try in 1 .. 50 loop
                              exit when Registered_Driver (DRIVER_GPU) /= Old_PID;
                              Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                           end loop;
                        end if;
                        if Stop_Tag /= NULL_TAG and then Registered_Driver (DRIVER_GPU) /= Old_PID
                          and then H.Valid (Intel_Control)
                        then
                           Reclaimed := HC.Release_Quiesced_DMA (Old_PID, Intel_Control);
                           if Reclaimed /= Unsigned_64'Last then
                              debugPrint ("devmgr: reclaimed" & Reclaimed'Image &
                                " quiesced intel retained DMA block(s)" & LF);
                           end if;
                        end if;
                     end;
                  end if;
                  if H.Valid (Intel_Broker) then
                     declare
                        Ignore_Ep : constant IPC.Close_Result := IPC.Close (Intel_Broker);
                        pragma Unreferenced (Ignore_Ep);
                     begin
                        Intel_Broker := H.No_Endpoint;
                     end;
                  end if;
                  if Intel_Child /= DL.No_Child then
                     DL.Abandon (Intel_Child);
                     Intel_Child := DL.No_Child;
                  end if;
                  Intel_Inspection_PID := No_Process;
                  Intel_Control := H.No_Process;
                  Intel_Mailbox := H.No_Endpoint;
                  if Intel_Allocation_Growth.Pending (Intel_Allocations) then
                     Intel_Allocation_Growth.Step (Intel_Allocations);
                  end if;
                  if H.Valid (Intel_Allocation_Reply) then
                     declare
                        Err_Msg : constant Message :=
                          (tag => (label => 16#F001#, length => 0,
                                   protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0, words => [others => 0], senderDomain => <>);
                        Ignore_A : constant Boolean := IPC.Answer (Intel_Allocation_Reply, Err_Msg);
                        pragma Unreferenced (Ignore_A);
                     begin
                        Intel_Allocation_Reply := H.No_Reply;
                     end;
                  end if;
                  --  Unfreeze PCI config BEFORE Close_Message_Interrupts so Close_MSI
                  --  can clear PCI MSI Enable cleanly.
                  Intel_Config_Frozen := False;
                  Close_Message_Interrupts (intelInterrupts);
                  Intel_GPU_Display_Claim.Reset (Intel_Display_Ownership);
                  Intel_IRQ_Disable.Reset;
                  Intel_IRQ_Active := False;
                  Intel_IRQ_Plan_Ready := False;
                  Intel_MSI_Enable_Attempted := False;
                  Intel_Claim_Base := 0;
                  Intel_Claim_Identity := 0;
                  Intel_Forcewake_Granted := False;
                  Intel_Reset_Granted := [others => False];
                  Intel_Reset_Authorized := False;
                  Intel_Display_Granted := [others => False];
                  Intel_PHY_Granted := [others => False];
                  Intel_Pipe_Granted := [others => False];
                  Intel_Modeset_Granted := [others => False];
                  Intel_GGTT_Granted := False;
                  Intel_GGTT_BAR := 0;
                  Intel_GGTT_Bytes := 0;
                  Intel_GGTT_Write_Attempted := False;
                  Intel_Buffer_Attempted := False;
                  Intel_Buffer_Physical := 0;
                  Intel_ADS_Attempted := False;
                  Intel_ADS_Physical := 0;
                  Intel_Buffer_Arena_Granted := False;
                  Intel_Heap_Configured := False;
                  Intel_Requested_Bytes := 0;
                  Buffer_Allocations.Reset (Intel_Buffer_Pool);
                  Reset_Intel_Extent_Growth (Rel_Ext_OK);
                  Reset_Intel_Allocations (Intel_Allocations, Rel_Alloc_OK);
                  Intel_Allocation_Growth.Configure
                    (Intel_Allocations, Intel_Metadata_Quota, Intel_Record_Quota, Cfg_OK);
                  if not (Rel_Ext_OK and then Rel_Alloc_OK and then Cfg_OK) then
                     Warnings.Warn ("devmgr: intel-gpu hot-swap allocator reset incomplete" &
                       " ext=" & Boolean'Image (Rel_Ext_OK) &
                       " alloc=" & Boolean'Image (Rel_Alloc_OK) &
                       " cfg=" & Boolean'Image (Cfg_OK));
                  end if;
                  if CuBit.Handles.Notifications.Valid (Intel_Control_Waker) then
                     declare
                        Ignore_W : constant Boolean :=
                          CuBit.Handles.Notifications.Close (Intel_Control_Waker);
                        pragma Unreferenced (Ignore_W);
                     begin
                        null;
                     end;
                     Intel_Control_Waker := CuBit.Handles.Notifications.No_Waker;
                  end if;
                  Intel_Control_Tokens := [others => 0];
                  Intel_Control_Cursor := 1;
                  Ignore_Sleep := CuBit.Waits.Sleep_For (25);

                  --  2. Spawn successor intel-gpu.drv with identical PCI/register/MSI grants.
                  Launch_Intel_Driver
                    (Use_ELF  => ELF_Bytes > 0,
                     ELF_Addr => (if ELF_Bytes > 0 then To_Address (Integer_Address (Boot_Spawn_Base))
                                  else System.Null_Address),
                     ELF_Size => ELF_Bytes,
                     Hot_Swap => True,
                     Launched => Launched);
               end if;
            end if;

            if MO.Valid (ELF_Mem) then
               Ignore_Close := MO.Close (ELF_Mem);
            end if;

            declare
               Ans : constant Message :=
                 (tag => (label => (if Launched then REPLY_OK else CuBit.Devices.REPLY_ERROR),
                          length => 2, protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0,
                  words => [0 => To_Word (Intel_Inspection_PID), 1 => To_Word (Old_PID), others => 0],
                  senderDomain => <>);
            begin
               if Saved_Rep.Saved then
                  declare
                     Answered_OK : constant Boolean := IPC.Answer (Saved_Rep.Handle, Ans);
                     pragma Unreferenced (Answered_OK);
                  begin
                     null;
                  end;
               else
                  ret := reply (from, Ans);
               end if;
            end;
         end;
      elsif msg.tag.label = CuBit.Service_Replacement.Handoff_Swap_Wifi_Operation then
         --  Live wifi.svc hot-swap with FIPS 180-4 SHA-384 Wifi_Handoff_ABI
         --  capsule (System-domain procmgr-only):
         --  words(0) = ELF byte length (0 => respawn boot storage binary for rollback);
         --  when words(0) > 0, carries 1 read-only CAP_MEMORY handle with the
         --  SIGN-001-verified candidate ELF64.
         declare
            package MO  renames CuBit.Handles.Memory_Objects;
            package SHA renames Service_Handoff_ABI;
            use type Memory_Object_ABI.Outcome;
            ELF_Bytes    : constant Unsigned_64 := msg.words (0);
            Saved_Rep    : constant IPC.Saved_Reply := IPC.Save_Reply;
            Taken        : constant IPC.Received_Handles :=
              (if ELF_Bytes > 0 then IPC.Take_Offered (from, 1)
               else (Count => 0, others => <>));
            ELF_Mem      : MO.Memory := MO.No_Memory;
            ELF_Addr     : System.Address := System.Null_Address;
            ELF_Mapped   : Boolean := False;
            Old_Child    : constant DL.Child := wifiChild;
            Old_PID      : constant Process_ID := wifiPID;
            New_Child    : DL.Child := DL.No_Child;
            New_PID      : Process_ID := No_Process;
            Cap          : MO.Memory := MO.No_Memory;
            Cap_Bytes    : Unsigned_64 := 0;
            Cap_Adopted  : Boolean := False;
            Swapped      : Boolean := False;
            No_Handles   : constant IPC.Sent_Handles (1 .. 0) := [others => <>];
            Ignore_MO    : Memory_Object_ABI.Outcome;
            Ignore_Close : Boolean;
            Ignore_Sleep : Unsigned_64;
            pragma Unreferenced (Ignore_MO, Ignore_Close, Ignore_Sleep);
         begin
            if procmgrPID /= No_Process and then from = procmgrPID
              and then msg.senderDomain = Domain_Identities.System_Domain
            then
               if ELF_Bytes > 0 and then ELF_Bytes <= Boot_Buffer_Bytes and then Taken.Count = 1 then
                  declare
                     Acc    : constant IPC.Accepted_Memory :=
                       IPC.Accept_Memory (IPC.Carried_At (Taken, 1));
                     Needed : constant Unsigned_64 := CuBit.Owned_Reservations.Page_Round (ELF_Bytes);
                  begin
                     if Acc.OK and then Needed > 0 and then Needed <= Boot_Buffer_Bytes then
                        ELF_Mem := Acc.Value;
                        if MO.Map (ELF_Mem, Writable => False, Address => ELF_Addr) = Memory_Object_ABI.Done
                          and then ELF_Addr /= System.Null_Address
                        then
                           if Boot_Spawn_Base = 0 then
                              Boot_Spawn_Base := CuBit.Owned_Reservations.Reserve (Boot_Buffer_Bytes);
                           end if;
                           if Boot_Spawn_Base /= 0 then
                              if Needed <= Boot_Spawn_Committed
                                or else CuBit.Owned_Reservations.Change
                                  (Boot_Spawn_Base + Boot_Spawn_Committed,
                                   Needed - Boot_Spawn_Committed,
                                   CuBit.Owned_Reservations.Commit)
                              then
                                 if Needed > Boot_Spawn_Committed then
                                    Boot_Spawn_Committed := Needed;
                                 end if;
                                 declare
                                    type Byte_Buf is array (1 .. Natural (ELF_Bytes)) of Unsigned_8;
                                    Src : Byte_Buf with Import, Address => ELF_Addr;
                                    Dst : Byte_Buf with Import, Address => To_Address (Integer_Address (Boot_Spawn_Base));
                                 begin
                                    Dst := Src;
                                 end;
                                 ELF_Mapped := True;
                              end if;
                           end if;
                           Ignore_MO := MO.Unmap (ELF_Mem);
                        end if;
                        Ignore_Close := MO.Close (ELF_Mem);
                        ELF_Mem := MO.No_Memory;
                     end if;
                  end;
               end if;

               if ELF_Bytes = 0 or else ELF_Mapped then
                  --  1. Export SHA-384 Wifi_Handoff_ABI capsule from live wifi.svc (if running).
                  if Old_Child /= DL.No_Child and then Old_PID /= No_Process then
                     declare
                        Exp_Req : Message :=
                          (tag => (label => SHA.Op_Handoff_Export, length => 1,
                                   protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0, words => [0 => 1, others => 0], senderDomain => <>);
                        Exp_Res : constant IPC.Call_Result :=
                          IPC.Call_With (DL.Mailbox (Old_Child), Exp_Req,
                                         CuBit.Monotonic.Milliseconds + 3_000, No_Handles, 1);
                     begin
                        if Exp_Res.Answered and then Exp_Res.Tag.label = REPLY_OK
                          and then Exp_Res.Received.Count = 1
                        then
                           Cap_Bytes := Exp_Req.words (0);
                           declare
                              Acc : constant IPC.Accepted_Memory :=
                                IPC.Accept_Memory (IPC.Carried_At (Exp_Res.Received, 1));
                           begin
                              if Acc.OK then
                                 Cap := Acc.Value;
                                 if MO.Adopt (Cap) = Memory_Object_ABI.Done then
                                    Cap_Adopted := True;
                                 end if;
                              end if;
                           end;
                        end if;
                     end;

                     --  Withdraw DRIVER_WIFI during cutover so drivers/clients retry cleanly.
                     DL.Provide (Unsigned_32 (DRIVER_WIFI), H.No_Endpoint);

                     --  2. Commit & retire old wifi.svc cleanly.
                     if Cap_Adopted then
                        declare
                           Com_Req : Message :=
                             (tag => (label => SHA.Op_Handoff_Commit, length => 0,
                                      protocol => 0, ipc => <>, reserved => 0),
                              authorityTag => 0, words => [others => 0], senderDomain => <>);
                           Com_Tag : MessageTag;
                           pragma Unreferenced (Com_Tag);
                        begin
                           Com_Tag := capCall (DL.Mailbox (Old_Child), Com_Req,
                                               CuBit.Monotonic.Milliseconds + 2_000);
                        end;
                     else
                        Ignore_Sleep := HC.Send_Control
                          (Old_PID,
                           CuBit.Control_Events.Control_Kind'Enum_Rep (CuBit.Control_Events.Stop),
                           DL.Control (Old_Child));
                     end if;

                     for Wait_Try in 1 .. 150 loop
                        exit when Registered_Driver (DRIVER_WIFI) /= Old_PID;
                        Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                     end loop;
                     if Registered_Driver (DRIVER_WIFI) = Old_PID then
                        DL.Abandon (Old_Child);
                        for Wait_Try in 1 .. 50 loop
                           exit when Registered_Driver (DRIVER_WIFI) /= Old_PID;
                           Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                        end loop;
                     end if;
                     DL.Release (Old_Child);
                     wifiChild := DL.No_Child;
                     wifiPID := No_Process;
                     Ignore_Sleep := CuBit.Waits.Sleep_For (25);
                  end if;

                  --  3. Spawn successor wifi.svc with identical Config scopes & logstore.
                  if ELF_Bytes > 0 then
                     New_Child := DL.Spawn
                       ("wifi.svc", To_Address (Integer_Address (Boot_Spawn_Base)), ELF_Bytes);
                     if New_Child /= DL.No_Child then
                        Sources.Started (DL.PID (New_Child), "", "wifi.svc");
                     end if;
                  else
                     New_Child := spawnFromBootStorage ("wifi.svc");
                  end if;
                  New_PID := PID_Of (New_Child);
                  if New_PID /= No_Process then
                     Give_Logstore (New_Child, Wifi_Log_Issuance);
                     Give_Secrets (New_Child);
                     if DL.Start (New_Child) then
                        declare
                           Rdy_Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 3_000;
                           Rdy_OK       : Boolean := False;
                           Got_Msg      : Boolean := False;
                           R_Sender     : Process_ID;
                           R_Msg        : Message;
                           Ignore_R     : Unsigned_64;
                           pragma Unreferenced (Ignore_R);
                        begin
                           while CuBit.Monotonic.Milliseconds < Rdy_Deadline loop
                              FRT.Poll_Request (R_Sender, R_Msg, Got_Msg);
                              if Got_Msg then
                                 if R_Sender = New_PID
                                   and then not
                                     (R_Msg.tag.label in CuBit.Late_Introduction.Await_Request |
                                                         CuBit.Late_Introduction.Refresh_Wifi_Request
                                      and then R_Msg.authorityTag = CuBit.Late_Introduction.Introducer_Tag)
                                 then
                                    Ignore_R := reply (R_Sender, NULL_MESSAGE);
                                    Rdy_OK := R_Msg.tag.label = OP_READY;
                                    exit;
                                 else
                                    Answer_Startup_Message (R_Sender, R_Msg);
                                 end if;
                              else
                                 Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                              end if;
                           end loop;

                           if Rdy_OK then
                              if Cap_Adopted then
                                 declare
                                    Adp_Req : Message :=
                                      (tag => (label => SHA.Op_Handoff_Adopt, length => 1,
                                               protocol => 0, ipc => <>, reserved => 0),
                                       authorityTag => 0,
                                       words => [0 => Cap_Bytes, others => 0],
                                       senderDomain => <>);
                                    Adp_Res : constant IPC.Call_Result :=
                                      IPC.Call_With
                                        (DL.Mailbox (New_Child), Adp_Req,
                                         CuBit.Monotonic.Milliseconds + 3_000,
                                         [1 => IPC.Copied (MO.Copy (Cap, H.Read_Only))], 0);
                                 begin
                                    if not (Adp_Res.Answered and then Adp_Res.Tag.label = REPLY_OK) then
                                       Warnings.Warn ("devmgr: wifi.svc successor declined SHA-384 handoff capsule");
                                    end if;
                                 end;
                              end if;
                              DL.Provide (Unsigned_32 (DRIVER_WIFI), DL.Mailbox (New_Child));
                              wifiChild := New_Child;
                              wifiPID := New_PID;
                              Swapped := True;
                              Warnings.Inform
                                ("devmgr: LIVE wifi.svc hot-swap complete (old pid=" &
                                 Decimal (Natural (To_Word (Old_PID) and 16#FFFF_FFFF#)) &
                                 ", new pid=" &
                                 Decimal (Natural (To_Word (New_PID) and 16#FFFF_FFFF#)) & ")");
                           else
                              DL.Abandon (New_Child);
                              DL.Release (New_Child);
                              New_PID := No_Process;
                           end if;
                        end;
                     else
                        DL.Release (New_Child);
                        New_PID := No_Process;
                     end if;
                  end if;
               end if;
            end if;

            if MO.Valid (Cap) then
               if Cap_Adopted then
                  Ignore_MO := MO.Unadopt (Cap);
               end if;
               Ignore_Close := MO.Close (Cap);
            end if;
            if MO.Valid (ELF_Mem) then
               Ignore_Close := MO.Close (ELF_Mem);
            end if;

            declare
               Ans : constant Message :=
                 (tag => (label => (if Swapped then REPLY_OK else CuBit.Devices.REPLY_ERROR),
                          length => 2, protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0,
                  words => [0 => To_Word (New_PID), 1 => To_Word (Old_PID), others => 0],
                  senderDomain => <>);
            begin
               if Saved_Rep.Saved then
                  declare
                     Answered_OK : constant Boolean := IPC.Answer (Saved_Rep.Handle, Ans);
                     pragma Unreferenced (Answered_OK);
                  begin
                     null;
                  end;
               else
                  ret := reply (from, Ans);
               end if;
            end;
         end;
      elsif msg.tag.label = CuBit.Service_Replacement.Handoff_Swap_Generic_PCI_Operation then
         --  Live hot-swap for any generic PCI driver (e.g. rtw89.drv, igc.drv):
         --  words(0) = ELF byte length (0 => respawn boot storage binary for rollback),
         --  words(1..3) = packed driver executable name (Pack_Driver_Name).
         declare
            package MO renames CuBit.Handles.Memory_Objects;
            package SR renames CuBit.Service_Replacement;
            use type Memory_Object_ABI.Outcome;
            ELF_Bytes    : constant Unsigned_64 := msg.words (0);
            Saved_Rep    : constant IPC.Saved_Reply := IPC.Save_Reply;
            Taken        : constant IPC.Received_Handles :=
              (if ELF_Bytes > 0 then IPC.Take_Offered (from, 1)
               else (Count => 0, others => <>));
            Name_Text    : SR.Generic_Name_Text;
            Name_Len     : SR.Generic_Name_Length := 0;
            Name_Valid   : Boolean := False;
            Slot         : Natural := 0;
            ELF_Mem      : MO.Memory := MO.No_Memory;
            ELF_Addr     : System.Address := System.Null_Address;
            ELF_Mapped   : Boolean := False;
            Old_PID      : Process_ID := No_Process;
            New_PID      : Process_ID := No_Process;
            Swapped      : Boolean := False;
            Ignore_MO    : Memory_Object_ABI.Outcome;
            Ignore_Close : Boolean;
            Ignore_Sleep : Unsigned_64;
            pragma Unreferenced (Ignore_MO, Ignore_Close, Ignore_Sleep);
         begin
            SR.Unpack_Driver_Name ([msg.words (1), msg.words (2), msg.words (3)],
                                   Name_Text, Name_Len, Name_Valid);
            if procmgrPID /= No_Process and then from = procmgrPID
              and then msg.senderDomain = Domain_Identities.System_Domain
              and then Name_Valid
            then
               for I in 1 .. Generic_Total loop
                  if Generic_Children (I).Name_Len = Name_Len
                    and then Generic_Children (I).Name (1 .. Name_Len) = Name_Text (1 .. Name_Len)
                  then
                     Slot := I;
                     exit;
                  end if;
               end loop;

               if Slot /= 0 then
                  if ELF_Bytes > 0 and then ELF_Bytes <= Boot_Buffer_Bytes and then Taken.Count = 1 then
                     declare
                        Acc    : constant IPC.Accepted_Memory :=
                          IPC.Accept_Memory (IPC.Carried_At (Taken, 1));
                        Needed : constant Unsigned_64 := CuBit.Owned_Reservations.Page_Round (ELF_Bytes);
                     begin
                        if Acc.OK and then Needed > 0 and then Needed <= Boot_Buffer_Bytes then
                           ELF_Mem := Acc.Value;
                           if MO.Map (ELF_Mem, Writable => False, Address => ELF_Addr) = Memory_Object_ABI.Done
                             and then ELF_Addr /= System.Null_Address
                           then
                              if Boot_Spawn_Base = 0 then
                                 Boot_Spawn_Base := CuBit.Owned_Reservations.Reserve (Boot_Buffer_Bytes);
                              end if;
                              if Boot_Spawn_Base /= 0 then
                                 if Needed <= Boot_Spawn_Committed
                                   or else CuBit.Owned_Reservations.Change
                                     (Boot_Spawn_Base + Boot_Spawn_Committed,
                                      Needed - Boot_Spawn_Committed,
                                      CuBit.Owned_Reservations.Commit)
                                 then
                                    if Needed > Boot_Spawn_Committed then
                                       Boot_Spawn_Committed := Needed;
                                    end if;
                                    declare
                                       type Byte_Buf is array (1 .. Natural (ELF_Bytes)) of Unsigned_8;
                                       Src : Byte_Buf with Import, Address => ELF_Addr;
                                       Dst : Byte_Buf with Import, Address => To_Address (Integer_Address (Boot_Spawn_Base));
                                    begin
                                       Dst := Src;
                                    end;
                                    ELF_Mapped := True;
                                 end if;
                              end if;
                              Ignore_MO := MO.Unmap (ELF_Mem);
                           end if;
                           Ignore_Close := MO.Close (ELF_Mem);
                           ELF_Mem := MO.No_Memory;
                        end if;
                     end;
                  end if;

                  if ELF_Bytes = 0 or else ELF_Mapped then
                     declare
                        Old_Child  : constant DL.Child := Generic_Children (Slot).Launched;
                        Old_Device : constant Inventory_Device := Generic_Children (Slot).Device;
                        Driver_Str : constant String := Name_Text (1 .. Name_Len);
                        Exited     : Boolean := False;
                        Exit_Rep   : CuBit.Child_Exits.Report;
                        Reclaimed  : Unsigned_64;
                        Launched   : Boolean := False;
                     begin
                        Old_PID := Generic_Children (Slot).PID;
                        --  1. Gracefully Stop & quiesce the live generic PCI driver.
                        if Old_Child /= DL.No_Child and then Old_PID /= No_Process then
                           Ignore_Sleep := HC.Send_Control
                             (Old_PID,
                              CuBit.Control_Events.Control_Kind'Enum_Rep (CuBit.Control_Events.Stop),
                              DL.Control (Old_Child));
                           for Wait_Try in 1 .. 250 loop
                              CuBit.Process_Events.Take_Exit (Old_PID, Exited, Exit_Rep);
                              exit when Exited;
                              Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                           end loop;
                           if not Exited then
                              DL.Abandon (Old_Child);
                              for Wait_Try in 1 .. 50 loop
                                 CuBit.Process_Events.Take_Exit (Old_PID, Exited, Exit_Rep);
                                 exit when Exited;
                                 Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                              end loop;
                           end if;
                           Close_Message_Interrupts (Generic_Children (Slot).Interrupts);
                           Reclaimed := HC.Release_Quiesced_DMA (Old_PID, DL.Control (Old_Child));
                           if Reclaimed /= Unsigned_64'Last and then Reclaimed > 0 then
                              Warnings.Inform ("devmgr: reclaimed" & Reclaimed'Image &
                                               " quiesced DMA block(s) from " & Driver_Str);
                           end if;
                           DL.Release (Old_Child);
                        end if;
                        Generic_Children (Slot).PID := No_Process;
                        Generic_Children (Slot).Launched := DL.No_Child;
                        Generic_Children (Slot).Waiting := False;
                        Generic_Children (Slot).Serving := False;
                        Ignore_Sleep := CuBit.Waits.Sleep_For (25);

                        --  2. Spawn successor generic PCI driver on the same PCI device.
                        Launch_Generic_PCI_Ex
                          (Item       => Old_Device,
                           Name       => Driver_Str,
                           Use_ELF    => ELF_Bytes > 0,
                           ELF_Addr   => (if ELF_Bytes > 0
                                          then To_Address (Integer_Address (Boot_Spawn_Base))
                                          else System.Null_Address),
                           ELF_Size   => ELF_Bytes,
                           Reuse_Slot => Slot,
                           Launched   => Launched);

                        if Launched then
                           New_PID := Generic_Children (Slot).PID;
                           declare
                              Rdy_Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 3_000;
                              Got_Msg      : Boolean := False;
                              R_Sender     : Process_ID;
                              R_Msg        : Message;
                           begin
                              while CuBit.Monotonic.Milliseconds < Rdy_Deadline loop
                                 exit when Generic_Children (Slot).Serving
                                   or else not Generic_Children (Slot).Waiting;
                                 FRT.Poll_Request (R_Sender, R_Msg, Got_Msg);
                                 if Got_Msg then
                                    if not Generic_Report (R_Sender, R_Msg) then
                                       Answer_Startup_Message (R_Sender, R_Msg);
                                    end if;
                                 else
                                    Ignore_Sleep := CuBit.Waits.Sleep_For (10);
                                 end if;
                              end loop;
                           end;
                           Swapped := Generic_Children (Slot).Serving;
                           if Swapped then
                              Warnings.Inform
                                ("devmgr: LIVE " & Driver_Str & " hot-swap complete (old pid=" &
                                 Decimal (Natural (To_Word (Old_PID) and 16#FFFF_FFFF#)) &
                                 ", new pid=" &
                                 Decimal (Natural (To_Word (New_PID) and 16#FFFF_FFFF#)) & ")");
                           end if;
                        end if;
                     end;
                  end if;
               end if;
            end if;

            if MO.Valid (ELF_Mem) then
               Ignore_Close := MO.Close (ELF_Mem);
            end if;

            declare
               Ans : constant Message :=
                 (tag => (label => (if Swapped then REPLY_OK else CuBit.Devices.REPLY_ERROR),
                          length => 2, protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0,
                  words => [0 => To_Word (New_PID), 1 => To_Word (Old_PID), others => 0],
                  senderDomain => <>);
            begin
               if Saved_Rep.Saved then
                  declare
                     Answered_OK : constant Boolean := IPC.Answer (Saved_Rep.Handle, Ans);
                     pragma Unreferenced (Answered_OK);
                  begin
                     null;
                  end;
               else
                  ret := reply (from, Ans);
               end if;
            end;
         end;
      elsif msg.tag.label = CuBit.Devices.OP_PCI_EXTENDED and then
            msg.tag.length >= 1 and then msg.words (0) >= 1 and then
            msg.words (0) <= Unsigned_64 (inventoryCount)
      then
         declare
            Idx  : constant Inventory_Index := Inventory_Index (msg.words (0));
            Item : Inventory_Device renames inventory (Idx);
            function Pack_Name (S : String) return Unsigned_64 is
               Acc : Unsigned_64 := 0;
               N   : constant Natural := Natural'Min (8, S'Length);
            begin
               for K in 0 .. N - 1 loop
                  Acc := Acc or Shift_Left (Unsigned_64 (Character'Pos (S (S'First + K))), K * 8);
               end loop;
               return Acc;
            end Pack_Name;
            Drv_Word : Unsigned_64 := 0;
            Cap_Flags : Unsigned_64 := 0;
            Bar_Mask : Unsigned_64 := 0;
            W0, W1, W3 : Unsigned_64;
         begin
            if deviceBindings (Idx).Kind = DI.Bound
              and then deviceBindings (Idx).Driver in 1 .. Devmgr_Bindings.Index.Count
            then
               Drv_Word := Pack_Name (Devmgr_Bindings.Name_Of (deviceBindings (Idx).Driver));
            elsif Same_Location (Item.location, ataDev) and then ataPID /= No_Process then
               Drv_Word := Pack_Name ("ata.drv");
            elsif Same_Location (Item.location, gpuDev) and then virtioGpuPID /= No_Process then
               Drv_Word := Pack_Name ("virtgpu");
            elsif Same_Location (Item.location, intelDev) and then Intel_Inspection_PID /= No_Process then
               Drv_Word := Pack_Name ("intelgpu");
            elsif Same_Location (Item.location, radeonDev) and then Radeon_PID /= No_Process then
               Drv_Word := Pack_Name ("radeon");
            end if;
            if Item.interrupts.MSI /= PCI_Capabilities.No_Entry then
               Cap_Flags := Cap_Flags or CuBit.Devices.PCI_CAP_MSI;
            end if;
            if Item.interrupts.MSIX /= PCI_Capabilities.No_Entry then
               Cap_Flags := Cap_Flags or CuBit.Devices.PCI_CAP_MSIX;
            end if;
            if Item.isPlatformMMIO then
               Cap_Flags := Cap_Flags or CuBit.Devices.PCI_CAP_PLATFORM_MMIO;
            end if;
            if Item.dmaNonCoherent then
               Cap_Flags := Cap_Flags or CuBit.Devices.PCI_CAP_DMA_NONCOHERENT;
            end if;
            for B in BAR_Snapshot_Array'Range loop
               if (Item.bars (B).Flags and CuBit.Devices.BAR_FLAG_PRESENT) /= 0 then
                  Bar_Mask := Bar_Mask or Shift_Left (Unsigned_64 (1), B);
               end if;
            end loop;
            W0 := Unsigned_64 (Item.revisionID) or
              Shift_Left (Unsigned_64 (Item.headerType), 8) or
              Shift_Left (Unsigned_64 (Item.irqLine), 16) or
              Shift_Left (Unsigned_64 (Item.irqPin), 24) or
              Shift_Left (Unsigned_64 (Item.subVendorID), 32) or
              Shift_Left (Unsigned_64 (Item.subDeviceID), 48);
            W1 := Unsigned_64 (Item.commandReg) or
              Shift_Left (Unsigned_64 (Item.statusReg), 16) or
              Shift_Left (Cap_Flags and 16#FFFF#, 32) or
              Shift_Left (Unsigned_64 (Natural'Min (255, Natural (Item.interrupts.MSI_Vectors))), 48) or
              Shift_Left (Unsigned_64 (Item.interrupts.MSIX_Vectors) and 16#FF#, 56);
            W3 := Bar_Mask or
              Shift_Left (Shift_Right (Unsigned_64 (Item.interrupts.MSIX_Vectors), 8) and 16#FF#, 8);
            ret := reply
              (from,
               (tag => (label => CuBit.Devices.REPLY_OK,
                        length => 4, protocol => 0, ipc => <>, reserved => 0),
                authorityTag => 0,
                words => [0 => W0, 1 => W1, 2 => Drv_Word, 3 => W3],
                senderDomain => <>));
         end;
      elsif msg.tag.label = CuBit.Devices.OP_PCI_BAR and then
            msg.tag.length >= 2 and then msg.words (0) >= 1 and then
            msg.words (0) <= Unsigned_64 (inventoryCount) and then
            msg.words (1) <= 5
      then
         declare
            Idx : constant Inventory_Index := Inventory_Index (msg.words (0));
            B   : constant Natural := Natural (msg.words (1));
            Bar : BAR_Snapshot renames inventory (Idx).bars (B);
         begin
            ret := reply
              (from,
               (tag => (label => CuBit.Devices.REPLY_OK,
                        length => 3, protocol => 0, ipc => <>, reserved => 0),
                authorityTag => 0,
                words => [0 => Bar.Base, 1 => Bar.Size, 2 => Bar.Flags, 3 => 0],
                senderDomain => <>));
         end;
      elsif msg.tag.label = CuBit.Devices.OP_PUBLISH_USB_DEVICE then
         Record_USB_Device_Report (from, msg);
      elsif msg.tag.label = CuBit.Devices.OP_USB_COUNT then
         declare
            Cnt : Natural := 0;
         begin
            for I in usbInventory'Range loop
               if usbInventory (I).Used then
                  Cnt := Cnt + 1;
               end if;
            end loop;
            ret := reply
              (from,
               (tag => (label => CuBit.Devices.REPLY_OK,
                        length => 1, protocol => 0, ipc => <>, reserved => 0),
                authorityTag => 0,
                words => [0 => Unsigned_64 (Cnt), others => 0],
                senderDomain => <>));
         end;
      elsif msg.tag.label = CuBit.Devices.OP_USB_ITEM and then
            msg.tag.length >= 1 and then msg.words (0) >= 1
      then
         declare
            Want : constant Natural := Natural (Unsigned_64'Min (Unsigned_64 (CuBit.Devices.MAX_USB_DEVICES), msg.words (0)));
            Seen : Natural := 0;
            Hit  : Natural := 0;
         begin
            for I in usbInventory'Range loop
               if usbInventory (I).Used then
                  Seen := Seen + 1;
                  if Seen = Want then
                     Hit := I;
                     exit;
                  end if;
               end if;
            end loop;
            if Hit > 0 then
               ret := reply
                 (from,
                  (tag => (label => CuBit.Devices.REPLY_OK,
                           length => 4, protocol => 0, ipc => <>, reserved => 0),
                   authorityTag => 0,
                   words => [0 => usbInventory (Hit).W0,
                             1 => usbInventory (Hit).W1,
                             2 => usbInventory (Hit).W2,
                             3 => Unsigned_64 (usbInventory (Hit).Controller_Idx)],
                   senderDomain => <>));
            else
               ret := reply
                 (from,
                  (tag => (label => CuBit.Devices.REPLY_ERROR,
                           length => 0, protocol => 0, ipc => <>, reserved => 0),
                   authorityTag => 0, words => [others => 0], senderDomain => <>));
            end if;
         end;
      elsif msg.tag.label = CuBit.Devices.OP_ACPI_COUNT then
         ret := reply
           (from,
            (tag => (label => CuBit.Devices.REPLY_OK,
                     length => 1, protocol => 0, ipc => <>, reserved => 0),
             authorityTag => 0,
             words => [0 => Unsigned_64 (Natural'Min (CuBit.Devices.MAX_ACPI_DEVICES,
                                                      ACPI_Device_Store.Length (ACPI_Devices))),
                       others => 0],
             senderDomain => <>));
      elsif msg.tag.label = CuBit.Devices.OP_ACPI_ITEM and then
            msg.tag.length >= 1 and then msg.words (0) >= 1 and then
            msg.words (0) <= Unsigned_64 (ACPI_Device_Store.Length (ACPI_Devices))
      then
         declare
            A_Dev : constant ACPI_Device := ACPI_Device_Store.Element_At (ACPI_Devices, Natural (msg.words (0)));
            HID   : constant String := HID_Text (A_Dev.Observed);
            Path  : constant String := ACPI_Path_Text (A_Dev.Observed);
            function Pack8 (S : String) return Unsigned_64 is
               Acc : Unsigned_64 := 0;
               N   : constant Natural := Natural'Min (8, S'Length);
            begin
               for K in 0 .. N - 1 loop
                  Acc := Acc or Shift_Left (Unsigned_64 (Character'Pos (S (S'First + K))), K * 8);
               end loop;
               return Acc;
            end Pack8;
            Tail : constant String :=
              (if Path'Length > 8 then Path (Path'Last - 7 .. Path'Last) else Path);
            Span0_Base : constant Unsigned_64 :=
              (if A_Dev.Spans.Count > 0 then A_Dev.Spans.Items (1).Base else 0);
            Span0_Size : constant Unsigned_64 :=
              (if A_Dev.Spans.Count > 0 then Unsigned_64'Min (16#FFFF_FFFF#, A_Dev.Spans.Items (1).Length) else 0);
            A_St : constant CuBit.Devices.ACPI_State :=
              (case A_Dev.State is
                 when Awaiting_Initialization => CuBit.Devices.ACPI_Awaiting_Init,
                 when Launch_Pending          => CuBit.Devices.ACPI_Launch_Pending,
                 when Driver_Launched         => CuBit.Devices.ACPI_Driver_Active,
                 when Not_Launched            => CuBit.Devices.ACPI_Not_Launched);
            Ver_Code : constant Unsigned_64 :=
              (case A_Dev.Verified is
                 when Spans_Admitted   => 0,
                 when P2SB_Communities => 1);
            W3 : constant Unsigned_64 :=
              Span0_Size or
              Shift_Left (Unsigned_64 (A_Dev.Spans.Count), 32) or
              Shift_Left (Unsigned_64 (CuBit.Devices.ACPI_State'Enum_Rep (A_St)), 40) or
              Shift_Left (Ver_Code, 44) or
              Shift_Left (To_Word (A_Dev.PID) and 16#FFFF#, 48);
         begin
            ret := reply
              (from,
               (tag => (label => CuBit.Devices.REPLY_OK,
                        length => 4, protocol => 0, ipc => <>, reserved => 0),
                authorityTag => 0,
                words => [0 => Pack8 (HID), 1 => Pack8 (Tail), 2 => Span0_Base, 3 => W3],
                senderDomain => <>));
         end;
      elsif msg.tag.label = CuBit.Devices.OP_XHCI_DIAGNOSTICS then
         declare
            xhciDiagnostics : constant XHCI_Diagnostic_Snapshot := Pointer_Diagnostics;
         begin
            ret := reply
                 (from,
                  (tag =>
                     (label => CuBit.Devices.REPLY_OK,
                      length => 4, protocol => 0, ipc => <>, reserved => 0),
                   authorityTag => 0,
                   words =>
                     [0 => xhciDiagnostics.decodedReports,
                      1 => xhciDiagnostics.motionReports,
                      2 => Unsigned_64 (xhciDiagnostics.buttonTransitions) or
                        Shift_Left
                          (Unsigned_64 (xhciDiagnostics.completionErrors), 32),
                      3 => Unsigned_64 (xhciDiagnostics.lastReport) or
                        Shift_Left
                          (Unsigned_64 (xhciDiagnostics.lastLength), 32) or
                        Shift_Left
                          (Unsigned_64 (xhciDiagnostics.lastCompletion), 40) or
                        Shift_Left
                          (Unsigned_64
                             (CuBit.Devices.Interrupt_Mode'Enum_Rep
                                (xhciDiagnostics.interruptMode)), 48) or
                        (if xhciDiagnostics.valid then 2**56 else 0)], senderDomain => <>));
         end;
      else
         debugPrint ("devmgr: rejected unknown message" & LF);
         ret := reply
              (from,
               (tag => (label => CuBit.Devices.REPLY_ERROR,
                        length => 0, protocol => 0, ipc => <>, reserved => 0),
                authorityTag => 0, words => [others => 0], senderDomain => <>));
      end if;
   end Handle_Devmgr_Request;

   package Devmgr_Service is new CuBit.Foundation.Service
     (Service_Role              => Fnd.No_Role,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => False,
      Deliver_Control_Events    => True,
      Init                      => Init_Devmgr,
      Handle_Request            => Handle_Devmgr_Request,
      Tick                      => Tick_Devmgr,
      On_Event                  => On_Devmgr_Event,
      Next_Deadline             => Next_Devmgr_Deadline,
      Quiesce                   => Quiesce_Devmgr,
      Use_Before_Request_Tick   => True,
      Before_Sleep              => Before_Sleep_Devmgr);

begin
   Devmgr_Service.Run;
end main;
