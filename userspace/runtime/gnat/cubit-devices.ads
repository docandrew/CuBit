------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Typed device-inventory protocol shared by devmgr, xhci, and inspection clients
------------------------------------------------------------------------------
with Interfaces; use Interfaces;

package CuBit.Devices is
   --  Device inspection is deliberately separate from reset, rebind, policy,
   --  and disable authority.  These messages return bounded snapshots only.
   OP_INVENTORY_COUNT    : constant Unsigned_32 := 16#0240#;
   OP_INVENTORY_ITEM     : constant Unsigned_32 := 16#0241#;
   OP_XHCI_DIAGNOSTICS   : constant Unsigned_32 := 16#0242#;
   OP_PUBLISH_XHCI_STATS : constant Unsigned_32 := 16#0243#;
   --  A device's message interrupts (docs/msi-interrupts.md). Request:
   --  word 0 the inventory index. Reply: word 0 the Interrupt_Mode, word 1
   --  the first device vector, word 2 the vector count, word 3 the
   --  interrupts the kernel delivered on them since boot. Polling devices
   --  report Interrupt_Polling and zeros.
   OP_INTERRUPT_VECTORS  : constant Unsigned_32 := 16#0244#;

   --  Extended lspci-grade PCI metadata for inventory item word 0 (1..count):
   --    word 0: revision (0..7) | headerType (8..15) | irqLine (16..23) |
   --            irqPin (24..31) | subVendorID (32..47) | subDeviceID (48..63)
   --    word 1: commandReg (0..15) | statusReg (16..31) |
   --            capFlags (32..47) | msiCapVectors (48..55) | msixCapVectors (56..63)
   --    word 2: up to 8 ASCII chars of bound driver name (little-endian bytes)
   --    word 3: barMask (bits 0..5) | (msixCapHigh << 8)
   --  Labels 16#02C0# .. 16#02C6# sit clear of Disk_Presence (0245),
   --  Service_Exchange (0248..0249), Disk_Install (024A), ACPI_Window_Exchange
   --  (024B..024F), and acpi-backend (0280..02BF).
   OP_PCI_EXTENDED       : constant Unsigned_32 := 16#02C0#;

   --  Sized PCI BAR (0..5) for inventory item word 0, bar index word 1:
   --    word 0: physical base address (or I/O port base)
   --    word 1: size in bytes (0 if unsized I/O BAR)
   --    word 2: BAR_FLAG_* bitmask
   OP_PCI_BAR            : constant Unsigned_32 := 16#02C1#;

   --  xhci.drv -> devmgr.svc one-way USB device attach/detach report:
   --    word 0: slot (0..7) | port (8..15) | speed (16..23) | role (24..31) |
   --            present (32) | parentSlot (40..47) | maxPacket (48..63)
   --    word 1: vendorID (0..15) | productID (16..31) | bcdUSB (32..47) | bcdDevice (48..63)
   --    word 2: devClass (0..7) | devSubClass (8..15) | devProtocol (16..23) |
   --            ifaceMask (24..39)
   OP_PUBLISH_USB_DEVICE : constant Unsigned_32 := 16#02C2#;

   --  Read-only lsusb inventory from devmgr.svc:
   --    OP_USB_COUNT -> word 0 = active USB device count
   --    OP_USB_ITEM (word 0 = 1..count) ->
   --      word 0..2: same packing as OP_PUBLISH_USB_DEVICE
   --      word 3: controller PCI inventory index (1..128, or 0)
   OP_USB_COUNT          : constant Unsigned_32 := 16#02C3#;
   OP_USB_ITEM           : constant Unsigned_32 := 16#02C4#;

   --  Read-only ACPI admitted device inventory from devmgr.svc:
   --    OP_ACPI_COUNT -> word 0 = ACPI device count
   --    OP_ACPI_ITEM (word 0 = 1..count) ->
   --      word 0: up to 8 ASCII chars of _HID (NUL-padded, little-endian bytes)
   --      word 1: up to 8 ASCII chars of ACPI namespace tail (little-endian bytes)
   --      word 2: first MMIO span physical base (or 0)
   --      word 3: firstSpanSize (0..31) | spanCount (32..39) |
   --              acpiState (40..43) | verifiedKind (44..47) | driverPID (48..63)
   OP_ACPI_COUNT         : constant Unsigned_32 := 16#02C5#;
   OP_ACPI_ITEM          : constant Unsigned_32 := 16#02C6#;

   REPLY_OK              : constant Unsigned_32 := 16#F000#;
   REPLY_ERROR           : constant Unsigned_32 := 16#F001#;

   --  PCI extended capability flags (word 1 bits 32..47 of OP_PCI_EXTENDED)
   PCI_CAP_MSI            : constant Unsigned_64 := 2 ** 0;
   PCI_CAP_MSIX           : constant Unsigned_64 := 2 ** 1;
   PCI_CAP_PLATFORM_MMIO  : constant Unsigned_64 := 2 ** 2;
   PCI_CAP_DMA_NONCOHERENT : constant Unsigned_64 := 2 ** 3;

   --  BAR flags (word 2 of OP_PCI_BAR)
   BAR_FLAG_PRESENT      : constant Unsigned_64 := 2 ** 0;
   BAR_FLAG_IO_SPACE     : constant Unsigned_64 := 2 ** 1;
   BAR_FLAG_64BIT        : constant Unsigned_64 := 2 ** 2;
   BAR_FLAG_PREFETCHABLE : constant Unsigned_64 := 2 ** 3;

   --  USB interface presence bits (word 2 bits 24..39 of OP_USB_ITEM)
   USB_IF_HUB            : constant Unsigned_64 := 2 ** 0;
   USB_IF_MOUSE          : constant Unsigned_64 := 2 ** 1;
   USB_IF_KEYBOARD       : constant Unsigned_64 := 2 ** 2;
   USB_IF_STORAGE        : constant Unsigned_64 := 2 ** 3;
   USB_IF_CCID           : constant Unsigned_64 := 2 ** 4;
   USB_IF_FIDO           : constant Unsigned_64 := 2 ** 5;
   USB_IF_AUDIO          : constant Unsigned_64 := 2 ** 6;
   USB_IF_MIDI           : constant Unsigned_64 := 2 ** 7;
   USB_IF_HID_POWER      : constant Unsigned_64 := 2 ** 8;
   USB_IF_VIDEO          : constant Unsigned_64 := 2 ** 9;
   USB_IF_BLUETOOTH      : constant Unsigned_64 := 2 ** 10;

   type Device_Kind is
     (Other_Device,
      Storage_Controller,
      Network_Controller,
      Display_Controller,
      Audio_Controller,
      USB_Controller);
   for Device_Kind use
     (Other_Device       => 0,
      Storage_Controller => 1,
      Network_Controller => 2,
      Display_Controller => 3,
      Audio_Controller   => 4,
      USB_Controller     => 5);

   type Driver_State is (Unclaimed, Driver_Starting, Driver_Active,
                         Driver_Failed);
   for Driver_State use
     (Unclaimed       => 0,
      Driver_Starting => 1,
      Driver_Active   => 2,
      Driver_Failed   => 3);

   type Interrupt_Mode is (Interrupt_Polling, Interrupt_MSI, Interrupt_MSIX);
   for Interrupt_Mode use
     (Interrupt_Polling => 0,
      Interrupt_MSI     => 1,
      Interrupt_MSIX    => 2);

   type USB_Speed is
     (USB_Speed_Unknown,
      USB_Full_Speed,
      USB_Low_Speed,
      USB_High_Speed,
      USB_Super_Speed,
      USB_Super_Plus);
   for USB_Speed use
     (USB_Speed_Unknown => 0,
      USB_Full_Speed    => 1,
      USB_Low_Speed     => 2,
      USB_High_Speed    => 3,
      USB_Super_Speed   => 4,
      USB_Super_Plus    => 5);

   type USB_Role is
     (USB_Role_Unknown,
      USB_Role_Hub,
      USB_Role_HID,
      USB_Role_Storage,
      USB_Role_CCID,
      USB_Role_Audio_MIDI,
      USB_Role_HID_Power,
      USB_Role_Video,
      USB_Role_Bluetooth);
   for USB_Role use
     (USB_Role_Unknown    => 0,
      USB_Role_Hub        => 1,
      USB_Role_HID        => 2,
      USB_Role_Storage    => 3,
      USB_Role_CCID       => 4,
      USB_Role_Audio_MIDI => 5,
      USB_Role_HID_Power  => 6,
      USB_Role_Video      => 7,
      USB_Role_Bluetooth  => 8);

   type ACPI_State is
     (ACPI_Awaiting_Init,
      ACPI_Launch_Pending,
      ACPI_Driver_Active,
      ACPI_Not_Launched);
   for ACPI_State use
     (ACPI_Awaiting_Init  => 0,
      ACPI_Launch_Pending => 1,
      ACPI_Driver_Active  => 2,
      ACPI_Not_Launched   => 3);

   --  Deliberately conservative bounds.
   MAX_PCI_DEVICES  : constant Positive := 128;
   MAX_USB_DEVICES  : constant Positive := 64;
   MAX_ACPI_DEVICES : constant Positive := 64;
end CuBit.Devices;
