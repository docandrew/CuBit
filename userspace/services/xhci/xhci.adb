------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  xHCI controller reset, rings, boot enumeration, hotplug and recovery.
--
--  Reference: eXtensible Host Controller Interface for USB, revision 1.2
--  (sections cited where used), and USB 2.0 chapters 7 and 9.
------------------------------------------------------------------------------
with CuBit.Barriers;
with CuBit.Secure_Zero;
with CuBit.Waits;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Monotonic;
with CuBit.Benchmark_Clock;
with CuBit.Handles.Devices;
with Boot_Log;
with CuBit.Devices;
with Startup;
with USB_Configurations;
with USB_Consumer_Report;
with USB_Device_Roles;
with CuBit.Bluetooth_Types;
with CuBit.USB_BT_Protocol;
with USB_HID_Raw_Protocol;
with USB_MIDI_Ring;
with USB_Music_Protocol;
with USB_PCM_Decode;
with VST_Audio_Ring;
with CuBit.USB_Video_Protocol;
with UVC_Packet_Ring;
with XHCI_Completions;
with XHCI_DMA_Layout; use XHCI_DMA_Layout;
with XHCI_Isoch;
with XHCI_Ports;
with XHCI_Registers; use XHCI_Registers;
with XHCI_Rings;
with XHCI_Port_Machine;
with XHCI_Endpoint_Recovery;
with XHCI_Topology;
with USB_Hubs;
with XHCI_Legacy;
with XHCI_Boot_Settle;
with USB_Bulk_Only;
with USB_Disk_Probe;
with USB_Mouse_Report;
with Disk_Reports;

package body XHCI is

   package R renames XHCI_Rings;
   use type SCSI.Data_Direction;
   package PM renames XHCI_Port_Machine;
   package Settle renames XHCI_Boot_Settle;
   use type Settle.Verdict;
   package ER renames XHCI_Endpoint_Recovery;
   package CI renames XHCI_Controller_Identity;
   use type PM.Phase;
   use type PM.Action;
   use type ER.Step;
   use type ER.Disposition;
   use type USB_Device_Roles.Role;
   use type XHCI_Topology.Speed;

   DMA_VIRT_BASE : constant Unsigned_64 := 16#0000_7000_0000_0000#;
   BAR_VIRT_BASE : constant Unsigned_64 := 16#0000_6000_0000_0000#;

   ---------------------------------------------------------------------------
   --  Register offsets (5.3, 5.4, 5.5)
   ---------------------------------------------------------------------------
   REG_CAPLENGTH  : constant Storage_Offset := 16#00#;
   REG_HCSPARAMS1 : constant Storage_Offset := 16#04#;
   REG_HCSPARAMS2 : constant Storage_Offset := 16#08#;
   REG_HCCPARAMS1 : constant Storage_Offset := 16#10#;
   REG_DBOFF      : constant Storage_Offset := 16#14#;
   REG_RTSOFF     : constant Storage_Offset := 16#18#;
   DBOFF_MASK     : constant Unsigned_32 := 16#FFFF_FFFC#;
   RTSOFF_MASK    : constant Unsigned_32 := 16#FFFF_FFE0#;
   MINIMUM_CAPLENGTH : constant := 16#20#;
   PAGESIZE_4K    : constant Unsigned_32 := 1;

   OP_USBCMD   : constant Storage_Offset := 16#00#;
   OP_USBSTS   : constant Storage_Offset := 16#04#;
   OP_PAGESIZE : constant Storage_Offset := 16#08#;
   OP_CRCR     : constant Storage_Offset := 16#18#;
   OP_DCBAAP   : constant Storage_Offset := 16#30#;
   OP_CONFIG   : constant Storage_Offset := 16#38#;
   OP_PORTSC_BASE : constant Storage_Offset := 16#400#;
   OP_PORT_STRIDE : constant Storage_Offset := 16#10#;

   RT_INTR0    : constant Storage_Offset := 16#20#;
   INTR_IMAN   : constant Storage_Offset := 16#00#;
   INTR_IMOD   : constant Storage_Offset := 16#04#;
   INTR_ERSTSZ : constant Storage_Offset := 16#08#;
   INTR_ERSTBA : constant Storage_Offset := 16#10#;
   INTR_ERDP   : constant Storage_Offset := 16#18#;
   ONE_SEGMENT : constant Unsigned_32 := 1;

   --  Doorbell targets (5.6): 0 rings the command ring; a slot's doorbell
   --  takes the DCI. EP0's DCI is 1.
   COMMAND_DOORBELL : constant Unsigned_32 := 0;
   EP0_DCI : constant := 1;

   ---------------------------------------------------------------------------
   --  Contexts (6.2)
   ---------------------------------------------------------------------------
   --  Input Control Context (6.2.5.1) add flags: A0 slot, A1 EP0.
   ADD_SLOT : constant Unsigned_32 := 2 ** 0;
   ADD_EP0  : constant Unsigned_32 := 2 ** 1;
   --  Slot context (6.2.2).
   SLOT_SPEED_SHIFT   : constant := 20;
   SLOT_MTT           : constant Unsigned_32 := 2 ** 25;
   SLOT_HUB           : constant Unsigned_32 := 2 ** 26;
   SLOT_ENTRIES_SHIFT : constant := 27;
   SLOT_ENTRIES_MASK  : constant Unsigned_32 := 16#F800_0000#;
   SLOT_ROOT_PORT_SHIFT : constant := 16;
   SLOT_PORTS_SHIFT   : constant := 24;
   SLOT_TT_THINK_SHIFT : constant := 16;
   SLOT_TT_THINK_MASK  : constant Unsigned_32 := 16#0003_0000#;
   LOW_24_BITS        : constant Unsigned_32 := 16#00FF_FFFF#;
   LOW_16_BITS        : constant Unsigned_32 := 16#0000_FFFF#;
   --  Endpoint context (6.2.3).
   EP_INTERVAL_SHIFT : constant := 16;
   EP_CERR_SHIFT     : constant := 1;
   EP_CERR_RETRIES   : constant Unsigned_32 := 3;
   EP_TYPE_SHIFT     : constant := 3;
   EP_TYPE_BULK_OUT  : constant Unsigned_32 := 2;
   EP_TYPE_INTERRUPT_OUT : constant Unsigned_32 := 3;
   EP_TYPE_CONTROL   : constant Unsigned_32 := 4;
   EP_TYPE_BULK_IN   : constant Unsigned_32 := 6;
   EP_TYPE_INTERRUPT_IN : constant Unsigned_32 := 7;
   EP_PACKET_SHIFT   : constant := 16;
   EP_ESIT_SHIFT     : constant := 16;
   EP0_AVERAGE_TRB   : constant Unsigned_32 := 8;
   BULK_AVERAGE_TRB  : constant Unsigned_32 := 32768;
   CONTEXT_DWORDS_32 : constant := 8;
   CONTEXT_DWORDS_64 : constant := 16;
   CONTEXT_COUNT     : constant := 33;   --  input control + slot + 31 EPs
   MAX_DCI           : constant := 31;

   ---------------------------------------------------------------------------
   --  USB requests (USB 2.0 9.3, 9.4; HID 1.11 7.2; hub 11.24; BOT 3.2)
   ---------------------------------------------------------------------------
   TYPE_DEVICE_IN      : constant Unsigned_8 := 16#80#;
   TYPE_INTERFACE_IN   : constant Unsigned_8 := 16#81#;
   TYPE_DEVICE_OUT     : constant Unsigned_8 := 16#00#;
   TYPE_INTERFACE_OUT  : constant Unsigned_8 := 16#01#;
   TYPE_ENDPOINT_OUT   : constant Unsigned_8 := 16#02#;
   TYPE_CLASS_INTERFACE_OUT : constant Unsigned_8 := 16#21#;
   TYPE_CLASS_ENDPOINT_OUT  : constant Unsigned_8 := 16#22#;
   TYPE_CLASS_INTERFACE_IN  : constant Unsigned_8 := 16#A1#;
   TYPE_CLASS_DEVICE_OUT : constant Unsigned_8 := 16#20#;
   TYPE_CLASS_DEVICE_IN : constant Unsigned_8 := 16#A0#;
   TYPE_CLASS_OTHER_IN  : constant Unsigned_8 := 16#A3#;
   TYPE_CLASS_OTHER_OUT : constant Unsigned_8 := 16#23#;
   DIRECTION_IN_BIT    : constant Unsigned_8 := 16#80#;
   REQUEST_GET_STATUS     : constant Unsigned_8 := 0;
   REQUEST_CLEAR_FEATURE  : constant Unsigned_8 := 1;
   REQUEST_SET_FEATURE    : constant Unsigned_8 := 3;
   REQUEST_GET_DESCRIPTOR : constant Unsigned_8 := 6;
   REQUEST_SET_CONFIGURATION : constant Unsigned_8 := 9;
   REQUEST_SET_INTERFACE  : constant Unsigned_8 := 11;
   HUB_REQUEST_SET_DEPTH  : constant Unsigned_8 := 12;
   UAC_SET_CUR            : constant Unsigned_8 := 16#01#;
   UAC_SAM_FREQ_VALUE     : constant Unsigned_16 := 16#0100#;
   HID_GET_REPORT         : constant Unsigned_8 := 16#01#;
   HID_SET_REPORT         : constant Unsigned_8 := 16#09#;
   HID_SET_PROTOCOL       : constant Unsigned_8 := 16#0B#;
   BOT_GET_MAX_LUN        : constant Unsigned_8 := 16#FE#;
   DESCRIPTOR_DEVICE        : constant Unsigned_16 := 16#0100#;
   DESCRIPTOR_CONFIGURATION : constant Unsigned_16 := 16#0200#;
   DESCRIPTOR_HID_REPORT    : constant Unsigned_16 := 16#2200#;
   DESCRIPTOR_HUB           : constant Unsigned_16 := 16#2900#;
   DESCRIPTOR_SS_HUB        : constant Unsigned_16 := 16#2A00#;
   FEATURE_ENDPOINT_HALT : constant Unsigned_16 := 0;
   HUB_PORT_RESET        : constant Unsigned_16 := 4;
   HUB_PORT_POWER        : constant Unsigned_16 := 8;
   HUB_BH_PORT_RESET     : constant Unsigned_16 := 28;
   HID_BOOT_PROTOCOL     : constant Unsigned_16 := 0;
   HID_REPORT_PROTOCOL   : constant Unsigned_16 := 1;
   HID_REPORT_OUTPUT_0   : constant Unsigned_16 := 16#0200#;
   DEVICE_DESCRIPTOR_BYTES : constant := 18;
   DEVICE_DESCRIPTOR_TYPE  : constant Unsigned_8 := 1;
   CONFIG_DESCRIPTOR_TYPE  : constant Unsigned_8 := 2;
   CONFIG_HEADER_BYTES     : constant := 9;
   EP0_PROBE_BYTES         : constant := 8;
   HUB_PORT_STATUS_BYTES   : constant := 4;
   HUB_DESCRIPTOR_MINIMUM  : constant := 8;
   HUB_DESCRIPTOR_MAXIMUM  : constant := 71;
   SS_HUB_DESCRIPTOR_BYTES : constant := 12;
   HUB_MAX_SS_DEPTH        : constant := 4;
   HUB_PROTOCOL_MULTI_TT   : constant Unsigned_8 := 2;
   USB_ENDPOINT_NUMBER_MASK : constant Unsigned_8 := 16#0F#;
   BOOT_MOUSE_MINIMUM_REPORT : constant := 3;
   BOOT_KEYBOARD_REPORT     : constant := 8;

   ---------------------------------------------------------------------------
   --  Explicit time limits and the specification's minimum delays
   ---------------------------------------------------------------------------
   --  Linux XHCI_CMD_DEFAULT_TIMEOUT and USB_CTRL_GET_TIMEOUT.
   Command_Timeout_Ms : constant Unsigned_64 := 5_000;
   Control_Timeout_Ms : constant Unsigned_64 := 5_000;
   Bulk_Timeout_Ms    : constant Unsigned_64 := 2_000;
   --  Halt, reset and run handshakes (5.4.1, 5.4.2: HCH within 16 ms of
   --  R/S clear; Linux allows 10 s for HCRST/CNR on some hosts).
   Register_Wait_Ms   : constant Natural := 1_000;
   --  Boot: a port may still be finishing a reset or SuperSpeed link
   --  training it began before HCRST settled (the IdeaPad, tests/usb-optical
   --  port_tests); Linux retries an 800 ms reset five times (hub.c
   --  HUB_RESET_TIMEOUT, PORT_RESET_TRIES).
   Port_Reset_Wait_Ms : constant Natural := 5 * Natural (PM.Reset_Limit_Ms);
   --  USB 2.0 9.2.6.3: SET_ADDRESS recovery interval (Address Device
   --  issues SET_ADDRESS; 4.6.5). Linux waits 10 ms; 2 ms is the minimum.
   SetAddress_Recovery_Ms : constant Unsigned_64 := 2;
   --  USB 2.0 11.23.2.1: hub power-on to power-good, at least 100 ms.
   Hub_Power_Good_Ms  : constant Natural := 100;
   Hub_Reset_Poll_Ms  : constant Unsigned_64 := 10;
   Hub_Reset_Polls    : constant := 50;
   --  The boot discovery window (XHCI_Boot_Settle): the ports are looked
   --  at this often until they hold still. A device arriving later is
   --  handled as hotplug.
   Boot_Settle_Step_Ms : constant Unsigned_64 := 10;
   Health_Interval_Ms : constant Unsigned_64 := 5_000;
   Quiet_Health_Interval_Ms : constant Unsigned_64 := 60_000;
   Tick_Interval_Ms   : constant Unsigned_64 := 1_000;
   --  First transfer events logged one per line (bring-up evidence).
   First_Logged_Transfers : constant := 6;
   Port_Change_Rereads : constant := 4;

   HID_REPORT_STRIDE  : constant := 64;
   HID_TRANSFER_DEPTH : constant := XHCI_Completions.Queue_Depth;
   pragma Compile_Time_Error
     (HID_TRANSFER_DEPTH > XHCI_Completions.Queue_Depth,
      "a pipe's outstanding TRBs must fit its completion mailbox");
   pragma Compile_Time_Error
     (HID_REPORT_STRIDE * R.Ring_Entries > 4096,
      "one report page holds one buffer per ring TRB");
   MAX_ROOT_PORTS : constant := 255;

   subtype TRB is XHCI_Completions.Event;
   NULL_TRB : constant TRB := (others => 0);
   --  Slot IDs as the protocol defines them; the slots in use are
   --  1 .. enabledSlots (HCSPARAMS1 MaxSlots, as devmgr allocated for).
   subtype Device_Index is Positive range 1 .. XHCI_Completions.PROTOCOL_MAX_SLOTS;
   subtype Slot_Or_None is Natural range 0 .. XHCI_Completions.PROTOCOL_MAX_SLOTS;
   pragma Compile_Time_Error
     (XHCI_Completions.PROTOCOL_MAX_SLOTS /= XHCI_DMA_Layout.PROTOCOL_MAX_SLOTS,
      "completion mailboxes and the DMA layout disagree on the slot ID range");
   subtype Root_Port_Number is Positive range 1 .. MAX_ROOT_PORTS;
   subtype Port_Or_None is Natural range 0 .. MAX_ROOT_PORTS;

   type Address_Array is array (Natural range <>) of Unsigned_64
     with Convention => C;
   type DWord_Array is array (Natural range <>) of Unsigned_32
     with Convention => C, Volatile_Components;
   type Byte_Array is array (Natural range <>) of Unsigned_8
     with Convention => C, Volatile_Components;
   type Page_TRBs is array (0 .. 255) of TRB with Convention => C;

   type ERST_Entry is record
      ringBase : Unsigned_64;
      ringSize : Unsigned_32;
      reserved : Unsigned_32;
   end record with Convention => C, Size => 128;
   for ERST_Entry use record
      ringBase at 0 range 0 .. 63;
      ringSize at 8 range 0 .. 31;
      reserved at 12 range 0 .. 31;
   end record;

   ---------------------------------------------------------------------------
   --  MMIO and DMA access
   ---------------------------------------------------------------------------
   --  Single-register, non-writeback MMIO accesses (required on AArch64
   --  under HVF) and ordered TRB stores (control dword, with the cycle bit,
   --  last).
   function Read8 (base : System.Address; offset : Storage_Offset) return Unsigned_8 is
     (CuBit.Barriers.MMIO_Read8 (base + offset));
   function Read32 (base : System.Address; offset : Storage_Offset) return Unsigned_32 is
     (CuBit.Barriers.MMIO_Read32 (base + offset));
   procedure Write8 (base : System.Address; offset : Storage_Offset; value : Unsigned_8) is
   begin
      CuBit.Barriers.MMIO_Write8 (base + offset, value);
   end Write8;
   procedure Write32 (base : System.Address; offset : Storage_Offset; value : Unsigned_32) is
   begin
      CuBit.Barriers.MMIO_Write32 (base + offset, value);
   end Write32;
   procedure Write64 (base : System.Address; offset : Storage_Offset; value : Unsigned_64) is
   begin
      --  Naturally aligned 64-bit registers as two dwords, low first.
      Write32 (base, offset, Unsigned_32 (value and 16#FFFF_FFFF#));
      Write32 (base, offset + 4, Unsigned_32 (Shift_Right (value, 32)));
   end Write64;

   function DMA (Offset : Unsigned_64) return System.Address is
     (To_Address (Integer_Address (DMA_VIRT_BASE + Offset)));
   function Low (Value : Unsigned_64) return Unsigned_32 is
     (Unsigned_32 (Value and 16#FFFF_FFFF#));
   function High (Value : Unsigned_64) return Unsigned_32 is
     (Unsigned_32 (Shift_Right (Value, 32)));

   barBase      : System.Address := System.Null_Address;
   barMappedBytes : Unsigned_64 := 0;
   operational  : System.Address := System.Null_Address;
   runtimeBase  : System.Address := System.Null_Address;
   doorbellBase : System.Address := System.Null_Address;
   dmaPhysical  : Unsigned_64 := 0;

   function Phys (Offset : Unsigned_64) return Unsigned_64 is (dmaPhysical + Offset);
   function Device_Offset (Slot : Device_Index; Offset : Unsigned_64) return Unsigned_64 is
     (Offset + Unsigned_64 (Slot - 1) * DEVICE_STRIDE);
   function PORTSC (Port : Root_Port_Number) return Storage_Offset is
     (OP_PORTSC_BASE + Storage_Offset (Port - 1) * OP_PORT_STRIDE);
   function Read_Port (Port : Root_Port_Number) return Unsigned_32 is
     (Read32 (operational, PORTSC (Port)));
   procedure Ring_Doorbell (Target : Natural; Value : Unsigned_32) is
   begin
      Write32 (doorbellBase, Storage_Offset (Target * 4), Value);
   end Ring_Doorbell;

   procedure Store_TRB (Ring_Offset : Unsigned_64; Index : R.Ring_Index; Item : TRB) is
      Base : constant System.Address := DMA (Ring_Offset + Unsigned_64 (Index) * R.TRB_Bytes);
   begin
      Write32 (Base, 0, Item.ParameterLo);
      Write32 (Base, 4, Item.ParameterHi);
      Write32 (Base, 8, Item.Status);
      Write32 (Base, 12, Item.Control);
   end Store_TRB;

   --  An empty ring (every cycle bit zero, unlike the fresh producer's one)
   --  closed by a Link TRB to its start (4.11.5.1).
   procedure Init_Ring (Ring_Offset : Unsigned_64) is
   begin
      for I in R.Ring_Index loop
         Store_TRB (Ring_Offset, I, NULL_TRB);
      end loop;
      Store_TRB (Ring_Offset, R.Link_Index,
        (ParameterLo => Low (Phys (Ring_Offset)), ParameterHi => High (Phys (Ring_Offset)),
         Status => 0,
         Control => Type_Field (TRB_LINK) or TRB_TOGGLE_CYCLE or TRB_CYCLE));
   end Init_Ring;

   --  Write Item at P's enqueue position with P's cycle; rewrite the Link
   --  TRB after the last slot of a pass (4.11.5.1). Returns its address.
   procedure Enqueue
     (Ring_Offset : Unsigned_64; P : in out R.Producer; Item : TRB; Pointer : out Unsigned_64)
   is
      Placed : R.Placement;
      Value : TRB := Item;
   begin
      R.Advance (P, Placed);
      Value.Control := (Item.Control and not TRB_CYCLE) or Unsigned_32 (Placed.Cycle);
      Store_TRB (Ring_Offset, Placed.Index, Value);
      Pointer := R.Address (Phys (Ring_Offset), Placed.Index);
      if Placed.Link_After then
         Store_TRB (Ring_Offset, R.Link_Index,
           (ParameterLo => Low (Phys (Ring_Offset)), ParameterHi => High (Phys (Ring_Offset)),
            Status => 0,
            Control => Type_Field (TRB_LINK) or TRB_TOGGLE_CYCLE or Unsigned_32 (Placed.Link_Cycle)));
      end if;
   end Enqueue;

   type Device_DMA_Area is record
      deviceContext, inputContext : DWord_Array (0 .. 1023);
      ep0Ring, hidRing : Page_TRBs;
      descriptorBytes, hidReports : Byte_Array (0 .. 4095);
      bulkOutRing, bulkInRing : Page_TRBs;
   end record with Convention => C, Size => DEVICE_PAGES * 4096 * 8;
   --  Only slots 1 .. enabledSlots are inside the allocation.
   type Device_DMA_Array is array (Device_Index) of Device_DMA_Area with Convention => C;
   pragma Compile_Time_Error
     (Device_DMA_Area'Size /= DEVICE_STRIDE * 8,
      "native device DMA area does not match shared allocation layout");
   deviceDMA : Device_DMA_Array with Import,
     Address => To_Address (Integer_Address (DMA_VIRT_BASE + DEVICE_CONTEXT_OFFSET));
   dcbaa : Address_Array (0 .. 255) with Import,
     Address => To_Address (Integer_Address (DMA_VIRT_BASE + DCBAA_OFFSET));
   erst : ERST_Entry with Import,
     Address => To_Address (Integer_Address (DMA_VIRT_BASE + ERST_OFFSET));

   ---------------------------------------------------------------------------
   --  Text for log lines
   ---------------------------------------------------------------------------
   Hex_Digits : constant String := "0123456789ABCDEF";
   function Hex (Value : Unsigned_64; Digits_Count : Positive) return String is
      Text : String (1 .. Digits_Count);
   begin
      for I in Text'Range loop
         Text (I) := Hex_Digits
           (Natural (Shift_Right (Value, (Digits_Count - I) * 4) and 16#F#) + 1);
      end loop;
      return Text;
   end Hex;
   function H32 (Value : Unsigned_32) return String is ("0x" & Hex (Unsigned_64 (Value), 8));
   function H16 (Value : Unsigned_16) return String is (Hex (Unsigned_64 (Value), 4));
   function H8 (Value : Unsigned_8) return String is (Hex (Unsigned_64 (Value), 2));
   function D (Value : Unsigned_64) return String is
      Text : constant String := Unsigned_64'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end D;
   function D (Value : Natural) return String is (D (Unsigned_64 (Value)));

   Location_Length : constant := 7;
   locationText : String (1 .. Location_Length) := "??:??.?";
   identity : CI.Identity;
   interruptMode : Runtime_Interrupt_Mode := INTERRUPT_POLLING;

   function Now_Ms return Unsigned_64 is (CuBit.Monotonic.Milliseconds);

   procedure Log (Text : String; Warning : Boolean := False) is
   begin
      Boot_Log.Line ("xhci: " & locationText & " " & Text, Warning);
   end Log;
   procedure Stage (Name : String; OK : Boolean; Detail : String) is
   begin
      Log ("stage " & Name & (if OK then " ok " else " fail ") & Detail, not OK);
   end Stage;
   procedure Trace (Text : String) is
   begin
      Boot_Log.Debug ("xhci: " & locationText & " " & Text);
   end Trace;

   function Speed_Name (S : Port_Speed) return String is
     (case S is
         when SPEED_FULL => "full", when SPEED_LOW => "low", when SPEED_HIGH => "high",
         when SPEED_SUPER => "super", when SPEED_SUPER_PLUS => "super+",
         when others => "none");
   function Link_Name (L : Link_State) return String is
     (case L is
         when LINK_U0 => "U0", when LINK_U3 => "U3", when LINK_DISABLED => "disabled",
         when LINK_RX_DETECT => "rxdetect", when LINK_INACTIVE => "inactive",
         when LINK_POLLING => "polling", when LINK_RECOVERY => "recovery",
         when LINK_HOT_RESET => "hotreset", when LINK_COMPLIANCE => "compliance",
         when LINK_RESUME => "resume", when others => "U" & D (Natural (L)));
   function Change_Names (Status : Unsigned_32) return String is
     ((if (Status and PORTSC_CSC) /= 0 then "c" else "") &
      (if (Status and PORTSC_PEC) /= 0 then "e" else "") &
      (if (Status and PORTSC_WRC) /= 0 then "w" else "") &
      (if (Status and PORTSC_OCC) /= 0 then "o" else "") &
      (if (Status and PORTSC_PRC) /= 0 then "r" else "") &
      (if (Status and PORTSC_PLC) /= 0 then "l" else "") &
      (if (Status and PORTSC_CEC) /= 0 then "f" else "") &
      (if Changes (Status) = 0 then "-" else ""));
   --  "portsc=0x.. ccs=1 ped=0 pls=polling spd=full chg=cr"
   function Port_Text (Status : Unsigned_32) return String is
     ("portsc=" & H32 (Status) &
      " ccs=" & (if Connected (Status) then "1" else "0") &
      " ped=" & (if Enabled (Status) then "1" else "0") &
      " pls=" & Link_Name (Link (Status)) &
      " spd=" & Speed_Name (Speed (Status)) &
      " chg=" & Change_Names (Status));

   ---------------------------------------------------------------------------
   --  Controller state
   ---------------------------------------------------------------------------
   maxPorts       : Natural := 0;
   connectedPorts : Natural := 0;
   contextStride  : Natural := CONTEXT_DWORDS_32;
   activeSlot     : Slot_Or_None := 0;
   --  The slots the controller has enabled (CONFIG MaxSlotsEn), which
   --  devmgr's DMA allocation covers.
   enabledSlots   : Slot_Or_None := 0;
   function Live_Slot (Slot : Natural) return Boolean is (Slot in 1 .. enabledSlots);

   events   : R.Consumer := R.Fresh_Consumer;
   commands : R.Producer := R.Fresh_Producer;
   --  Sized to enabledSlots at Initialize (CuAlloc).
   type Mailboxes_Access is access XHCI_Completions.Mailboxes;
   mailboxStore : Mailboxes_Access := null;
   ehbPending : Boolean := False;
   hotplugArmed : Boolean := False;

   type Control_State is record
      Ring   : R.Producer := R.Fresh_Producer;
      Failed : Boolean := False;
      Busy   : Boolean := False;
   end record;
   ep0State : array (Device_Index) of Control_State;
   slotPort    : array (Device_Index) of Port_Or_None := [others => 0];
   slotRetired : array (Device_Index) of Boolean := [others => False];

   --  Read-only lsusb inventory snapshot per slot, published to devmgr.svc
   --  via CuBit.Devices.OP_PUBLISH_USB_DEVICE on attach/detach.
   type USB_Slot_Snapshot is record
      Present       : Boolean := False;
      Dirty         : Boolean := False;
      Port          : Unsigned_8 := 0;
      Parent_Slot   : Unsigned_8 := 0;
      Speed         : CuBit.Devices.USB_Speed := CuBit.Devices.USB_Speed_Unknown;
      Role          : CuBit.Devices.USB_Role := CuBit.Devices.USB_Role_Unknown;
      Vendor_ID     : Unsigned_16 := 0;
      Product_ID    : Unsigned_16 := 0;
      BCD_USB       : Unsigned_16 := 0;
      BCD_Device    : Unsigned_16 := 0;
      Dev_Class     : Unsigned_8 := 0;
      Dev_Sub_Class : Unsigned_8 := 0;
      Dev_Protocol  : Unsigned_8 := 0;
      Max_Packet    : Unsigned_16 := 0;
      Iface_Mask    : Unsigned_64 := 0;
   end record;
   slotInventory : array (Device_Index) of USB_Slot_Snapshot;

   function To_USB_Speed (S : XHCI_Topology.Speed) return CuBit.Devices.USB_Speed is
     (case S is
        when XHCI_Topology.Full_Speed  => CuBit.Devices.USB_Full_Speed,
        when XHCI_Topology.Low_Speed   => CuBit.Devices.USB_Low_Speed,
        when XHCI_Topology.High_Speed  => CuBit.Devices.USB_High_Speed,
        when XHCI_Topology.Super_Speed => CuBit.Devices.USB_Super_Speed);

   function To_USB_Role (R : USB_Device_Roles.Role) return CuBit.Devices.USB_Role is
     (case R is
        when USB_Device_Roles.Hub_Role        => CuBit.Devices.USB_Role_Hub,
        when USB_Device_Roles.HID_Role        => CuBit.Devices.USB_Role_HID,
        when USB_Device_Roles.Storage_Role    => CuBit.Devices.USB_Role_Storage,
        when USB_Device_Roles.CCID_Role       => CuBit.Devices.USB_Role_CCID,
        when USB_Device_Roles.Audio_MIDI_Role => CuBit.Devices.USB_Role_Audio_MIDI,
        when USB_Device_Roles.Bluetooth_Role  => CuBit.Devices.USB_Role_Bluetooth,
        when USB_Device_Roles.HID_Power_Role  => CuBit.Devices.USB_Role_HID_Power,
        when USB_Device_Roles.Video_Role      => CuBit.Devices.USB_Role_Video,
        when USB_Device_Roles.Unsupported     => CuBit.Devices.USB_Role_Unknown);

   function Iface_Mask_Of (Cfg : USB_Configurations.Configuration) return Unsigned_64 is
     ((if Cfg.Hub.Present       then CuBit.Devices.USB_IF_HUB       else 0) or
      (if Cfg.Mouse.Present     then CuBit.Devices.USB_IF_MOUSE     else 0) or
      (if Cfg.Keyboard.Present  then CuBit.Devices.USB_IF_KEYBOARD  else 0) or
      (if Cfg.Storage.Present   then CuBit.Devices.USB_IF_STORAGE   else 0) or
      (if Cfg.CCID.Present      then CuBit.Devices.USB_IF_CCID      else 0) or
      (if Cfg.FIDO.Present      then CuBit.Devices.USB_IF_FIDO      else 0) or
      (if Cfg.Audio.Present     then CuBit.Devices.USB_IF_AUDIO     else 0) or
      (if Cfg.MIDI.Present      then CuBit.Devices.USB_IF_MIDI      else 0) or
      (if Cfg.HID_Raw.Present   then CuBit.Devices.USB_IF_HID_POWER else 0) or
      (if Cfg.Video.Present     then CuBit.Devices.USB_IF_VIDEO     else 0) or
      (if Cfg.Bluetooth.Present then CuBit.Devices.USB_IF_BLUETOOTH else 0));

   procedure Record_Slot_Device_Desc
     (Slot        : Device_Index;
      Path        : XHCI_Topology.Path;
      Parent_Slot : Natural := 0)
   is
      B : Byte_Array renames deviceDMA (Slot).descriptorBytes;
   begin
      slotInventory (Slot).Port          := Unsigned_8 (XHCI_Topology.Root_Port (Path));
      slotInventory (Slot).Parent_Slot   := Unsigned_8 (Natural'Min (255, Parent_Slot));
      slotInventory (Slot).Speed         := To_USB_Speed (XHCI_Topology.Device_Speed (Path));
      slotInventory (Slot).BCD_USB       := Unsigned_16 (B (2)) or Shift_Left (Unsigned_16 (B (3)), 8);
      slotInventory (Slot).Dev_Class     := B (4);
      slotInventory (Slot).Dev_Sub_Class := B (5);
      slotInventory (Slot).Dev_Protocol  := B (6);
      slotInventory (Slot).Max_Packet    :=
        (if XHCI_Topology.Device_Speed (Path) = XHCI_Topology.Super_Speed
           and then B (7) <= 10
         then Shift_Left (Unsigned_16 (1), Natural (B (7)))
         else Unsigned_16 (B (7)));
      slotInventory (Slot).Vendor_ID     := Unsigned_16 (B (8)) or Shift_Left (Unsigned_16 (B (9)), 8);
      slotInventory (Slot).Product_ID    := Unsigned_16 (B (10)) or Shift_Left (Unsigned_16 (B (11)), 8);
      slotInventory (Slot).BCD_Device    := Unsigned_16 (B (12)) or Shift_Left (Unsigned_16 (B (13)), 8);
   end Record_Slot_Device_Desc;

   procedure Mark_Slot_Published
     (Slot  : Device_Index;
      Roles : USB_Device_Roles.Selection;
      Cfg   : USB_Configurations.Configuration)
   is
   begin
      slotInventory (Slot).Role       := To_USB_Role (Roles.Kind);
      slotInventory (Slot).Iface_Mask := Iface_Mask_Of (Cfg);
      slotInventory (Slot).Present    := True;
      slotInventory (Slot).Dirty      := True;
   end Mark_Slot_Published;

   procedure Peek_USB_Device_Report
     (Has_Report : out Boolean;
      Slot_Out   : out Unsigned_8;
      W0, W1, W2 : out Unsigned_64)
   is
   begin
      Has_Report := False;
      Slot_Out := 0;
      W0 := 0;
      W1 := 0;
      W2 := 0;
      for Slot in 1 .. enabledSlots loop
         if slotInventory (Slot).Dirty then
            declare
               S : USB_Slot_Snapshot renames slotInventory (Slot);
            begin
               Has_Report := True;
               Slot_Out := Unsigned_8 (Slot);
               W0 := Unsigned_64 (Slot) or
                 Shift_Left (Unsigned_64 (S.Port), 8) or
                 Shift_Left (Unsigned_64 (CuBit.Devices.USB_Speed'Enum_Rep (S.Speed)), 16) or
                 Shift_Left (Unsigned_64 (CuBit.Devices.USB_Role'Enum_Rep (S.Role)), 24) or
                 (if S.Present then 2 ** 32 else 0) or
                 Shift_Left (Unsigned_64 (S.Parent_Slot), 40) or
                 Shift_Left (Unsigned_64 (S.Max_Packet), 48);
               W1 := Unsigned_64 (S.Vendor_ID) or
                 Shift_Left (Unsigned_64 (S.Product_ID), 16) or
                 Shift_Left (Unsigned_64 (S.BCD_USB), 32) or
                 Shift_Left (Unsigned_64 (S.BCD_Device), 48);
               W2 := Unsigned_64 (S.Dev_Class) or
                 Shift_Left (Unsigned_64 (S.Dev_Sub_Class), 8) or
                 Shift_Left (Unsigned_64 (S.Dev_Protocol), 16) or
                 Shift_Left (S.Iface_Mask and 16#FFFF#, 24);
               return;
            end;
         end if;
      end loop;
   end Peek_USB_Device_Report;

   procedure Ack_USB_Device_Report (Slot_ID : Unsigned_8) is
   begin
      if Natural (Slot_ID) in 1 .. enabledSlots then
         slotInventory (Device_Index (Slot_ID)).Dirty := False;
      end if;
   end Ack_USB_Device_Report;
   ports : array (Root_Port_Number) of PM.Port_State;
   portResetStarted : array (Root_Port_Number) of Unsigned_64 := [others => 0];

   --  Health counters (one line every Health_Interval_Ms when they move).
   type Health_Counters is record
      Events, Transfers, Commands, Port_Changes, Controller_Events, Other_Events : Unsigned_64 := 0;
      Interrupts, Stalls, Babbles, Transaction_Errors, Other_Errors : Unsigned_64 := 0;
      Recoveries, Port_Resets, Given_Up, Ring_Full, Mailbox_Overruns, Quarantines, EHB_Stuck, Late_Events : Unsigned_64 := 0;
      Dropped, Invalid_Targets, Attaches, Detaches, Enumeration_Failures : Unsigned_64 := 0;
      Last_Code : Completion_Code := CC_INVALID;
   end record;
   health, healthBefore : Health_Counters;
   healthDue, healthWindowStart, tickDue : Unsigned_64 := 0;
   transfersLogged : Natural := 0;
   --  Interrupt delivery check: Silent_Ticks_Limit ticks in a row with
   --  events waiting and no interrupt, and the driver stops trusting the
   --  interrupt (masked MSI, lost routing) and polls instead.
   Silent_Ticks_Limit : constant := 3;
   silentTicks : Natural := 0;
   interruptsAtTick : Unsigned_64 := 0;
   interruptsTrusted : Boolean := True;

   mouseDiagnostics : Boot_Mouse_Diagnostics;
   mouseLayout : USB_Mouse_Report.Layout := USB_Mouse_Report.Boot_Fallback;
   kbdLedPending : Boolean := False;
   kbdLedMask    : Unsigned_8 := 0;
   diagnosticButtons : Unsigned_8 := 0;

   procedure Count_Error (Code : Completion_Code) is
   begin
      if Code = CC_STALL then health.Stalls := health.Stalls + 1;
      elsif Code = CC_BABBLE then health.Babbles := health.Babbles + 1;
      elsif Code = CC_TRANSACTION_ERROR or else Code = CC_SPLIT_TRANSACTION_ERROR then
         health.Transaction_Errors := health.Transaction_Errors + 1;
      else health.Other_Errors := health.Other_Errors + 1;
      end if;
   end Count_Error;

   ---------------------------------------------------------------------------
   --  Event ring (4.9.4): the single owner. Events drain into per-endpoint
   --  completion mailboxes; port and controller events are handled here.
   ---------------------------------------------------------------------------
   procedure Handle_Port_Event (Port : Natural);

   function Event_At (Index : R.Event_Index; Control : Unsigned_32) return TRB is
      Base : constant System.Address :=
        DMA (EVENT_RING_OFFSET + Unsigned_64 (Index) * R.TRB_Bytes);
   begin
      return (ParameterLo => Read32 (Base, 0), ParameterHi => Read32 (Base, 4),
              Status => Read32 (Base, 8), Control => Control);
   end Event_At;

   procedure Write_Dequeue is
   begin
      Write64 (runtimeBase + RT_INTR0, INTR_ERDP,
               R.Dequeue_Register (Phys (EVENT_RING_OFFSET), events));
      ehbPending := False;
   end Write_Dequeue;

   type Quarantine_Stop_Entry is record
      Active : Boolean := False;
      Slot   : Device_Index := 1;
      DCI    : Natural := 1;
   end record;
   Quarantine_Stop_Limit : constant := 16;
   quarantineStops : array (1 .. Quarantine_Stop_Limit) of Quarantine_Stop_Entry;
   stoppingQuarantineIdx : Natural range 0 .. Quarantine_Stop_Limit := 0;

   procedure Queue_Quarantine_Stop (Slot : Device_Index; DCI : Natural) is
      Free_Idx : Natural := 0;
   begin
      if DCI not in 1 .. MAX_DCI then
         return;
      end if;
      for I in quarantineStops'Range loop
         if quarantineStops (I).Active
           and then quarantineStops (I).Slot = Slot
           and then quarantineStops (I).DCI = DCI
         then
            return;
         elsif not quarantineStops (I).Active and then Free_Idx = 0 then
            Free_Idx := I;
         end if;
      end loop;
      if Free_Idx /= 0 then
         quarantineStops (Free_Idx) := (Active => True, Slot => Slot, DCI => DCI);
      end if;
   end Queue_Quarantine_Stop;

   procedure Dispatch (Item : TRB) is
      Result            : XHCI_Completions.Route_Result;
      Target_Slot       : XHCI_Completions.Slot_Number;
      Target_Endpoint   : XHCI_Completions.Endpoint_Number;
      Newly_Quarantined : Boolean;
      Kind : constant TRB_Type := Type_Of (Item.Control);
   begin
      health.Events := health.Events + 1;
      if Kind = TRB_TRANSFER_EVENT and then
        Live_Slot (Natural (Slot_Of (Item.Control))) and then
        slotRetired (Device_Index (Slot_Of (Item.Control)))
      then
         --  A detached device's late completion: its slot is being disabled.
         health.Dropped := health.Dropped + 1;
         return;
      end if;
      XHCI_Completions.Route
        (mailboxStore.all, Item, Result, Target_Slot, Target_Endpoint, Newly_Quarantined);
      case Result is
         when XHCI_Completions.Queued =>
            if Kind = TRB_TRANSFER_EVENT then
               health.Transfers := health.Transfers + 1;
               health.Last_Code := Code_Of (Item.Status);
               if hotplugArmed and then transfersLogged < First_Logged_Transfers then
                  transfersLogged := transfersLogged + 1;
                  Log ("event" & Natural'Image (transfersLogged) & " xfer slot=" &
                       D (Unsigned_64 (Slot_Of (Item.Control))) & " dci=" &
                       D (Unsigned_64 (Endpoint_Of (Item.Control))) & " cc=" &
                       Code_Name (Code_Of (Item.Status)) & " residual=" &
                       D (Unsigned_64 (Residual_Of (Item.Status))) & " deq=" &
                       D (events.Head) & "/" & D (Natural (events.Cycle)));
               end if;
            else
               health.Commands := health.Commands + 1;
            end if;
         when XHCI_Completions.Overrun =>
            health.Mailbox_Overruns := health.Mailbox_Overruns + 1;
            if Newly_Quarantined and then Live_Slot (Target_Slot) then
               health.Quarantines := health.Quarantines + 1;
               Log ("quarantine runaway slot=" & D (Unsigned_64 (Target_Slot)) &
                    " dci=" & D (Unsigned_64 (Target_Endpoint)) &
                    " (mailbox overrun); queuing stop-endpoint", True);
               Queue_Quarantine_Stop (Device_Index (Target_Slot), Target_Endpoint);
            end if;
         when XHCI_Completions.Not_A_Completion =>
            if Kind = TRB_PORT_STATUS_CHANGE then
               health.Port_Changes := health.Port_Changes + 1;
               if hotplugArmed then
                  Handle_Port_Event (Natural (Port_Of (Item.ParameterLo)));
               end if;
            elsif Kind = TRB_HOST_CONTROLLER then
               health.Controller_Events := health.Controller_Events + 1;
               if Code_Of (Item.Status) = CC_EVENT_RING_FULL then
                  health.Ring_Full := health.Ring_Full + 1;
               end if;
               Log ("host controller event cc=" & Code_Name (Code_Of (Item.Status)) &
                    " usbsts=" & H32 (Read32 (operational, OP_USBSTS)), True);
            else
               health.Other_Events := health.Other_Events + 1;
            end if;
         when XHCI_Completions.Invalid_Target =>
            health.Invalid_Targets := health.Invalid_Targets + 1;
            Log ("event for no slot control=" & H32 (Item.Control) &
                 " status=" & H32 (Item.Status), True);
      end case;
   end Dispatch;

   --  Consume up to Budget events. Never stalls on any single endpoint's
   --  mailbox: Route isolates per-endpoint overruns so ERDP (with EHB) always
   --  advances and commands, hotplug, and healthy devices stay responsive.
   procedure Drain (Budget : Positive; Consumed : out Natural) is
      Control : Unsigned_32;
      Item : TRB;
   begin
      Consumed := 0;
      for I in 1 .. Budget loop
         Control := Read32 (DMA (EVENT_RING_OFFSET + Unsigned_64 (events.Head) * R.TRB_Bytes), 12);
         exit when not R.Owned (events, Control);
         Item := Event_At (events.Head, Control);
         R.Consume (events);
         Consumed := Consumed + 1;
         Dispatch (Item);
      end loop;
      if R.Must_Write_Dequeue (Consumed, ehbPending) then
         Write_Dequeue;
      end if;
   end Drain;

   function Collect_Event return Boolean is
      Consumed : Natural;
   begin
      Drain (16, Consumed);
      return Consumed > 0;
   end Collect_Event;

   ---------------------------------------------------------------------------
   --  Commands (4.6): one in flight; the owner takes its completion.
   ---------------------------------------------------------------------------
   type Command_Owner is
     (No_Owner, Boot_Owner, Engine_Owner, Mouse_Owner, Keyboard_Owner, Consumer_Owner,
      Storage_Owner, CCID_Owner, FIDO_Owner, HID_Power_Owner, Video_Owner, BT_Owner,
      Release_Owner, Quarantine_Owner, Orphan_Owner);
   type Command_State is record
      Busy, Done : Boolean := False;
      Owner : Command_Owner := No_Owner;
      Pointer, Deadline : Unsigned_64 := 0;
      Code : Completion_Code := CC_INVALID;
      Slot : Natural := 0;
   end record;
   command : Command_State;

   procedure Issue_Command (Item : TRB; Owner : Command_Owner) is
   begin
      Enqueue (COMMAND_RING_OFFSET, commands, Item, command.Pointer);
      command := (Busy => True, Done => False, Owner => Owner, Pointer => command.Pointer,
                  Deadline => PM.Plus (Now_Ms, Command_Timeout_Ms), Code => CC_INVALID, Slot => 0);
      Ring_Doorbell (0, COMMAND_DOORBELL);
   end Issue_Command;

   function Command_Free return Boolean is (not command.Busy);
   function Command_Done_For (Owner : Command_Owner) return Boolean is
     (command.Busy and then command.Done and then command.Owner = Owner);
   procedure Release_Command is
   begin
      command := (others => <>);
   end Release_Command;

   procedure Poll_Command is
      Item : TRB;
      Found : Boolean;
      Pointer : Unsigned_64;
   begin
      loop
         XHCI_Completions.Take (mailboxStore.all, 0, 0, Item, Found);
         exit when not Found;
         Pointer := (Unsigned_64 (Item.ParameterLo) or Shift_Left (Unsigned_64 (Item.ParameterHi), 32))
           and not Unsigned_64 (R.TRB_Bytes - 1);
         --  Command Ring Stopped (after an abort) names no command of ours.
         if command.Busy and then not command.Done and then Pointer = command.Pointer then
            command.Done := True;
            command.Code := Code_Of (Item.Status);
            command.Slot := Natural (Slot_Of (Item.Control));
         end if;
      end loop;
      if command.Busy and then not command.Done and then Now_Ms >= command.Deadline then
         --  4.6.1.2: abort the command ring; the controller completes the
         --  command as aborted and stops; the next doorbell restarts it.
         Write32 (operational, OP_CRCR, CRCR_CA);
         command.Done := True;
         command.Code := CC_COMMAND_ABORTED;
         Log ("command timeout ms=" & D (Command_Timeout_Ms) & " crcr-abort usbsts=" &
              H32 (Read32 (operational, OP_USBSTS)), True);
      end if;
      if command.Busy and then command.Done and then command.Owner = Orphan_Owner then
         Release_Command;
      end if;
   end Poll_Command;

   --  Boot path / runtime helper: issue, then wait for completion (bounded).
   procedure Submit_Command
     (Item : TRB; Code : out Completion_Code; Slot : out Natural; Completed : out Boolean)
   is
      Ignore : Unsigned_64;
      Progressed : Boolean;
   begin
      Code := CC_INVALID;
      Slot := 0;
      Completed := False;
      if command.Busy then
         return;
      end if;
      Issue_Command (Item, Boot_Owner);
      loop
         Progressed := Collect_Event;
         Poll_Command;
         if command.Done then
            Code := command.Code;
            Slot := command.Slot;
            Completed := Code /= CC_COMMAND_ABORTED;
            Release_Command;
            return;
         end if;
         if not Progressed then
            Ignore := CuBit.Waits.Sleep_For (1);
         end if;
      end loop;
   end Submit_Command;

   function Command_TRB (Kind : TRB_Type; Slot : Natural; Pointer : Unsigned_64 := 0;
                         Extra : Unsigned_32 := 0) return TRB is
     ((ParameterLo => Low (Pointer), ParameterHi => High (Pointer), Status => 0,
       Control => Type_Field (Kind) or Slot_Field (Unsigned_32 (Slot)) or Extra));

   ---------------------------------------------------------------------------
   --  Control transfers on EP0 (4.11.2.2): Setup, optional Data, Status.
   ---------------------------------------------------------------------------
   type Control_Result is (Control_Pending, Control_OK, Control_Error, Control_Timeout);
   type Control_Transfer is record
      Active : Boolean := False;
      Slot   : Slot_Or_None := 0;
      Setup_Pointer, Data_Pointer, Status_Pointer : Unsigned_64 := 0;
      Length, Actual : Natural := 0;
      Data_In, Data_Done : Boolean := False;
      Deadline : Unsigned_64 := 0;
      Result : Control_Result := Control_Pending;
      Code : Completion_Code := CC_INVALID;
   end record;

   procedure Start_Control
     (C : out Control_Transfer; Slot : Device_Index;
      Request_Type, Request : Unsigned_8; Value, Index : Unsigned_16;
      Length : Natural; Buffer_Offset : Unsigned_64)
   is
      Ring_Offset : constant Unsigned_64 := Device_Offset (Slot, EP0_RING_OFFSET);
      Data_In : constant Boolean := (Request_Type and DIRECTION_IN_BIT) /= 0;
      Transfer : constant Unsigned_32 :=
        (if Length = 0 then TRANSFER_NO_DATA elsif Data_In then TRANSFER_IN else TRANSFER_OUT);
      Buffer : constant Unsigned_64 := Phys (Buffer_Offset);
   begin
      C := (Slot => Slot, Length => Length, Data_In => Data_In, others => <>);
      if Length > 4096 or else ep0State (Slot).Failed or else ep0State (Slot).Busy then
         C.Result := Control_Error;
         return;
      end if;
      C.Active := True;
      ep0State (Slot).Busy := True;
      Enqueue (Ring_Offset, ep0State (Slot).Ring,
        (ParameterLo => Unsigned_32 (Request_Type) or Shift_Left (Unsigned_32 (Request), 8)
                        or Shift_Left (Unsigned_32 (Value), 16),
         ParameterHi => Unsigned_32 (Index) or Shift_Left (Unsigned_32 (Length), 16),
         Status => EP0_PROBE_BYTES,
         Control => Type_Field (TRB_SETUP_STAGE) or TRB_IDT or
                    Shift_Left (Transfer, TRB_TRT_SHIFT)), C.Setup_Pointer);
      if Length > 0 then
         Enqueue (Ring_Offset, ep0State (Slot).Ring,
           (ParameterLo => Low (Buffer), ParameterHi => High (Buffer),
            Status => Unsigned_32 (Length),
            Control => Type_Field (TRB_DATA_STAGE) or TRB_IOC or TRB_ISP or
                       (if Data_In then TRB_DIRECTION_IN else 0)), C.Data_Pointer);
      end if;
      Enqueue (Ring_Offset, ep0State (Slot).Ring,
        (ParameterLo => 0, ParameterHi => 0, Status => 0,
         Control => Type_Field (TRB_STATUS_STAGE) or TRB_IOC or
                    (if Length = 0 or else not Data_In then TRB_DIRECTION_IN else 0)),
         C.Status_Pointer);
      C.Deadline := PM.Plus (Now_Ms, Control_Timeout_Ms);
      Ring_Doorbell (Slot, EP0_DCI);
   end Start_Control;

   procedure Finish_Control (C : in out Control_Transfer; Result : Control_Result) is
   begin
      C.Result := Result;
      C.Active := False;
      if Live_Slot (C.Slot) then
         ep0State (C.Slot).Busy := False;
         if Result /= Control_OK then
            --  Quarantine the ring after an error or timeout; an endpoint
            --  recovery, not another Setup TRB, clears it.
            ep0State (C.Slot).Failed := True;
         end if;
      end if;
   end Finish_Control;

   procedure Poll_Control (C : in out Control_Transfer) is
      Item : TRB;
      Found : Boolean;
      Pointer : Unsigned_64;
      Code : Completion_Code;
      Residual : Unsigned_32;
   begin
      while C.Active loop
         XHCI_Completions.Take (mailboxStore.all, C.Slot, EP0_DCI, Item, Found);
         exit when not Found;
         Pointer := Unsigned_64 (Item.ParameterLo) or Shift_Left (Unsigned_64 (Item.ParameterHi), 32);
         Code := Code_Of (Item.Status);
         Residual := Residual_Of (Item.Status);
         C.Code := Code;
         if (Item.Control and TRB_EVENT_DATA) /= 0 or else
           (Pointer /= C.Setup_Pointer and then Pointer /= C.Data_Pointer and then
            Pointer /= C.Status_Pointer)
         then
            Finish_Control (C, Control_Error);
         elsif Code /= CC_SUCCESS and then Code /= CC_SHORT_PACKET then
            Finish_Control (C, Control_Error);
         elsif C.Length > 0 and then Pointer = C.Data_Pointer then
            if C.Data_Done or else Residual > Unsigned_32 (C.Length) then
               Finish_Control (C, Control_Error);
            else
               C.Actual := C.Length - Natural (Residual);
               C.Data_Done := True;
            end if;
         elsif Pointer = C.Status_Pointer and then Code = CC_SUCCESS and then Residual = 0
           and then (C.Length = 0 or else C.Data_Done)
         then
            Finish_Control (C, Control_OK);
         else
            Finish_Control (C, Control_Error);
         end if;
      end loop;
      if C.Active and then Now_Ms >= C.Deadline then
         C.Code := CC_INVALID;
         Finish_Control (C, Control_Timeout);
      end if;
   end Poll_Control;

   lastControlCode : Completion_Code := CC_INVALID;

   --  Boot path only.
   procedure Control_Request
     (Slot : Device_Index; Request_Type, Request : Unsigned_8; Value, Index : Unsigned_16;
      Length : Natural; Buffer_Offset : Unsigned_64; Actual : out Natural; Success : out Boolean)
   is
      C : Control_Transfer;
      Progressed : Boolean;
      Ignore : Unsigned_64;
   begin
      Start_Control (C, Slot, Request_Type, Request, Value, Index, Length, Buffer_Offset);
      while C.Active loop
         Progressed := Collect_Event;
         Poll_Control (C);
         if C.Active and then not Progressed then
            Ignore := CuBit.Waits.Sleep_For (1);
         end if;
      end loop;
      lastControlCode := C.Code;
      Actual := C.Actual;
      Success := C.Result = Control_OK;
   end Control_Request;

   function Descriptor_Buffer (Slot : Device_Index) return Unsigned_64 is
     (Device_Offset (Slot, DESCRIPTOR_OFFSET));

   --  4.8.3: after a Stall, Reset Endpoint and Set TR Dequeue Pointer
   --  return EP0 to Stopped with a clean ring (boot path).
   function Recover_Control_Stall (Slot : Device_Index) return Boolean is
      Code : Completion_Code;
      Ignore_Slot : Natural;
      Done : Boolean;
   begin
      if lastControlCode /= CC_STALL or else not ep0State (Slot).Failed then
         return False;
      end if;
      Submit_Command (Command_TRB (TRB_RESET_ENDPOINT, Slot, Extra => Endpoint_Field (EP0_DCI)),
                      Code, Ignore_Slot, Done);
      if not Done or else Code /= CC_SUCCESS then return False; end if;
      Submit_Command (Command_TRB (TRB_SET_TR_DEQUEUE, Slot,
                        R.Restart_Pointer (Phys (Device_Offset (Slot, EP0_RING_OFFSET)),
                                           ep0State (Slot).Ring),
                        Endpoint_Field (EP0_DCI)), Code, Ignore_Slot, Done);
      if not Done or else Code /= CC_SUCCESS then return False; end if;
      ep0State (Slot).Failed := False;
      return True;
   end Recover_Control_Stall;

   ---------------------------------------------------------------------------
   --  Device contexts
   ---------------------------------------------------------------------------
   procedure Clear_Slot_DMA (Slot : Device_Index) is
      Bytes : array (0 .. Natural (DEVICE_STRIDE) - 1) of Unsigned_8
        with Import, Volatile, Address => DMA (Device_Offset (Slot, DEVICE_CONTEXT_OFFSET));
   begin
      for I in Bytes'Range loop
         Bytes (I) := 0;
      end loop;
   end Clear_Slot_DMA;

   procedure Clear_Input (Slot : Device_Index) is
   begin
      for I in 0 .. CONTEXT_COUNT * contextStride - 1 loop
         deviceDMA (Slot).inputContext (I) := 0;
      end loop;
   end Clear_Input;

   function Speed_Code (S : XHCI_Topology.Speed) return Unsigned_32 is
     (Unsigned_32 (XHCI_Topology.Speed'Enum_Rep (S)));
   function Default_Packet (S : XHCI_Topology.Speed) return Unsigned_32 is
     (case S is
        when XHCI_Topology.Full_Speed | XHCI_Topology.Low_Speed => 8,
        when XHCI_Topology.High_Speed => 64,
        when XHCI_Topology.Super_Speed => 512);

   --  4.3.3: an Input Context adding the slot and EP0, for Address Device.
   procedure Build_Address_Input (Slot : Device_Index; Path : XHCI_Topology.Path) is
      Stride : constant Natural := contextStride;
      EP0 : constant Natural := 2 * Stride;
      Ring : constant Unsigned_64 := Phys (Device_Offset (Slot, EP0_RING_OFFSET));
   begin
      Clear_Input (Slot);
      Init_Ring (Device_Offset (Slot, EP0_RING_OFFSET));
      ep0State (Slot) := (others => <>);
      deviceDMA (Slot).inputContext (1) := ADD_SLOT or ADD_EP0;
      deviceDMA (Slot).inputContext (Stride) :=
        XHCI_Topology.Route_String (Path) or
        Shift_Left (Speed_Code (XHCI_Topology.Device_Speed (Path)), SLOT_SPEED_SHIFT) or
        Shift_Left (1, SLOT_ENTRIES_SHIFT);
      deviceDMA (Slot).inputContext (Stride + 1) :=
        Shift_Left (Unsigned_32 (XHCI_Topology.Root_Port (Path)), SLOT_ROOT_PORT_SHIFT);
      deviceDMA (Slot).inputContext (Stride + 2) := XHCI_Topology.TT_Context (Path);
      deviceDMA (Slot).inputContext (EP0 + 1) :=
        Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT) or
        Shift_Left (EP_TYPE_CONTROL, EP_TYPE_SHIFT) or
        Shift_Left (Default_Packet (XHCI_Topology.Device_Speed (Path)), EP_PACKET_SHIFT);
      deviceDMA (Slot).inputContext (EP0 + 2) := Low (Ring) or TRB_CYCLE;
      deviceDMA (Slot).inputContext (EP0 + 3) := High (Ring);
      deviceDMA (Slot).inputContext (EP0 + 4) := EP0_AVERAGE_TRB;
      dcbaa (Slot) := Phys (Device_Offset (Slot, DEVICE_CONTEXT_OFFSET));
   end Build_Address_Input;

   function Address_Device_TRB (Slot : Device_Index) return TRB is
     (Command_TRB (TRB_ADDRESS_DEVICE, Slot, Phys (Device_Offset (Slot, INPUT_CONTEXT_OFFSET))));
   function Input_Command (Kind : TRB_Type; Slot : Device_Index) return TRB is
     (Command_TRB (Kind, Slot, Phys (Device_Offset (Slot, INPUT_CONTEXT_OFFSET))));

   --  The EP0 max packet size the device descriptor's byte 7 encodes for
   --  the port's speed (USB 2.0 9.6.1; USB 3.2 9.6.1: 2**bMaxPacketSize0),
   --  or 0 when it is not one the speed allows.
   function EP0_Packet (S : XHCI_Topology.Speed; Encoded : Unsigned_8) return Unsigned_32 is
     (case S is
        when XHCI_Topology.Full_Speed =>
          (if Encoded in 8 | 16 | 32 | 64 then Unsigned_32 (Encoded) else 0),
        when XHCI_Topology.Low_Speed => (if Encoded = 8 then 8 else 0),
        when XHCI_Topology.High_Speed => (if Encoded = 64 then 64 else 0),
        when XHCI_Topology.Super_Speed => (if Encoded = 9 then 512 else 0));

   --  4.6.7: Evaluate Context with EP0's corrected max packet size.
   procedure Build_Evaluate_Packet (Slot : Device_Index; Packet : Unsigned_32) is
      Stride : constant Natural := contextStride;
   begin
      Clear_Input (Slot);
      deviceDMA (Slot).inputContext (1) := ADD_EP0;
      for I in 0 .. Stride - 1 loop
         deviceDMA (Slot).inputContext (2 * Stride + I) :=
           deviceDMA (Slot).deviceContext (Stride + I);
      end loop;
      deviceDMA (Slot).inputContext (2 * Stride + 1) :=
        (deviceDMA (Slot).inputContext (2 * Stride + 1) and LOW_16_BITS) or
        Shift_Left (Packet, EP_PACKET_SHIFT);
   end Build_Evaluate_Packet;

   --  A Configure Endpoint input context starting from the slot context.
   procedure Begin_Configure (Slot : Device_Index; Add : Unsigned_32; Last_DCI : Natural) is
      Stride : constant Natural := contextStride;
   begin
      Clear_Input (Slot);
      deviceDMA (Slot).inputContext (1) := ADD_SLOT or Add;
      for I in 0 .. Stride - 1 loop
         deviceDMA (Slot).inputContext (Stride + I) := deviceDMA (Slot).deviceContext (I);
      end loop;
      deviceDMA (Slot).inputContext (Stride) :=
        (deviceDMA (Slot).inputContext (Stride) and not SLOT_ENTRIES_MASK) or
        Shift_Left (Unsigned_32 (Last_DCI), SLOT_ENTRIES_SHIFT);
   end Begin_Configure;

   --  Table 6-12: the xHCI Interval (2**Interval x 125 us) of an interrupt
   --  endpoint. HS/SS bInterval is already an exponent plus one; FS/LS
   --  bInterval counts 1 ms frames: floor(log2(8 * bInterval)), 3 .. 10.
   function Interrupt_Interval (S : XHCI_Topology.Speed; Descriptor : Unsigned_8) return Unsigned_32 is
      Frames : Natural := Natural'Max (Natural (Descriptor), 1) * 8;
      Exponent : Unsigned_32 := 0;
   begin
      if S in XHCI_Topology.High_Speed | XHCI_Topology.Super_Speed then
         return Unsigned_32 (Natural'Min (Natural'Max (Natural (Descriptor), 1) - 1, 15));
      end if;
      while Frames > 1 and then Exponent < 15 loop
         Frames := Frames / 2;
         Exponent := Exponent + 1;
      end loop;
      return Unsigned_32'Max (3, Unsigned_32'Min (Exponent, 10));
   end Interrupt_Interval;

   function Interval_Us (Exponent : Unsigned_32) return Unsigned_64 is
     (Shift_Left (Unsigned_64 (125), Natural (Exponent)));

   ---------------------------------------------------------------------------
   --  Interrupt-IN pipes (boot mouse, boot keyboard, HID consumer control)
   ---------------------------------------------------------------------------
   type Pipe_Kind is (Mouse_Pipe, Keyboard_Pipe, Consumer_Pipe);
   type Ring_Area is (Primary_Area, Secondary_Area);
   type Pipe_State is record
      Slot      : Slot_Or_None := 0;
      DCI       : Natural range 0 .. MAX_DCI := 0;
      Packet    : Natural range 0 .. HID_REPORT_STRIDE := 0;
      Address   : Unsigned_8 := 0;
      Interface_Number : Unsigned_8 := 0;
      Interval  : Unsigned_8 := 0;
      Area      : Ring_Area := Primary_Area;
      Ring      : R.Producer := R.Fresh_Producer;
      Started   : Boolean := False;
      Recovery  : ER.Pipe_Recovery;
      Control   : Control_Transfer;
      --  When a report last arrived, and whether the first halt was described.
      Last_Good : Unsigned_64 := 0;
      Described : Boolean := False;
      Gave_Up   : Boolean := False;
   end record;
   pipes : array (Pipe_Kind) of Pipe_State;
   consumerLayout : USB_Consumer_Report.Layout := USB_Consumer_Report.Empty_Layout;

   function Pipe_Name (K : Pipe_Kind) return String is
     (case K is
         when Mouse_Pipe    => "mouse",
         when Keyboard_Pipe => "keyboard",
         when Consumer_Pipe => "consumer");
   function Ring_Offset (P : Pipe_State) return Unsigned_64 is
     (Device_Offset (P.Slot, (if P.Area = Primary_Area then HID_RING_OFFSET
                              else SECOND_INTERRUPT_RING_OFFSET)));
   function Report_Offset (P : Pipe_State) return Unsigned_64 is
     (Device_Offset (P.Slot, (if P.Area = Primary_Area then HID_REPORT_OFFSET
                              else SECOND_INTERRUPT_REPORT_OFFSET)));
   function Owner_Of (K : Pipe_Kind) return Command_Owner is
     (case K is
         when Mouse_Pipe    => Mouse_Owner,
         when Keyboard_Pipe => Keyboard_Owner,
         when Consumer_Pipe => Consumer_Owner);

   procedure Queue_Pipe (K : Pipe_Kind) is
      P : Pipe_State renames pipes (K);
      Index : constant R.Enqueue_Index := P.Ring.Tail;
      Buffer : constant Unsigned_64 := Report_Offset (P) + Unsigned_64 (Index) * HID_REPORT_STRIDE;
      Ignore_Pointer : Unsigned_64;
   begin
      --  Every live TRB owns a distinct report buffer; the queue is shorter
      --  than the ring, so a buffer is never cleared while being written.
      for I in 0 .. HID_REPORT_STRIDE - 1 loop
         Write8 (DMA (Buffer), Storage_Offset (I), 0);
      end loop;
      Enqueue (Ring_Offset (P), P.Ring,
        (ParameterLo => Low (Phys (Buffer)), ParameterHi => High (Phys (Buffer)),
         Status => Unsigned_32 (P.Packet),
         Control => Type_Field (TRB_NORMAL) or TRB_IOC), Ignore_Pointer);
   end Queue_Pipe;

   procedure Ring_Pipe (K : Pipe_Kind) is
   begin
      Ring_Doorbell (pipes (K).Slot, Unsigned_32 (pipes (K).DCI));
   end Ring_Pipe;

   procedure Fill_Pipe (K : Pipe_Kind) is
   begin
      for I in 1 .. HID_TRANSFER_DEPTH loop
         Queue_Pipe (K);
      end loop;
      Ring_Pipe (K);
   end Fill_Pipe;

   procedure Start_Pipe (K : Pipe_Kind) is
   begin
      if pipes (K).Slot = 0 or else pipes (K).Started or else pipes (K).DCI = 0 or else
        pipes (K).Packet = 0
      then
         return;
      end if;
      pipes (K).Started := True;
      Fill_Pipe (K);
   end Start_Pipe;

   --  Assign pipe K on Slot from interface Item; Area picks its pages.
   procedure Assign_Pipe
     (K : Pipe_Kind; Slot : Device_Index; Item : USB_Configurations.Interrupt_Interface;
      Area : Ring_Area)
   is
   begin
      pipes (K) := (Slot => Slot,
                    DCI => Natural (Item.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1,
                    Packet => Natural'Min (Item.Input.Packet_Bytes, HID_REPORT_STRIDE),
                    Address => Item.Input.Address, Interface_Number => Item.Number,
                    Interval => Item.Input.Interval, Area => Area, others => <>);
      Init_Ring (Ring_Offset (pipes (K)));
   end Assign_Pipe;

   --  Add pipe K's endpoint context to Slot's input context (6.2.3).
   procedure Add_Pipe_Context (K : Pipe_Kind; S : XHCI_Topology.Speed) is
      P : Pipe_State renames pipes (K);
      Base : constant Natural := (P.DCI + 1) * contextStride;
      Ring : constant Unsigned_64 := Phys (Ring_Offset (P));
      Exponent : constant Unsigned_32 := Interrupt_Interval (S, P.Interval);
   begin
      deviceDMA (P.Slot).inputContext (Base) := Shift_Left (Exponent, EP_INTERVAL_SHIFT);
      deviceDMA (P.Slot).inputContext (Base + 1) :=
        Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT) or
        Shift_Left (EP_TYPE_INTERRUPT_IN, EP_TYPE_SHIFT) or
        Shift_Left (Unsigned_32 (P.Packet), EP_PACKET_SHIFT);
      deviceDMA (P.Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
      deviceDMA (P.Slot).inputContext (Base + 3) := High (Ring);
      deviceDMA (P.Slot).inputContext (Base + 4) :=
        Unsigned_32 (P.Packet) or Shift_Left (Unsigned_32 (P.Packet), EP_ESIT_SHIFT);
      Log ("slot " & D (Natural (P.Slot)) & " " & Pipe_Name (K) & " ok if=" &
           D (Natural (P.Interface_Number)) & " ep=0x" & H8 (P.Address) & " mps=" &
           D (P.Packet) & " bInterval=" & D (Natural (P.Interval)) & " xhci-interval=" &
           D (Unsigned_64 (Exponent)) & " (" & D (Interval_Us (Exponent)) & " us)");
   end Add_Pipe_Context;

   --  Build the Configure Endpoint input context for the pipes on Slot.
   procedure Build_Pipe_Configure (Slot : Device_Index; S : XHCI_Topology.Speed) is
      Add : Unsigned_32 := 0;
      Last : Natural := 0;
   begin
      for K in Pipe_Kind loop
         if pipes (K).Slot = Slot then
            Add := Add or Shift_Left (1, pipes (K).DCI);
            Last := Natural'Max (Last, pipes (K).DCI);
         end if;
      end loop;
      Begin_Configure (Slot, Add, Last);
      for K in Pipe_Kind loop
         if pipes (K).Slot = Slot then
            Add_Pipe_Context (K, S);
         end if;
      end loop;
   end Build_Pipe_Configure;

   function Context_Halted (P : Pipe_State) return Boolean is
     (Live_Slot (P.Slot) and then
      State_Of (deviceDMA (P.Slot).deviceContext (P.DCI * contextStride)) = EP_HALTED);

   PORTPMSC_OFFSET : constant Storage_Offset := 4;   --  5.4.9, after PORTSC
   PORTPMSC_HLE    : constant Unsigned_32 := 2 ** 16;  --  USB2 hardware LPM enable
   PORTPMSC_U1_U2  : constant Unsigned_32 := 16#FFFF#; --  USB3 U1/U2 timeouts
   SLOT_STATE_SHIFT : constant := 27;
   EP_INTERVAL_MASK : constant Unsigned_32 := 16#FF#;

   --  The first halt of a pipe, once: why do transfers fail at all? The
   --  port's link (PLS, PED, change bits, speed), link power management
   --  (PORTPMSC: this driver never enables USB2 LPM or U1/U2, so HLE and
   --  the U1/U2 timeouts must read zero), the slot and endpoint context
   --  states, the interval the controller runs, and the quiet time.
   procedure Describe_Halt (K : Pipe_Kind; Code : Completion_Code) is
      P : Pipe_State renames pipes (K);
      Port : constant Natural := slotPort (P.Slot);
      PMSC : Unsigned_32 := 0;
      EP0 : constant Unsigned_32 := deviceDMA (P.Slot).deviceContext (P.DCI * contextStride);
   begin
      if Port in 1 .. maxPorts then
         PMSC := Read32 (operational, PORTSC (Port) + PORTPMSC_OFFSET);
         Log ("slot " & D (Natural (P.Slot)) & " " & Pipe_Name (K) & " first-halt cc=" &
              Code_Name (Code) & " port " & D (Port) & " " & Port_Text (Read_Port (Port)), True);
      end if;
      Log ("slot " & D (Natural (P.Slot)) & " " & Pipe_Name (K) & " first-halt portpmsc=" &
           H32 (PMSC) & " hle=" & (if (PMSC and PORTPMSC_HLE) /= 0 then "1" else "0") &
           " u1u2=" & H32 (PMSC and PORTPMSC_U1_U2) & " slot-state=" &
           D (Unsigned_64 (Shift_Right (deviceDMA (P.Slot).deviceContext (3), SLOT_STATE_SHIFT))) &
           " ep-state=" & D (Unsigned_64 (State_Of (EP0))) & " ep-interval=" &
           D (Unsigned_64 (Shift_Right (EP0, EP_INTERVAL_SHIFT) and EP_INTERVAL_MASK)) &
           " quiet-ms=" & (if P.Last_Good = 0 then "never" else D (PM.Since (Now_Ms, P.Last_Good))), True);
   end Describe_Halt;

   --  Take pipe K's next completion: what it means and, for data, the
   --  report buffer and length.
   procedure Take_Pipe_Event
     (K : Pipe_Kind; Found : out Boolean; Disposition : out ER.Disposition;
      Buffer : out Unsigned_64; Actual : out Natural; Code : out Completion_Code)
   is
      P : Pipe_State renames pipes (K);
      Item : TRB;
      Pointer, Base : Unsigned_64;
      Residual : Natural;
   begin
      Disposition := ER.Ignore;
      Buffer := 0;
      Actual := 0;
      Code := CC_INVALID;
      Found := False;
      if P.Slot = 0 or else not P.Started then
         return;
      end if;
      XHCI_Completions.Take (mailboxStore.all, P.Slot, P.DCI, Item, Found);
      if not Found then
         return;
      end if;
      Code := Code_Of (Item.Status);
      Base := Phys (Ring_Offset (P));
      Pointer := (Unsigned_64 (Item.ParameterLo) or Shift_Left (Unsigned_64 (Item.ParameterHi), 32))
        and not Unsigned_64 (R.TRB_Bytes - 1);
      if P.Recovery.Current /= ER.Running then
         return;   --  queued behind the error; recovery restarts the ring
      end if;
      Disposition := ER.Classify (Code, Context_Halted (P));
      if Disposition = ER.Deliver then
         if R.Names_TRB (Base, Pointer) then
            Buffer := Report_Offset (P) + Unsigned_64 (R.Index_Of (Base, Pointer)) * HID_REPORT_STRIDE;
            Residual := Natural (Residual_Of (Item.Status));
            Actual := (if Residual <= P.Packet then P.Packet - Residual else 0);
         else
            Disposition := ER.Replace;   --  unknown TRB: replace it, no data
         end if;
      end if;
      case Disposition is
         when ER.Deliver | ER.Replace =>
            if Disposition = ER.Deliver then
               P.Last_Good := Now_Ms;
            end if;
            --  Replenish before decoding so the controller always has work.
            Queue_Pipe (K);
            Ring_Pipe (K);
            if Disposition = ER.Replace and then Code /= CC_SUCCESS then
               Count_Error (Code);
            end if;
         when ER.Recover =>
            Count_Error (Code);
            if not P.Described then
               P.Described := True;
               Describe_Halt (K, Code);
            end if;
            ER.Halted (P.Recovery, Code);
            Log ("slot " & D (Natural (P.Slot)) & " " & Pipe_Name (K) & " halted cc=" &
                 Code_Name (Code) & " next=" &
                 (case P.Recovery.Current is
                     when ER.Need_Soft_Reset => "soft-retry " & D (P.Recovery.Soft) & "/" & D (Natural (ER.Soft_Limit)),
                     when ER.Need_Reset => "hard-reset " & D (P.Recovery.Hard) & "/" & D (Natural (ER.Hard_Limit)),
                     when others => "port-reset"), True);
         when ER.Ignore =>
            null;
      end case;
   end Take_Pipe_Event;

   --  Drive one pipe's halted-endpoint recovery (XHCI_Endpoint_Recovery).
   procedure Run_Recovery (K : Pipe_Kind) is
      P : Pipe_State renames pipes (K);
   begin
      if P.Slot = 0 or else not P.Started then
         return;
      end if;
      case P.Recovery.Current is
         when ER.Running | ER.Need_Port_Reset => null;   --  Run_Port_Recovery
         when ER.Need_Soft_Reset =>
            if Command_Free then
               --  4.6.8.1, TSP=1: keep the toggle and the queued transfer.
               Issue_Command (Command_TRB (TRB_RESET_ENDPOINT, P.Slot,
                                Extra => Endpoint_Field (Unsigned_32 (P.DCI)) or TRB_TSP),
                              Owner_Of (K));
               ER.Issued (P.Recovery);
            end if;
         when ER.Need_Reset =>
            if Command_Free then
               --  4.6.8, TSP=0: Halted -> Stopped, host toggle DATA0.
               Issue_Command (Command_TRB (TRB_RESET_ENDPOINT, P.Slot,
                                Extra => Endpoint_Field (Unsigned_32 (P.DCI))), Owner_Of (K));
               ER.Issued (P.Recovery);
            end if;
         when ER.Need_Dequeue =>
            if Command_Free then
               --  4.6.10: restart at the next enqueue position.
               Issue_Command (Command_TRB (TRB_SET_TR_DEQUEUE, P.Slot,
                                R.Restart_Pointer (Phys (Ring_Offset (P)), P.Ring),
                                Endpoint_Field (Unsigned_32 (P.DCI))), Owner_Of (K));
               ER.Issued (P.Recovery);
            end if;
         when ER.Await_Soft_Reset | ER.Await_Reset | ER.Await_Dequeue =>
            if Command_Done_For (Owner_Of (K)) then
               ER.Completed (P.Recovery, command.Code);
               Release_Command;
            elsif command.Busy and then command.Owner /= Owner_Of (K) then
               ER.Escalate (P.Recovery);   --  lost its command: cannot happen
            end if;
         when ER.Need_Clear_Halt =>
            if not ep0State (P.Slot).Busy and then not ep0State (P.Slot).Failed then
               --  USB 2.0 9.4.5: clears the device's halt and data toggle.
               Start_Control (P.Control, P.Slot, TYPE_ENDPOINT_OUT, REQUEST_CLEAR_FEATURE,
                              FEATURE_ENDPOINT_HALT, Unsigned_16 (P.Address), 0, 0);
               ER.Issued (P.Recovery);
            elsif ep0State (P.Slot).Failed then
               ER.Escalate (P.Recovery);   --  EP0 quarantined: replug
            end if;
         when ER.Await_Clear_Halt =>
            Poll_Control (P.Control);
            if not P.Control.Active then
               ER.Completed (P.Recovery, P.Control.Code);
            end if;
         when ER.Need_Doorbell =>
            Ring_Pipe (K);
            ER.Rang (P.Recovery);
            health.Recoveries := health.Recoveries + 1;
            Log ("slot " & D (Natural (P.Slot)) & " " & Pipe_Name (K) & " soft-retry " &
                 D (P.Recovery.Soft) & " done");
         when ER.Need_Requeue =>
            Fill_Pipe (K);
            ER.Rang (P.Recovery);
            health.Recoveries := health.Recoveries + 1;
            Log ("slot " & D (Natural (P.Slot)) & " " & Pipe_Name (K) & " hard-reset " &
                 D (P.Recovery.Hard) & " done clear-halt cc=" & Code_Name (P.Control.Code));
      end case;
   end Run_Recovery;

   ---------------------------------------------------------------------------
   --  Bulk-only mass storage (BOT 1.0): every configured unit, and one
   --  transaction at a time on the shared bulk buffers. Two owners use it:
   --  the optical medium (the boot medium, USB_Optical, read only) and the
   --  disk (USB_Bulk_Only, USB_Disk_Probe; read and write).
   ---------------------------------------------------------------------------
   type Storage_Unit is record
      Present          : Boolean := False;
      In_DCI, Out_DCI  : Natural := 0;
      In_Address, Out_Address : Unsigned_8 := 0;
      Interface_Number : Unsigned_8 := 0;
      Bulk_In, Bulk_Out : R.Producer := R.Fresh_Producer;
      --  A transport fault left the pipes unusable until a reset recovery.
      Broken           : Boolean := False;
      --  GET MAX LUN's answer (boot) and whether a disk probe is due.
      Last_LUN         : USB_Bulk_Only.Logical_Unit := 0;
      Needs_Probe      : Boolean := False;
   end record;
   units : array (Device_Index) of Storage_Unit;

   --  The optical medium's unit (the first unit with ISO 9660 at boot).
   storageSlot : Slot_Or_None := 0;
   opticalSelected : Boolean := False;

   type Bulk_Owner is (Optical_Owner, Disk_Owner);
   type Bulk_Phase is
     (Bulk_Idle, Command_Out, Data_In, Data_Out, Status_In, Bulk_Finished, Bulk_Faulted);
   bulkPhase : Bulk_Phase := Bulk_Idle;
   bulkOwner : Bulk_Owner := Optical_Owner;
   bulkSlot : Slot_Or_None := 0;
   bulkExpectedPointer : Unsigned_64 := 0;
   bulkExpectedLength : Unsigned_32 := 0;
   bulkDeadline : Unsigned_64 := 0;
   bulkTimeout : Unsigned_64 := Bulk_Timeout_Ms;
   bulkTag : Unsigned_32 := 0;
   --  The data stage: its length and direction.
   bulkDataBytes : Unsigned_32 := 0;
   bulkDataIn : Boolean := True;
   bulkReceived : Unsigned_32 := 0;
   --  The optical owner's command and verdict.
   bulkCommand : USB_Optical.Command;
   bulkResult : USB_Optical.Status_Result := USB_Optical.Invalid_Status;
   --  The disk owner's verdict.
   diskReport : USB_Bulk_Only.Status_Report;
   opticalLUN : USB_Optical.Logical_Unit := 0;
   opticalBlocks : Unsigned_64 := 0;
   storageFormat : USB_Optical.Sector_Format := USB_Optical.Sector_2048;
   --  An optical read waiting for the bulk buffers.
   opticalQueued : Boolean := False;
   opticalQueuedFirst : Unsigned_32 := 0;
   opticalQueuedCount : USB_Optical.Read_Block_Count := 1;
   CBW_BYTES : constant := 31;
   CSW_BYTES : constant := 13;
   pragma Compile_Time_Error
     (CBW_BYTES /= USB_Bulk_Only.CBW_Bytes or else CSW_BYTES /= USB_Bulk_Only.CSW_Bytes,
      "the BOT wrapper sizes");
   pragma Compile_Time_Error
     (BULK_DATA_PAGES * PAGE_SIZE /= Disk_Buffer_Bytes, "the disk buffer is the bulk data pages");
   bulkData : USB_Optical.Bytes (1 .. 32768) with Import, Volatile,
     Address => To_Address (Integer_Address (DMA_VIRT_BASE + BULK_DATA_OFFSET));
   bulkCBW : USB_Optical.Command_Wrapper with Import, Volatile,
     Address => To_Address (Integer_Address (DMA_VIRT_BASE + BULK_CBW_OFFSET));
   bulkCSW : USB_Optical.Bytes (1 .. CSW_BYTES) with Import, Volatile,
     Address => To_Address (Integer_Address (DMA_VIRT_BASE + BULK_CSW_OFFSET));

   --  No transaction holds the bulk buffers (a finished one's owner has
   --  taken its result).
   function Bulk_Free return Boolean is (bulkPhase = Bulk_Idle);
   function Bulk_Active return Boolean is
     (bulkPhase in Command_Out | Data_In | Data_Out | Status_In);

   procedure Queue_Bulk (Input : Boolean; Offset : Unsigned_64; Length : Unsigned_32) is
      Unit : Storage_Unit renames units (bulkSlot);
      Ring : constant Unsigned_64 :=
        Device_Offset (bulkSlot, (if Input then BULK_IN_RING_OFFSET else BULK_OUT_RING_OFFSET));
      Item : constant TRB :=
        (ParameterLo => Low (Phys (Offset)), ParameterHi => High (Phys (Offset)),
         Status => Length,
         Control => Type_Field (TRB_NORMAL) or TRB_IOC or (if Input then TRB_ISP else 0));
   begin
      bulkExpectedLength := Length;
      bulkDeadline := PM.Plus (Now_Ms, bulkTimeout);
      if Input then
         Enqueue (Ring, Unit.Bulk_In, Item, bulkExpectedPointer);
      else
         Enqueue (Ring, Unit.Bulk_Out, Item, bulkExpectedPointer);
      end if;
      Ring_Doorbell (bulkSlot, Unsigned_32 (if Input then Unit.In_DCI else Unit.Out_DCI));
   end Queue_Bulk;

   --  Sends CBW on Slot's bulk-out pipe; the data and status stages follow.
   procedure Begin_Transaction
     (Owner : Bulk_Owner; Slot : Device_Index; CBW : USB_Optical.Command_Wrapper;
      Data_Bytes : Unsigned_32; Data_In : Boolean; Timeout : Unsigned_64) is
   begin
      bulkOwner := Owner;
      bulkSlot := Slot;
      bulkDataBytes := Data_Bytes;
      bulkDataIn := Data_In;
      bulkReceived := 0;
      bulkTimeout := Timeout;
      bulkCBW := CBW;
      bulkPhase := Command_Out;
      Queue_Bulk (False, BULK_CBW_OFFSET, CBW_BYTES);
   end Begin_Transaction;

   function Next_Tag return Unsigned_32 is
   begin
      bulkTag := (if bulkTag = Unsigned_32'Last then 1 else bulkTag + 1);
      return bulkTag;
   end Next_Tag;

   --  The optical owner's command on Slot. Refused while another owner
   --  holds the buffers or Slot's pipes are broken.
   procedure Begin_Bulk
     (Slot : Slot_Or_None; Item : USB_Optical.Command; LUN : USB_Optical.Logical_Unit;
      Accepted : out Boolean) is
      Tag : Unsigned_32;
   begin
      Accepted := False;
      if Slot = 0 or else not units (Slot).Present or else units (Slot).Broken or else
        not (Bulk_Free or else
             (bulkOwner = Optical_Owner and then bulkPhase in Bulk_Finished | Bulk_Faulted))
      then
         return;
      end if;
      Tag := Next_Tag;
      bulkCommand := Item;
      bulkResult := USB_Optical.Invalid_Status;
      Begin_Transaction (Optical_Owner, Slot, USB_Optical.Encode (Item, Tag, LUN),
                         USB_Optical.Transfer_Bytes (Item), True, Bulk_Timeout_Ms);
      Accepted := True;
   end Begin_Bulk;

   --  The disk owner's SCSI command on Slot (the buffers must be free).
   procedure Begin_Disk_Bulk
     (Slot : Device_Index; Block : SCSI.Command_Block; LUN : USB_Bulk_Only.Logical_Unit;
      Timeout : Unsigned_64) is
      Tag : constant Unsigned_32 := Next_Tag;
      Encoded : constant USB_Bulk_Only.Command_Wrapper := USB_Bulk_Only.Encode (Block, Tag, LUN);
      Wrapper : USB_Optical.Command_Wrapper;
   begin
      for I in Wrapper'Range loop
         Wrapper (I) := Encoded (I);
      end loop;
      diskReport := (others => <>);
      Begin_Transaction
        (Disk_Owner, Slot, Wrapper,
         Block.Expected, Block.Direction /= SCSI.To_Device, Timeout);
   end Begin_Disk_Bulk;

   --  The transaction cannot go on: Slot's pipes need a reset recovery.
   procedure Fault_Bulk (Code : Completion_Code; Why : String) is
   begin
      if bulkSlot /= 0 then
         units (bulkSlot).Broken := True;
      end if;
      bulkPhase := Bulk_Faulted;
      case bulkOwner is
         when Optical_Owner =>
            --  No caller memory is exposed to this DMA. Retain all private
            --  DMA buffers and forbid further optical submissions.
            opticalBlocks := 0;
            bulkResult := USB_Optical.Reset_Recovery_Required;
            Log ("storage transport quarantined cc=" & Code_Name (Code) & " " & Why, True);
         when Disk_Owner =>
            diskReport := (others => <>);
            Log ("slot " & D (Natural (bulkSlot)) & " disk transport fault cc=" &
                 Code_Name (Code) & " " & Why, True);
      end case;
   end Fault_Bulk;

   --  Takes the current stage's completion, if it came, and moves on.
   procedure Pump_Bulk (Progressed : out Boolean) is
      Item : TRB;
      Found : Boolean;
      Pointer : Unsigned_64;
      Residual, Actual : Unsigned_32;
      Code : Completion_Code := CC_INVALID;
      use type USB_Optical.Status_Result;
      use type USB_Bulk_Only.Status_Kind;
   begin
      Progressed := False;
      if not Bulk_Active then
         return;
      end if;
      if bulkSlot = 0 or else not units (bulkSlot).Present then
         Fault_Bulk (Code, "device gone");
         Progressed := True;
         return;
      end if;
      XHCI_Completions.Take (mailboxStore.all, bulkSlot,
        (if bulkPhase in Command_Out | Data_Out then units (bulkSlot).Out_DCI
         else units (bulkSlot).In_DCI), Item, Found);
      if not hotplugArmed then
         Progressed := Collect_Event or else Found;
      else
         Progressed := Found;
      end if;
      if not Found then
         if Now_Ms >= bulkDeadline then
            Log ("storage transfer timeout ms=" & D (bulkTimeout), True);
            Fault_Bulk (Code, "timeout");
            Progressed := True;
         end if;
         return;
      end if;
      Pointer := Unsigned_64 (Item.ParameterLo) or Shift_Left (Unsigned_64 (Item.ParameterHi), 32);
      Residual := Residual_Of (Item.Status);
      Code := Code_Of (Item.Status);
      if Pointer /= bulkExpectedPointer or else (Item.Control and TRB_EVENT_DATA) /= 0
        or else Residual > bulkExpectedLength
        or else (Code /= CC_SUCCESS and then Code /= CC_SHORT_PACKET)
      then
         Fault_Bulk (Code, "stage " & Bulk_Phase'Image (bulkPhase));
         return;
      end if;
      Actual := bulkExpectedLength - Residual;
      case bulkPhase is
         when Command_Out =>
            if Actual /= CBW_BYTES then
               Fault_Bulk (Code, "short cbw");
            elsif bulkDataBytes = 0 then
               bulkPhase := Status_In;
               Queue_Bulk (True, BULK_CSW_OFFSET, CSW_BYTES);
            elsif bulkDataIn then
               bulkPhase := Data_In;
               Queue_Bulk (True, BULK_DATA_OFFSET, bulkDataBytes);
            else
               bulkPhase := Data_Out;
               Queue_Bulk (False, BULK_DATA_OFFSET, bulkDataBytes);
            end if;
         when Data_In | Data_Out =>
            bulkReceived := Actual;
            bulkPhase := Status_In;
            Queue_Bulk (True, BULK_CSW_OFFSET, CSW_BYTES);
         when Status_In =>
            if Actual /= CSW_BYTES then
               Fault_Bulk (Code, "short csw");
               return;
            end if;
            declare
               Snapshot : constant USB_Optical.Bytes (1 .. CSW_BYTES) := bulkCSW;
            begin
               case bulkOwner is
                  when Optical_Owner =>
                     bulkResult := USB_Optical.Decode_Status
                       (Snapshot, bulkTag, USB_Optical.Transfer_Bytes (bulkCommand), bulkReceived);
                     if bulkResult in USB_Optical.Invalid_Status | USB_Optical.Reset_Recovery_Required then
                        Fault_Bulk (Code, "csw");
                     elsif opticalBlocks /= 0 and then bulkResult /= USB_Optical.Command_Passed then
                        --  Once mounted, a failed READ invalidates the
                        --  media session; never reuse cached extents
                        --  against a replacement disc.
                        Fault_Bulk (Code, "read failed");
                     else
                        bulkPhase := Bulk_Finished;
                     end if;
                  when Disk_Owner =>
                     diskReport := USB_Bulk_Only.Decode_Status
                       (SCSI.Bytes (Snapshot), bulkTag, bulkDataBytes, bulkReceived);
                     if diskReport.Kind in USB_Bulk_Only.Phase_Error | USB_Bulk_Only.Invalid then
                        Fault_Bulk (Code, "csw " & USB_Bulk_Only.Status_Kind'Image (diskReport.Kind));
                     else
                        bulkPhase := Bulk_Finished;
                     end if;
               end case;
            end;
         when others => null;
      end case;
   end Pump_Bulk;

   --  The optical read buffer was copied out: the buffers are free.
   procedure Release_Optical_Read is
   begin
      if bulkOwner = Optical_Owner and then bulkPhase in Bulk_Finished | Bulk_Faulted then
         bulkPhase := Bulk_Idle;
      end if;
   end Release_Optical_Read;

   procedure Poll_Optical_Read
     (Done : out Boolean; Result : out USB_Optical.Status_Result; Progressed : out Boolean)
   is
      Accepted : Boolean;
   begin
      Pump_Bulk (Progressed);
      if opticalQueued and then Bulk_Free then
         opticalQueued := False;
         Begin_Bulk (storageSlot,
                     USB_Optical.Read_Request (opticalQueuedFirst, opticalQueuedCount, storageFormat),
                     opticalLUN, Accepted);
         if not Accepted then
            bulkOwner := Optical_Owner;
            bulkResult := USB_Optical.Reset_Recovery_Required;
            bulkPhase := Bulk_Faulted;
         end if;
         Progressed := True;
      end if;
      Done := not opticalQueued and then bulkOwner = Optical_Owner
        and then bulkPhase in Bulk_Finished | Bulk_Faulted;
      Result := (if Done then bulkResult else USB_Optical.Invalid_Status);
   end Poll_Optical_Read;

   ---------------------------------------------------------------------------
   --  The disk: probe, commands, sense, reset recovery (BOT 5.3.4)
   ---------------------------------------------------------------------------
   --  Linux's sd allows 30 s per command; a stick stalling on wear
   --  levelling can take seconds. Probe commands get less: a unit that
   --  does not answer INQUIRY in time is not served.
   Disk_Command_Timeout_Ms : constant Unsigned_64 := 20_000;
   Disk_Probe_Timeout_Ms   : constant Unsigned_64 := 5_000;
   --  A whole probe (every LUN), however the unit answers.
   Probe_Deadline_Ms       : constant Unsigned_64 := 15_000;

   package Badge_Units renames CuBit.Block_Unit_Badges;

   --  Each device slot's disk (FS-034: any number per controller, one per
   --  USB device): its unit, state and LUN.
   type Disk_Record is record
      Unit : Badge_Units.Maybe_Unit := Badge_Units.No_Unit;
      Status : Disk_Status;
      LUN : USB_Bulk_Only.Logical_Unit := 0;
      --  SYNCHRONIZE CACHE was refused: nothing to commit, flushes pass.
      No_Cache_Command : Boolean := False;
   end record;
   disks : array (Device_Index) of Disk_Record;
   --  The last unit given; units are never reused while the driver runs.
   lastUnit : Badge_Units.Maybe_Unit := Badge_Units.No_Unit;

   package Report_State is new Disk_Reports (Device_Index);
   diskReports : Report_State.State;
   --  The slot whose report Next_Report gave last (Report_Sent's).
   reportSlot : Slot_Or_None := 0;

   --  The slot serving Unit, or 0.
   function Slot_Of (Unit : Badge_Units.Unit) return Slot_Or_None is
   begin
      for S in Device_Index loop
         if disks (S).Unit = Unit then
            return S;
         end if;
      end loop;
      return 0;
   end Slot_Of;

   type Disk_Command_State is
     (Cmd_Free, Cmd_Queued, Cmd_Running, Cmd_Sensing, Cmd_Recovering, Cmd_Finished);
   type Disk_Command is record
      State  : Disk_Command_State := Cmd_Free;
      Slot   : Slot_Or_None := 0;   --  the disk's slot (0: its disk is gone)
      Block  : SCSI.Command_Block;
      Result : Disk_Result;
   end record;
   cmd : Disk_Command;

   type Probe_State is record
      Active    : Boolean := False;
      Running   : Boolean := False;   --  a probe command holds the buffers
      Slot      : Slot_Or_None := 0;
      LUN       : USB_Bulk_Only.Logical_Unit := 0;
      P         : USB_Disk_Probe.Probe;
      Wait_Until, Started_At : Unsigned_64 := 0;
   end record;
   probe : Probe_State;

   type Recovery_Step is
     (Recovery_Idle, Reset_In, Stop_In, Dequeue_In, Reset_Out, Stop_Out, Dequeue_Out,
      Mass_Reset, Clear_In, Clear_Out, Recovery_Succeeded);
   type Recovery_State is record
      Step    : Recovery_Step := Recovery_Idle;
      Slot    : Slot_Or_None := 0;
      Issued  : Boolean := False;
      Control : Control_Transfer;
   end record;
   recovery : Recovery_State;

   --  Slot's disk is gone for good (its unit is never served again); a
   --  command in flight on it is answered at once, and devmgr is owed a
   --  Gone report if it heard of the disk.
   procedure Disk_Lost (Slot : Device_Index; Why : String) is
   begin
      if disks (Slot).Status.Presence = Disk_Ready then
         disks (Slot).Status.Presence := Disk_Gone;
         Report_State.Vanish (diskReports, Slot);
         Log ("slot " & D (Natural (Slot)) & " disk gone (" & Why & ") unit=" &
              D (Unsigned_64 (disks (Slot).Unit)) & " in-flight=" &
              (if cmd.Slot = Slot then Disk_Command_State'Image (cmd.State) else "none"), True);
      end if;
      if cmd.Slot = Slot and then cmd.State in Cmd_Queued | Cmd_Running | Cmd_Sensing | Cmd_Recovering then
         cmd.Result := (Outcome => Disk_Unavailable, Moved => 0, Sense => SCSI_Disks.No_Error);
         cmd.State := Cmd_Finished;
      end if;
   end Disk_Lost;

   --  Reset recovery of Slot's pipes (BOT 5.3.4): both bulk endpoints
   --  stopped and their rings restarted past whatever was queued, then the
   --  Bulk-Only Mass Storage Reset and CLEAR_FEATURE(ENDPOINT_HALT) on each.
   procedure Start_Recovery (Slot : Device_Index) is
   begin
      recovery := (Step => Reset_In, Slot => Slot, Issued => False, Control => <>);
      Log ("slot " & D (Natural (Slot)) & " storage reset recovery start");
   end Start_Recovery;

   function Recovering return Boolean is (recovery.Step /= Recovery_Idle);

   procedure Drain_Unit (Slot : Device_Index) is
      Item : TRB;
      Found : Boolean;
   begin
      loop
         XHCI_Completions.Take (mailboxStore.all, Slot, units (Slot).In_DCI, Item, Found);
         exit when not Found;
      end loop;
      loop
         XHCI_Completions.Take (mailboxStore.all, Slot, units (Slot).Out_DCI, Item, Found);
         exit when not Found;
      end loop;
   end Drain_Unit;

   procedure Finish_Recovery (OK : Boolean) is
      Slot : constant Slot_Or_None := recovery.Slot;
   begin
      recovery.Step := Recovery_Idle;
      if Slot /= 0 and then units (Slot).Present then
         if OK then
            Drain_Unit (Slot);
            units (Slot).Broken := False;
            Log ("slot " & D (Natural (Slot)) & " storage reset recovery ok");
         else
            Log ("slot " & D (Natural (Slot)) & " storage reset recovery failed", True);
         end if;
      end if;
      if Slot /= 0 and then not OK then
         Disk_Lost (Slot, "recovery failed");
      end if;
   end Finish_Recovery;

   procedure Run_Recovery_Step is
      Slot : constant Slot_Or_None := recovery.Slot;
      Code : Completion_Code;

      function Endpoint_Command (Kind : TRB_Type; DCI : Natural) return TRB is
        (if Kind = TRB_SET_TR_DEQUEUE then
            Command_TRB (Kind, Slot,
              R.Restart_Pointer
                (Phys (Device_Offset (Slot, (if DCI = units (Slot).In_DCI then BULK_IN_RING_OFFSET
                                             else BULK_OUT_RING_OFFSET))),
                 (if DCI = units (Slot).In_DCI then units (Slot).Bulk_In else units (Slot).Bulk_Out)),
              Endpoint_Field (Unsigned_32 (DCI)))
         else Command_TRB (Kind, Slot, Extra => Endpoint_Field (Unsigned_32 (DCI))));

      --  One endpoint command; Next once it completed with an acceptable code.
      procedure Command_Step (Kind : TRB_Type; DCI : Natural; Next : Recovery_Step) is
      begin
         if not recovery.Issued then
            if Command_Free then
               Issue_Command (Endpoint_Command (Kind, DCI), Storage_Owner);
               recovery.Issued := True;
            end if;
         elsif Command_Done_For (Storage_Owner) then
            Code := command.Code;
            Release_Command;
            recovery.Issued := False;
            --  Reset Endpoint on an endpoint that is not halted, and Stop
            --  Endpoint on one that is not running, complete with Context
            --  State Error (4.6.8, 4.6.9): the endpoint is stopped either way.
            if Code = CC_SUCCESS or else
              (Kind /= TRB_SET_TR_DEQUEUE and then Code = CC_CONTEXT_STATE_ERROR)
            then
               recovery.Step := Next;
            else
               Log ("slot " & D (Natural (Slot)) & " storage recovery step " &
                    Recovery_Step'Image (recovery.Step) & " cc=" & Code_Name (Code), True);
               Finish_Recovery (False);
            end if;
         end if;
      end Command_Step;

      procedure Control_Step
        (Request_Type, Request : Unsigned_8; Value, Index : Unsigned_16; Next : Recovery_Step) is
      begin
         if not recovery.Issued then
            if ep0State (Slot).Failed then
               Finish_Recovery (False);
            elsif not ep0State (Slot).Busy then
               Start_Control (recovery.Control, Slot, Request_Type, Request, Value, Index, 0, 0);
               recovery.Issued := True;
            end if;
         else
            Poll_Control (recovery.Control);
            if not recovery.Control.Active then
               recovery.Issued := False;
               if recovery.Control.Result = Control_OK then
                  recovery.Step := Next;
               else
                  Log ("slot " & D (Natural (Slot)) & " storage recovery step " &
                       Recovery_Step'Image (recovery.Step) & " cc=" &
                       Code_Name (recovery.Control.Code), True);
                  Finish_Recovery (False);
               end if;
            end if;
         end if;
      end Control_Step;
   begin
      if Slot = 0 or else not units (Slot).Present then
         --  The device went away meanwhile.
         recovery.Step := Recovery_Idle;
         return;
      end if;
      case recovery.Step is
         when Recovery_Idle => null;
         when Reset_In    => Command_Step (TRB_RESET_ENDPOINT, units (Slot).In_DCI, Stop_In);
         when Stop_In     => Command_Step (TRB_STOP_ENDPOINT, units (Slot).In_DCI, Dequeue_In);
         when Dequeue_In  => Command_Step (TRB_SET_TR_DEQUEUE, units (Slot).In_DCI, Reset_Out);
         when Reset_Out   => Command_Step (TRB_RESET_ENDPOINT, units (Slot).Out_DCI, Stop_Out);
         when Stop_Out    => Command_Step (TRB_STOP_ENDPOINT, units (Slot).Out_DCI, Dequeue_Out);
         when Dequeue_Out => Command_Step (TRB_SET_TR_DEQUEUE, units (Slot).Out_DCI, Mass_Reset);
         when Mass_Reset  =>
            Control_Step (TYPE_CLASS_INTERFACE_OUT, USB_Bulk_Only.Mass_Storage_Reset, 0,
                          Unsigned_16 (units (Slot).Interface_Number), Clear_In);
         when Clear_In    =>
            Control_Step (TYPE_ENDPOINT_OUT, REQUEST_CLEAR_FEATURE, FEATURE_ENDPOINT_HALT,
                          Unsigned_16 (units (Slot).In_Address), Clear_Out);
         when Clear_Out   =>
            Control_Step (TYPE_ENDPOINT_OUT, REQUEST_CLEAR_FEATURE, FEATURE_ENDPOINT_HALT,
                          Unsigned_16 (units (Slot).Out_Address), Recovery_Succeeded);
         when Recovery_Succeeded =>
            Finish_Recovery (True);
      end case;
   end Run_Recovery_Step;

   function Inquiry_Text (Item : SCSI.Inquiry_Data) return String is
     (Item.Vendor & " " & Item.Product & " " & Item.Revision);

   --  Starts probing Slot's LUN.
   procedure Start_Probe (Slot : Device_Index; LUN : USB_Bulk_Only.Logical_Unit) is
   begin
      probe := (Active => True, Running => False, Slot => Slot, LUN => LUN,
                P => USB_Disk_Probe.Start, Wait_Until => 0, Started_At => Now_Ms);
      units (Slot).Needs_Probe := False;
   end Start_Probe;

   --  The probe of probe.Slot ended (its LUN's verdict).
   procedure Finish_Probe is
      use type USB_Disk_Probe.Step;
      Slot : constant Slot_Or_None := probe.Slot;
      P : USB_Disk_Probe.Probe renames probe.P;
   begin
      probe.Active := False;
      if Slot = 0 or else not units (Slot).Present then
         return;
      end if;
      if P.Current /= USB_Disk_Probe.Ready then
         Log ("slot " & D (Natural (Slot)) & " storage lun=" & D (Natural (probe.LUN)) &
              " not a disk: " & USB_Disk_Probe.Step'Image (P.Current) & " sense=" &
              SCSI_Disks.Sense_Meaning'Image (P.Sense),
              P.Current in USB_Disk_Probe.Failed);
         if probe.LUN < units (Slot).Last_LUN then
            Start_Probe (Slot, probe.LUN + 1);
         end if;
         return;
      end if;
      Log ("slot " & D (Natural (Slot)) & " disk ready lun=" & D (Natural (probe.LUN)) &
           " blocks=" & D (P.Geometry.Blocks) & " block=" &
           D (Unsigned_64 (SCSI_Disks.Bytes_Of (P.Geometry.Size))) &
           " wp=" & (if P.Write_Protected then "1" else "0") &
           (if P.Mode_Unknown then " (no mode sense)" else "") &
           " removable=" & (if P.Removable then "1" else "0") &
           " id=""" & Inquiry_Text (P.Identity) & """");
      if disks (Slot).Status.Presence /= No_Disk then
         --  One disk per USB device (its first ready LUN).
         Log ("slot " & D (Natural (Slot)) & " lun=" & D (Natural (probe.LUN)) &
              " not served: the device's disk is another LUN");
         return;
      elsif lastUnit = Badge_Units.Maximum_Unit then
         Log ("slot " & D (Natural (Slot)) & " disk not served: CAPACITY units: every one of" &
              " the driver's units was given (" & D (Unsigned_64 (Badge_Units.Maximum_Unit)) & ")", True);
         return;
      elsif Report_State.Has_Disk (diskReports, Slot) or else not Report_State.Valid (diskReports) then
         return;   --  not reached: a slot's disk is cleared before reuse
      end if;
      lastUnit := lastUnit + 1;
      disks (Slot) := (Unit => lastUnit, LUN => probe.LUN, No_Cache_Command => False,
                       Status => (Presence => Disk_Ready, Geometry => P.Geometry,
                                  Write_Protected => P.Write_Protected, Removable => P.Removable,
                                  Identity => P.Identity));
      Report_State.Appear (diskReports, Slot, lastUnit, P.Write_Protected);
      --  The headless usb-disk tests' marker.
      Trace ("usb disk ready slot=" & D (Natural (Slot)) & " unit=" & D (Unsigned_64 (lastUnit)));
   end Finish_Probe;

   --  The disk owner's finished transaction, for the probe.
   procedure Take_Probe_Result is
      Kind : USB_Bulk_Only.Status_Kind := USB_Bulk_Only.Invalid;
      Moved : Natural := 0;
      Faulted : constant Boolean := bulkPhase = Bulk_Faulted;
      Was : constant USB_Disk_Probe.Step := probe.P.Current;
      use type USB_Disk_Probe.Step;
   begin
      probe.Running := False;
      if not Faulted then
         Kind := diskReport.Kind;
         Moved := Natural (Unsigned_32'Min (diskReport.Moved, USB_Disk_Probe.Largest_Probe_Bytes));
      end if;
      declare
         Data : constant SCSI.Bytes (1 .. Moved) := SCSI.Bytes (bulkData (1 .. Moved));
      begin
         bulkPhase := Bulk_Idle;
         USB_Disk_Probe.Advance (probe.P, Kind, Data);
      end;
      if Faulted and then probe.Slot /= 0 and then units (probe.Slot).Present then
         Start_Recovery (probe.Slot);
      end if;
      if probe.P.Current = USB_Disk_Probe.Test_Ready and then Was = USB_Disk_Probe.Read_Sense then
         probe.Wait_Until := PM.Plus (Now_Ms, USB_Disk_Probe.Ready_Retry_Ms);
      end if;
      if probe.P.Current in USB_Disk_Probe.Finished then
         Finish_Probe;
      end if;
   end Take_Probe_Result;

   --  The disk owner's finished transaction, for the served disk.
   procedure Take_Command_Result is
      Faulted : constant Boolean := bulkPhase = Bulk_Faulted;
      Report : constant USB_Bulk_Only.Status_Report := diskReport;
      use type USB_Bulk_Only.Status_Kind;
      use type SCSI.Operation_Code;
      use type SCSI_Disks.Sense_Meaning;
   begin
      bulkPhase := Bulk_Idle;
      case cmd.State is
         when Cmd_Running =>
            if Faulted then
               cmd.Result := (Outcome => Disk_Failed, Moved => 0, Sense => SCSI_Disks.Medium_Failure);
               if cmd.Slot /= 0 and then units (cmd.Slot).Present then
                  cmd.State := Cmd_Recovering;
                  Start_Recovery (cmd.Slot);
               else
                  cmd.State := Cmd_Finished;
               end if;
            elsif Report.Kind = USB_Bulk_Only.Check_Condition then
               --  Why: REQUEST SENSE (the unit keeps it for the next command).
               cmd.State := Cmd_Sensing;
               Begin_Disk_Bulk (cmd.Slot, SCSI.Request_Sense (SCSI.Fixed_Sense_Bytes), disks (cmd.Slot).LUN,
                                Disk_Command_Timeout_Ms);
            elsif USB_Bulk_Only.Complete (Report, cmd.Block.Expected) then
               cmd.Result := (Outcome => Disk_Passed, Moved => Report.Moved, Sense => SCSI_Disks.No_Error);
               cmd.State := Cmd_Finished;
            else
               --  Passed, but not all of it: a short transfer is a failure.
               cmd.Result := (Outcome => Disk_Failed, Moved => 0, Sense => SCSI_Disks.Medium_Failure);
               cmd.State := Cmd_Finished;
            end if;
         when Cmd_Sensing =>
            declare
               Sense : SCSI.Sense_Data;
               Valid : Boolean := False;
               Meaning : SCSI_Disks.Sense_Meaning := SCSI_Disks.Medium_Failure;
            begin
               if not Faulted and then Report.Kind = USB_Bulk_Only.Good then
                  SCSI.Decode_Sense
                    (SCSI.Bytes (bulkData (1 .. Natural (Unsigned_32'Min (Report.Moved, SCSI.Fixed_Sense_Bytes)))),
                     Sense, Valid);
                  if Valid then
                     Meaning := SCSI_Disks.Meaning (Sense);
                  end if;
               end if;
               cmd.Result := (Outcome => Disk_Failed, Moved => 0, Sense => Meaning);
               cmd.State := Cmd_Finished;
               case Meaning is
                  when SCSI_Disks.Write_Protected =>
                     if not disks (cmd.Slot).Status.Write_Protected then
                        disks (cmd.Slot).Status.Write_Protected := True;
                        Log ("slot " & D (Natural (cmd.Slot)) & " disk write protected (DATA PROTECT)");
                     end if;
                  when SCSI_Disks.Medium_Absent | SCSI_Disks.Medium_Changed =>
                     Disk_Lost (cmd.Slot, SCSI_Disks.Sense_Meaning'Image (Meaning));
                  when SCSI_Disks.Command_Refused =>
                     if cmd.Block.Operation = SCSI.Synchronize_Cache_10 then
                        --  SBC-3: a unit without a volatile cache need not
                        --  implement SYNCHRONIZE CACHE; its completed
                        --  writes are on the medium already.
                        disks (cmd.Slot).No_Cache_Command := True;
                        cmd.Result := (Outcome => Disk_Passed, Moved => 0, Sense => Meaning);
                        Log ("slot " & D (Natural (cmd.Slot)) &
                             " disk refuses SYNCHRONIZE CACHE: no cache to commit");
                     end if;
                  when others => null;
               end case;
               if Faulted and then cmd.Slot /= 0 and then units (cmd.Slot).Present then
                  cmd.State := Cmd_Recovering;
                  Start_Recovery (cmd.Slot);
               end if;
            end;
         when others =>
            --  Abandoned (Cancel_Disk_Command): nothing waits for it.
            if Faulted and then cmd.Slot /= 0 and then units (cmd.Slot).Present then
               Start_Recovery (cmd.Slot);
            end if;
      end case;
   end Take_Command_Result;

   --  Everything storage does without blocking; the boot path and Service
   --  call it.
   procedure Run_Storage (Progressed : out Boolean) is
      Pumped : Boolean;
   begin
      Pump_Bulk (Pumped);
      Progressed := Pumped;
      if Recovering then
         Run_Recovery_Step;
         if not Recovering then
            Progressed := True;
            if cmd.State = Cmd_Recovering then
               cmd.State := Cmd_Finished;
            end if;
         end if;
         return;
      end if;
      if bulkOwner = Disk_Owner and then bulkPhase in Bulk_Finished | Bulk_Faulted then
         if probe.Active and then probe.Running then
            Take_Probe_Result;
         else
            Take_Command_Result;
         end if;
         Progressed := True;
         if Recovering then
            return;
         end if;
      end if;
      if probe.Active and then not probe.Running
        and then PM.Since (Now_Ms, probe.Started_At) >= Probe_Deadline_Ms
      then
         Log ("slot " & D (Natural (probe.Slot)) & " storage probe gave up after ms=" &
              D (Probe_Deadline_Ms), True);
         probe.Active := False;
      end if;
      if not Bulk_Free then
         return;
      end if;
      if not probe.Active then
         for S in 1 .. enabledSlots loop
            if units (S).Present and then units (S).Needs_Probe then
               Start_Probe (S, 0);
               exit;
            end if;
         end loop;
      end if;
      if probe.Active and then not probe.Running and then Now_Ms >= probe.Wait_Until then
         if units (probe.Slot).Broken then
            Start_Recovery (probe.Slot);
         else
            probe.Running := True;
            Begin_Disk_Bulk (probe.Slot, USB_Disk_Probe.Command (probe.P), probe.LUN,
                             Disk_Probe_Timeout_Ms);
         end if;
         Progressed := True;
      elsif cmd.State = Cmd_Queued then
         if cmd.Slot = 0 or else disks (cmd.Slot).Status.Presence /= Disk_Ready then
            cmd.Result := (Outcome => Disk_Unavailable, Moved => 0, Sense => SCSI_Disks.No_Error);
            cmd.State := Cmd_Finished;
         elsif units (cmd.Slot).Broken then
            Start_Recovery (cmd.Slot);
         else
            cmd.State := Cmd_Running;
            Begin_Disk_Bulk (cmd.Slot, cmd.Block, disks (cmd.Slot).LUN, Disk_Command_Timeout_Ms);
         end if;
         Progressed := True;
      end if;
   end Run_Storage;

   function Disk (Unit : Badge_Units.Unit) return Disk_Status is
      Slot : constant Slot_Or_None := Slot_Of (Unit);
   begin
      if Slot = 0 then
         return (others => <>);
      end if;
      return disks (Slot).Status;
   end Disk;

   procedure Next_Report (Due : out Boolean; Report : out CuBit.Disk_Presence.Report) is
   begin
      Due := False;
      Report := (others => <>);
      reportSlot := 0;
      if not Report_State.Valid (diskReports) then
         return;
      end if;
      for S in Device_Index loop
         Report_State.Next (diskReports, S, Due, Report);
         if Due then
            reportSlot := S;
            return;
         end if;
      end loop;
   end Next_Report;

   procedure Report_Sent is
   begin
      if reportSlot /= 0 and then Report_State.Valid (diskReports) then
         Report_State.Sent (diskReports, reportSlot);
      end if;
      reportSlot := 0;
   end Report_Sent;
   function Disk_Buffer return System.Address is
     (To_Address (Integer_Address (DMA_VIRT_BASE + BULK_DATA_OFFSET)));
   function Storage_Busy return Boolean is
     (probe.Active or else Recovering
      or else (for some S in 1 .. enabledSlots => units (S).Present and then units (S).Needs_Probe));
   function Optical_Selected return Boolean is (opticalSelected);

   procedure Start_Disk_Command (Unit : Badge_Units.Unit; Block : SCSI.Command_Block) is
      use type SCSI.Operation_Code;
      Slot : constant Slot_Or_None := Slot_Of (Unit);
   begin
      if Slot /= 0 and then disks (Slot).No_Cache_Command
        and then Block.Operation = SCSI.Synchronize_Cache_10
        and then disks (Slot).Status.Presence = Disk_Ready
      then
         cmd := (State => Cmd_Finished, Slot => Slot, Block => Block,
                 Result => (Outcome => Disk_Passed, Moved => 0, Sense => SCSI_Disks.No_Error));
         return;
      end if;
      --  A gone unit's command finishes Disk_Unavailable in Run_Storage.
      cmd := (State => Cmd_Queued, Slot => Slot, Block => Block, Result => <>);
   end Start_Disk_Command;

   function Disk_Command_Done return Boolean is (cmd.State = Cmd_Finished);

   function Disk_Command_Result return Disk_Result is
      Result : constant Disk_Result := cmd.Result;
   begin
      cmd.State := Cmd_Free;
      return Result;
   end Disk_Command_Result;

   procedure Cancel_Disk_Command is
   begin
      if cmd.State /= Cmd_Free then
         if cmd.Slot /= 0 then
            Disk_Lost (cmd.Slot, "a command outlived its deadline");
         end if;
         cmd.State := Cmd_Free;
      end if;
   end Cancel_Disk_Command;

   function Storage_Deadline return Unsigned_64 is
     (if Bulk_Active then bulkDeadline
      elsif Recovering or else cmd.State = Cmd_Queued then PM.Plus (Now_Ms, 1)
      elsif probe.Active then Unsigned_64'Max (probe.Wait_Until, Now_Ms)
      else Unsigned_64'Last);

   ---------------------------------------------------------------------------
   --  USB CCID Smart Card / Hardware Security Key (Slice C, Class 0x0B)
   ---------------------------------------------------------------------------
   CCID_Timeout_Ms : constant Unsigned_64 := 5_000;
   type CCID_Phase is
     (CCID_Idle, CCID_Running_Out, CCID_Running_In,
      CCID_Recover_Stop, CCID_Recover_Dequeue, CCID_Finished, CCID_Faulted);
   ccidSlot            : Slot_Or_None := 0;
   ccidInDCI           : Natural := 0;
   ccidOutDCI          : Natural := 0;
   ccidPacketBytes     : Natural := 0;
   ccidBulkIn          : R.Producer := R.Fresh_Producer;
   ccidBulkOut         : R.Producer := R.Fresh_Producer;
   ccidGeneration      : Unsigned_64 := 0;
   ccidPhase           : CCID_Phase := CCID_Idle;
   ccidExpectedPointer : Unsigned_64 := 0;
   ccidExpectedLength  : Unsigned_32 := 0;
   ccidActual          : Natural := 0;
   ccidDeadline        : Unsigned_64 := Unsigned_64'Last;
   ccidRecoverIsIn     : Boolean := False;
   ccidRecoverDCI      : Natural := 0;
   ccidRecoverIssued   : Boolean := False;

   function Has_CCID return Boolean is (ccidSlot /= 0);
   function CCID_Generation return Unsigned_64 is (ccidGeneration);
   function CCID_Slot return Natural is (Natural (ccidSlot));
   function CCID_Packet_Bytes return Natural is (ccidPacketBytes);
   function CCID_Busy return Boolean is (ccidPhase /= CCID_Idle);
   function CCID_Buffer return System.Address is
     (if ccidSlot = 0 then System.Null_Address
      else To_Address
        (Integer_Address (DMA_VIRT_BASE + Device_Offset (ccidSlot, HID_REPORT_OFFSET))));

   function CCID_Deadline return Unsigned_64 is
     (if ccidPhase in CCID_Running_Out | CCID_Running_In | CCID_Recover_Stop | CCID_Recover_Dequeue
      then ccidDeadline
      else Unsigned_64'Last);

   procedure Queue_CCID (Input : Boolean; Length : Unsigned_32) is
      Ring : constant Unsigned_64 :=
        Device_Offset
          (ccidSlot, (if Input then BULK_IN_RING_OFFSET else BULK_OUT_RING_OFFSET));
      Buf_Offset : constant Unsigned_64 := Device_Offset (ccidSlot, HID_REPORT_OFFSET);
      Item : constant TRB :=
        (ParameterLo => Low (Phys (Buf_Offset)),
         ParameterHi => High (Phys (Buf_Offset)),
         Status      => Length,
         Control     => Type_Field (TRB_NORMAL) or TRB_IOC
                        or (if Input then TRB_ISP else 0));
   begin
      ccidExpectedLength := Length;
      ccidActual := 0;
      ccidDeadline := PM.Plus (Now_Ms, CCID_Timeout_Ms);
      if Input then
         Enqueue (Ring, ccidBulkIn, Item, ccidExpectedPointer);
         ccidPhase := CCID_Running_In;
         Ring_Doorbell (ccidSlot, Unsigned_32 (ccidInDCI));
      else
         Enqueue (Ring, ccidBulkOut, Item, ccidExpectedPointer);
         ccidPhase := CCID_Running_Out;
         Ring_Doorbell (ccidSlot, Unsigned_32 (ccidOutDCI));
      end if;
   end Queue_CCID;

   procedure Start_CCID_Bulk_Out (Length : Natural; Accepted : out Boolean) is
   begin
      Accepted := False;
      if ccidSlot = 0 or else ccidPhase /= CCID_Idle
        or else Length not in 1 .. CCID_Buffer_Bytes
      then
         return;
      end if;
      Queue_CCID (Input => False, Length => Unsigned_32 (Length));
      Accepted := True;
   end Start_CCID_Bulk_Out;

   procedure Start_CCID_Bulk_In (Max_Length : Natural; Accepted : out Boolean) is
   begin
      Accepted := False;
      if ccidSlot = 0 or else ccidPhase /= CCID_Idle
        or else Max_Length not in 1 .. CCID_Buffer_Bytes
      then
         return;
      end if;
      Queue_CCID (Input => True, Length => Unsigned_32 (Max_Length));
      Accepted := True;
   end Start_CCID_Bulk_In;

   procedure Pump_CCID (Progressed : out Boolean) is
      Item : TRB;
      Found : Boolean;
      Pointer : Unsigned_64;
      Residual : Unsigned_32;
      Code : Completion_Code;
   begin
      Progressed := False;
      if ccidPhase in CCID_Recover_Stop | CCID_Recover_Dequeue then
         if ccidSlot = 0 then
            if command.Busy and then command.Owner = CCID_Owner then
               command.Owner := Orphan_Owner;
            end if;
            ccidRecoverIssued := False;
            ccidPhase := CCID_Faulted;
            Progressed := True;
            return;
         end if;
         if not ccidRecoverIssued then
            if Command_Free then
               if ccidPhase = CCID_Recover_Stop then
                  Issue_Command
                    (Command_TRB (TRB_STOP_ENDPOINT, ccidSlot,
                                  Extra => Endpoint_Field (Unsigned_32 (ccidRecoverDCI))),
                     CCID_Owner);
               else
                  Issue_Command
                    (Command_TRB
                       (TRB_SET_TR_DEQUEUE, ccidSlot,
                        R.Restart_Pointer
                          (Phys (Device_Offset
                             (ccidSlot,
                              (if ccidRecoverIsIn then BULK_IN_RING_OFFSET else BULK_OUT_RING_OFFSET))),
                           (if ccidRecoverIsIn then ccidBulkIn else ccidBulkOut)),
                        Endpoint_Field (Unsigned_32 (ccidRecoverDCI))),
                     CCID_Owner);
               end if;
               ccidRecoverIssued := True;
               Progressed := True;
            elsif Now_Ms >= ccidDeadline then
               ccidPhase := CCID_Faulted;
               Progressed := True;
            end if;
         elsif Command_Done_For (CCID_Owner) then
            Code := command.Code;
            Release_Command;
            ccidRecoverIssued := False;
            Progressed := True;
            if ccidPhase = CCID_Recover_Stop
              and then (Code = CC_SUCCESS or else Code = CC_CONTEXT_STATE_ERROR)
            then
               ccidPhase := CCID_Recover_Dequeue;
               ccidDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
            else
               ccidPhase := CCID_Faulted;
            end if;
         elsif Now_Ms >= ccidDeadline then
            if command.Busy and then command.Owner = CCID_Owner then
               command.Owner := Orphan_Owner;
            end if;
            ccidRecoverIssued := False;
            ccidPhase := CCID_Faulted;
            Progressed := True;
         end if;
         return;
      end if;

      if ccidPhase not in CCID_Running_Out | CCID_Running_In then
         return;
      end if;
      if ccidSlot = 0 then
         ccidPhase := CCID_Faulted;
         Progressed := True;
         return;
      end if;
      XHCI_Completions.Take
        (mailboxStore.all, ccidSlot,
         (if ccidPhase = CCID_Running_Out then ccidOutDCI else ccidInDCI),
         Item, Found);
      if not Found then
         if Now_Ms >= ccidDeadline then
            Log ("slot " & D (Natural (ccidSlot)) & " ccid transfer timeout (stopping endpoint)", True);
            ccidRecoverIsIn := (ccidPhase = CCID_Running_In);
            ccidRecoverDCI := (if ccidRecoverIsIn then ccidInDCI else ccidOutDCI);
            ccidRecoverIssued := False;
            ccidDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
            ccidPhase := CCID_Recover_Stop;
            Progressed := True;
         end if;
         return;
      end if;
      Progressed := True;
      Pointer := Unsigned_64 (Item.ParameterLo) or Shift_Left (Unsigned_64 (Item.ParameterHi), 32);
      Residual := Residual_Of (Item.Status);
      Code := Code_Of (Item.Status);
      if Pointer /= ccidExpectedPointer or else (Item.Control and TRB_EVENT_DATA) /= 0
        or else Residual > ccidExpectedLength
        or else (Code /= CC_SUCCESS and then Code /= CC_SHORT_PACKET)
      then
         Log ("slot " & D (Natural (ccidSlot)) & " ccid transfer fault cc=" & Code_Name (Code), True);
         ccidPhase := CCID_Faulted;
         return;
      end if;
      ccidActual := Natural (ccidExpectedLength - Residual);
      ccidPhase := CCID_Finished;
   end Pump_CCID;

   procedure Poll_CCID
     (Done : out Boolean; OK : out Boolean; Actual : out Natural;
      Progressed : out Boolean)
   is
   begin
      Pump_CCID (Progressed);
      Done := ccidPhase in CCID_Finished | CCID_Faulted;
      OK := ccidPhase = CCID_Finished;
      Actual := (if OK then ccidActual else 0);
   end Poll_CCID;

   procedure Release_CCID is
   begin
      if ccidPhase in CCID_Finished | CCID_Faulted then
         ccidPhase := CCID_Idle;
      end if;
   end Release_CCID;

   ---------------------------------------------------------------------------
   --  USB FIDO2 / CTAPHID Security Key (HID Class 0x03, Usage Page 0xF1D0)
   --  Shares HID_RING_OFFSET's 4 KiB page on the security-key slot:
   --    +0    .. +1023 : Interrupt IN ring  (64 TRBs * 16 B)
   --    +1024 .. +2047 : Interrupt OUT ring (64 TRBs * 16 B)
   --    +2048 .. +2111 : 64-byte CTAPHID report DMA buffer
   ---------------------------------------------------------------------------
   FIDO_IN_RING_OFFSET  : constant Unsigned_64 := HID_RING_OFFSET;
   FIDO_OUT_RING_OFFSET : constant Unsigned_64 := HID_RING_OFFSET + 1024;
   FIDO_DATA_OFFSET     : constant Unsigned_64 := HID_RING_OFFSET + 2048;
   FIDO_Timeout_Ms      : constant Unsigned_64 := 5_000;

   type FIDO_Phase is
     (FIDO_Idle, FIDO_Running_Out, FIDO_Running_In,
      FIDO_Recover_Stop, FIDO_Recover_Dequeue, FIDO_Finished, FIDO_Faulted);
   fidoSlot            : Slot_Or_None := 0;
   fidoInDCI           : Natural := 0;
   fidoOutDCI          : Natural := 0;
   fidoPacketBytes     : Natural := 0;
   fidoIntrIn          : R.Producer := R.Fresh_Producer;
   fidoIntrOut         : R.Producer := R.Fresh_Producer;
   fidoGeneration      : Unsigned_64 := 0;
   fidoPhase           : FIDO_Phase := FIDO_Idle;
   fidoExpectedPointer : Unsigned_64 := 0;
   fidoExpectedLength  : Unsigned_32 := 0;
   fidoActual          : Natural := 0;
   fidoDeadline        : Unsigned_64 := Unsigned_64'Last;
   fidoRecoverIsIn     : Boolean := False;
   fidoRecoverDCI      : Natural := 0;
   fidoRecoverIssued   : Boolean := False;

   function Has_FIDO return Boolean is (fidoSlot /= 0);
   function FIDO_Generation return Unsigned_64 is (fidoGeneration);
   function FIDO_Slot return Natural is (Natural (fidoSlot));
   function FIDO_Packet_Bytes return Natural is (fidoPacketBytes);
   function FIDO_Busy return Boolean is (fidoPhase /= FIDO_Idle);
   function FIDO_Buffer return System.Address is
     (if fidoSlot = 0 then System.Null_Address
      else To_Address
        (Integer_Address (DMA_VIRT_BASE + Device_Offset (fidoSlot, FIDO_DATA_OFFSET))));

   function FIDO_Deadline return Unsigned_64 is
     (if fidoPhase in FIDO_Running_Out | FIDO_Running_In | FIDO_Recover_Stop | FIDO_Recover_Dequeue
      then fidoDeadline
      else Unsigned_64'Last);

   procedure Queue_FIDO (Input : Boolean; Length : Unsigned_32) is
      Ring : constant Unsigned_64 :=
        Device_Offset
          (fidoSlot, (if Input then FIDO_IN_RING_OFFSET else FIDO_OUT_RING_OFFSET));
      Buf_Offset : constant Unsigned_64 := Device_Offset (fidoSlot, FIDO_DATA_OFFSET);
      Item : constant TRB :=
        (ParameterLo => Low (Phys (Buf_Offset)),
         ParameterHi => High (Phys (Buf_Offset)),
         Status      => Length,
         Control     => Type_Field (TRB_NORMAL) or TRB_IOC
                        or (if Input then TRB_ISP else 0));
   begin
      fidoExpectedLength := Length;
      fidoActual := 0;
      fidoDeadline := PM.Plus (Now_Ms, FIDO_Timeout_Ms);
      if Input then
         Enqueue (Ring, fidoIntrIn, Item, fidoExpectedPointer);
         fidoPhase := FIDO_Running_In;
         Ring_Doorbell (fidoSlot, Unsigned_32 (fidoInDCI));
      else
         Enqueue (Ring, fidoIntrOut, Item, fidoExpectedPointer);
         fidoPhase := FIDO_Running_Out;
         Ring_Doorbell (fidoSlot, Unsigned_32 (fidoOutDCI));
      end if;
   end Queue_FIDO;

   procedure Start_FIDO_Out (Length : Natural; Accepted : out Boolean) is
   begin
      Accepted := False;
      if fidoSlot = 0 or else fidoPhase /= FIDO_Idle
        or else Length not in 1 .. FIDO_Buffer_Bytes
      then
         return;
      end if;
      Queue_FIDO (Input => False, Length => Unsigned_32 (Length));
      Accepted := True;
   end Start_FIDO_Out;

   procedure Start_FIDO_In (Max_Length : Natural; Accepted : out Boolean) is
   begin
      Accepted := False;
      if fidoSlot = 0 or else fidoPhase /= FIDO_Idle
        or else Max_Length not in 1 .. FIDO_Buffer_Bytes
      then
         return;
      end if;
      Queue_FIDO (Input => True, Length => Unsigned_32 (Max_Length));
      Accepted := True;
   end Start_FIDO_In;

   procedure Pump_FIDO (Progressed : out Boolean) is
      Item : TRB;
      Found : Boolean;
      Pointer : Unsigned_64;
      Residual : Unsigned_32;
      Code : Completion_Code;
   begin
      Progressed := False;
      if fidoPhase in FIDO_Recover_Stop | FIDO_Recover_Dequeue then
         if fidoSlot = 0 then
            if command.Busy and then command.Owner = FIDO_Owner then
               command.Owner := Orphan_Owner;
            end if;
            fidoRecoverIssued := False;
            fidoPhase := FIDO_Faulted;
            Progressed := True;
            return;
         end if;
         if not fidoRecoverIssued then
            if Command_Free then
               if fidoPhase = FIDO_Recover_Stop then
                  Issue_Command
                    (Command_TRB (TRB_STOP_ENDPOINT, fidoSlot,
                                  Extra => Endpoint_Field (Unsigned_32 (fidoRecoverDCI))),
                     FIDO_Owner);
               else
                  Issue_Command
                    (Command_TRB
                       (TRB_SET_TR_DEQUEUE, fidoSlot,
                        R.Restart_Pointer
                          (Phys (Device_Offset
                             (fidoSlot,
                              (if fidoRecoverIsIn then FIDO_IN_RING_OFFSET else FIDO_OUT_RING_OFFSET))),
                           (if fidoRecoverIsIn then fidoIntrIn else fidoIntrOut)),
                        Endpoint_Field (Unsigned_32 (fidoRecoverDCI))),
                     FIDO_Owner);
               end if;
               fidoRecoverIssued := True;
               Progressed := True;
            elsif Now_Ms >= fidoDeadline then
               fidoPhase := FIDO_Faulted;
               Progressed := True;
            end if;
         elsif Command_Done_For (FIDO_Owner) then
            Code := command.Code;
            Release_Command;
            fidoRecoverIssued := False;
            Progressed := True;
            if fidoPhase = FIDO_Recover_Stop
              and then (Code = CC_SUCCESS or else Code = CC_CONTEXT_STATE_ERROR)
            then
               fidoPhase := FIDO_Recover_Dequeue;
               fidoDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
            else
               fidoPhase := FIDO_Faulted;
            end if;
         elsif Now_Ms >= fidoDeadline then
            if command.Busy and then command.Owner = FIDO_Owner then
               command.Owner := Orphan_Owner;
            end if;
            fidoRecoverIssued := False;
            fidoPhase := FIDO_Faulted;
            Progressed := True;
         end if;
         return;
      end if;

      if fidoPhase not in FIDO_Running_Out | FIDO_Running_In then
         return;
      end if;
      if fidoSlot = 0 then
         fidoPhase := FIDO_Faulted;
         Progressed := True;
         return;
      end if;
      XHCI_Completions.Take
        (mailboxStore.all, fidoSlot,
         (if fidoPhase = FIDO_Running_Out then fidoOutDCI else fidoInDCI),
         Item, Found);
      if not Found then
         if Now_Ms >= fidoDeadline then
            Log ("slot " & D (Natural (fidoSlot)) & " fido transfer timeout (stopping endpoint)", True);
            fidoRecoverIsIn := (fidoPhase = FIDO_Running_In);
            fidoRecoverDCI := (if fidoRecoverIsIn then fidoInDCI else fidoOutDCI);
            fidoRecoverIssued := False;
            fidoDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
            fidoPhase := FIDO_Recover_Stop;
            Progressed := True;
         end if;
         return;
      end if;
      Progressed := True;
      Pointer := Unsigned_64 (Item.ParameterLo) or Shift_Left (Unsigned_64 (Item.ParameterHi), 32);
      Residual := Residual_Of (Item.Status);
      Code := Code_Of (Item.Status);
      if Pointer /= fidoExpectedPointer or else (Item.Control and TRB_EVENT_DATA) /= 0
        or else Residual > fidoExpectedLength
        or else (Code /= CC_SUCCESS and then Code /= CC_SHORT_PACKET)
      then
         Log ("slot " & D (Natural (fidoSlot)) & " fido transfer fault cc=" & Code_Name (Code), True);
         fidoPhase := FIDO_Faulted;
         return;
      end if;
      fidoActual := Natural (fidoExpectedLength - Residual);
      fidoPhase := FIDO_Finished;
   end Pump_FIDO;

   procedure Poll_FIDO
     (Done : out Boolean; OK : out Boolean; Actual : out Natural;
      Progressed : out Boolean)
   is
   begin
      Pump_FIDO (Progressed);
      Done := fidoPhase in FIDO_Finished | FIDO_Faulted;
      OK := fidoPhase = FIDO_Finished;
      Actual := (if OK then fidoActual else 0);
   end Poll_FIDO;

   procedure Release_FIDO is
   begin
      if fidoPhase in FIDO_Finished | FIDO_Faulted then
         fidoPhase := FIDO_Idle;
      end if;
   end Release_FIDO;

   ---------------------------------------------------------------------------
   --  USB HID Power Device Raw Transport (HID Class 0x03, Usage Page 0x84/0x85)
   --  Uses the HID Power slot's existing HID_RING_OFFSET (Interrupt IN ring),
   --  HID_REPORT_OFFSET (Interrupt IN DMA buffer), and DESCRIPTOR_OFFSET
   --  (EP0 control DMA buffer for GET_DESCRIPTOR(HID_REPORT) and GET_REPORT).
   ---------------------------------------------------------------------------
   HID_POWER_QUEUE_CAP : constant := 16;
   type HID_Power_Packet_Bytes is array (0 .. 63) of Unsigned_8;
   type HID_Power_Packet is record
      Length : Natural range 0 .. 64 := 0;
      Data   : HID_Power_Packet_Bytes := [others => 0];
   end record;
   type HID_Power_Queue_Array is array (0 .. HID_POWER_QUEUE_CAP - 1) of HID_Power_Packet;

   type HID_Power_Ctrl_Phase is
     (HP_Idle, HP_Running, HP_Recover_Reset, HP_Recover_Dequeue, HP_Finished, HP_Faulted);

   hidPowerSlot            : Slot_Or_None := 0;
   hidPowerGeneration      : Unsigned_64 := 0;
   hidPowerGenDirty        : Boolean := False;
   hidPowerVID             : Unsigned_16 := 0;
   hidPowerPID             : Unsigned_16 := 0;
   hidPowerIf              : Unsigned_8 := 0;
   hidPowerInDCI           : Natural range 0 .. MAX_DCI := 0;
   hidPowerPacketBytes     : Natural range 0 .. 64 := 0;
   hidPowerReportDescBytes : Natural range 0 .. 4096 := 0;
   hidPowerIntrRing        : R.Producer := R.Fresh_Producer;
   hidPowerIntrArmed       : Boolean := False;
   hidPowerQueue           : HID_Power_Queue_Array;
   hidPowerQHead           : Natural range 0 .. HID_POWER_QUEUE_CAP - 1 := 0;
   hidPowerQTail           : Natural range 0 .. HID_POWER_QUEUE_CAP - 1 := 0;
   hidPowerQCount          : Natural range 0 .. HID_POWER_QUEUE_CAP := 0;
   hidPowerQDropped        : Unsigned_64 := 0;

   hidPowerCtrlPhase       : HID_Power_Ctrl_Phase := HP_Idle;
   hidPowerCtrl            : Control_Transfer;
   hidPowerCtrlActual      : Natural := 0;
   hidPowerRecoverIssued   : Boolean := False;
   hidPowerCtrlDeadline    : Unsigned_64 := 0;

   function Has_HID_Power return Boolean is (hidPowerSlot /= 0);
   function HID_Power_Generation return Unsigned_64 is (hidPowerGeneration);
   function HID_Power_Report_Desc_Bytes return Natural is (hidPowerReportDescBytes);
   function HID_Power_Has_Intr_In return Boolean is (hidPowerSlot /= 0 and then hidPowerInDCI /= 0);
   function HID_Power_Busy return Boolean is (hidPowerCtrlPhase /= HP_Idle);

   function HID_Power_Device_Info_Word return Unsigned_64 is
     (if hidPowerSlot = 0 then 0
      else USB_HID_Raw_Protocol.Pack_Device_Info
        (hidPowerVID, hidPowerPID, hidPowerIf, Unsigned_8 (hidPowerPacketBytes)));

   function HID_Power_Ctrl_Buffer return System.Address is
     (if hidPowerSlot = 0 then System.Null_Address
      else To_Address
        (Integer_Address (DMA_VIRT_BASE + Descriptor_Buffer (hidPowerSlot))));

   function HID_Power_Deadline return Unsigned_64 is
     (if hidPowerCtrlPhase = HP_Running and then hidPowerCtrl.Active
      then hidPowerCtrl.Deadline
      elsif hidPowerCtrlPhase in HP_Recover_Reset | HP_Recover_Dequeue
      then hidPowerCtrlDeadline
      else Unsigned_64'Last);

   procedure Arm_HID_Power_Intr is
      Buf_Phys : Unsigned_64;
      Ignored  : Unsigned_64;
   begin
      if hidPowerSlot = 0 or else hidPowerInDCI = 0
        or else hidPowerPacketBytes = 0 or else hidPowerIntrArmed
      then
         return;
      end if;
      Buf_Phys := Phys (Device_Offset (hidPowerSlot, HID_REPORT_OFFSET));
      Enqueue
        (Device_Offset (hidPowerSlot, HID_RING_OFFSET),
         hidPowerIntrRing,
         (ParameterLo => Low (Buf_Phys),
          ParameterHi => High (Buf_Phys),
          Status      => Unsigned_32 (hidPowerPacketBytes),
          Control     => Type_Field (TRB_NORMAL) or TRB_IOC or TRB_ISP),
         Ignored);
      hidPowerIntrArmed := True;
      Ring_Doorbell (hidPowerSlot, Unsigned_32 (hidPowerInDCI));
   end Arm_HID_Power_Intr;

   procedure Start_HID_Power_Get_Report_Desc
     (Max_Length : Natural;
      Accepted   : out Boolean)
   is
      Req_Len : Natural;
   begin
      Accepted := False;
      if hidPowerSlot = 0 or else hidPowerCtrlPhase /= HP_Idle
        or else Max_Length not in 1 .. 4096
        or else ep0State (hidPowerSlot).Busy or else ep0State (hidPowerSlot).Failed
      then
         return;
      end if;
      Req_Len :=
        (if hidPowerReportDescBytes > 0
         then Natural'Min (hidPowerReportDescBytes, Max_Length)
         else Max_Length);
      if Req_Len = 0 then
         return;
      end if;
      Start_Control
        (hidPowerCtrl, hidPowerSlot,
         TYPE_INTERFACE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_HID_REPORT,
         Unsigned_16 (hidPowerIf), Req_Len, Descriptor_Buffer (hidPowerSlot));
      if not hidPowerCtrl.Active then
         return;
      end if;
      hidPowerCtrlActual := 0;
      hidPowerCtrlPhase := HP_Running;
      Accepted := True;
   end Start_HID_Power_Get_Report_Desc;

   procedure Start_HID_Power_Get_Report
     (Report_Type : Unsigned_8;
      Report_ID   : Unsigned_8;
      Max_Length  : Natural;
      Accepted    : out Boolean)
   is
      W_Value : constant Unsigned_16 :=
        Shift_Left (Unsigned_16 (Report_Type), 8) or Unsigned_16 (Report_ID);
   begin
      Accepted := False;
      if hidPowerSlot = 0 or else hidPowerCtrlPhase /= HP_Idle
        or else Max_Length not in 1 .. USB_HID_Raw_Protocol.Max_Report_Bytes
        or else ep0State (hidPowerSlot).Busy or else ep0State (hidPowerSlot).Failed
      then
         return;
      end if;
      Start_Control
        (hidPowerCtrl, hidPowerSlot,
         TYPE_CLASS_INTERFACE_IN, HID_GET_REPORT, W_Value,
         Unsigned_16 (hidPowerIf), Max_Length, Descriptor_Buffer (hidPowerSlot));
      if not hidPowerCtrl.Active then
         return;
      end if;
      hidPowerCtrlActual := 0;
      hidPowerCtrlPhase := HP_Running;
      Accepted := True;
   end Start_HID_Power_Get_Report;

   procedure Pump_HID_Power_Ctrl (Progressed : out Boolean) is
   begin
      Progressed := False;
      if hidPowerCtrlPhase in HP_Recover_Reset | HP_Recover_Dequeue then
         if hidPowerSlot = 0 then
            if command.Busy and then command.Owner = HID_Power_Owner then
               command.Owner := Orphan_Owner;
            end if;
            hidPowerRecoverIssued := False;
            hidPowerCtrlPhase := HP_Faulted;
            Progressed := True;
            return;
         end if;
         if not hidPowerRecoverIssued then
            if Command_Free then
               if hidPowerCtrlPhase = HP_Recover_Reset then
                  Issue_Command
                    (Command_TRB (TRB_RESET_ENDPOINT, hidPowerSlot,
                                  Extra => Endpoint_Field (EP0_DCI)),
                     HID_Power_Owner);
               else
                  Issue_Command
                    (Command_TRB (TRB_SET_TR_DEQUEUE, hidPowerSlot,
                                  R.Restart_Pointer
                                    (Phys (Device_Offset (hidPowerSlot, EP0_RING_OFFSET)),
                                     ep0State (hidPowerSlot).Ring),
                                  Endpoint_Field (EP0_DCI)),
                     HID_Power_Owner);
               end if;
               hidPowerRecoverIssued := True;
               Progressed := True;
            elsif Now_Ms >= hidPowerCtrlDeadline then
               hidPowerCtrlPhase := HP_Faulted;
               Progressed := True;
            end if;
         elsif Command_Done_For (HID_Power_Owner) then
            declare
               Code : constant Completion_Code := command.Code;
            begin
               Release_Command;
               hidPowerRecoverIssued := False;
               if hidPowerCtrlPhase = HP_Recover_Reset
                 and then (Code = CC_SUCCESS or else Code = CC_CONTEXT_STATE_ERROR)
               then
                  hidPowerCtrlPhase := HP_Recover_Dequeue;
                  hidPowerCtrlDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
               else
                  if hidPowerCtrlPhase = HP_Recover_Dequeue and then Code = CC_SUCCESS then
                     ep0State (hidPowerSlot).Failed := False;
                  end if;
                  hidPowerCtrlPhase := HP_Faulted;
               end if;
               Progressed := True;
            end;
         elsif Now_Ms >= hidPowerCtrlDeadline then
            if command.Busy and then command.Owner = HID_Power_Owner then
               command.Owner := Orphan_Owner;
            end if;
            hidPowerRecoverIssued := False;
            hidPowerCtrlPhase := HP_Faulted;
            Progressed := True;
         end if;
         return;
      end if;

      if hidPowerCtrlPhase /= HP_Running then
         return;
      end if;
      if hidPowerSlot = 0 then
         hidPowerCtrl.Active := False;
         hidPowerCtrlPhase := HP_Faulted;
         Progressed := True;
         return;
      end if;
      Poll_Control (hidPowerCtrl);
      if hidPowerCtrl.Active then
         return;
      end if;
      Progressed := True;
      if hidPowerCtrl.Result = Control_OK then
         hidPowerCtrlActual := hidPowerCtrl.Actual;
         hidPowerCtrlPhase := HP_Finished;
      elsif ep0State (hidPowerSlot).Failed then
         --  Recover EP0 after STALL/error so subsequent GET_REPORT calls succeed.
         hidPowerRecoverIssued := False;
         hidPowerCtrlDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
         hidPowerCtrlPhase := HP_Recover_Reset;
      else
         hidPowerCtrlPhase := HP_Faulted;
      end if;
   end Pump_HID_Power_Ctrl;

   procedure Poll_HID_Power_Ctrl
     (Done       : out Boolean;
      OK         : out Boolean;
      Actual     : out Natural;
      Progressed : out Boolean)
   is
   begin
      Pump_HID_Power_Ctrl (Progressed);
      Done := hidPowerCtrlPhase in HP_Finished | HP_Faulted;
      OK := hidPowerCtrlPhase = HP_Finished;
      Actual := (if OK then hidPowerCtrlActual else 0);
   end Poll_HID_Power_Ctrl;

   procedure Release_HID_Power_Ctrl is
   begin
      if hidPowerCtrlPhase in HP_Finished | HP_Faulted then
         hidPowerCtrlPhase := HP_Idle;
      end if;
   end Release_HID_Power_Ctrl;

   procedure Poll_HID_Power_Intr
     (Intr_Arrived : out Boolean;
      Gen_Changed  : out Boolean;
      Progressed   : out Boolean)
   is
      Item     : TRB;
      Found    : Boolean;
      Code     : Completion_Code;
      Residual : Unsigned_32;
      Actual   : Natural;
   begin
      Intr_Arrived := False;
      Gen_Changed := hidPowerGenDirty;
      if hidPowerGenDirty then
         hidPowerGenDirty := False;
      end if;
      Progressed := Gen_Changed;
      if hidPowerSlot = 0 or else hidPowerInDCI = 0 then
         return;
      end if;
      loop
         XHCI_Completions.Take (mailboxStore.all, hidPowerSlot, hidPowerInDCI, Item, Found);
         exit when not Found;
         Progressed := True;
         hidPowerIntrArmed := False;
         Code := Code_Of (Item.Status);
         Residual := Residual_Of (Item.Status);
         if (Code = CC_SUCCESS or else Code = CC_SHORT_PACKET)
           and then Natural (Residual) <= hidPowerPacketBytes
         then
            Actual := hidPowerPacketBytes - Natural (Residual);
            if Actual > 0 and then Actual <= 64 then
               if hidPowerQCount = HID_POWER_QUEUE_CAP then
                  hidPowerQHead := (hidPowerQHead + 1) mod HID_POWER_QUEUE_CAP;
                  hidPowerQCount := hidPowerQCount - 1;
                  hidPowerQDropped := hidPowerQDropped + 1;
               end if;
               hidPowerQueue (hidPowerQTail).Length := Actual;
               declare
                  Buf_Off : constant Unsigned_64 := Device_Offset (hidPowerSlot, HID_REPORT_OFFSET);
               begin
                  for I in 0 .. Actual - 1 loop
                     hidPowerQueue (hidPowerQTail).Data (I) := Read8 (DMA (Buf_Off), Storage_Offset (I));
                  end loop;
               end;
               hidPowerQTail := (hidPowerQTail + 1) mod HID_POWER_QUEUE_CAP;
               hidPowerQCount := hidPowerQCount + 1;
               Intr_Arrived := True;
            end if;
         end if;
         Arm_HID_Power_Intr;
      end loop;
   end Poll_HID_Power_Intr;

   procedure Take_HID_Power_Intr
     (Dest       : System.Address;
      Max_Length : Natural;
      Actual     : out Natural;
      Remaining  : out Natural;
      Dropped    : out Unsigned_64)
   is
   begin
      Actual := 0;
      Dropped := hidPowerQDropped;
      if hidPowerQCount = 0 or else System."=" (Dest, System.Null_Address) or else Max_Length = 0 then
         Remaining := hidPowerQCount;
         return;
      end if;
      declare
         Pkt : HID_Power_Packet renames hidPowerQueue (hidPowerQHead);
         Copy_Len : constant Natural := Natural'Min (Pkt.Length, Max_Length);
         Out_Bytes : array (0 .. Copy_Len - 1) of Unsigned_8 with Import, Address => Dest;
      begin
         for I in 0 .. Copy_Len - 1 loop
            Out_Bytes (I) := Pkt.Data (I);
         end loop;
         Actual := Copy_Len;
      end;
      hidPowerQHead := (hidPowerQHead + 1) mod HID_POWER_QUEUE_CAP;
      hidPowerQCount := hidPowerQCount - 1;
      Remaining := hidPowerQCount;
   end Take_HID_Power_Intr;

   function Build_HID_Power_Configure
     (Slot          : Device_Index;
      S             : XHCI_Topology.Speed;
      Configuration : USB_Configurations.Configuration) return Boolean
   is
      Raw : USB_Configurations.HID_Raw_Interface renames Configuration.HID_Raw;
      DCI : Natural;
      Base : Natural;
      Ring : Unsigned_64;
      Exponent : Unsigned_32;
      Packet : Natural;
   begin
      if not Raw.Present or else Raw.Input.Address = 0
        or else Raw.Input.Packet_Bytes not in 1 .. 64
      then
         return False;
      end if;
      DCI := Natural (Raw.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
      if DCI not in 2 .. MAX_DCI then
         return False;
      end if;
      Packet := Raw.Input.Packet_Bytes;
      Begin_Configure (Slot, Shift_Left (1, DCI), DCI);
      Init_Ring (Device_Offset (Slot, HID_RING_OFFSET));
      Base := (DCI + 1) * contextStride;
      Ring := Phys (Device_Offset (Slot, HID_RING_OFFSET));
      Exponent := Interrupt_Interval (S, (if Raw.Input.Interval = 0 then 10 else Raw.Input.Interval));
      deviceDMA (Slot).inputContext (Base) := Shift_Left (Exponent, EP_INTERVAL_SHIFT);
      deviceDMA (Slot).inputContext (Base + 1) :=
        Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT)
        or Shift_Left (EP_TYPE_INTERRUPT_IN, EP_TYPE_SHIFT)
        or Shift_Left (Unsigned_32 (Packet), EP_PACKET_SHIFT);
      deviceDMA (Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
      deviceDMA (Slot).inputContext (Base + 3) := High (Ring);
      deviceDMA (Slot).inputContext (Base + 4) :=
        Unsigned_32 (Packet) or Shift_Left (Unsigned_32 (Packet), EP_ESIT_SHIFT);
      return True;
   end Build_HID_Power_Configure;

   procedure Commit_HID_Power
     (Slot          : Device_Index;
      Vendor_ID     : Unsigned_16;
      Product_ID    : Unsigned_16;
      Configuration : USB_Configurations.Configuration)
   is
      Raw : USB_Configurations.HID_Raw_Interface renames Configuration.HID_Raw;
   begin
      hidPowerSlot := Slot;
      hidPowerVID := Vendor_ID;
      hidPowerPID := Product_ID;
      hidPowerIf := Raw.Number;
      hidPowerInDCI := Natural (Raw.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
      hidPowerPacketBytes := Raw.Input.Packet_Bytes;
      hidPowerReportDescBytes := Raw.Report_Desc_Bytes;
      hidPowerIntrRing := R.Fresh_Producer;
      hidPowerIntrArmed := False;
      hidPowerQHead := 0;
      hidPowerQTail := 0;
      hidPowerQCount := 0;
      hidPowerQDropped := 0;
      hidPowerCtrlPhase := HP_Idle;
      hidPowerGeneration := hidPowerGeneration + 1;
      hidPowerGenDirty := True;
      Log ("slot " & D (Natural (Slot)) & " hid-power ok id=" &
           H16 (Vendor_ID) & ":" & H16 (Product_ID) & " if=" & D (Natural (Raw.Number)) &
           " in=0x" & H8 (Raw.Input.Address) & " pkt=" & D (hidPowerPacketBytes) &
           " rdesc=" & D (hidPowerReportDescBytes));
      Arm_HID_Power_Intr;
   end Commit_HID_Power;

   procedure Configure_HID_Power
     (Slot          : Device_Index;
      S             : XHCI_Topology.Speed;
      Vendor_ID     : Unsigned_16;
      Product_ID    : Unsigned_16;
      Configuration : USB_Configurations.Configuration;
      Result        : out Init_Result)
   is
      Actual : Natural;
      OK : Boolean;
      Code : Completion_Code;
      Ignore_Slot : Natural;
      Done : Boolean;
      Is_Power : Boolean := False;
   begin
      Control_Request (Slot, TYPE_DEVICE_OUT, REQUEST_SET_CONFIGURATION,
                       Unsigned_16 (Configuration.Value), 0, 0, 0, Actual, OK);
      if not OK then
         Result := INIT_CONFIGURE_FAILED;
         return;
      end if;
      Control_Request
        (Slot, TYPE_INTERFACE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_HID_REPORT,
         Unsigned_16 (Configuration.HID_Raw.Number), 64, Descriptor_Buffer (Slot), Actual, OK);
      if OK and then Actual >= 2 then
         declare
            Desc : USB_Configurations.Bytes (1 .. Actual);
         begin
            for I in Desc'Range loop
               Desc (I) := deviceDMA (Slot).descriptorBytes (I - 1);
            end loop;
            Is_Power := USB_Configurations.Is_HID_Power_Report_Descriptor (Desc);
         end;
      else
         declare
            Recovered : constant Boolean := Recover_Control_Stall (Slot);
            pragma Unreferenced (Recovered);
         begin
            null;
         end;
      end if;
      if not Is_Power then
         Log ("slot " & D (Natural (Slot)) & " hid if=" & D (Natural (Configuration.HID_Raw.Number)) &
              " not HID Power Device Usage Page 0x84/0x85; skipping");
         Result := INIT_NOT_BOOT_MOUSE;
         return;
      end if;
      if not Build_HID_Power_Configure (Slot, S, Configuration) then
         Result := INIT_CONFIGURE_FAILED;
         return;
      end if;
      Submit_Command (Input_Command (TRB_CONFIGURE_ENDPOINT, Slot), Code, Ignore_Slot, Done);
      if not Done or else Code /= CC_SUCCESS then
         Log ("slot " & D (Natural (Slot)) & " hid-power configure-ep fail cc=" & Code_Name (Code), True);
         Result := INIT_CONFIGURE_FAILED;
         return;
      end if;
      Commit_HID_Power (Slot, Vendor_ID, Product_ID, Configuration);
      Result := INIT_OK;
   end Configure_HID_Power;

   ---------------------------------------------------------------------------
   --  USB Bluetooth HCI Transport (Class 0xE0/0x01/0x01)
   --  Zero HCI/L2CAP/SDP parsing inside xhci.drv. Reuses the slot's 8-page
   --  DMA area without expanding XHCI_DMA_Layout:
   --    * DESCRIPTOR_OFFSET        : EP0 HCI Command OUT buffer (0..257)
   --    * HID_RING_OFFSET          : Interrupt IN ring (HCI Events)
   --    * HID_REPORT_OFFSET + 0    : Interrupt IN Event DMA buffer (64 B)
   --    * HID_REPORT_OFFSET + 512  : Bulk OUT ACL DMA buffer (1028 B)
   --    * HID_REPORT_OFFSET + 2048 : Bulk IN ACL DMA buffer (1028 B)
   --    * BULK_OUT_RING_OFFSET     : Bulk OUT ring (ACL TX)
   --    * BULK_IN_RING_OFFSET      : Bulk IN ring (ACL RX)
   ---------------------------------------------------------------------------
   BT_ACL_OUT_DMA_DELTA : constant Unsigned_64 := 512;
   BT_ACL_IN_DMA_DELTA  : constant Unsigned_64 := 2048;
   BT_EVENT_QUEUE_CAP   : constant := 32;
   BT_ACL_QUEUE_CAP     : constant := 64;
   BT_TX_TIMEOUT_MS     : constant Unsigned_64 := 3_000;

   type BT_Event_Chunk_Bytes is array (0 .. 63) of Unsigned_8;
   type BT_Event_Chunk is record
      Length : Natural range 0 .. 64 := 0;
      Data   : BT_Event_Chunk_Bytes := [others => 0];
   end record;
   type BT_Event_Queue_Array is array (0 .. BT_EVENT_QUEUE_CAP - 1) of BT_Event_Chunk;

   type BT_ACL_Chunk_Bytes is
     array (0 .. CuBit.Bluetooth_Types.Max_ACL_Packet_Bytes - 1) of Unsigned_8;
   type BT_ACL_Chunk is record
      Length : Natural range 0 .. CuBit.Bluetooth_Types.Max_ACL_Packet_Bytes := 0;
      Data   : BT_ACL_Chunk_Bytes := [others => 0];
   end record;
   type BT_ACL_Queue_Array is array (0 .. BT_ACL_QUEUE_CAP - 1) of BT_ACL_Chunk;

   type BT_Cmd_Phase is
     (BT_Cmd_Idle, BT_Cmd_Running, BT_Cmd_Recover_Reset, BT_Cmd_Recover_Dequeue,
      BT_Cmd_Finished, BT_Cmd_Faulted);
   type BT_ACL_Out_Phase is
     (BT_ACL_Idle, BT_ACL_Running, BT_ACL_Recover_Stop, BT_ACL_Recover_Reset,
      BT_ACL_Recover_Dequeue, BT_ACL_Finished, BT_ACL_Faulted);

   btSlot           : Slot_Or_None := 0;
   btGeneration     : Unsigned_64 := 0;
   btGenDirty       : Boolean := False;
   btVID            : Unsigned_16 := 0;
   btPID            : Unsigned_16 := 0;
   btIf             : Unsigned_8 := 0;
   btEventDCI       : Natural range 0 .. MAX_DCI := 0;
   btEventMPS       : Natural range 0 .. 64 := 0;
   btAclInDCI       : Natural range 0 .. MAX_DCI := 0;
   btAclInMPS       : Natural range 0 .. 1024 := 0;
   btAclOutDCI      : Natural range 0 .. MAX_DCI := 0;
   btAclOutMPS      : Natural range 0 .. 1024 := 0;

   btEventRing      : R.Producer := R.Fresh_Producer;
   btEventArmed     : Boolean := False;
   btAclInRing      : R.Producer := R.Fresh_Producer;
   btAclInArmed     : Boolean := False;
   btAclOutRing     : R.Producer := R.Fresh_Producer;

   btEventQueue     : BT_Event_Queue_Array;
   btEvtHead        : Natural range 0 .. BT_EVENT_QUEUE_CAP - 1 := 0;
   btEvtTail        : Natural range 0 .. BT_EVENT_QUEUE_CAP - 1 := 0;
   btEvtCount       : Natural range 0 .. BT_EVENT_QUEUE_CAP := 0;
   btEvtDropped     : Unsigned_64 := 0;

   btAclQueue       : BT_ACL_Queue_Array;
   btAclHead        : Natural range 0 .. BT_ACL_QUEUE_CAP - 1 := 0;
   btAclTail        : Natural range 0 .. BT_ACL_QUEUE_CAP - 1 := 0;
   btAclCount       : Natural range 0 .. BT_ACL_QUEUE_CAP := 0;
   btAclDropped     : Unsigned_64 := 0;

   btCmdPhase       : BT_Cmd_Phase := BT_Cmd_Idle;
   btCmdCtrl        : Control_Transfer;
   btCmdExpected    : Natural := 0;
   btCmdRecoverSent : Boolean := False;
   btCmdDeadline    : Unsigned_64 := 0;

   btAclPhase       : BT_ACL_Out_Phase := BT_ACL_Idle;
   btAclExpected    : Natural := 0;
   btAclActual      : Natural := 0;
   btAclRecoverSent : Boolean := False;
   btAclDeadline    : Unsigned_64 := 0;

   function Has_Bluetooth return Boolean is (btSlot /= 0);
   function BT_Generation return Unsigned_64 is (btGeneration);
   function BT_Busy return Boolean is
     (btCmdPhase /= BT_Cmd_Idle or else btAclPhase /= BT_ACL_Idle);

   function BT_Device_Info_Word return Unsigned_64 is
     (if btSlot = 0 then 0
      else CuBit.USB_BT_Protocol.Pack_Device_Info
        (CuBit.Bluetooth_Types.USB_Vendor_ID (btVID),
         CuBit.Bluetooth_Types.USB_Product_ID (btPID),
         btIf,
         Unsigned_16 (btEventMPS)));

   function BT_Endpoint_Info_Word return Unsigned_64 is
     (if btSlot = 0 then 0
      else CuBit.USB_BT_Protocol.Pack_Endpoint_Info
        (Unsigned_16 (btAclInMPS),
         Unsigned_16 (btAclOutMPS),
         Unsigned_8 (btSlot)));

   function BT_Command_Buffer return System.Address is
     (if btSlot = 0 then System.Null_Address
      else To_Address (Integer_Address (DMA_VIRT_BASE + Descriptor_Buffer (btSlot))));

   function BT_ACL_Out_Buffer return System.Address is
     (if btSlot = 0 then System.Null_Address
      else To_Address
        (Integer_Address (DMA_VIRT_BASE + Device_Offset (btSlot, HID_REPORT_OFFSET) + BT_ACL_OUT_DMA_DELTA)));

   function BT_Deadline return Unsigned_64 is
      D : Unsigned_64 := Unsigned_64'Last;
   begin
      if btCmdPhase = BT_Cmd_Running and then btCmdCtrl.Active then
         D := Unsigned_64'Min (D, btCmdCtrl.Deadline);
      elsif btCmdPhase in BT_Cmd_Recover_Reset | BT_Cmd_Recover_Dequeue then
         D := Unsigned_64'Min (D, btCmdDeadline);
      end if;
      if btAclPhase in BT_ACL_Running | BT_ACL_Recover_Stop | BT_ACL_Recover_Dequeue then
         D := Unsigned_64'Min (D, btAclDeadline);
      end if;
      return D;
   end BT_Deadline;

   procedure Arm_BT_Event_In is
      Buf_Phys : Unsigned_64;
      Ignored  : Unsigned_64;
   begin
      if btSlot = 0 or else btEventDCI = 0 or else btEventMPS = 0 or else btEventArmed then
         return;
      end if;
      Buf_Phys := Phys (Device_Offset (btSlot, HID_REPORT_OFFSET));
      Enqueue
        (Device_Offset (btSlot, HID_RING_OFFSET),
         btEventRing,
         (ParameterLo => Low (Buf_Phys),
          ParameterHi => High (Buf_Phys),
          Status      => Unsigned_32 (btEventMPS),
          Control     => Type_Field (TRB_NORMAL) or TRB_IOC or TRB_ISP),
         Ignored);
      btEventArmed := True;
      Ring_Doorbell (btSlot, Unsigned_32 (btEventDCI));
   end Arm_BT_Event_In;

   procedure Arm_BT_ACL_In is
      Buf_Phys : Unsigned_64;
      Ignored  : Unsigned_64;
      Chunk_Sz : Natural;
   begin
      if btSlot = 0 or else btAclInDCI = 0 or else btAclInMPS = 0 or else btAclInArmed then
         return;
      end if;
      Chunk_Sz := Natural'Min (btAclInMPS, CuBit.Bluetooth_Types.Max_ACL_Packet_Bytes);
      Buf_Phys := Phys (Device_Offset (btSlot, HID_REPORT_OFFSET) + BT_ACL_IN_DMA_DELTA);
      Enqueue
        (Device_Offset (btSlot, BULK_IN_RING_OFFSET),
         btAclInRing,
         (ParameterLo => Low (Buf_Phys),
          ParameterHi => High (Buf_Phys),
          Status      => Unsigned_32 (Chunk_Sz),
          Control     => Type_Field (TRB_NORMAL) or TRB_IOC or TRB_ISP),
         Ignored);
      btAclInArmed := True;
      Ring_Doorbell (btSlot, Unsigned_32 (btAclInDCI));
   end Arm_BT_ACL_In;

   procedure Start_BT_Command (Length : Natural; Accepted : out Boolean) is
   begin
      Accepted := False;
      if btSlot = 0 or else btCmdPhase /= BT_Cmd_Idle
        or else Length not in CuBit.USB_BT_Protocol.Min_HCI_Command_Bytes .. CuBit.Bluetooth_Types.Max_HCI_Command_Bytes
        or else ep0State (btSlot).Busy or else ep0State (btSlot).Failed
      then
         return;
      end if;
      --  Bluetooth Core Vol 4 Part B §2.2: Class-specific Device OUT request
      --  (bmRequestType = 0x20, bRequest = 0x00, wValue = 0, wIndex = 0).
      Start_Control
        (btCmdCtrl, btSlot,
         TYPE_CLASS_DEVICE_OUT, 0, 0, 0,
         Length, Descriptor_Buffer (btSlot));
      if not btCmdCtrl.Active then
         return;
      end if;
      btCmdExpected := Length;
      btCmdPhase := BT_Cmd_Running;
      Accepted := True;
   end Start_BT_Command;

   procedure Pump_BT_Command (Progressed : out Boolean) is
   begin
      Progressed := False;
      if btCmdPhase in BT_Cmd_Recover_Reset | BT_Cmd_Recover_Dequeue then
         if btSlot = 0 then
            if command.Busy and then command.Owner = BT_Owner then
               command.Owner := Orphan_Owner;
            end if;
            btCmdRecoverSent := False;
            btCmdPhase := BT_Cmd_Faulted;
            Progressed := True;
            return;
         end if;
         if not btCmdRecoverSent then
            if Command_Free then
               if btCmdPhase = BT_Cmd_Recover_Reset then
                  Issue_Command
                    (Command_TRB (TRB_RESET_ENDPOINT, btSlot,
                                  Extra => Endpoint_Field (EP0_DCI)),
                     BT_Owner);
               else
                  Issue_Command
                    (Command_TRB (TRB_SET_TR_DEQUEUE, btSlot,
                                  R.Restart_Pointer
                                    (Phys (Device_Offset (btSlot, EP0_RING_OFFSET)),
                                     ep0State (btSlot).Ring),
                                  Endpoint_Field (EP0_DCI)),
                     BT_Owner);
               end if;
               btCmdRecoverSent := True;
               Progressed := True;
            elsif Now_Ms >= btCmdDeadline then
               btCmdPhase := BT_Cmd_Faulted;
               Progressed := True;
            end if;
         elsif Command_Done_For (BT_Owner) then
            declare
               Code : constant Completion_Code := command.Code;
            begin
               Release_Command;
               btCmdRecoverSent := False;
               if btCmdPhase = BT_Cmd_Recover_Reset
                 and then (Code = CC_SUCCESS or else Code = CC_CONTEXT_STATE_ERROR)
               then
                  btCmdPhase := BT_Cmd_Recover_Dequeue;
                  btCmdDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
               else
                  if btCmdPhase = BT_Cmd_Recover_Dequeue and then Code = CC_SUCCESS then
                     ep0State (btSlot).Failed := False;
                  end if;
                  btCmdPhase := BT_Cmd_Faulted;
               end if;
               Progressed := True;
            end;
         elsif Now_Ms >= btCmdDeadline then
            if command.Busy and then command.Owner = BT_Owner then
               command.Owner := Orphan_Owner;
            end if;
            btCmdRecoverSent := False;
            btCmdPhase := BT_Cmd_Faulted;
            Progressed := True;
         end if;
         return;
      end if;

      if btCmdPhase /= BT_Cmd_Running then
         return;
      end if;
      if btSlot = 0 then
         btCmdCtrl.Active := False;
         btCmdPhase := BT_Cmd_Faulted;
         Progressed := True;
         return;
      end if;
      Poll_Control (btCmdCtrl);
      if btCmdCtrl.Active then
         return;
      end if;
      Progressed := True;
      if btCmdCtrl.Result = Control_OK then
         btCmdPhase := BT_Cmd_Finished;
      elsif ep0State (btSlot).Failed then
         btCmdRecoverSent := False;
         btCmdDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
         btCmdPhase := BT_Cmd_Recover_Reset;
      else
         btCmdPhase := BT_Cmd_Faulted;
      end if;
   end Pump_BT_Command;

   procedure Poll_BT_Command
     (Done       : out Boolean;
      OK         : out Boolean;
      Actual     : out Natural;
      Progressed : out Boolean)
   is
   begin
      Pump_BT_Command (Progressed);
      Done := btCmdPhase in BT_Cmd_Finished | BT_Cmd_Faulted;
      OK := btCmdPhase = BT_Cmd_Finished;
      Actual := (if OK then btCmdExpected else 0);
   end Poll_BT_Command;

   procedure Release_BT_Command is
   begin
      if btCmdPhase in BT_Cmd_Finished | BT_Cmd_Faulted then
         btCmdPhase := BT_Cmd_Idle;
      end if;
   end Release_BT_Command;

   procedure Start_BT_ACL_Out (Length : Natural; Accepted : out Boolean) is
      Buf_Phys : Unsigned_64;
      Ignored  : Unsigned_64;
   begin
      Accepted := False;
      if btSlot = 0 or else btAclOutDCI = 0 or else btAclPhase /= BT_ACL_Idle
        or else Length not in CuBit.USB_BT_Protocol.Min_ACL_Packet_Bytes .. CuBit.Bluetooth_Types.Max_ACL_Packet_Bytes
      then
         return;
      end if;
      Buf_Phys := Phys (Device_Offset (btSlot, HID_REPORT_OFFSET) + BT_ACL_OUT_DMA_DELTA);
      Enqueue
        (Device_Offset (btSlot, BULK_OUT_RING_OFFSET),
         btAclOutRing,
         (ParameterLo => Low (Buf_Phys),
          ParameterHi => High (Buf_Phys),
          Status      => Unsigned_32 (Length),
          Control     => Type_Field (TRB_NORMAL) or TRB_IOC),
         Ignored);
      btAclExpected := Length;
      btAclActual := 0;
      btAclDeadline := PM.Plus (Now_Ms, BT_TX_TIMEOUT_MS);
      btAclPhase := BT_ACL_Running;
      Ring_Doorbell (btSlot, Unsigned_32 (btAclOutDCI));
      Accepted := True;
   end Start_BT_ACL_Out;

   procedure Pump_BT_ACL_Out (Progressed : out Boolean) is
      Item     : TRB;
      Found    : Boolean;
      Code     : Completion_Code;
      Residual : Unsigned_32;
   begin
      Progressed := False;
      if btAclPhase in BT_ACL_Recover_Stop | BT_ACL_Recover_Reset | BT_ACL_Recover_Dequeue then
         if btSlot = 0 then
            if command.Busy and then command.Owner = BT_Owner then
               command.Owner := Orphan_Owner;
            end if;
            btAclRecoverSent := False;
            btAclPhase := BT_ACL_Faulted;
            Progressed := True;
            return;
         end if;
         if not btAclRecoverSent then
            if Command_Free then
               if btAclPhase = BT_ACL_Recover_Stop then
                  Issue_Command
                    (Command_TRB (TRB_STOP_ENDPOINT, btSlot,
                                  Extra => Endpoint_Field (Unsigned_32 (btAclOutDCI))),
                     BT_Owner);
               elsif btAclPhase = BT_ACL_Recover_Reset then
                  Issue_Command
                    (Command_TRB (TRB_RESET_ENDPOINT, btSlot,
                                  Extra => Endpoint_Field (Unsigned_32 (btAclOutDCI))),
                     BT_Owner);
               else
                  Issue_Command
                    (Command_TRB (TRB_SET_TR_DEQUEUE, btSlot,
                                  R.Restart_Pointer
                                    (Phys (Device_Offset (btSlot, BULK_OUT_RING_OFFSET)),
                                     btAclOutRing),
                                  Endpoint_Field (Unsigned_32 (btAclOutDCI))),
                     BT_Owner);
               end if;
               btAclRecoverSent := True;
               Progressed := True;
            elsif Now_Ms >= btAclDeadline then
               btAclPhase := BT_ACL_Faulted;
               Progressed := True;
            end if;
         elsif Command_Done_For (BT_Owner) then
            Code := command.Code;
            Release_Command;
            btAclRecoverSent := False;
            if btAclPhase = BT_ACL_Recover_Stop then
               if Code = CC_SUCCESS then
                  btAclPhase := BT_ACL_Recover_Dequeue;
                  btAclDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
               elsif Code = CC_CONTEXT_STATE_ERROR then
                  --  Endpoint is Halted: issue TRB_RESET_ENDPOINT before Set TR Dequeue.
                  btAclPhase := BT_ACL_Recover_Reset;
                  btAclDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
               else
                  btAclPhase := BT_ACL_Faulted;
               end if;
            elsif btAclPhase = BT_ACL_Recover_Reset
              and then (Code = CC_SUCCESS or else Code = CC_CONTEXT_STATE_ERROR)
            then
               btAclPhase := BT_ACL_Recover_Dequeue;
               btAclDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
            else
               btAclPhase := BT_ACL_Faulted;
            end if;
            Progressed := True;
         elsif Now_Ms >= btAclDeadline then
            if command.Busy and then command.Owner = BT_Owner then
               command.Owner := Orphan_Owner;
            end if;
            btAclRecoverSent := False;
            btAclPhase := BT_ACL_Faulted;
            Progressed := True;
         end if;
         return;
      end if;

      if btAclPhase /= BT_ACL_Running then
         return;
      end if;
      if btSlot = 0 then
         btAclPhase := BT_ACL_Faulted;
         Progressed := True;
         return;
      end if;
      XHCI_Completions.Take (mailboxStore.all, btSlot, btAclOutDCI, Item, Found);
      if not Found then
         if Now_Ms >= btAclDeadline then
            Log ("slot " & D (Natural (btSlot)) & " bt acl-out timeout (stopping endpoint)", True);
            btAclRecoverSent := False;
            btAclDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
            btAclPhase := BT_ACL_Recover_Stop;
            Progressed := True;
         end if;
         return;
      end if;
      Progressed := True;
      Code := Code_Of (Item.Status);
      Residual := Residual_Of (Item.Status);
      if (Code = CC_SUCCESS or else Code = CC_SHORT_PACKET)
        and then Natural (Residual) <= btAclExpected
      then
         btAclActual := btAclExpected - Natural (Residual);
         btAclPhase := BT_ACL_Finished;
      else
         Log ("slot " & D (Natural (btSlot)) & " bt acl-out fault cc=" & Code_Name (Code) &
              " (resetting halted endpoint)", True);
         btAclRecoverSent := False;
         btAclDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
         btAclPhase := BT_ACL_Recover_Reset;
      end if;
   end Pump_BT_ACL_Out;

   procedure Poll_BT_ACL_Out
     (Done       : out Boolean;
      OK         : out Boolean;
      Actual     : out Natural;
      Progressed : out Boolean)
   is
   begin
      Pump_BT_ACL_Out (Progressed);
      Done := btAclPhase in BT_ACL_Finished | BT_ACL_Faulted;
      OK := btAclPhase = BT_ACL_Finished;
      Actual := (if OK then btAclActual else 0);
   end Poll_BT_ACL_Out;

   procedure Release_BT_ACL_Out is
   begin
      if btAclPhase in BT_ACL_Finished | BT_ACL_Faulted then
         btAclPhase := BT_ACL_Idle;
      end if;
   end Release_BT_ACL_Out;

   procedure Poll_BT_Rx
     (Event_Arrived : out Boolean;
      ACL_Arrived   : out Boolean;
      Gen_Changed   : out Boolean;
      Progressed    : out Boolean)
   is
      Item     : TRB;
      Found    : Boolean;
      Code     : Completion_Code;
      Residual : Unsigned_32;
      Actual   : Natural;
   begin
      Event_Arrived := False;
      ACL_Arrived := False;
      Gen_Changed := btGenDirty;
      if btGenDirty then
         btGenDirty := False;
      end if;
      Progressed := Gen_Changed;
      if btSlot = 0 then
         return;
      end if;

      --  1. Drain Interrupt-IN HCI Event packets.
      if btEventDCI /= 0 then
         if XHCI_Completions.Is_Quarantined (mailboxStore.all, btSlot, btEventDCI) then
            XHCI_Completions.Clear_Endpoint (mailboxStore.all, btSlot, btEventDCI);
            btEventArmed := False;
            Arm_BT_Event_In;
         end if;
         loop
            XHCI_Completions.Take (mailboxStore.all, btSlot, btEventDCI, Item, Found);
            exit when not Found;
            Progressed := True;
            btEventArmed := False;
            Code := Code_Of (Item.Status);
            Residual := Residual_Of (Item.Status);
            if (Code = CC_SUCCESS or else Code = CC_SHORT_PACKET)
              and then Natural (Residual) <= btEventMPS
            then
               Actual := btEventMPS - Natural (Residual);
               if Actual > 0 and then Actual <= 64 then
                  if btEvtCount = BT_EVENT_QUEUE_CAP then
                     btEvtHead := (btEvtHead + 1) mod BT_EVENT_QUEUE_CAP;
                     btEvtCount := btEvtCount - 1;
                     btEvtDropped := btEvtDropped + 1;
                  end if;
                  btEventQueue (btEvtTail).Length := Actual;
                  declare
                     Buf_Off : constant Unsigned_64 := Device_Offset (btSlot, HID_REPORT_OFFSET);
                  begin
                     for I in 0 .. Actual - 1 loop
                        btEventQueue (btEvtTail).Data (I) := Read8 (DMA (Buf_Off), Storage_Offset (I));
                     end loop;
                  end;
                  btEvtTail := (btEvtTail + 1) mod BT_EVENT_QUEUE_CAP;
                  btEvtCount := btEvtCount + 1;
                  Event_Arrived := True;
               end if;
            end if;
            Arm_BT_Event_In;
         end loop;
      end if;

      --  2. Drain Bulk-IN ACL Data packets.
      if btAclInDCI /= 0 then
         if XHCI_Completions.Is_Quarantined (mailboxStore.all, btSlot, btAclInDCI) then
            XHCI_Completions.Clear_Endpoint (mailboxStore.all, btSlot, btAclInDCI);
            btAclInArmed := False;
            Arm_BT_ACL_In;
         end if;
         declare
            Chunk_Sz : constant Natural :=
              Natural'Min (btAclInMPS, CuBit.Bluetooth_Types.Max_ACL_Packet_Bytes);
         begin
            loop
               XHCI_Completions.Take (mailboxStore.all, btSlot, btAclInDCI, Item, Found);
               exit when not Found;
               Progressed := True;
               btAclInArmed := False;
               Code := Code_Of (Item.Status);
               Residual := Residual_Of (Item.Status);
               if (Code = CC_SUCCESS or else Code = CC_SHORT_PACKET)
                 and then Natural (Residual) <= Chunk_Sz
               then
                  Actual := Chunk_Sz - Natural (Residual);
                  if Actual > 0 and then Actual <= CuBit.Bluetooth_Types.Max_ACL_Packet_Bytes then
                     if btAclCount = BT_ACL_QUEUE_CAP then
                        btAclHead := (btAclHead + 1) mod BT_ACL_QUEUE_CAP;
                        btAclCount := btAclCount - 1;
                        btAclDropped := btAclDropped + 1;
                     end if;
                     btAclQueue (btAclTail).Length := Actual;
                     declare
                        Buf_Off : constant Unsigned_64 :=
                          Device_Offset (btSlot, HID_REPORT_OFFSET) + BT_ACL_IN_DMA_DELTA;
                     begin
                        for I in 0 .. Actual - 1 loop
                           btAclQueue (btAclTail).Data (I) := Read8 (DMA (Buf_Off), Storage_Offset (I));
                        end loop;
                     end;
                     btAclTail := (btAclTail + 1) mod BT_ACL_QUEUE_CAP;
                     btAclCount := btAclCount + 1;
                     ACL_Arrived := True;
                  end if;
               end if;
               Arm_BT_ACL_In;
            end loop;
         end;
      end if;
   end Poll_BT_Rx;

   procedure Take_BT_Event
     (Dest       : System.Address;
      Max_Length : Natural;
      Actual     : out Natural;
      Remaining  : out Natural;
      Dropped    : out Unsigned_64)
   is
   begin
      Actual := 0;
      Dropped := btEvtDropped;
      if btEvtCount = 0 or else System."=" (Dest, System.Null_Address) or else Max_Length = 0 then
         Remaining := btEvtCount;
         return;
      end if;
      declare
         Pkt : BT_Event_Chunk renames btEventQueue (btEvtHead);
         Copy_Len : constant Natural := Natural'Min (Pkt.Length, Max_Length);
         Out_Bytes : array (0 .. Copy_Len - 1) of Unsigned_8 with Import, Address => Dest;
      begin
         for I in 0 .. Copy_Len - 1 loop
            Out_Bytes (I) := Pkt.Data (I);
         end loop;
         CuBit.Secure_Zero.Wipe_Span (Pkt.Data'Address, Pkt.Data'Length);
         Pkt.Length := 0;
         Actual := Copy_Len;
      end;
      btEvtHead := (btEvtHead + 1) mod BT_EVENT_QUEUE_CAP;
      btEvtCount := btEvtCount - 1;
      Remaining := btEvtCount;
   end Take_BT_Event;

   procedure Take_BT_ACL_In
     (Dest       : System.Address;
      Max_Length : Natural;
      Actual     : out Natural;
      Remaining  : out Natural;
      Dropped    : out Unsigned_64)
   is
   begin
      Actual := 0;
      Dropped := btAclDropped;
      if btAclCount = 0 or else System."=" (Dest, System.Null_Address) or else Max_Length = 0 then
         Remaining := btAclCount;
         return;
      end if;
      declare
         Pkt : BT_ACL_Chunk renames btAclQueue (btAclHead);
         Copy_Len : constant Natural := Natural'Min (Pkt.Length, Max_Length);
         Out_Bytes : array (0 .. Copy_Len - 1) of Unsigned_8 with Import, Address => Dest;
      begin
         for I in 0 .. Copy_Len - 1 loop
            Out_Bytes (I) := Pkt.Data (I);
         end loop;
         CuBit.Secure_Zero.Wipe_Span (Pkt.Data'Address, Pkt.Data'Length);
         Pkt.Length := 0;
         Actual := Copy_Len;
      end;
      btAclHead := (btAclHead + 1) mod BT_ACL_QUEUE_CAP;
      btAclCount := btAclCount - 1;
      Remaining := btAclCount;
   end Take_BT_ACL_In;

   function Build_Bluetooth_Configure
     (Slot          : Device_Index;
      S             : XHCI_Topology.Speed;
      Configuration : USB_Configurations.Configuration) return Boolean
   is
      BT : USB_Configurations.Bluetooth_Interface renames Configuration.Bluetooth;
      Evt_DCI, In_DCI, Out_DCI : Natural;
      Max_D     : Natural;
      Add_Flags : Unsigned_32;
      Base      : Natural;
      Ring      : Unsigned_64;
      Exp       : Unsigned_32;
      Bulk_OK   : constant Boolean :=
        (case S is
           when XHCI_Topology.Full_Speed =>
             BT.ACL_In.Packet_Bytes in 8 .. 64 and then BT.ACL_Out.Packet_Bytes in 8 .. 64,
           when XHCI_Topology.High_Speed =>
             BT.ACL_In.Packet_Bytes in 8 .. 512 and then BT.ACL_Out.Packet_Bytes in 8 .. 512,
           when XHCI_Topology.Super_Speed =>
             BT.ACL_In.Packet_Bytes in 8 .. 1024 and then BT.ACL_Out.Packet_Bytes in 8 .. 1024,
           when XHCI_Topology.Low_Speed => False);
   begin
      if not BT.Present or else not Bulk_OK
        or else BT.Event_In.Address = 0 or else BT.Event_In.Packet_Bytes not in 1 .. 64
        or else BT.ACL_In.Address = 0 or else BT.ACL_Out.Address = 0
      then
         return False;
      end if;
      Evt_DCI := Natural (BT.Event_In.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
      In_DCI  := Natural (BT.ACL_In.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
      Out_DCI := Natural (BT.ACL_Out.Address and USB_ENDPOINT_NUMBER_MASK) * 2;
      if Evt_DCI not in 2 .. MAX_DCI or else In_DCI not in 2 .. MAX_DCI
        or else Out_DCI not in 2 .. MAX_DCI
        or else Evt_DCI = In_DCI or else Evt_DCI = Out_DCI or else In_DCI = Out_DCI
      then
         return False;
      end if;

      Add_Flags := Shift_Left (1, Evt_DCI) or Shift_Left (1, In_DCI) or Shift_Left (1, Out_DCI);
      Max_D := Natural'Max (Evt_DCI, Natural'Max (In_DCI, Out_DCI));
      Begin_Configure (Slot, Add_Flags, Max_D);

      --  1. Interrupt IN (HCI Events) on HID_RING_OFFSET.
      Init_Ring (Device_Offset (Slot, HID_RING_OFFSET));
      Base := (Evt_DCI + 1) * contextStride;
      Ring := Phys (Device_Offset (Slot, HID_RING_OFFSET));
      Exp := Interrupt_Interval (S, (if BT.Event_In.Interval = 0 then 1 else BT.Event_In.Interval));
      deviceDMA (Slot).inputContext (Base) := Shift_Left (Exp, EP_INTERVAL_SHIFT);
      deviceDMA (Slot).inputContext (Base + 1) :=
        Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT)
        or Shift_Left (EP_TYPE_INTERRUPT_IN, EP_TYPE_SHIFT)
        or Shift_Left (Unsigned_32 (BT.Event_In.Packet_Bytes), EP_PACKET_SHIFT);
      deviceDMA (Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
      deviceDMA (Slot).inputContext (Base + 3) := High (Ring);
      deviceDMA (Slot).inputContext (Base + 4) :=
        Unsigned_32 (BT.Event_In.Packet_Bytes)
        or Shift_Left (Unsigned_32 (BT.Event_In.Packet_Bytes), EP_ESIT_SHIFT);

      --  2. Bulk IN (ACL RX) on BULK_IN_RING_OFFSET.
      Init_Ring (Device_Offset (Slot, BULK_IN_RING_OFFSET));
      Base := (In_DCI + 1) * contextStride;
      Ring := Phys (Device_Offset (Slot, BULK_IN_RING_OFFSET));
      deviceDMA (Slot).inputContext (Base + 1) :=
        Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT)
        or Shift_Left (EP_TYPE_BULK_IN, EP_TYPE_SHIFT)
        or Shift_Left (Unsigned_32 (BT.ACL_In.Packet_Bytes), EP_PACKET_SHIFT);
      deviceDMA (Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
      deviceDMA (Slot).inputContext (Base + 3) := High (Ring);
      deviceDMA (Slot).inputContext (Base + 4) := Unsigned_32 (BT.ACL_In.Packet_Bytes);

      --  3. Bulk OUT (ACL TX) on BULK_OUT_RING_OFFSET.
      Init_Ring (Device_Offset (Slot, BULK_OUT_RING_OFFSET));
      Base := (Out_DCI + 1) * contextStride;
      Ring := Phys (Device_Offset (Slot, BULK_OUT_RING_OFFSET));
      deviceDMA (Slot).inputContext (Base + 1) :=
        Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT)
        or Shift_Left (EP_TYPE_BULK_OUT, EP_TYPE_SHIFT)
        or Shift_Left (Unsigned_32 (BT.ACL_Out.Packet_Bytes), EP_PACKET_SHIFT);
      deviceDMA (Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
      deviceDMA (Slot).inputContext (Base + 3) := High (Ring);
      deviceDMA (Slot).inputContext (Base + 4) := Unsigned_32 (BT.ACL_Out.Packet_Bytes);
      return True;
   end Build_Bluetooth_Configure;

   procedure Commit_Bluetooth
     (Slot          : Device_Index;
      Vendor_ID     : Unsigned_16;
      Product_ID    : Unsigned_16;
      Configuration : USB_Configurations.Configuration)
   is
      BT : USB_Configurations.Bluetooth_Interface renames Configuration.Bluetooth;
   begin
      btSlot := Slot;
      btVID := Vendor_ID;
      btPID := Product_ID;
      btIf := BT.Number;
      btEventDCI := Natural (BT.Event_In.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
      btEventMPS := BT.Event_In.Packet_Bytes;
      btAclInDCI := Natural (BT.ACL_In.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
      btAclInMPS := BT.ACL_In.Packet_Bytes;
      btAclOutDCI := Natural (BT.ACL_Out.Address and USB_ENDPOINT_NUMBER_MASK) * 2;
      btAclOutMPS := BT.ACL_Out.Packet_Bytes;
      btEventRing := R.Fresh_Producer;
      btEventArmed := False;
      btAclInRing := R.Fresh_Producer;
      btAclInArmed := False;
      btAclOutRing := R.Fresh_Producer;
      btEvtHead := 0; btEvtTail := 0; btEvtCount := 0; btEvtDropped := 0;
      btAclHead := 0; btAclTail := 0; btAclCount := 0; btAclDropped := 0;
      btCmdPhase := BT_Cmd_Idle;
      btAclPhase := BT_ACL_Idle;
      btGeneration := btGeneration + 1;
      btGenDirty := True;
      Log ("slot " & D (Natural (Slot)) & " bluetooth ok id=" &
           H16 (Vendor_ID) & ":" & H16 (Product_ID) & " if=" & D (Natural (BT.Number)) &
           " evt=0x" & H8 (BT.Event_In.Address) & "(" & D (btEventMPS) & ")" &
           " acl-in=0x" & H8 (BT.ACL_In.Address) & "(" & D (btAclInMPS) & ")" &
           " acl-out=0x" & H8 (BT.ACL_Out.Address) & "(" & D (btAclOutMPS) & ")");
      Arm_BT_Event_In;
      Arm_BT_ACL_In;
   end Commit_Bluetooth;

   procedure Configure_Bluetooth
     (Slot          : Device_Index;
      S             : XHCI_Topology.Speed;
      Vendor_ID     : Unsigned_16;
      Product_ID    : Unsigned_16;
      Configuration : USB_Configurations.Configuration;
      Result        : out Init_Result)
   is
      Actual : Natural;
      OK     : Boolean;
      Code   : Completion_Code;
      Ignore_Slot : Natural;
      Done   : Boolean;
   begin
      Control_Request (Slot, TYPE_DEVICE_OUT, REQUEST_SET_CONFIGURATION,
                       Unsigned_16 (Configuration.Value), 0, 0, 0, Actual, OK);
      if not OK then
         Result := INIT_CONFIGURE_FAILED;
         return;
      end if;
      if not Build_Bluetooth_Configure (Slot, S, Configuration) then
         Result := INIT_CONFIGURE_FAILED;
         return;
      end if;
      Submit_Command (Input_Command (TRB_CONFIGURE_ENDPOINT, Slot), Code, Ignore_Slot, Done);
      if not Done or else Code /= CC_SUCCESS then
         Log ("slot " & D (Natural (Slot)) & " bluetooth configure-ep fail cc=" & Code_Name (Code), True);
         Result := INIT_CONFIGURE_FAILED;
         return;
      end if;
      Commit_Bluetooth (Slot, Vendor_ID, Product_ID, Configuration);
      Result := INIT_OK;
   end Configure_Bluetooth;

   ---------------------------------------------------------------------------
   --  Slot release (hotplug detach): Disable Slot (4.6.4) then forget it.
   ---------------------------------------------------------------------------
   disablingSlot : Slot_Or_None := 0;

   --  Stop using Slot now; Run_Releases disables it in the controller.
   --  USB MIDI 1.0 & USB Audio Class 1.0/2.0 runtime state
   AUDIO_IN_RING_OFFSET  : constant Unsigned_64 := HID_RING_OFFSET;
   AUDIO_IN_BUF_OFFSET   : constant Unsigned_64 := DESCRIPTOR_OFFSET;
   MIDI_IN_RING_OFFSET   : constant Unsigned_64 := HID_REPORT_OFFSET;
   MIDI_IN_BUF_OFFSET    : constant Unsigned_64 := HID_REPORT_OFFSET + 1024;
   AUDIO_OUT_RING_OFFSET : constant Unsigned_64 := BULK_OUT_RING_OFFSET;
   AUDIO_OUT_BUF_OFFSET  : constant Unsigned_64 := BULK_IN_RING_OFFSET;

   AUDIO_ISOCH_DEPTH  : constant := 8;
   AUDIO_ISOCH_STRIDE : constant := 512;

   midiSlot        : Slot_Or_None := 0;
   midiInDCI       : Natural range 0 .. MAX_DCI := 0;
   midiPacketBytes : Natural range 0 .. 512 := 0;
   midiBulkIn      : R.Producer := R.Fresh_Producer;
   midiArmed       : Boolean := False;
   midiGeneration  : Unsigned_64 := 0;
   midiRingAddr    : System.Address := System.Null_Address;

   audioSlot           : Slot_Or_None := 0;
   audioInDCI          : Natural range 0 .. MAX_DCI := 0;
   audioOutDCI         : Natural range 0 .. MAX_DCI := 0;
   audioInReqBytes     : Natural range 0 .. AUDIO_ISOCH_STRIDE := 0;
   audioOutReqBytes    : Natural range 0 .. AUDIO_ISOCH_STRIDE := 0;
   audioInChannels     : USB_PCM_Decode.Channel_Count := 2;
   audioInSubslot      : USB_PCM_Decode.Subslot_Size := 2;
   audioOutChannels    : USB_PCM_Decode.Channel_Count := 2;
   audioOutSubslot     : USB_PCM_Decode.Subslot_Size := 2;
   audioProtocol       : Unsigned_8 := 0;
   audioGeneration     : Unsigned_64 := 0;
   audioInRing         : R.Producer := R.Fresh_Producer;
   audioOutRing        : R.Producer := R.Fresh_Producer;
   audioInArmed        : Natural := 0;
   audioOutArmed       : Natural := 0;
   audioInNextBuf      : Natural range 0 .. AUDIO_ISOCH_DEPTH - 1 := 0;
   audioOutNextBuf     : Natural range 0 .. AUDIO_ISOCH_DEPTH - 1 := 0;
   audioInBufForTRB    : array (R.Enqueue_Index) of Natural range 0 .. AUDIO_ISOCH_DEPTH - 1 := [others => 0];
   audioInTargetAddr   : System.Address := System.Null_Address;
   audioOutTargetAddr  : System.Address := System.Null_Address;
   mixerOutTargetAddr  : System.Address := System.Null_Address;
   audioInProdState    : VST_Audio_Ring.Block_Rings.Producer :=
     VST_Audio_Ring.Block_Rings.New_Producer;
   audioOutConsState   : VST_Audio_Ring.Block_Rings.Consumer :=
     VST_Audio_Ring.Block_Rings.New_Consumer;
   mixerOutConsState   : VST_Audio_Ring.Block_Rings.Consumer :=
     VST_Audio_Ring.Block_Rings.New_Consumer;
   audioCaptureGain    : USB_PCM_Decode.Gain_Percent := 150;
   audioCaptureRouting : USB_PCM_Decode.Channel_Routing := USB_PCM_Decode.Route_Mono_Mix;
   audioAccum          : VST_Audio_Ring.Audio_Block;
   audioAccumPos       : Natural range 0 .. VST_Audio_Ring.Block_Frames := 0;
   audioOutBlock       : VST_Audio_Ring.Audio_Block;
   audioOutBlockPos    : Natural range 0 .. VST_Audio_Ring.Block_Frames := VST_Audio_Ring.Block_Frames;
   mixerOutBlock       : VST_Audio_Ring.Audio_Block;
   mixerOutBlockPos    : Natural range 0 .. VST_Audio_Ring.Block_Frames := VST_Audio_Ring.Block_Frames;
   audioBlockSeq       : Unsigned_64 := 0;

   ---------------------------------------------------------------------------
   --  USB Video Class 1.1 / 1.5 (Class 0x0E Isochronous IN) runtime state
   --  Reuses the existing 8-page DEVICE_STRIDE with zero DMA layout change:
   --    * EP0_RING_OFFSET (page 2): Probe/Commit & SET_INTERFACE control pipe
   --    * HID_RING_OFFSET (page 3): Isoch IN Transfer Ring
   --    * DESCRIPTOR_OFFSET (page 4): Control transfer DMA bounce buffer
   --    * HID_REPORT_OFFSET .. BULK_IN_RING_OFFSET (pages 5..7, 12 KiB):
   --      4 contiguous 3072 B Isoch IN bounce buffers (supports HS 3x1024 B)
   ---------------------------------------------------------------------------
   VIDEO_IN_RING_OFFSET : constant Unsigned_64 := HID_RING_OFFSET;
   VIDEO_IN_BUF_OFFSET  : constant Unsigned_64 := HID_REPORT_OFFSET;
   VIDEO_ISOCH_DEPTH    : constant := 4;
   VIDEO_ISOCH_STRIDE   : constant := 3_072;
   pragma Compile_Time_Error
     (VIDEO_ISOCH_DEPTH * VIDEO_ISOCH_STRIDE > 3 * 4096,
      "UVC Isoch bounce buffers must fit in pages 5..7 of DEVICE_STRIDE");

   type Video_Ctrl_Phase is
     (VC_Idle, VC_Running, VC_Recover_Reset, VC_Recover_Dequeue, VC_Finished, VC_Faulted);

   videoSlot           : Slot_Or_None := 0;
   videoSpeed          : XHCI_Topology.Speed := XHCI_Topology.High_Speed;
   videoVID            : Unsigned_16 := 0;
   videoPID            : Unsigned_16 := 0;
   videoVCIf           : Unsigned_8 := 0;
   videoVSIf           : Unsigned_8 := 0;
   videoActiveAlt      : Unsigned_8 := 0;
   videoStreaming      : Boolean := False;
   videoGeneration     : Unsigned_64 := 0;
   videoInDCI          : Natural range 0 .. MAX_DCI := 0;
   videoConfiguredDCI  : Natural range 0 .. MAX_DCI := 0;
   videoInReqBytes     : Natural range 0 .. VIDEO_ISOCH_STRIDE := 0;
   videoInRing         : R.Producer := R.Fresh_Producer;
   videoInArmed        : Natural := 0;
   videoInNextBuf      : Natural range 0 .. VIDEO_ISOCH_DEPTH - 1 := 0;
   videoInBufForTRB    : array (R.Enqueue_Index) of Natural range 0 .. VIDEO_ISOCH_DEPTH - 1 := [others => 0];
   videoRingAddr       : System.Address := System.Null_Address;
   videoRingProd       : UVC_Packet_Ring.Packet_Rings.Producer :=
     UVC_Packet_Ring.Packet_Rings.New_Producer;
   videoPacketSeq      : Unsigned_64 := 0;
   videoPacketScratch  : UVC_Packet_Ring.Video_Packet;

   videoConfigDesc     : array (0 .. USB_Configurations.Maximum_Descriptor_Bytes - 1) of Unsigned_8 := [others => 0];
   videoConfigDescLen  : Natural range 0 .. USB_Configurations.Maximum_Descriptor_Bytes := 0;

   videoCtrl           : Control_Transfer;
   videoCtrlPhase      : Video_Ctrl_Phase := VC_Idle;
   videoCtrlActual     : Natural := 0;
   videoCtrlDeadline   : Unsigned_64 := 0;
   videoRecoverIssued  : Boolean := False;

   ---------------------------------------------------------------------------
   --  Hubs (USB 2.0 and USB 3.0 SuperSpeed): runtime status-change tracking
   ---------------------------------------------------------------------------
   Max_Tracked_Hubs : constant := 16;
   MAX_HUB_PORTS    : constant := 16;
   subtype Hub_Index is Positive range 1 .. Max_Tracked_Hubs;
   subtype Hub_Or_None is Natural range 0 .. Max_Tracked_Hubs;
   subtype Hub_Port_Slot_Index is Positive range 1 .. MAX_HUB_PORTS;
   type Hub_Child_Slots is array (Hub_Port_Slot_Index) of Slot_Or_None;

   type Hub_State is record
      Active         : Boolean := False;
      Slot           : Slot_Or_None := 0;
      Path           : XHCI_Topology.Path;
      Kind           : USB_Hubs.Hub_Kind := USB_Hubs.USB2_Hub;
      Ports          : Natural range 0 .. 255 := 0;
      Power_Delay_MS : Natural range 0 .. 510 := 0;
      Intr_DCI       : Natural range 0 .. MAX_DCI := 0;
      Intr_Packet    : Natural range 0 .. HID_REPORT_STRIDE := 0;
      Intr_Ring      : R.Producer := R.Fresh_Producer;
      Intr_Armed     : Boolean := False;
      Pending_Ports  : Unsigned_32 := 0;
      Child_Slot     : Hub_Child_Slots := [others => 0];
   end record;
   hubs : array (Hub_Index) of Hub_State;

   type Hub_Work_Step is
     (Hub_Work_Idle,
      Hub_Work_Status,
      Hub_Work_Clear,
      Hub_Work_Debounce,
      Hub_Work_Power,
      Hub_Work_Power_Wait,
      Hub_Work_Reset,
      Hub_Work_Reset_Wait,
      Hub_Work_Recovery_Wait);
   type Hub_Work_State is record
      Step            : Hub_Work_Step := Hub_Work_Idle;
      Hub             : Hub_Or_None := 0;
      Port            : Natural range 0 .. MAX_HUB_PORTS := 0;
      Issued          : Boolean := False;
      Status          : Unsigned_16 := 0;
      Change          : Unsigned_16 := 0;
      Clear_Mask      : Unsigned_16 := 0;
      Clear_Feature   : Unsigned_16 := 0;
      Reset_Feature   : Unsigned_16 := HUB_PORT_RESET;
      Polls           : Natural := 0;
      Debounced       : Boolean := False;
      Powered_Once    : Boolean := False;
      Reset_Done      : Boolean := False;
      Warm_Reset_Done : Boolean := False;
      Wait_Until      : Unsigned_64 := 0;
      Control         : Control_Transfer;
   end record;
   hubWork : Hub_Work_State;

   function Build_Hub_Configure
     (Slot : Device_Index; Path : XHCI_Topology.Path;
      Hub  : USB_Hubs.Descriptor; Item : USB_Configurations.Hub_Interface)
     return Boolean
   is
      S : constant XHCI_Topology.Speed := XHCI_Topology.Device_Speed (Path);
      Intr_DCI : constant Natural :=
        Natural (Item.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
      Packet : constant Natural :=
        Natural'Min (Item.Input.Packet_Bytes, HID_REPORT_STRIDE);
      Stride : constant Natural := contextStride;
      Base : Natural;
      Ring : Unsigned_64;
      Exponent : Unsigned_32;
   begin
      if Intr_DCI not in 2 .. MAX_DCI or else Packet = 0 then
         return False;
      end if;
      Begin_Configure (Slot, Shift_Left (1, Intr_DCI), Intr_DCI);
      --  xHCI 6.2.2: Hub = 1, Number of Ports = bNbrPorts; MTT = 0 and TTT = 0
      --  for SuperSpeed hubs (no Transaction Translators).
      deviceDMA (Slot).inputContext (Stride) :=
        (deviceDMA (Slot).inputContext (Stride) and not SLOT_MTT) or SLOT_HUB;
      deviceDMA (Slot).inputContext (Stride + 1) :=
        (deviceDMA (Slot).inputContext (Stride + 1) and LOW_24_BITS) or
        Shift_Left (Unsigned_32 (Hub.Ports), SLOT_PORTS_SHIFT);
      if S = XHCI_Topology.High_Speed then
         deviceDMA (Slot).inputContext (Stride + 2) :=
           (deviceDMA (Slot).inputContext (Stride + 2) and not SLOT_TT_THINK_MASK) or
           Shift_Left (Unsigned_32 (Hub.TT_Think_Time), SLOT_TT_THINK_SHIFT);
      elsif S = XHCI_Topology.Super_Speed then
         deviceDMA (Slot).inputContext (Stride + 2) :=
           deviceDMA (Slot).inputContext (Stride + 2) and not SLOT_TT_THINK_MASK;
      end if;
      --  Configure the hub's status-change Interrupt IN endpoint (6.2.3).
      Init_Ring (Device_Offset (Slot, HID_RING_OFFSET));
      Base := (Intr_DCI + 1) * Stride;
      Ring := Phys (Device_Offset (Slot, HID_RING_OFFSET));
      Exponent := Interrupt_Interval (S, Item.Input.Interval);
      deviceDMA (Slot).inputContext (Base) := Shift_Left (Exponent, EP_INTERVAL_SHIFT);
      deviceDMA (Slot).inputContext (Base + 1) :=
        Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT) or
        Shift_Left (EP_TYPE_INTERRUPT_IN, EP_TYPE_SHIFT) or
        Shift_Left (Unsigned_32 (Packet), EP_PACKET_SHIFT);
      deviceDMA (Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
      deviceDMA (Slot).inputContext (Base + 3) := High (Ring);
      deviceDMA (Slot).inputContext (Base + 4) :=
        Unsigned_32 (Packet) or Shift_Left (Unsigned_32 (Packet), EP_ESIT_SHIFT);
      return True;
   end Build_Hub_Configure;

   procedure Register_Hub
     (Slot : Device_Index; Path : XHCI_Topology.Path;
      Hub  : USB_Hubs.Descriptor; Item : USB_Configurations.Hub_Interface;
      Idx  : out Hub_Or_None)
   is
      Intr_DCI : constant Natural :=
        Natural (Item.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
      Packet : constant Natural :=
        Natural'Min (Item.Input.Packet_Bytes, HID_REPORT_STRIDE);
   begin
      Idx := 0;
      for I in Hub_Index loop
         if not hubs (I).Active then
            hubs (I) :=
              (Active         => True,
               Slot           => Slot,
               Path           => Path,
               Kind           => Hub.Kind,
               Ports          => Hub.Ports,
               Power_Delay_MS => Hub.Power_Delay_MS,
               Intr_DCI       => Intr_DCI,
               Intr_Packet    => Packet,
               Intr_Ring      => R.Fresh_Producer,
               Intr_Armed     => False,
               Pending_Ports  => 0,
               Child_Slot     => [others => 0]);
            Idx := I;
            return;
         end if;
      end loop;
   end Register_Hub;

   procedure Queue_Hub_Interrupt (I : Hub_Index) is
      H : Hub_State renames hubs (I);
      Index : constant R.Enqueue_Index := H.Intr_Ring.Tail;
      Buffer : constant Unsigned_64 :=
        Device_Offset (H.Slot, HID_REPORT_OFFSET) + Unsigned_64 (Index) * HID_REPORT_STRIDE;
      Ignore_Pointer : Unsigned_64;
   begin
      if not H.Active or else H.Slot = 0 or else H.Intr_DCI = 0 or else H.Intr_Packet = 0 then
         return;
      end if;
      for B in 0 .. HID_REPORT_STRIDE - 1 loop
         Write8 (DMA (Buffer), Storage_Offset (B), 0);
      end loop;
      Enqueue (Device_Offset (H.Slot, HID_RING_OFFSET), H.Intr_Ring,
        (ParameterLo => Low (Phys (Buffer)), ParameterHi => High (Phys (Buffer)),
         Status => Unsigned_32 (H.Intr_Packet),
         Control => Type_Field (TRB_NORMAL) or TRB_IOC or TRB_ISP), Ignore_Pointer);
      Ring_Doorbell (H.Slot, Unsigned_32 (H.Intr_DCI));
   end Queue_Hub_Interrupt;

   procedure Arm_Hub_Interrupt (I : Hub_Index) is
   begin
      if hubs (I).Active and then not hubs (I).Intr_Armed then
         hubs (I).Intr_Armed := True;
         Queue_Hub_Interrupt (I);
      end if;
   end Arm_Hub_Interrupt;

   procedure Retire_Slot (Slot : Device_Index) is
   begin
      slotRetired (Slot) := True;
      XHCI_Completions.Clear_Slot (mailboxStore.all, Slot);
      for I in Hub_Index loop
         if hubs (I).Active then
            if hubs (I).Slot = Slot then
               declare
                  Children : constant Hub_Child_Slots := hubs (I).Child_Slot;
               begin
                  if hubWork.Step /= Hub_Work_Idle and then hubWork.Hub = I then
                     hubWork := (others => <>);
                  end if;
                  hubs (I) := (others => <>);
                  for P in Children'Range loop
                     if Children (P) /= 0 and then not slotRetired (Children (P)) then
                        Retire_Slot (Children (P));
                     end if;
                  end loop;
               end;
            else
               for P in Hub_Port_Slot_Index loop
                  if hubs (I).Child_Slot (P) = Slot then
                     hubs (I).Child_Slot (P) := 0;
                  end if;
               end loop;
            end if;
         end if;
      end loop;
      for K in Pipe_Kind loop
         if pipes (K).Slot = Slot then
            if command.Busy and then command.Owner = Owner_Of (K) then
               command.Owner := Orphan_Owner;
            end if;
            if K = Consumer_Pipe then
               consumerLayout := USB_Consumer_Report.Empty_Layout;
            end if;
            pipes (K) := (others => <>);
         end if;
      end loop;
      if units (Slot).Present then
         if bulkSlot = Slot and then Bulk_Active then
            Fault_Bulk (CC_INVALID, "device gone");
         end if;
         units (Slot) := (others => <>);
         if storageSlot = Slot then
            storageSlot := 0;
            if bulkOwner = Optical_Owner then
               bulkPhase := Bulk_Faulted;
            end if;
            opticalBlocks := 0;
         end if;
         if probe.Active and then probe.Slot = Slot then
            probe := (others => <>);
         end if;
         if recovery.Step /= Recovery_Idle and then recovery.Slot = Slot then
            if command.Busy and then command.Owner = Storage_Owner then
               command.Owner := Orphan_Owner;
            end if;
            recovery := (others => <>);
         end if;
         Disk_Lost (Slot, "detached");
         --  The slot may take a new device: its disk record starts over
         --  (the unit is never given again; a Gone owed stays in reports).
         if cmd.Slot = Slot then
            cmd.Slot := 0;
         end if;
         disks (Slot) := (others => <>);
      end if;
      if ccidSlot = Slot then
         if command.Busy and then command.Owner = CCID_Owner then
            command.Owner := Orphan_Owner;
         end if;
         ccidRecoverIssued := False;
         ccidSlot := 0;
         ccidInDCI := 0;
         ccidOutDCI := 0;
         ccidPacketBytes := 0;
         ccidGeneration := ccidGeneration + 1;
         if ccidPhase in CCID_Running_Out | CCID_Running_In | CCID_Recover_Stop | CCID_Recover_Dequeue then
            ccidPhase := CCID_Faulted;
         end if;
         Log ("slot " & D (Natural (Slot)) & " ccid detached");
      end if;
      if fidoSlot = Slot then
         if command.Busy and then command.Owner = FIDO_Owner then
            command.Owner := Orphan_Owner;
         end if;
         fidoRecoverIssued := False;
         fidoSlot := 0;
         fidoInDCI := 0;
         fidoOutDCI := 0;
         fidoPacketBytes := 0;
         fidoGeneration := fidoGeneration + 1;
         if fidoPhase in FIDO_Running_Out | FIDO_Running_In | FIDO_Recover_Stop | FIDO_Recover_Dequeue then
            fidoPhase := FIDO_Faulted;
         end if;
         Log ("slot " & D (Natural (Slot)) & " fido detached");
      end if;
      if midiSlot = Slot then
         midiSlot := 0;
         midiInDCI := 0;
         midiPacketBytes := 0;
         midiArmed := False;
         midiGeneration := midiGeneration + 1;
         Log ("slot " & D (Natural (Slot)) & " usb-midi detached");
      end if;
      if audioSlot = Slot then
         audioSlot := 0;
         audioInDCI := 0;
         audioOutDCI := 0;
         audioInArmed := 0;
         audioOutArmed := 0;
         audioAccumPos := 0;
         audioGeneration := audioGeneration + 1;
         Log ("slot " & D (Natural (Slot)) & " usb-audio detached");
      end if;
      if hidPowerSlot = Slot then
         if command.Busy and then command.Owner = HID_Power_Owner then
            command.Owner := Orphan_Owner;
         end if;
         hidPowerRecoverIssued := False;
         hidPowerSlot := 0;
         hidPowerVID := 0;
         hidPowerPID := 0;
         hidPowerIf := 0;
         hidPowerInDCI := 0;
         hidPowerPacketBytes := 0;
         hidPowerReportDescBytes := 0;
         hidPowerIntrArmed := False;
         hidPowerQHead := 0;
         hidPowerQTail := 0;
         hidPowerQCount := 0;
         hidPowerGeneration := hidPowerGeneration + 1;
         hidPowerGenDirty := True;
         if hidPowerCtrlPhase in HP_Running | HP_Recover_Reset | HP_Recover_Dequeue then
            hidPowerCtrl.Active := False;
            hidPowerCtrlPhase := HP_Faulted;
         end if;
         Log ("slot " & D (Natural (Slot)) & " hid-power detached");
      end if;
      if videoSlot = Slot then
         if command.Busy and then command.Owner = Video_Owner then
            command.Owner := Orphan_Owner;
         end if;
         videoRecoverIssued := False;
         videoSlot := 0;
         videoVID := 0;
         videoPID := 0;
         videoVCIf := 0;
         videoVSIf := 0;
         videoActiveAlt := 0;
         videoStreaming := False;
         videoInDCI := 0;
         videoConfiguredDCI := 0;
         videoInReqBytes := 0;
         videoInArmed := 0;
         videoConfigDescLen := 0;
         videoGeneration := videoGeneration + 1;
         if videoCtrlPhase in VC_Running | VC_Recover_Reset | VC_Recover_Dequeue then
            videoCtrl.Active := False;
            videoCtrlPhase := VC_Faulted;
         end if;
         Log ("slot " & D (Natural (Slot)) & " usb-video detached");
      end if;
      if btSlot = Slot then
         if command.Busy and then command.Owner = BT_Owner then
            command.Owner := Orphan_Owner;
         end if;
         btCmdRecoverSent := False;
         btAclRecoverSent := False;
         btSlot := 0;
         btVID := 0;
         btPID := 0;
         btIf := 0;
         btEventDCI := 0; btEventMPS := 0; btEventArmed := False;
         btAclInDCI := 0; btAclInMPS := 0; btAclInArmed := False;
         btAclOutDCI := 0; btAclOutMPS := 0;
         btEvtHead := 0; btEvtTail := 0; btEvtCount := 0;
         btAclHead := 0; btAclTail := 0; btAclCount := 0;
         btGeneration := btGeneration + 1;
         btGenDirty := True;
         if btCmdPhase in BT_Cmd_Running | BT_Cmd_Recover_Reset | BT_Cmd_Recover_Dequeue then
            btCmdCtrl.Active := False;
            btCmdPhase := BT_Cmd_Faulted;
         end if;
         if btAclPhase in BT_ACL_Running | BT_ACL_Recover_Stop | BT_ACL_Recover_Dequeue then
            btAclPhase := BT_ACL_Faulted;
         end if;
         Log ("slot " & D (Natural (Slot)) & " bluetooth detached");
      end if;
   end Retire_Slot;

   procedure Free_Slot (Slot : Device_Index) is
   begin
      if slotInventory (Slot).Present then
         slotInventory (Slot).Present := False;
         slotInventory (Slot).Dirty   := True;
      end if;
      dcbaa (Slot) := 0;
      ep0State (Slot) := (others => <>);
      slotPort (Slot) := 0;
      slotRetired (Slot) := False;
      XHCI_Completions.Clear_Slot (mailboxStore.all, Slot);
   end Free_Slot;

   function Slots_Of (Port : Root_Port_Number) return Natural is
      Count : Natural := 0;
   begin
      for S in 1 .. enabledSlots loop
         if slotPort (S) = Port then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Slots_Of;

   ---------------------------------------------------------------------------
   --  Boot enumeration (bounded; before the bring-up report to devmgr)
   ---------------------------------------------------------------------------
   procedure Disable_Slot_Now (Slot : Device_Index) is
      Code : Completion_Code;
      Ignore_Slot : Natural;
      Done : Boolean;
   begin
      Retire_Slot (Slot);
      Submit_Command (Command_TRB (TRB_DISABLE_SLOT, Slot), Code, Ignore_Slot, Done);
      Log ("slot " & D (Natural (Slot)) & " disable " & (if Done then "ok" else "fail") &
           " cc=" & Code_Name (Code), not Done);
      Free_Slot (Slot);
   end Disable_Slot_Now;

   procedure Enumerate_Device
     (Path : XHCI_Topology.Path; Result : out Init_Result;
      Allocated_Slot : out Slot_Or_None);

   --  Configure a USB 2.0 or USB 3.0 SuperSpeed hub at Slot and enumerate its
   --  connected children (boot).
   procedure Enumerate_Hub
     (Slot : Device_Index; Path : XHCI_Topology.Path;
      Configuration : USB_Configurations.Configuration; Result : out Init_Result)
   is
      use type USB_Hubs.Decode_Result;
      use type USB_Hubs.Hub_Kind;
      use type USB_Hubs.Power_Mode;
      use type USB_Hubs.Port_Action;
      use type XHCI_Topology.Attach_Result;
      Is_SS : constant Boolean :=
        XHCI_Topology.Device_Speed (Path) = XHCI_Topology.Super_Speed;
      Hub : USB_Hubs.Descriptor;
      Decoded : USB_Hubs.Decode_Result;
      Status : Unsigned_16 := 0;
      Change : Unsigned_16 := 0;
      Actual : Natural;
      OK : Boolean;
      Code : Completion_Code;
      Ignore_Slot : Natural;
      Done : Boolean;
      Child_Path : XHCI_Topology.Path;
      Attached : XHCI_Topology.Attach_Result;
      Child_Result : Init_Result;
      Child_Slot : Slot_Or_None;
      Hub_Idx : Hub_Or_None := 0;
      Ignore : Unsigned_64;

      function Read_Hub_Port (Port : Positive) return Boolean is
      begin
         Control_Request (Slot, TYPE_CLASS_OTHER_IN, REQUEST_GET_STATUS, 0, Unsigned_16 (Port),
                          HUB_PORT_STATUS_BYTES, Descriptor_Buffer (Slot), Actual, OK);
         if not OK or else Actual /= HUB_PORT_STATUS_BYTES then return False; end if;
         Status := Unsigned_16 (deviceDMA (Slot).descriptorBytes (0)) or
           Shift_Left (Unsigned_16 (deviceDMA (Slot).descriptorBytes (1)), 8);
         Change := Unsigned_16 (deviceDMA (Slot).descriptorBytes (2)) or
           Shift_Left (Unsigned_16 (deviceDMA (Slot).descriptorBytes (3)), 8);
         return True;
      end Read_Hub_Port;

      procedure Clear_Port_Changes (Port : Positive; Clear_OK : out Boolean) is
         Mask : Unsigned_16 := Change;
         Feature : Unsigned_16;
         Found : Boolean;
      begin
         Clear_OK := True;
         loop
            USB_Hubs.Next_Change_Feature (Mask, Hub.Kind, Feature, Found);
            exit when not Found;
            Control_Request (Slot, TYPE_CLASS_OTHER_OUT, REQUEST_CLEAR_FEATURE, Feature,
                             Unsigned_16 (Port), 0, 0, Actual, OK);
            if not OK then
               Clear_OK := False;
               return;
            end if;
         end loop;
      end Clear_Port_Changes;

      procedure Poll_Reset_Done (Port : Positive; Stop_Action : USB_Hubs.Port_Action;
                                 Read_OK : out Boolean) is
      begin
         Read_OK := True;
         for Attempt in 1 .. Hub_Reset_Polls loop
            Ignore := CuBit.Waits.Sleep_For (Hub_Reset_Poll_Ms);
            if not Read_Hub_Port (Port) then
               Read_OK := False;
               return;
            end if;
            exit when USB_Hubs.Action (Status, Hub.Kind) /= USB_Hubs.Resetting
              and then USB_Hubs.Action (Status, Hub.Kind) /= Stop_Action;
         end loop;
      end Poll_Reset_Done;
   begin
      Control_Request (Slot, TYPE_DEVICE_OUT, REQUEST_SET_CONFIGURATION,
                       Unsigned_16 (Configuration.Value), 0, 0, 0, Actual, OK);
      if not OK then Result := INIT_CONFIGURE_FAILED; return; end if;
      Control_Request
        (Slot, TYPE_CLASS_DEVICE_IN, REQUEST_GET_DESCRIPTOR,
         (if Is_SS then DESCRIPTOR_SS_HUB else DESCRIPTOR_HUB), 0,
         (if Is_SS then SS_HUB_DESCRIPTOR_BYTES else HUB_DESCRIPTOR_MAXIMUM),
         Descriptor_Buffer (Slot), Actual, OK);
      if not OK or else Actual not in HUB_DESCRIPTOR_MINIMUM .. HUB_DESCRIPTOR_MAXIMUM then
         Log ("slot " & D (Natural (Slot)) & " hub fail get-desc cc=" &
              Code_Name (lastControlCode) & " bytes=" & D (Actual), True);
         Result := INIT_DESCRIPTOR_FAILED; return;
      end if;
      declare
         Data : USB_Hubs.Bytes (1 .. Actual);
      begin
         for I in Data'Range loop
            Data (I) := deviceDMA (Slot).descriptorBytes (I - 1);
         end loop;
         USB_Hubs.Decode (Data, Hub, Decoded);
      end;
      if Decoded /= USB_Hubs.Decoded
        or else (Hub.Kind = USB_Hubs.SuperSpeed_Hub) /= Is_SS
        or else (not Is_SS and then Configuration.Hub.Protocol = HUB_PROTOCOL_MULTI_TT)
      then
         Log ("slot " & D (Natural (Slot)) & " hub fail unsupported descriptor bytes=" & D (Actual) &
              " protocol=" & D (Natural (Configuration.Hub.Protocol)), True);
         Result := INIT_DESCRIPTOR_FAILED; return;
      end if;
      if Is_SS then
         if XHCI_Topology.Depth (Path) > HUB_MAX_SS_DEPTH then
            Log ("slot " & D (Natural (Slot)) & " hub fail depth=" &
                 D (Natural (XHCI_Topology.Depth (Path))), True);
            Result := INIT_CONFIGURE_FAILED; return;
         end if;
         --  USB 3.2 10.16.2.9: SET_HUB_DEPTH before powering/resetting downstream ports.
         Control_Request (Slot, TYPE_CLASS_DEVICE_OUT, HUB_REQUEST_SET_DEPTH,
                          Unsigned_16 (XHCI_Topology.Depth (Path)), 0, 0, 0, Actual, OK);
         if not OK then
            Log ("slot " & D (Natural (Slot)) & " hub fail set-depth cc=" &
                 Code_Name (lastControlCode), True);
            Result := INIT_CONFIGURE_FAILED; return;
         end if;
      end if;
      --  Tell the controller this slot routes downstream traffic (6.2.2) and
      --  configure its status-change interrupt endpoint (6.2.3).
      if not Build_Hub_Configure (Slot, Path, Hub, Configuration.Hub) then
         Result := INIT_CONFIGURE_FAILED; return;
      end if;
      Submit_Command (Input_Command (TRB_CONFIGURE_ENDPOINT, Slot), Code, Ignore_Slot, Done);
      if not Done or else Code /= CC_SUCCESS then
         Log ("slot " & D (Natural (Slot)) & " hub configure-ep fail cc=" & Code_Name (Code), True);
         Result := INIT_CONFIGURE_FAILED; return;
      end if;
      Log ("slot " & D (Natural (Slot)) & " hub ok kind=" &
           (if Is_SS then "ss" else "usb2") & " ports=" & D (Hub.Ports) &
           " depth=" & D (Natural (XHCI_Topology.Depth (Path))) &
           " ep=0x" & H8 (Configuration.Hub.Input.Address) &
           " mps=" & D (Configuration.Hub.Input.Packet_Bytes));
      if Hub.Power /= USB_Hubs.Always_On or else Is_SS then
         for Port in 1 .. Hub.Ports loop
            Control_Request (Slot, TYPE_CLASS_OTHER_OUT, REQUEST_SET_FEATURE, HUB_PORT_POWER,
                             Unsigned_16 (Port), 0, 0, Actual, OK);
            if not OK then Result := INIT_CONFIGURE_FAILED; return; end if;
         end loop;
      end if;
      Ignore := CuBit.Waits.Sleep_For (Unsigned_64 (Natural'Max (Hub.Power_Delay_MS, Hub_Power_Good_Ms)));
      Register_Hub (Slot, Path, Hub, Configuration.Hub, Hub_Idx);
      for Port in 1 .. Hub.Ports loop
         if not Read_Hub_Port (Port) then Result := INIT_DESCRIPTOR_FAILED; return; end if;
         if USB_Hubs.Action (Status, Hub.Kind) = USB_Hubs.Resetting then
            --  SuperSpeed links may still be finishing Polling/Recovery right after PORT_POWER.
            Poll_Reset_Done (Port, USB_Hubs.Resetting, OK);
            if not OK then Result := INIT_DESCRIPTOR_FAILED; return; end if;
         end if;
         if USB_Hubs.Action (Status, Hub.Kind) = USB_Hubs.Warm_Reset_Required then
            Control_Request (Slot, TYPE_CLASS_OTHER_OUT, REQUEST_SET_FEATURE, HUB_BH_PORT_RESET,
                             Unsigned_16 (Port), 0, 0, Actual, OK);
            if not OK then Result := INIT_CONFIGURE_FAILED; return; end if;
            Poll_Reset_Done (Port, USB_Hubs.Warm_Reset_Required, OK);
            if not OK then Result := INIT_DESCRIPTOR_FAILED; return; end if;
         elsif USB_Hubs.Action (Status, Hub.Kind) = USB_Hubs.Reset_Required then
            Control_Request (Slot, TYPE_CLASS_OTHER_OUT, REQUEST_SET_FEATURE, HUB_PORT_RESET,
                             Unsigned_16 (Port), 0, 0, Actual, OK);
            if not OK then Result := INIT_CONFIGURE_FAILED; return; end if;
            Poll_Reset_Done (Port, USB_Hubs.Reset_Required, OK);
            if not OK then Result := INIT_DESCRIPTOR_FAILED; return; end if;
            if Is_SS and then USB_Hubs.Action (Status, Hub.Kind) = USB_Hubs.Warm_Reset_Required then
               Control_Request (Slot, TYPE_CLASS_OTHER_OUT, REQUEST_SET_FEATURE, HUB_BH_PORT_RESET,
                                Unsigned_16 (Port), 0, 0, Actual, OK);
               if not OK then Result := INIT_CONFIGURE_FAILED; return; end if;
               Poll_Reset_Done (Port, USB_Hubs.Warm_Reset_Required, OK);
               if not OK then Result := INIT_DESCRIPTOR_FAILED; return; end if;
            end if;
         end if;
         Clear_Port_Changes (Port, OK);
         if not OK then Result := INIT_CONFIGURE_FAILED; return; end if;
         if USB_Hubs.Action (Status, Hub.Kind) /= USB_Hubs.Disconnected then
            Log ("slot " & D (Natural (Slot)) & " hub port " & D (Port) & " status=0x" &
                 H16 (Status) & " change=0x" & H16 (Change) & " action=" &
                 D (Natural (USB_Hubs.Port_Action'Pos (USB_Hubs.Action (Status, Hub.Kind)))));
         end if;
         if USB_Hubs.Action (Status, Hub.Kind) = USB_Hubs.Ready then
            Ignore := CuBit.Waits.Sleep_For (PM.Reset_Recovery_Ms);
            XHCI_Topology.Child
              (Path, Slot, Port, USB_Hubs.Rate (Status, Hub.Kind), Child_Path, Attached);
            if Attached /= XHCI_Topology.Attached then
               Log ("slot " & D (Natural (Slot)) & " hub port " & D (Port) &
                    " skip child topology-err", True);
            else
               --  Address this child before resetting any sibling.
               Enumerate_Device (Child_Path, Child_Result, Child_Slot);
               if Child_Result = INIT_OK and then Child_Slot /= 0
                 and then Hub_Idx /= 0 and then Port <= MAX_HUB_PORTS
               then
                  hubs (Hub_Idx).Child_Slot (Port) := Child_Slot;
               end if;
               if Child_Result in INIT_COMMAND_TIMEOUT | INIT_COMMAND_FAILED then
                  Result := Child_Result; return;
               end if;
            end if;
         end if;
      end loop;
      Result := INIT_OK;
   end Enumerate_Hub;

   --  The input context adding Storage's bulk endpoints to Slot (4.6.6).
   --  False: a transport this driver does not run (full speed, or packet
   --  sizes the speed does not allow).
   function Build_Storage_Configure
     (Slot : Device_Index; S : XHCI_Topology.Speed;
      Storage : USB_Configurations.Storage_Interface) return Boolean
   is
      In_DCI : constant Natural := Natural (Storage.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
      Out_DCI : constant Natural := Natural (Storage.Output.Address and USB_ENDPOINT_NUMBER_MASK) * 2;
      Super_Packet : constant := 1024;
      High_Packet : constant := 512;
      procedure Add_Endpoint (DCI : Natural; EP : USB_Configurations.Endpoint;
                              EP_Type : Unsigned_32; Ring_Page : Unsigned_64) is
         Base : constant Natural := (DCI + 1) * contextStride;
         Ring : constant Unsigned_64 := Phys (Device_Offset (Slot, Ring_Page));
      begin
         Init_Ring (Device_Offset (Slot, Ring_Page));
         deviceDMA (Slot).inputContext (Base + 1) :=
           Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT) or Shift_Left (EP_Type, EP_TYPE_SHIFT) or
           Shift_Left (Unsigned_32 (EP.Packet_Bytes), EP_PACKET_SHIFT);
         deviceDMA (Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
         deviceDMA (Slot).inputContext (Base + 3) := High (Ring);
         deviceDMA (Slot).inputContext (Base + 4) := BULK_AVERAGE_TRB;
      end Add_Endpoint;
   begin
      if S not in XHCI_Topology.High_Speed | XHCI_Topology.Super_Speed or else
        Storage.Input.Packet_Bytes /= (if S = XHCI_Topology.High_Speed then High_Packet else Super_Packet)
        or else Storage.Output.Packet_Bytes /= Storage.Input.Packet_Bytes
      then
         return False;
      end if;
      Begin_Configure (Slot, Shift_Left (1, In_DCI) or Shift_Left (1, Out_DCI), Natural'Max (In_DCI, Out_DCI));
      Add_Endpoint (In_DCI, Storage.Input, EP_TYPE_BULK_IN, BULK_IN_RING_OFFSET);
      Add_Endpoint (Out_DCI, Storage.Output, EP_TYPE_BULK_OUT, BULK_OUT_RING_OFFSET);
      return True;
   end Build_Storage_Configure;

   --  Slot's bulk endpoints are configured: a storage unit to probe.
   procedure Commit_Storage (Slot : Device_Index; Storage : USB_Configurations.Storage_Interface) is
   begin
      units (Slot) :=
        (Present => True,
         In_DCI => Natural (Storage.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1,
         Out_DCI => Natural (Storage.Output.Address and USB_ENDPOINT_NUMBER_MASK) * 2,
         In_Address => Storage.Input.Address,
         Out_Address => Storage.Output.Address,
         Interface_Number => Storage.Number,
         Bulk_In => R.Fresh_Producer,
         Bulk_Out => R.Fresh_Producer,
         Broken => False,
         Last_LUN => 0,
         Needs_Probe => False);
      Log ("slot " & D (Natural (Slot)) & " storage ok if=" & D (Natural (Storage.Number)) &
           " in=0x" & H8 (Storage.Input.Address) & " out=0x" & H8 (Storage.Output.Address));
   end Commit_Storage;

   procedure Configure_Storage
     (Slot : Device_Index; S : XHCI_Topology.Speed;
      Configuration : USB_Configurations.Configuration; Result : out Init_Result)
   is
      Actual : Natural;
      OK : Boolean;
      Code : Completion_Code;
      Ignore_Slot : Natural;
      Done : Boolean;
   begin
      Control_Request (Slot, TYPE_DEVICE_OUT, REQUEST_SET_CONFIGURATION,
                       Unsigned_16 (Configuration.Value), 0, 0, 0, Actual, OK);
      if not OK or else not Build_Storage_Configure (Slot, S, Configuration.Storage) then
         Result := INIT_CONFIGURE_FAILED; return;
      end if;
      Submit_Command (Input_Command (TRB_CONFIGURE_ENDPOINT, Slot), Code, Ignore_Slot, Done);
      if not Done or else Code /= CC_SUCCESS then
         Log ("slot " & D (Natural (Slot)) & " configure-ep fail cc=" & Code_Name (Code), True);
         Result := INIT_CONFIGURE_FAILED; return;
      end if;
      Commit_Storage (Slot, Configuration.Storage);
      Result := INIT_OK;
   end Configure_Storage;

   function Build_Security_Key_Configure
     (Slot : Device_Index; S : XHCI_Topology.Speed;
      Configuration : USB_Configurations.Configuration;
      Use_CCID, Use_FIDO : Boolean) return Boolean
   is
      CCID : USB_Configurations.CCID_Interface renames Configuration.CCID;
      FIDO : USB_Configurations.FIDO_Interface renames Configuration.FIDO;
      Add_Flags : Unsigned_32 := 0;
      Max_D     : Natural := 0;
      CCID_In_DCI, CCID_Out_DCI : Natural := 0;
      FIDO_In_DCI, FIDO_Out_DCI : Natural := 0;
      CCID_Packet_OK : constant Boolean :=
        not Use_CCID or else
        (case S is
           when XHCI_Topology.Full_Speed =>
             CCID.Input.Packet_Bytes in 8 .. 64
             and then CCID.Output.Packet_Bytes in 8 .. 64,
           when XHCI_Topology.High_Speed =>
             CCID.Input.Packet_Bytes = 512 and then CCID.Output.Packet_Bytes = 512,
           when XHCI_Topology.Super_Speed =>
             CCID.Input.Packet_Bytes = 1024 and then CCID.Output.Packet_Bytes = 1024,
           when XHCI_Topology.Low_Speed => False);
      FIDO_Packet_OK : constant Boolean :=
        not Use_FIDO or else
        (S /= XHCI_Topology.Low_Speed
         and then FIDO.Input.Packet_Bytes = 64
         and then FIDO.Output.Packet_Bytes = 64);

      procedure Add_Bulk_Endpoint (DCI : Natural; EP : USB_Configurations.Endpoint;
                                   EP_Type : Unsigned_32; Ring_Page : Unsigned_64) is
         Base : constant Natural := (DCI + 1) * contextStride;
         Ring : constant Unsigned_64 := Phys (Device_Offset (Slot, Ring_Page));
      begin
         Init_Ring (Device_Offset (Slot, Ring_Page));
         deviceDMA (Slot).inputContext (Base + 1) :=
           Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT) or Shift_Left (EP_Type, EP_TYPE_SHIFT) or
           Shift_Left (Unsigned_32 (EP.Packet_Bytes), EP_PACKET_SHIFT);
         deviceDMA (Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
         deviceDMA (Slot).inputContext (Base + 3) := High (Ring);
         deviceDMA (Slot).inputContext (Base + 4) := Unsigned_32 (EP.Packet_Bytes);
      end Add_Bulk_Endpoint;

      procedure Add_Intr_Endpoint (DCI : Natural; EP : USB_Configurations.Endpoint;
                                   EP_Type : Unsigned_32; Ring_Off : Unsigned_64) is
         Base : constant Natural := (DCI + 1) * contextStride;
         Ring : constant Unsigned_64 := Phys (Device_Offset (Slot, Ring_Off));
         Exp  : constant Unsigned_32 := Interrupt_Interval (S, EP.Interval);
      begin
         Init_Ring (Device_Offset (Slot, Ring_Off));
         deviceDMA (Slot).inputContext (Base) := Shift_Left (Exp, EP_INTERVAL_SHIFT);
         deviceDMA (Slot).inputContext (Base + 1) :=
           Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT) or Shift_Left (EP_Type, EP_TYPE_SHIFT) or
           Shift_Left (Unsigned_32 (EP.Packet_Bytes), EP_PACKET_SHIFT);
         deviceDMA (Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
         deviceDMA (Slot).inputContext (Base + 3) := High (Ring);
         deviceDMA (Slot).inputContext (Base + 4) :=
           Unsigned_32 (EP.Packet_Bytes) or Shift_Left (Unsigned_32 (EP.Packet_Bytes), EP_ESIT_SHIFT);
      end Add_Intr_Endpoint;
   begin
      if (not Use_CCID and then not Use_FIDO)
        or else not CCID_Packet_OK or else not FIDO_Packet_OK
      then
         return False;
      end if;
      if Use_CCID then
         CCID_In_DCI := Natural (CCID.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
         CCID_Out_DCI := Natural (CCID.Output.Address and USB_ENDPOINT_NUMBER_MASK) * 2;
         if CCID_In_DCI not in 2 .. MAX_DCI or else CCID_Out_DCI not in 2 .. MAX_DCI
           or else CCID_In_DCI = CCID_Out_DCI
         then
            return False;
         end if;
         Add_Flags := Add_Flags or Shift_Left (1, CCID_In_DCI) or Shift_Left (1, CCID_Out_DCI);
         Max_D := Natural'Max (Max_D, Natural'Max (CCID_In_DCI, CCID_Out_DCI));
      end if;
      if Use_FIDO then
         FIDO_In_DCI := Natural (FIDO.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
         FIDO_Out_DCI := Natural (FIDO.Output.Address and USB_ENDPOINT_NUMBER_MASK) * 2;
         if FIDO_In_DCI not in 2 .. MAX_DCI or else FIDO_Out_DCI not in 2 .. MAX_DCI
           or else FIDO_In_DCI = FIDO_Out_DCI
           or else (Use_CCID and then (FIDO_In_DCI = CCID_In_DCI or else FIDO_Out_DCI = CCID_Out_DCI))
         then
            return False;
         end if;
         Add_Flags := Add_Flags or Shift_Left (1, FIDO_In_DCI) or Shift_Left (1, FIDO_Out_DCI);
         Max_D := Natural'Max (Max_D, Natural'Max (FIDO_In_DCI, FIDO_Out_DCI));
      end if;
      Begin_Configure (Slot, Add_Flags, Max_D);
      if Use_CCID then
         Add_Bulk_Endpoint (CCID_In_DCI, CCID.Input, EP_TYPE_BULK_IN, BULK_IN_RING_OFFSET);
         Add_Bulk_Endpoint (CCID_Out_DCI, CCID.Output, EP_TYPE_BULK_OUT, BULK_OUT_RING_OFFSET);
      end if;
      if Use_FIDO then
         Add_Intr_Endpoint (FIDO_In_DCI, FIDO.Input, EP_TYPE_INTERRUPT_IN, FIDO_IN_RING_OFFSET);
         Add_Intr_Endpoint (FIDO_Out_DCI, FIDO.Output, EP_TYPE_INTERRUPT_OUT, FIDO_OUT_RING_OFFSET);
      end if;
      return True;
   end Build_Security_Key_Configure;

   procedure Commit_Security_Key
     (Slot : Device_Index; Configuration : USB_Configurations.Configuration;
      Use_CCID, Use_FIDO : Boolean)
   is
   begin
      if Use_CCID then
         declare
            CCID : USB_Configurations.CCID_Interface renames Configuration.CCID;
         begin
            ccidSlot := Slot;
            ccidInDCI := Natural (CCID.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
            ccidOutDCI := Natural (CCID.Output.Address and USB_ENDPOINT_NUMBER_MASK) * 2;
            ccidPacketBytes := CCID.Input.Packet_Bytes;
            ccidBulkIn := R.Fresh_Producer;
            ccidBulkOut := R.Fresh_Producer;
            ccidPhase := CCID_Idle;
            ccidGeneration := ccidGeneration + 1;
            Log ("slot " & D (Natural (Slot)) & " ccid ok if=" & D (Natural (CCID.Number)) &
                 " in=0x" & H8 (CCID.Input.Address) & " out=0x" & H8 (CCID.Output.Address) &
                 " pkt=" & D (ccidPacketBytes));
         end;
      end if;
      if Use_FIDO then
         declare
            FIDO : USB_Configurations.FIDO_Interface renames Configuration.FIDO;
         begin
            fidoSlot := Slot;
            fidoInDCI := Natural (FIDO.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
            fidoOutDCI := Natural (FIDO.Output.Address and USB_ENDPOINT_NUMBER_MASK) * 2;
            fidoPacketBytes := FIDO.Input.Packet_Bytes;
            fidoIntrIn := R.Fresh_Producer;
            fidoIntrOut := R.Fresh_Producer;
            fidoPhase := FIDO_Idle;
            fidoGeneration := fidoGeneration + 1;
            Log ("slot " & D (Natural (Slot)) & " fido ok if=" & D (Natural (FIDO.Number)) &
                 " in=0x" & H8 (FIDO.Input.Address) & " out=0x" & H8 (FIDO.Output.Address) &
                 " pkt=" & D (fidoPacketBytes));
         end;
      end if;
   end Commit_Security_Key;

   procedure Configure_CCID
     (Slot : Device_Index; S : XHCI_Topology.Speed;
      Configuration : USB_Configurations.Configuration;
      Roles : USB_Device_Roles.Selection; Result : out Init_Result)
   is
      Actual : Natural;
      OK : Boolean;
      Code : Completion_Code;
      Ignore_Slot : Natural;
      Done : Boolean;
      Want_CCID : constant Boolean := Roles.CCID;
      Want_FIDO : Boolean := Roles.FIDO;
   begin
      Control_Request (Slot, TYPE_DEVICE_OUT, REQUEST_SET_CONFIGURATION,
                       Unsigned_16 (Configuration.Value), 0, 0, 0, Actual, OK);
      if not OK then
         Result := INIT_CONFIGURE_FAILED; return;
      end if;
      if Want_FIDO then
         Control_Request
           (Slot, TYPE_INTERFACE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_HID_REPORT,
            Unsigned_16 (Configuration.FIDO.Number), 64, Descriptor_Buffer (Slot), Actual, OK);
         if OK and then Actual >= 3 then
            declare
               Desc : USB_Configurations.Bytes (1 .. Actual);
            begin
               for I in Desc'Range loop
                  Desc (I) := deviceDMA (Slot).descriptorBytes (I - 1);
               end loop;
               Want_FIDO := USB_Configurations.Is_FIDO_Report_Descriptor (Desc);
            end;
         else
            Want_FIDO := False;
         end if;
         if not Want_FIDO then
            Log ("slot " & D (Natural (Slot)) & " hid if=" & D (Natural (Configuration.FIDO.Number)) &
                 " not FIDO Usage Page 0xF1D0; skipping");
         end if;
      end if;
      if not Build_Security_Key_Configure (Slot, S, Configuration, Want_CCID, Want_FIDO) then
         Result := INIT_CONFIGURE_FAILED; return;
      end if;
      Submit_Command (Input_Command (TRB_CONFIGURE_ENDPOINT, Slot), Code, Ignore_Slot, Done);
      if not Done or else Code /= CC_SUCCESS then
         Log ("slot " & D (Natural (Slot)) & " security-key configure-ep fail cc=" & Code_Name (Code), True);
         Result := INIT_CONFIGURE_FAILED; return;
      end if;
      Commit_Security_Key (Slot, Configuration, Want_CCID, Want_FIDO);
      Result := INIT_OK;
   end Configure_CCID;

   ---------------------------------------------------------------------------
   --  USB MIDI 1.0 (Bulk IN) & USB Audio Class 1.0/2.0 (Isochronous IN/OUT)
   ---------------------------------------------------------------------------
   function Has_MIDI return Boolean is (midiSlot /= 0);
   function Has_Audio_In return Boolean is (audioSlot /= 0 and then audioInDCI /= 0);
   function Has_Audio_Out return Boolean is (audioSlot /= 0 and then audioOutDCI /= 0);
   function MIDI_Generation return Unsigned_64 is (midiGeneration);
   function Audio_Generation return Unsigned_64 is (audioGeneration);

   function Audio_Capture_Format_Word return Unsigned_64 is
     (Unsigned_64 (audioInChannels)
      or Shift_Left (Unsigned_64 (audioInSubslot), 8)
      or Shift_Left (Unsigned_64 (audioProtocol), 16));

   procedure Set_MIDI_Target (Ring_Addr : System.Address) is
   begin
      midiRingAddr := Ring_Addr;
   end Set_MIDI_Target;

   procedure Set_Audio_In_Target (Ring_Addr : System.Address) is
   begin
      audioInTargetAddr := Ring_Addr;
      audioInProdState := VST_Audio_Ring.Block_Rings.New_Producer;
   end Set_Audio_In_Target;

   procedure Set_Audio_Out_Target (Ring_Addr : System.Address) is
   begin
      audioOutTargetAddr := Ring_Addr;
      audioOutConsState := VST_Audio_Ring.Block_Rings.New_Consumer;
      audioOutBlockPos := VST_Audio_Ring.Block_Frames;
   end Set_Audio_Out_Target;

   procedure Set_Mixer_Audio_Out_Target (Ring_Addr : System.Address) is
   begin
      mixerOutTargetAddr := Ring_Addr;
      mixerOutConsState := VST_Audio_Ring.Block_Rings.New_Consumer;
      mixerOutBlockPos := VST_Audio_Ring.Block_Frames;
   end Set_Mixer_Audio_Out_Target;

   procedure Set_Audio_Capture_Params (Gain_Pct : Unsigned_64; Channel_Mode : Unsigned_64) is
      G : constant Natural := Natural (Unsigned_64'Min (400, Gain_Pct));
   begin
      audioCaptureGain := G;
      if Channel_Mode = USB_Music_Protocol.Channel_Mono_Ch1 then
         audioCaptureRouting := USB_PCM_Decode.Route_Mono_Ch1;
      elsif Channel_Mode = USB_Music_Protocol.Channel_Mono_Ch2 then
         audioCaptureRouting := USB_PCM_Decode.Route_Mono_Ch2;
      elsif Channel_Mode = USB_Music_Protocol.Channel_Stereo then
         audioCaptureRouting := USB_PCM_Decode.Route_Stereo;
      else
         audioCaptureRouting := USB_PCM_Decode.Route_Mono_Mix;
      end if;
   end Set_Audio_Capture_Params;

   procedure Arm_MIDI_In is
      Len : constant Unsigned_32 :=
        Unsigned_32 (Natural'Max (4, Natural'Min (64, midiPacketBytes)));
      Buf : constant Unsigned_64 :=
        Phys (Device_Offset (midiSlot, MIDI_IN_BUF_OFFSET));
      Ignore_Ptr : Unsigned_64;
   begin
      if midiSlot = 0 or else midiInDCI = 0 or else midiArmed then
         return;
      end if;
      Enqueue
        (Device_Offset (midiSlot, MIDI_IN_RING_OFFSET),
         midiBulkIn,
         (ParameterLo => Low (Buf),
          ParameterHi => High (Buf),
          Status      => Len,
          Control     => Type_Field (TRB_NORMAL) or TRB_IOC or TRB_ISP),
         Ignore_Ptr);
      midiArmed := True;
      Ring_Doorbell (midiSlot, Unsigned_32 (midiInDCI));
   end Arm_MIDI_In;

   procedure Arm_Audio_In_One is
      Buf_Idx : constant Natural range 0 .. AUDIO_ISOCH_DEPTH - 1 := audioInNextBuf;
      Buf     : constant Unsigned_64 :=
        Phys (Device_Offset (audioSlot, AUDIO_IN_BUF_OFFSET) +
              Unsigned_64 (Buf_Idx) * AUDIO_ISOCH_STRIDE);
      TRB_Idx : constant R.Enqueue_Index := audioInRing.Tail;
      Ignore_Ptr : Unsigned_64;
   begin
      if audioSlot = 0 or else audioInDCI = 0 or else audioInReqBytes = 0 then
         return;
      end if;
      audioInBufForTRB (TRB_Idx) := Buf_Idx;
      audioInNextBuf := (Buf_Idx + 1) mod AUDIO_ISOCH_DEPTH;
      Enqueue
        (Device_Offset (audioSlot, AUDIO_IN_RING_OFFSET),
         audioInRing,
         (ParameterLo => Low (Buf),
          ParameterHi => High (Buf),
          Status      => Unsigned_32 (audioInReqBytes),
          Control     => XHCI_Isoch.Isoch_TRB_Control (Is_Input => True)),
         Ignore_Ptr);
      audioInArmed := audioInArmed + 1;
   end Arm_Audio_In_One;

   procedure Top_Up_Audio_In is
      Queued : Boolean := False;
   begin
      if audioSlot = 0 or else audioInDCI = 0 or else audioInReqBytes = 0 then
         return;
      end if;
      while audioInArmed < AUDIO_ISOCH_DEPTH loop
         Arm_Audio_In_One;
         Queued := True;
      end loop;
      if Queued then
         Ring_Doorbell (audioSlot, Unsigned_32 (audioInDCI));
      end if;
   end Top_Up_Audio_In;

   procedure Top_Up_Audio_Out is
      Queued      : Boolean := False;
      Frame_Bytes : constant Natural := audioOutChannels * audioOutSubslot;
      Frames_Per  : Natural;
      CCL_Live    : Boolean := False;
      Mixer_Live  : Boolean := False;

      function Clamp_S16 (V : Integer_32) return Integer_16 is
        (if V > 32_767 then 32_767 elsif V < -32_768 then -32_768 else Integer_16 (V));
   begin
      if audioSlot = 0 or else audioOutDCI = 0
        or else audioOutReqBytes = 0 or else Frame_Bytes = 0
        or else (audioOutTargetAddr = System.Null_Address
                 and then mixerOutTargetAddr = System.Null_Address)
      then
         return;
      end if;
      if audioOutTargetAddr /= System.Null_Address then
         declare
            Ring : VST_Audio_Ring.Shared_Ring
              with Import, Address => audioOutTargetAddr;
         begin
            CCL_Live := VST_Audio_Ring.Is_Active (Ring);
         end;
      end if;
      if mixerOutTargetAddr /= System.Null_Address then
         declare
            Ring : VST_Audio_Ring.Shared_Ring
              with Import, Address => mixerOutTargetAddr;
         begin
            Mixer_Live := VST_Audio_Ring.Is_Active (Ring);
         end;
      end if;
      if not CCL_Live and then not Mixer_Live then
         return;
      end if;

      Frames_Per := Natural'Max (1, Natural'Min (48, audioOutReqBytes / Frame_Bytes));
      while audioOutArmed < 4 loop
         declare
            Buf_Idx  : constant Natural range 0 .. AUDIO_ISOCH_DEPTH - 1 := audioOutNextBuf;
            Buf_Off  : constant Unsigned_64 :=
              Device_Offset (audioSlot, AUDIO_OUT_BUF_OFFSET) +
              Unsigned_64 (Buf_Idx) * AUDIO_ISOCH_STRIDE;
            Buf_Phys : constant Unsigned_64 := Phys (Buf_Off);
            Pkt_Len  : constant Natural := Frames_Per * Frame_Bytes;
            Scratch  : USB_PCM_Decode.Byte_Array (0 .. Pkt_Len - 1) := [others => 0];
            Taken    : Boolean;
            Ignore_P : Unsigned_64;
         begin
            for F in 0 .. Frames_Per - 1 loop
               declare
                  Sum_L : Integer_32 := 0;
                  Sum_R : Integer_32 := 0;
               begin
                  if CCL_Live then
                     if audioOutBlockPos = VST_Audio_Ring.Block_Frames then
                        declare
                           Ring : VST_Audio_Ring.Shared_Ring
                             with Import, Address => audioOutTargetAddr;
                        begin
                           VST_Audio_Ring.Try_Take (audioOutConsState, Ring, audioOutBlock, Taken);
                        end;
                        if Taken then
                           audioOutBlockPos := 0;
                        else
                           audioOutBlockPos := VST_Audio_Ring.Block_Frames;
                        end if;
                     end if;
                     if audioOutBlockPos < VST_Audio_Ring.Block_Frames then
                        Sum_L := Sum_L + Integer_32 (audioOutBlock.Samples (audioOutBlockPos * 2));
                        Sum_R := Sum_R + Integer_32 (audioOutBlock.Samples (audioOutBlockPos * 2 + 1));
                        audioOutBlockPos := audioOutBlockPos + 1;
                     end if;
                  end if;

                  if Mixer_Live then
                     if mixerOutBlockPos = VST_Audio_Ring.Block_Frames then
                        declare
                           Ring : VST_Audio_Ring.Shared_Ring
                             with Import, Address => mixerOutTargetAddr;
                        begin
                           VST_Audio_Ring.Try_Take (mixerOutConsState, Ring, mixerOutBlock, Taken);
                        end;
                        if Taken then
                           mixerOutBlockPos := 0;
                        else
                           mixerOutBlockPos := VST_Audio_Ring.Block_Frames;
                        end if;
                     end if;
                     if mixerOutBlockPos < VST_Audio_Ring.Block_Frames then
                        Sum_L := Sum_L + Integer_32 (mixerOutBlock.Samples (mixerOutBlockPos * 2));
                        Sum_R := Sum_R + Integer_32 (mixerOutBlock.Samples (mixerOutBlockPos * 2 + 1));
                        mixerOutBlockPos := mixerOutBlockPos + 1;
                     end if;
                  end if;

                  USB_PCM_Decode.Encode_Frame
                    (Scratch, F * Frame_Bytes, audioOutChannels, audioOutSubslot,
                     (Left => Clamp_S16 (Sum_L), Right => Clamp_S16 (Sum_R)));
               end;
            end loop;
            for K in Scratch'Range loop
               Write8 (DMA (Buf_Off), Storage_Offset (K), Scratch (K));
            end loop;
            audioOutNextBuf := (Buf_Idx + 1) mod AUDIO_ISOCH_DEPTH;
            Enqueue
              (Device_Offset (audioSlot, AUDIO_OUT_RING_OFFSET),
               audioOutRing,
               (ParameterLo => Low (Buf_Phys),
                ParameterHi => High (Buf_Phys),
                Status      => Unsigned_32 (Pkt_Len),
                Control     => XHCI_Isoch.Isoch_TRB_Control (Is_Input => False)),
               Ignore_P);
            audioOutArmed := audioOutArmed + 1;
            Queued := True;
         end;
      end loop;
      if Queued then
         Ring_Doorbell (audioSlot, Unsigned_32 (audioOutDCI));
      end if;
   end Top_Up_Audio_Out;

   function Build_Audio_MIDI_Configure
     (Slot          : Device_Index;
      S             : XHCI_Topology.Speed;
      Configuration : USB_Configurations.Configuration;
      Use_Audio     : Boolean;
      Use_MIDI      : Boolean) return Boolean
   is
      Add_Flags  : Unsigned_32 := 0;
      Max_D      : Natural := 0;
      MIDI_DCI   : Natural := 0;
      Cap_DCI    : Natural := 0;
      Play_DCI   : Natural := 0;
      Want_MIDI  : constant Boolean :=
        Use_MIDI and then Configuration.MIDI.Present
        and then Configuration.MIDI.Input.Address /= 0;
      Want_Cap   : constant Boolean :=
        Use_Audio and then Configuration.Audio.Capture.Present
        and then Configuration.Audio.Capture.Data.Address /= 0;
      Want_Play  : constant Boolean :=
        Use_Audio and then Configuration.Audio.Playback.Present
        and then Configuration.Audio.Playback.Data.Address /= 0;

      procedure Add_Bulk_In (DCI : Natural; EP : USB_Configurations.Endpoint; Ring_Off : Unsigned_64) is
         Base : constant Natural := (DCI + 1) * contextStride;
         Ring : constant Unsigned_64 := Phys (Device_Offset (Slot, Ring_Off));
      begin
         Init_Ring (Device_Offset (Slot, Ring_Off));
         deviceDMA (Slot).inputContext (Base + 1) :=
           Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT) or Shift_Left (EP_TYPE_BULK_IN, EP_TYPE_SHIFT) or
           Shift_Left (Unsigned_32 (EP.Packet_Bytes), EP_PACKET_SHIFT);
         deviceDMA (Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
         deviceDMA (Slot).inputContext (Base + 3) := High (Ring);
         deviceDMA (Slot).inputContext (Base + 4) := Unsigned_32 (EP.Packet_Bytes);
      end Add_Bulk_In;

      procedure Add_Intr_In (DCI : Natural; EP : USB_Configurations.Endpoint; Ring_Off : Unsigned_64) is
         Base : constant Natural := (DCI + 1) * contextStride;
         Ring : constant Unsigned_64 := Phys (Device_Offset (Slot, Ring_Off));
         Exp  : constant Unsigned_32 :=
           Interrupt_Interval (S, (if EP.Interval = 0 then 1 else EP.Interval));
      begin
         Init_Ring (Device_Offset (Slot, Ring_Off));
         deviceDMA (Slot).inputContext (Base) := Shift_Left (Exp, EP_INTERVAL_SHIFT);
         deviceDMA (Slot).inputContext (Base + 1) :=
           Shift_Left (EP_CERR_RETRIES, EP_CERR_SHIFT) or Shift_Left (EP_TYPE_INTERRUPT_IN, EP_TYPE_SHIFT) or
           Shift_Left (Unsigned_32 (EP.Packet_Bytes), EP_PACKET_SHIFT);
         deviceDMA (Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
         deviceDMA (Slot).inputContext (Base + 3) := High (Ring);
         deviceDMA (Slot).inputContext (Base + 4) :=
           Unsigned_32 (EP.Packet_Bytes) or Shift_Left (Unsigned_32 (EP.Packet_Bytes), EP_ESIT_SHIFT);
      end Add_Intr_In;

      procedure Add_Isoch_EP
        (DCI      : Natural;
         EP       : USB_Configurations.Endpoint;
         Is_Input : Boolean;
         Ring_Off : Unsigned_64)
      is
         Base : constant Natural := (DCI + 1) * contextStride;
         Ring : constant Unsigned_64 := Phys (Device_Offset (Slot, Ring_Off));
         CW   : constant XHCI_Isoch.Endpoint_Context_Words :=
           XHCI_Isoch.Build_Context_Words
             (S, Is_Input, EP.Packet_Bytes, EP.Max_Burst, EP.Interval);
      begin
         Init_Ring (Device_Offset (Slot, Ring_Off));
         deviceDMA (Slot).inputContext (Base)     := CW.DW0;
         deviceDMA (Slot).inputContext (Base + 1) := CW.DW1;
         deviceDMA (Slot).inputContext (Base + 2) := Low (Ring) or TRB_CYCLE;
         deviceDMA (Slot).inputContext (Base + 3) := High (Ring);
         deviceDMA (Slot).inputContext (Base + 4) := CW.DW4;
      end Add_Isoch_EP;
   begin
      if S = XHCI_Topology.Low_Speed or else (not Want_MIDI and then not Want_Cap and then not Want_Play) then
         return False;
      end if;
      if Want_MIDI then
         MIDI_DCI := Natural (Configuration.MIDI.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
         if MIDI_DCI not in 2 .. MAX_DCI then return False; end if;
         Add_Flags := Add_Flags or Shift_Left (1, MIDI_DCI);
         Max_D := Natural'Max (Max_D, MIDI_DCI);
      end if;
      if Want_Cap then
         Cap_DCI := Natural (Configuration.Audio.Capture.Data.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
         if Cap_DCI not in 2 .. MAX_DCI or else Cap_DCI = MIDI_DCI then return False; end if;
         Add_Flags := Add_Flags or Shift_Left (1, Cap_DCI);
         Max_D := Natural'Max (Max_D, Cap_DCI);
      end if;
      if Want_Play then
         Play_DCI := Natural (Configuration.Audio.Playback.Data.Address and USB_ENDPOINT_NUMBER_MASK) * 2;
         if Play_DCI not in 2 .. MAX_DCI or else Play_DCI = MIDI_DCI or else Play_DCI = Cap_DCI then
            return False;
         end if;
         Add_Flags := Add_Flags or Shift_Left (1, Play_DCI);
         Max_D := Natural'Max (Max_D, Play_DCI);
      end if;

      Begin_Configure (Slot, Add_Flags, Max_D);
      if Want_MIDI then
         if Configuration.MIDI.Input_Interrupt then
            Add_Intr_In (MIDI_DCI, Configuration.MIDI.Input, MIDI_IN_RING_OFFSET);
         else
            Add_Bulk_In (MIDI_DCI, Configuration.MIDI.Input, MIDI_IN_RING_OFFSET);
         end if;
      end if;
      if Want_Cap then
         Add_Isoch_EP (Cap_DCI, Configuration.Audio.Capture.Data, True, AUDIO_IN_RING_OFFSET);
      end if;
      if Want_Play then
         Add_Isoch_EP (Play_DCI, Configuration.Audio.Playback.Data, False, AUDIO_OUT_RING_OFFSET);
      end if;
      return True;
   end Build_Audio_MIDI_Configure;

   procedure Commit_Audio_MIDI
     (Slot          : Device_Index;
      Configuration : USB_Configurations.Configuration;
      Use_Audio     : Boolean;
      Use_MIDI      : Boolean)
   is
   begin
      if Use_MIDI and then Configuration.MIDI.Present
        and then Configuration.MIDI.Input.Address /= 0
      then
         midiSlot := Slot;
         midiInDCI := Natural (Configuration.MIDI.Input.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
         midiPacketBytes := Natural'Min (512, Configuration.MIDI.Input.Packet_Bytes);
         midiBulkIn := R.Fresh_Producer;
         midiArmed := False;
         midiGeneration := midiGeneration + 1;
         Log ("slot " & D (Natural (Slot)) & " usb-midi ok if=" & D (Natural (Configuration.MIDI.Number)) &
              " in=0x" & H8 (Configuration.MIDI.Input.Address) &
              (if Configuration.MIDI.Input_Interrupt then " intr" else " bulk") &
              " pkt=" & D (midiPacketBytes));
         Arm_MIDI_In;
      end if;
      if Use_Audio and then Configuration.Audio.Present then
         audioSlot := Slot;
         audioProtocol := Configuration.Audio.Protocol;
         audioInDCI := 0;
         audioOutDCI := 0;
         audioInReqBytes := 0;
         audioOutReqBytes := 0;
         audioInRing := R.Fresh_Producer;
         audioOutRing := R.Fresh_Producer;
         audioInArmed := 0;
         audioOutArmed := 0;
         audioInNextBuf := 0;
         audioOutNextBuf := 0;
         audioAccumPos := 0;
         audioOutBlockPos := VST_Audio_Ring.Block_Frames;
         mixerOutBlockPos := VST_Audio_Ring.Block_Frames;
         if Configuration.Audio.Capture.Present then
            declare
               Cap : USB_Configurations.Audio_Stream_Interface renames Configuration.Audio.Capture;
               ESIT : constant Natural := Natural (XHCI_Isoch.Max_ESIT_Payload (Cap.Data.Packet_Bytes, Cap.Data.Max_Burst));
            begin
               audioInDCI := Natural (Cap.Data.Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
               audioInReqBytes := Natural'Min (AUDIO_ISOCH_STRIDE, ESIT);
               audioInChannels := Natural (Cap.Channels);
               audioInSubslot := Natural (Cap.Subslot_Bytes);
            end;
         end if;
         if Configuration.Audio.Playback.Present then
            declare
               Play : USB_Configurations.Audio_Stream_Interface renames Configuration.Audio.Playback;
               ESIT : constant Natural := Natural (XHCI_Isoch.Max_ESIT_Payload (Play.Data.Packet_Bytes, Play.Data.Max_Burst));
            begin
               audioOutDCI := Natural (Play.Data.Address and USB_ENDPOINT_NUMBER_MASK) * 2;
               audioOutReqBytes := Natural'Min (AUDIO_ISOCH_STRIDE, ESIT);
               audioOutChannels := Natural (Play.Channels);
               audioOutSubslot := Natural (Play.Subslot_Bytes);
            end;
         end if;
         audioGeneration := audioGeneration + 1;
         Log ("slot " & D (Natural (Slot)) & " usb-audio ok proto=" &
              (if audioProtocol = 16#20# then "UAC2" else "UAC1") &
              " clk=" & D (Natural (Configuration.Audio.Clock_ID)) &
              " cap-ch=" & D (audioInChannels) & " cap-sub=" & D (audioInSubslot) &
              " cap-dci=" & D (audioInDCI) & " play-dci=" & D (audioOutDCI));
         Top_Up_Audio_In;
      end if;
   end Commit_Audio_MIDI;

   procedure Configure_Audio_MIDI
     (Slot : Device_Index; S : XHCI_Topology.Speed;
      Configuration : USB_Configurations.Configuration;
      Roles : USB_Device_Roles.Selection; Result : out Init_Result)
   is
      Actual : Natural;
      OK : Boolean;
      Code : Completion_Code;
      Ignore_Slot : Natural;
      Done : Boolean;
   begin
      Control_Request (Slot, TYPE_DEVICE_OUT, REQUEST_SET_CONFIGURATION,
                       Unsigned_16 (Configuration.Value), 0, 0, 0, Actual, OK);
      if not OK then
         Result := INIT_CONFIGURE_FAILED; return;
      end if;
      if not Build_Audio_MIDI_Configure (Slot, S, Configuration, Roles.Audio, Roles.MIDI) then
         Result := INIT_CONFIGURE_FAILED; return;
      end if;
      Submit_Command (Input_Command (TRB_CONFIGURE_ENDPOINT, Slot), Code, Ignore_Slot, Done);
      if not Done or else Code /= CC_SUCCESS then
         Log ("slot " & D (Natural (Slot)) & " audio-midi configure-ep fail cc=" & Code_Name (Code), True);
         Result := INIT_CONFIGURE_FAILED; return;
      end if;
      if Roles.Audio and then Configuration.Audio.Present then
         if Configuration.Audio.Capture.Present then
            Control_Request
              (Slot, TYPE_INTERFACE_OUT, REQUEST_SET_INTERFACE,
               Unsigned_16 (Configuration.Audio.Capture.Alt_Setting),
               Unsigned_16 (Configuration.Audio.Capture.Number), 0, 0, Actual, OK);
         end if;
         if Configuration.Audio.Playback.Present then
            Control_Request
              (Slot, TYPE_INTERFACE_OUT, REQUEST_SET_INTERFACE,
               Unsigned_16 (Configuration.Audio.Playback.Alt_Setting),
               Unsigned_16 (Configuration.Audio.Playback.Number), 0, 0, Actual, OK);
         end if;
         --  Select 48,000 Hz sample rate (UAC2 Clock Source CUR or UAC1 EP SET_CUR).
         if Configuration.Audio.Protocol = 16#20# and then Configuration.Audio.Clock_ID /= 0 then
            Write8 (DMA (Descriptor_Buffer (Slot)), 0, 16#80#);
            Write8 (DMA (Descriptor_Buffer (Slot)), 1, 16#BB#);
            Write8 (DMA (Descriptor_Buffer (Slot)), 2, 16#00#);
            Write8 (DMA (Descriptor_Buffer (Slot)), 3, 16#00#);
            Control_Request
              (Slot, TYPE_CLASS_INTERFACE_OUT, UAC_SET_CUR, UAC_SAM_FREQ_VALUE,
               Shift_Left (Unsigned_16 (Configuration.Audio.Clock_ID), 8)
                 or Unsigned_16 (Configuration.Audio.Control_Number),
               4, Descriptor_Buffer (Slot), Actual, OK);
         else
            if Configuration.Audio.Capture.Present then
               Write8 (DMA (Descriptor_Buffer (Slot)), 0, 16#80#);
               Write8 (DMA (Descriptor_Buffer (Slot)), 1, 16#BB#);
               Write8 (DMA (Descriptor_Buffer (Slot)), 2, 16#00#);
               Control_Request
                 (Slot, TYPE_CLASS_ENDPOINT_OUT, UAC_SET_CUR, UAC_SAM_FREQ_VALUE,
                  Unsigned_16 (Configuration.Audio.Capture.Data.Address),
                  3, Descriptor_Buffer (Slot), Actual, OK);
            end if;
            if Configuration.Audio.Playback.Present then
               Write8 (DMA (Descriptor_Buffer (Slot)), 0, 16#80#);
               Write8 (DMA (Descriptor_Buffer (Slot)), 1, 16#BB#);
               Write8 (DMA (Descriptor_Buffer (Slot)), 2, 16#00#);
               Control_Request
                 (Slot, TYPE_CLASS_ENDPOINT_OUT, UAC_SET_CUR, UAC_SAM_FREQ_VALUE,
                  Unsigned_16 (Configuration.Audio.Playback.Data.Address),
                  3, Descriptor_Buffer (Slot), Actual, OK);
            end if;
         end if;
      end if;
      Commit_Audio_MIDI (Slot, Configuration, Roles.Audio, Roles.MIDI);
      Result := INIT_OK;
   end Configure_Audio_MIDI;

   procedure Poll_USB_Music
     (MIDI_Pushed     : out Boolean;
      Audio_In_Pushed : out Boolean;
      Progressed      : out Boolean)
   is
      Item     : TRB;
      Found    : Boolean;
      Code     : Completion_Code;
      Residual : Unsigned_32;
      Actual   : Natural;
   begin
      MIDI_Pushed := False;
      Audio_In_Pushed := False;
      Progressed := False;

      --  1. USB MIDI 1.0 Bulk IN completions (4-byte USB-MIDI Event Packets).
      if midiSlot /= 0 and then midiInDCI /= 0 then
         loop
            XHCI_Completions.Take (mailboxStore.all, midiSlot, midiInDCI, Item, Found);
            exit when not Found;
            Progressed := True;
            midiArmed := False;
            Code := Code_Of (Item.Status);
            Residual := Item.Status and LOW_24_BITS;
            declare
               Req_Len : constant Natural := Natural'Max (4, Natural'Min (64, midiPacketBytes));
               Buf_Off : constant Unsigned_64 := Device_Offset (midiSlot, MIDI_IN_BUF_OFFSET);
            begin
               if (Code = CC_SUCCESS or else Code = CC_SHORT_PACKET)
                 and then Natural (Residual) <= Req_Len
               then
                  Actual := Req_Len - Natural (Residual);
                  if Actual >= 4 and then midiRingAddr /= System.Null_Address then
                     declare
                        Ring  : USB_MIDI_Ring.Ring_Buffer with Import, Address => midiRingAddr;
                        Off   : Natural := 0;
                        Ev    : USB_MIDI_Ring.MIDI_Event;
                        Valid : Boolean;
                        Push  : Boolean;
                        Now_T : constant Unsigned_64 := CuBit.Benchmark_Clock.Read_Counter;
                     begin
                        if USB_MIDI_Ring.Is_Active (Ring) then
                           while Off + 4 <= Actual loop
                              USB_MIDI_Ring.Decode_USB_Packet
                                (Read8 (DMA (Buf_Off), Storage_Offset (Off)),
                                 Read8 (DMA (Buf_Off), Storage_Offset (Off + 1)),
                                 Read8 (DMA (Buf_Off), Storage_Offset (Off + 2)),
                                 Read8 (DMA (Buf_Off), Storage_Offset (Off + 3)),
                                 Now_T, Ev, Valid);
                              if Valid then
                                 USB_MIDI_Ring.Push (Ring, Ev, Push);
                                 if Push then
                                    MIDI_Pushed := True;
                                 end if;
                              end if;
                              Off := Off + 4;
                           end loop;
                        end if;
                     end;
                  end if;
               end if;
            end;
            Arm_MIDI_In;
         end loop;
         if not midiArmed then
            Arm_MIDI_In;
         end if;
      end if;

      --  2. USB Audio Class Isochronous IN completions (live guitar/mic capture).
      if audioSlot /= 0 and then audioInDCI /= 0 then
         loop
            XHCI_Completions.Take (mailboxStore.all, audioSlot, audioInDCI, Item, Found);
            exit when not Found;
            Progressed := True;
            if audioInArmed > 0 then
               audioInArmed := audioInArmed - 1;
            end if;
            Code := Code_Of (Item.Status);
            Residual := Item.Status and LOW_24_BITS;
            if (Code = CC_SUCCESS or else Code = CC_SHORT_PACKET)
              and then Natural (Residual) <= audioInReqBytes
            then
               Actual := audioInReqBytes - Natural (Residual);
               declare
                  Ring_Base : constant Unsigned_64 :=
                    Phys (Device_Offset (audioSlot, AUDIO_IN_RING_OFFSET));
                  TRB_Ptr   : constant Unsigned_64 :=
                    Unsigned_64 (Item.ParameterLo) or Shift_Left (Unsigned_64 (Item.ParameterHi), 32);
                  Frame_B   : constant Natural := audioInChannels * audioInSubslot;
               begin
                  if Actual >= Frame_B and then Frame_B > 0
                    and then R.Names_TRB (Ring_Base, TRB_Ptr)
                  then
                     declare
                        Idx     : constant R.Enqueue_Index := R.Index_Of (Ring_Base, TRB_Ptr);
                        Buf_Idx : constant Natural := audioInBufForTRB (Idx);
                        Buf_Off : constant Unsigned_64 :=
                          Device_Offset (audioSlot, AUDIO_IN_BUF_OFFSET) +
                          Unsigned_64 (Buf_Idx) * AUDIO_ISOCH_STRIDE;
                        Scratch : USB_PCM_Decode.Byte_Array (0 .. Actual - 1);
                        Off     : Natural := 0;
                        Pair    : USB_PCM_Decode.Sample_Pair;
                        Pushed  : Boolean;
                     begin
                        for K in Scratch'Range loop
                           Scratch (K) := Read8 (DMA (Buf_Off), Storage_Offset (K));
                        end loop;
                        while Off + Frame_B <= Actual loop
                           Pair := USB_PCM_Decode.Decode_Frame
                             (Scratch, Off, audioInChannels, audioInSubslot,
                              audioCaptureRouting, audioCaptureGain);
                           audioAccum.Samples (audioAccumPos * 2)     := Pair.Left;
                           audioAccum.Samples (audioAccumPos * 2 + 1) := Pair.Right;
                           audioAccumPos := audioAccumPos + 1;
                           if audioAccumPos = VST_Audio_Ring.Block_Frames then
                              audioBlockSeq := audioBlockSeq + 1;
                              audioAccum.Sequence := audioBlockSeq;
                              audioAccum.Produced_TSC := CuBit.Benchmark_Clock.Read_Counter;
                              audioAccum.Generation := audioGeneration;
                              audioAccum.Flags := 0;
                              if audioInTargetAddr /= System.Null_Address then
                                 declare
                                    Ring : VST_Audio_Ring.Shared_Ring
                                      with Import, Address => audioInTargetAddr;
                                 begin
                                    if VST_Audio_Ring.Is_Active (Ring) then
                                       VST_Audio_Ring.Try_Push (audioInProdState, Ring, audioAccum, Pushed);
                                       if Pushed then
                                          Audio_In_Pushed := True;
                                       end if;
                                    end if;
                                 end;
                              end if;
                              audioAccumPos := 0;
                           end if;
                           Off := Off + Frame_B;
                        end loop;
                     end;
                  end if;
               end;
            elsif XHCI_Isoch.Is_Ring_Slip (Unsigned_32 (Code)) then
               --  Non-fatal Isoch service interval slip; simply keep ring topped up.
               null;
            end if;
         end loop;
         Top_Up_Audio_In;
      end if;

      --  3. USB Audio Class Isochronous OUT completions (monitor playback).
      if audioSlot /= 0 and then audioOutDCI /= 0 then
         loop
            XHCI_Completions.Take (mailboxStore.all, audioSlot, audioOutDCI, Item, Found);
            exit when not Found;
            Progressed := True;
            if audioOutArmed > 0 then
               audioOutArmed := audioOutArmed - 1;
            end if;
         end loop;
         Top_Up_Audio_Out;
      end if;
   end Poll_USB_Music;

   ---------------------------------------------------------------------------
   --  USB Video Class 1.1 / 1.5 (UVC Isochronous IN transport for camera.svc)
   ---------------------------------------------------------------------------
   function Has_Video return Boolean is (videoSlot /= 0);
   function Video_Streaming return Boolean is (videoSlot /= 0 and then videoStreaming);
   function Video_Generation return Unsigned_64 is (videoGeneration);

   function Video_Device_Info_Word return Unsigned_64 is
     (CuBit.USB_Video_Protocol.Pack_Device_Info
        (Vendor_ID  => videoVID,
         Product_ID => videoPID,
         VC_If      => videoVCIf,
         VS_If      => videoVSIf,
         Active_Alt => videoActiveAlt));

   function Video_Config_Desc_Bytes return Natural is (videoConfigDescLen);

   procedure Copy_Video_Config_Desc
     (Dest       : System.Address;
      Max_Length : Natural;
      Actual     : out Natural)
   is
      Count : constant Natural := Natural'Min (videoConfigDescLen, Max_Length);
   begin
      Actual := 0;
      if videoSlot = 0 or else Count = 0 or else Dest = System.Null_Address then
         return;
      end if;
      for I in 0 .. Count - 1 loop
         Write8 (Dest, Storage_Offset (I), videoConfigDesc (I));
      end loop;
      Actual := Count;
   end Copy_Video_Config_Desc;

   procedure Set_Video_Ring_Target (Ring_Addr : System.Address) is
   begin
      videoRingAddr := Ring_Addr;
      videoRingProd := UVC_Packet_Ring.Packet_Rings.New_Producer;
   end Set_Video_Ring_Target;

   function Video_Ctrl_Busy return Boolean is (videoCtrlPhase /= VC_Idle);

   function Video_Ctrl_Buffer return System.Address is
     (if videoSlot /= 0 then DMA (Descriptor_Buffer (videoSlot)) else System.Null_Address);

   procedure Start_Video_Ctrl_Transfer
     (Req_Type : Unsigned_8;
      Request  : Unsigned_8;
      Value    : Unsigned_16;
      Index    : Unsigned_16;
      Length   : Natural;
      Accepted : out Boolean)
   is
      Target_If : constant Unsigned_8 := Unsigned_8 (Index and 16#FF#);
   begin
      Accepted := False;
      if videoSlot = 0 or else videoCtrlPhase /= VC_Idle
        or else Length not in 1 .. CuBit.USB_Video_Protocol.Max_Control_Data_Bytes
        or else Req_Type not in TYPE_CLASS_INTERFACE_OUT | TYPE_CLASS_INTERFACE_IN
        or else Target_If not in videoVCIf | videoVSIf
        or else ep0State (videoSlot).Busy or else ep0State (videoSlot).Failed
      then
         return;
      end if;
      Start_Control
        (videoCtrl, videoSlot, Req_Type, Request, Value, Index,
         Length, Descriptor_Buffer (videoSlot));
      if not videoCtrl.Active then
         return;
      end if;
      videoCtrlActual := 0;
      videoCtrlPhase := VC_Running;
      Accepted := True;
   end Start_Video_Ctrl_Transfer;

   procedure Pump_Video_Ctrl (Progressed : out Boolean) is
   begin
      Progressed := False;
      if videoCtrlPhase in VC_Recover_Reset | VC_Recover_Dequeue then
         if videoSlot = 0 then
            if command.Busy and then command.Owner = Video_Owner then
               command.Owner := Orphan_Owner;
            end if;
            videoRecoverIssued := False;
            videoCtrlPhase := VC_Faulted;
            Progressed := True;
            return;
         end if;
         if not videoRecoverIssued then
            if Command_Free then
               if videoCtrlPhase = VC_Recover_Reset then
                  Issue_Command
                    (Command_TRB (TRB_RESET_ENDPOINT, videoSlot,
                                  Extra => Endpoint_Field (EP0_DCI)),
                     Video_Owner);
               else
                  Issue_Command
                    (Command_TRB (TRB_SET_TR_DEQUEUE, videoSlot,
                                  R.Restart_Pointer
                                    (Phys (Device_Offset (videoSlot, EP0_RING_OFFSET)),
                                     ep0State (videoSlot).Ring),
                                  Endpoint_Field (EP0_DCI)),
                     Video_Owner);
               end if;
               videoRecoverIssued := True;
               Progressed := True;
            elsif Now_Ms >= videoCtrlDeadline then
               videoCtrlPhase := VC_Faulted;
               Progressed := True;
            end if;
         elsif Command_Done_For (Video_Owner) then
            declare
               Code : constant Completion_Code := command.Code;
            begin
               Release_Command;
               videoRecoverIssued := False;
               if videoCtrlPhase = VC_Recover_Reset
                 and then (Code = CC_SUCCESS or else Code = CC_CONTEXT_STATE_ERROR)
               then
                  videoCtrlPhase := VC_Recover_Dequeue;
                  videoCtrlDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
               else
                  if videoCtrlPhase = VC_Recover_Dequeue and then Code = CC_SUCCESS then
                     ep0State (videoSlot).Failed := False;
                  end if;
                  videoCtrlPhase := VC_Faulted;
               end if;
               Progressed := True;
            end;
         elsif Now_Ms >= videoCtrlDeadline then
            if command.Busy and then command.Owner = Video_Owner then
               command.Owner := Orphan_Owner;
            end if;
            videoRecoverIssued := False;
            videoCtrlPhase := VC_Faulted;
            Progressed := True;
         end if;
         return;
      end if;

      if videoCtrlPhase /= VC_Running then
         return;
      end if;
      if videoSlot = 0 then
         videoCtrl.Active := False;
         videoCtrlPhase := VC_Faulted;
         Progressed := True;
         return;
      end if;
      Poll_Control (videoCtrl);
      if videoCtrl.Active then
         return;
      end if;
      Progressed := True;
      if videoCtrl.Result = Control_OK then
         videoCtrlActual := videoCtrl.Actual;
         videoCtrlPhase := VC_Finished;
      elsif ep0State (videoSlot).Failed then
         videoRecoverIssued := False;
         videoCtrlDeadline := PM.Plus (Now_Ms, Command_Timeout_Ms);
         videoCtrlPhase := VC_Recover_Reset;
      else
         videoCtrlPhase := VC_Faulted;
      end if;
   end Pump_Video_Ctrl;

   procedure Poll_Video_Ctrl
     (Done       : out Boolean;
      OK         : out Boolean;
      Actual     : out Natural;
      Progressed : out Boolean)
   is
   begin
      Pump_Video_Ctrl (Progressed);
      Done := videoCtrlPhase in VC_Finished | VC_Faulted;
      OK := videoCtrlPhase = VC_Finished;
      Actual := (if OK then videoCtrlActual else 0);
   end Poll_Video_Ctrl;

   procedure Release_Video_Ctrl is
   begin
      videoCtrlPhase := VC_Idle;
      videoCtrlActual := 0;
   end Release_Video_Ctrl;

   procedure Arm_Video_In_One is
      Buf_Idx : constant Natural range 0 .. VIDEO_ISOCH_DEPTH - 1 := videoInNextBuf;
      Buf     : constant Unsigned_64 :=
        Phys (Device_Offset (videoSlot, VIDEO_IN_BUF_OFFSET) +
              Unsigned_64 (Buf_Idx) * VIDEO_ISOCH_STRIDE);
      TRB_Idx : constant R.Enqueue_Index := videoInRing.Tail;
      Ignore_Ptr : Unsigned_64;
   begin
      if videoSlot = 0 or else not videoStreaming or else videoInDCI = 0 or else videoInReqBytes = 0 then
         return;
      end if;
      videoInBufForTRB (TRB_Idx) := Buf_Idx;
      videoInNextBuf := (Buf_Idx + 1) mod VIDEO_ISOCH_DEPTH;
      Enqueue
        (Device_Offset (videoSlot, VIDEO_IN_RING_OFFSET),
         videoInRing,
         (ParameterLo => Low (Buf),
          ParameterHi => High (Buf),
          Status      => Unsigned_32 (videoInReqBytes),
          Control     => XHCI_Isoch.Isoch_TRB_Control (Is_Input => True)),
         Ignore_Ptr);
      videoInArmed := videoInArmed + 1;
   end Arm_Video_In_One;

   procedure Top_Up_Video_In is
      Queued : Boolean := False;
   begin
      if videoSlot = 0 or else not videoStreaming or else videoInDCI = 0 or else videoInReqBytes = 0 then
         return;
      end if;
      while videoInArmed < VIDEO_ISOCH_DEPTH loop
         Arm_Video_In_One;
         Queued := True;
      end loop;
      if Queued then
         Ring_Doorbell (videoSlot, Unsigned_32 (videoInDCI));
      end if;
   end Top_Up_Video_In;

   procedure Discard_Video_In_Mailbox (DCI : Natural) is
   begin
      if videoSlot = 0 or else DCI not in 2 .. MAX_DCI then
         return;
      end if;
      XHCI_Completions.Clear_Endpoint (mailboxStore.all, videoSlot, DCI);
      videoInArmed := 0;
   end Discard_Video_In_Mailbox;

   procedure Stop_Video_Stream is
      Actual      : Natural;
      Set_OK      : Boolean;
      Code        : Completion_Code;
      Ignore_Slot : Natural;
      Done        : Boolean;
      Prev_DCI    : constant Natural := videoInDCI;
   begin
      videoStreaming := False;
      videoActiveAlt := 0;
      if videoSlot = 0 then
         videoInArmed := 0;
         return;
      end if;
      --  1. Stop the Isoch IN endpoint FIRST so 8000/s Isoch tokens do not
      --     keep hitting the camera or filling mailboxStore while switching
      --     to Alternate Setting 0.
      if Prev_DCI in 2 .. MAX_DCI then
         Discard_Video_In_Mailbox (Prev_DCI);
         Submit_Command
           (Command_TRB (TRB_STOP_ENDPOINT, videoSlot, Extra => Endpoint_Field (Unsigned_32 (Prev_DCI))),
            Code, Ignore_Slot, Done);
         Discard_Video_In_Mailbox (Prev_DCI);
      end if;
      --  Drop the Isoch IN endpoint context per xHCI §4.6.6 so a subsequent
      --  Start_Video_Stream configures a clean Disabled endpoint.
      if videoConfiguredDCI in 2 .. MAX_DCI then
         Begin_Configure (videoSlot, 0, EP0_DCI);
         deviceDMA (videoSlot).inputContext (0) := Shift_Left (1, videoConfiguredDCI);
         Submit_Command (Input_Command (TRB_CONFIGURE_ENDPOINT, videoSlot), Code, Ignore_Slot, Done);
         videoConfiguredDCI := 0;
      end if;
      pragma Unreferenced (Code, Ignore_Slot, Done);
      videoInArmed := 0;
      --  2. Switch VideoStreaming interface back to Alternate Setting 0
      --     (zero bandwidth) immediately so the laptop camera LED turns OFF.
      Control_Request
        (videoSlot, TYPE_INTERFACE_OUT, REQUEST_SET_INTERFACE,
         0, Unsigned_16 (videoVSIf), 0, 0, Actual, Set_OK);
      if Prev_DCI in 2 .. MAX_DCI then
         Discard_Video_In_Mailbox (Prev_DCI);
      end if;
      Log ("slot " & D (Natural (videoSlot)) & " usb-video stream stopped (alt=0, led=off)");
      pragma Unreferenced (Actual, Set_OK);
   end Stop_Video_Stream;

   procedure Start_Video_Stream
     (Alt_Setting  : Unsigned_8;
      EP_Address   : Unsigned_8;
      Packet_Bytes : Natural;
      Max_Burst    : Natural;
      Interval     : Unsigned_8;
      OK           : out Boolean)
   is
      DCI         : constant Natural := Natural (EP_Address and USB_ENDPOINT_NUMBER_MASK) * 2 + 1;
      Code        : Completion_Code;
      Ignore_Slot : Natural;
      Done        : Boolean;
      Actual      : Natural;
      Set_OK      : Boolean;
      Base        : Natural;
      Ring_Phys   : Unsigned_64;
      CW          : XHCI_Isoch.Endpoint_Context_Words;
      ESIT        : Natural;
   begin
      OK := False;
      if videoSlot = 0 or else videoSpeed = XHCI_Topology.Low_Speed
        or else Alt_Setting = 0 or else DCI not in 2 .. MAX_DCI
        or else Packet_Bytes not in 1 .. 1024 or else Max_Burst > 2
      then
         return;
      end if;

      if videoStreaming then
         Stop_Video_Stream;
      end if;

      XHCI_Completions.Clear_Endpoint (mailboxStore.all, videoSlot, DCI);
      Init_Ring (Device_Offset (videoSlot, VIDEO_IN_RING_OFFSET));
      Begin_Configure (videoSlot, Shift_Left (1, DCI), DCI);
      if videoConfiguredDCI in 2 .. MAX_DCI then
         deviceDMA (videoSlot).inputContext (0) := Shift_Left (1, videoConfiguredDCI);
      end if;
      Base := (DCI + 1) * contextStride;
      Ring_Phys := Phys (Device_Offset (videoSlot, VIDEO_IN_RING_OFFSET));
      CW := XHCI_Isoch.Build_Context_Words
        (videoSpeed, Is_Input => True, Packet => Packet_Bytes,
         Burst => Max_Burst, Descriptor => (if Interval = 0 then 1 else Interval));
      deviceDMA (videoSlot).inputContext (Base)     := CW.DW0;
      deviceDMA (videoSlot).inputContext (Base + 1) := CW.DW1;
      deviceDMA (videoSlot).inputContext (Base + 2) := Low (Ring_Phys) or TRB_CYCLE;
      deviceDMA (videoSlot).inputContext (Base + 3) := High (Ring_Phys);
      deviceDMA (videoSlot).inputContext (Base + 4) := CW.DW4;

      Submit_Command (Input_Command (TRB_CONFIGURE_ENDPOINT, videoSlot), Code, Ignore_Slot, Done);
      if not Done or else Code /= CC_SUCCESS then
         Log ("slot " & D (Natural (videoSlot)) & " usb-video configure-ep fail cc=" & Code_Name (Code), True);
         return;
      end if;
      videoConfiguredDCI := DCI;

      Control_Request
        (videoSlot, TYPE_INTERFACE_OUT, REQUEST_SET_INTERFACE,
         Unsigned_16 (Alt_Setting), Unsigned_16 (videoVSIf), 0, 0, Actual, Set_OK);
      if not Set_OK then
         Log ("slot " & D (Natural (videoSlot)) & " usb-video set-interface alt=" & D (Natural (Alt_Setting)) & " fail", True);
         Begin_Configure (videoSlot, 0, EP0_DCI);
         deviceDMA (videoSlot).inputContext (0) := Shift_Left (1, DCI);
         Submit_Command (Input_Command (TRB_CONFIGURE_ENDPOINT, videoSlot), Code, Ignore_Slot, Done);
         videoConfiguredDCI := 0;
         return;
      end if;

      ESIT := Natural (XHCI_Isoch.Max_ESIT_Payload (Packet_Bytes, Max_Burst));
      videoInDCI := DCI;
      videoInReqBytes := Natural'Min (VIDEO_ISOCH_STRIDE, ESIT);
      videoInRing := R.Fresh_Producer;
      videoInArmed := 0;
      videoInNextBuf := 0;
      videoActiveAlt := Alt_Setting;
      videoStreaming := True;
      Top_Up_Video_In;
      Log ("slot " & D (Natural (videoSlot)) & " usb-video streaming alt=" & D (Natural (Alt_Setting)) &
           " ep=0x" & H8 (EP_Address) & " dci=" & D (DCI) & " esit=" & D (videoInReqBytes));
      OK := True;
      pragma Unreferenced (Ignore_Slot, Actual);
   end Start_Video_Stream;

   procedure Poll_USB_Video
     (Packet_Pushed : out Boolean;
      Progressed    : out Boolean)
   is
      Item     : TRB;
      Found    : Boolean;
      Code     : Completion_Code;
      Residual : Unsigned_32;
      Actual   : Natural;
   begin
      Packet_Pushed := False;
      Progressed := False;
      if videoSlot = 0 or else videoInDCI = 0 then
         return;
      end if;
      if not videoStreaming then
         Discard_Video_In_Mailbox (videoInDCI);
         return;
      end if;
      --  Recover Isoch IN cleanly if a transient CC_RING_OVERRUN burst caused
      --  mailbox quarantine instead of leaving the webcam permanently frozen.
      if XHCI_Completions.Is_Quarantined (mailboxStore.all, videoSlot, videoInDCI) then
         XHCI_Completions.Clear_Endpoint (mailboxStore.all, videoSlot, videoInDCI);
         videoInArmed := 0;
         Top_Up_Video_In;
         Progressed := True;
      end if;

      loop
         XHCI_Completions.Take (mailboxStore.all, videoSlot, videoInDCI, Item, Found);
         exit when not Found;
         Progressed := True;
         if videoInArmed > 0 then
            videoInArmed := videoInArmed - 1;
         end if;
         Code := Code_Of (Item.Status);
         Residual := Item.Status and LOW_24_BITS;
         if (Code = CC_SUCCESS or else Code = CC_SHORT_PACKET)
           and then Natural (Residual) <= videoInReqBytes
         then
            Actual := videoInReqBytes - Natural (Residual);
            declare
               Ring_Base : constant Unsigned_64 :=
                 Phys (Device_Offset (videoSlot, VIDEO_IN_RING_OFFSET));
               TRB_Ptr   : constant Unsigned_64 :=
                 Unsigned_64 (Item.ParameterLo) or Shift_Left (Unsigned_64 (Item.ParameterHi), 32);
            begin
               if Actual >= 2 and then Actual <= UVC_Packet_Ring.Max_Packet_Bytes
                 and then R.Names_TRB (Ring_Base, TRB_Ptr)
                 and then videoRingAddr /= System.Null_Address
               then
                  declare
                     Idx     : constant R.Enqueue_Index := R.Index_Of (Ring_Base, TRB_Ptr);
                     Buf_Idx : constant Natural := videoInBufForTRB (Idx);
                     Buf_Off : constant Unsigned_64 :=
                       Device_Offset (videoSlot, VIDEO_IN_BUF_OFFSET) +
                       Unsigned_64 (Buf_Idx) * VIDEO_ISOCH_STRIDE;
                     Ring    : UVC_Packet_Ring.Shared_Ring
                       with Import, Address => videoRingAddr;
                     Pushed  : Boolean;
                  begin
                     if UVC_Packet_Ring.Is_Active (Ring) then
                        videoPacketSeq := videoPacketSeq + 1;
                        videoPacketScratch.Sequence := videoPacketSeq;
                        videoPacketScratch.Generation := videoGeneration;
                        videoPacketScratch.Length := Unsigned_32 (Actual);
                        videoPacketScratch.Flags := 0;
                        for K in 0 .. Actual - 1 loop
                           videoPacketScratch.Data (K) := Read8 (DMA (Buf_Off), Storage_Offset (K));
                        end loop;
                        UVC_Packet_Ring.Try_Push (videoRingProd, Ring, videoPacketScratch, Pushed);
                        if Pushed then
                           Packet_Pushed := True;
                        end if;
                     end if;
                  end;
               end if;
            end;
         elsif XHCI_Isoch.Is_Ring_Slip (Unsigned_32 (Code)) then
            null;
         end if;
      end loop;
      Top_Up_Video_In;
   end Poll_USB_Video;

   procedure Commit_Video
     (Slot          : Device_Index;
      S             : XHCI_Topology.Speed;
      Vendor_ID     : Unsigned_16;
      Product_ID    : Unsigned_16;
      Total_Desc    : Natural;
      Configuration : USB_Configurations.Configuration)
   is
      Copy_Len : constant Natural :=
        Natural'Min (Total_Desc, USB_Configurations.Maximum_Descriptor_Bytes);
   begin
      videoSlot := Slot;
      videoSpeed := S;
      videoVID := Vendor_ID;
      videoPID := Product_ID;
      videoVCIf := Configuration.Video.Control_Number;
      videoVSIf := Configuration.Video.Stream_Number;
      videoActiveAlt := 0;
      videoStreaming := False;
      videoInDCI := 0;
      videoConfiguredDCI := 0;
      videoInReqBytes := 0;
      videoInArmed := 0;
      videoInNextBuf := 0;
      videoCtrlPhase := VC_Idle;
      videoConfigDescLen := Copy_Len;
      for I in 0 .. Copy_Len - 1 loop
         videoConfigDesc (I) := deviceDMA (Slot).descriptorBytes (I);
      end loop;
      videoGeneration := videoGeneration + 1;
      Log ("slot " & D (Natural (Slot)) & " usb-video ok id=" & H16 (Vendor_ID) & ":" & H16 (Product_ID) &
           " vc-if=" & D (Natural (videoVCIf)) & " vs-if=" & D (Natural (videoVSIf)) &
           " desc=" & D (Copy_Len) & "B (alt=0 idle, led=off)");
   end Commit_Video;

   procedure Configure_Video
     (Slot          : Device_Index;
      S             : XHCI_Topology.Speed;
      Vendor_ID     : Unsigned_16;
      Product_ID    : Unsigned_16;
      Total_Desc    : Natural;
      Configuration : USB_Configurations.Configuration;
      Result        : out Init_Result)
   is
      Actual : Natural;
      OK     : Boolean;
   begin
      Control_Request
        (Slot, TYPE_DEVICE_OUT, REQUEST_SET_CONFIGURATION,
         Unsigned_16 (Configuration.Value), 0, 0, 0, Actual, OK);
      if not OK then
         Result := INIT_CONFIGURE_FAILED;
         return;
      end if;
      --  Deliberately keep VS interface at Alternate Setting 0 (zero bandwidth,
      --  hardware camera LED OFF) until camera.svc starts a capture session.
      Commit_Video (Slot, S, Vendor_ID, Product_ID, Total_Desc, Configuration);
      Result := INIT_OK;
      pragma Unreferenced (Actual);
   end Configure_Video;

   procedure Configure_HID
     (Slot : Device_Index; S : XHCI_Topology.Speed;
      Configuration : USB_Configurations.Configuration;
      Roles : USB_Device_Roles.Selection; Result : out Init_Result)
   is
      Actual : Natural;
      OK : Boolean;
      Code : Completion_Code;
      Ignore_Slot : Natural;
      Done : Boolean;
   begin
      Control_Request (Slot, TYPE_DEVICE_OUT, REQUEST_SET_CONFIGURATION,
                       Unsigned_16 (Configuration.Value), 0, 0, 0, Actual, OK);
      if not OK then Result := INIT_CONFIGURE_FAILED; return; end if;
      if Roles.Mouse then
         Assign_Pipe (Mouse_Pipe, Slot, Configuration.Mouse, Primary_Area);
      end if;
      if Roles.Keyboard then
         Assign_Pipe (Keyboard_Pipe, Slot, Configuration.Keyboard,
                      (if Roles.Mouse then Secondary_Area else Primary_Area));
         --  If a standalone keyboard also exposes a non-boot HID interface
         --  (e.g. Das Keyboard 4 volume knob & media keys), parse its HID
         --  Report Descriptor for Consumer Control (Usage Page 0x0C) and bind
         --  it on the slot's Secondary_Area interrupt pipe.
         if not Roles.Mouse and then pipes (Consumer_Pipe).Slot = 0
           and then Configuration.HID_Raw.Present
           and then Configuration.HID_Raw.Input.Address /= 0
         then
            declare
               Want_Bytes : constant Natural :=
                 Natural'Min
                   (USB_Consumer_Report.Max_Descriptor_Bytes,
                    (if Configuration.HID_Raw.Report_Desc_Bytes > 0
                     then Configuration.HID_Raw.Report_Desc_Bytes
                     else USB_Consumer_Report.Max_Descriptor_Bytes));
               Parsed : USB_Consumer_Report.Layout;
            begin
               Control_Request
                 (Slot, TYPE_INTERFACE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_HID_REPORT,
                  Unsigned_16 (Configuration.HID_Raw.Number), Want_Bytes,
                  Descriptor_Buffer (Slot), Actual, OK);
               if not OK then
                  declare
                     Recovered : constant Boolean := Recover_Control_Stall (Slot);
                     pragma Unreferenced (Recovered);
                  begin
                     null;
                  end;
               elsif Actual > 0 then
                  declare
                     Len : constant Natural :=
                       Natural'Min (Actual, USB_Consumer_Report.Max_Descriptor_Bytes);
                     Raw : USB_Consumer_Report.Byte_Array (0 .. Len - 1);
                  begin
                     for I in Raw'Range loop
                        Raw (I) := Read8 (DMA (Descriptor_Buffer (Slot)), Storage_Offset (I));
                     end loop;
                     USB_Consumer_Report.Parse (Raw, Parsed);
                  end;
                  if Parsed.Valid then
                     consumerLayout := Parsed;
                     Assign_Pipe
                       (Consumer_Pipe, Slot,
                        (Present => True,
                         Number  => Configuration.HID_Raw.Number,
                         Input   => Configuration.HID_Raw.Input),
                        Secondary_Area);
                     Log ("slot " & D (Natural (Slot)) & " consumer ok if=" &
                          D (Natural (Configuration.HID_Raw.Number)) & " mode=" &
                          (if USB_Consumer_Report."=" (Parsed.Mode, USB_Consumer_Report.Mode_Array)
                           then "array" else "bitmap") &
                          " rid=" & D (Natural (Parsed.Report_ID)) &
                          " min=" & D (Parsed.Min_Bytes));
                  end if;
               end if;
            end;
         end if;
      end if;
      Build_Pipe_Configure (Slot, S);
      Submit_Command (Input_Command (TRB_CONFIGURE_ENDPOINT, Slot), Code, Ignore_Slot, Done);
      if not Done or else Code /= CC_SUCCESS then
         Log ("slot " & D (Natural (Slot)) & " configure-ep fail cc=" & Code_Name (Code), True);
         Result := INIT_CONFIGURE_FAILED; return;
      end if;
      --  Parse mouse HID Report Descriptor so physical wheel mice can run in
      --  Report Protocol (protocol 1) instead of 3-byte Boot Protocol (INPUT-001.1).
      --  Keyboards stay in Boot Protocol.
      for K in Pipe_Kind loop
         if pipes (K).Slot = Slot then
            if K = Mouse_Pipe then
               mouseLayout := USB_Mouse_Report.Boot_Fallback;
               Control_Request
                 (Slot, TYPE_INTERFACE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_HID_REPORT,
                  Unsigned_16 (pipes (K).Interface_Number), USB_Mouse_Report.Max_Descriptor_Bytes,
                  Descriptor_Buffer (Slot), Actual, OK);
               if not OK then
                  declare
                     Recovered : constant Boolean := Recover_Control_Stall (Slot);
                     pragma Unreferenced (Recovered);
                  begin
                     null;
                  end;
               elsif Actual > 0 then
                  declare
                     Len : constant Natural :=
                       Natural'Min (Actual, USB_Mouse_Report.Max_Descriptor_Bytes);
                     Raw : USB_Mouse_Report.Byte_Array (0 .. Len - 1);
                  begin
                     for I in Raw'Range loop
                        Raw (I) := Read8 (DMA (Descriptor_Buffer (Slot)), Storage_Offset (I));
                     end loop;
                     USB_Mouse_Report.Parse (Raw, mouseLayout);
                  end;
               end if;
               declare
                  Proto : constant Unsigned_16 :=
                    (if mouseLayout.Valid then HID_REPORT_PROTOCOL else HID_BOOT_PROTOCOL);
               begin
                  Control_Request (Slot, TYPE_CLASS_INTERFACE_OUT, HID_SET_PROTOCOL, Proto,
                                   Unsigned_16 (pipes (K).Interface_Number), 0, 0, Actual, OK);
                  if not OK and then mouseLayout.Valid then
                     --  HID 1.11 7.2.6: devices default to Report Protocol; a
                     --  STALL on SET_PROTOCOL(1) still leaves Report Protocol active.
                     declare
                        Recovered : constant Boolean := Recover_Control_Stall (Slot);
                        pragma Unreferenced (Recovered);
                     begin
                        OK := True;
                     end;
                  end if;
                  if not OK then
                     Log ("slot " & D (Natural (Slot)) & " set-protocol fail " & Pipe_Name (K) &
                          " cc=" & Code_Name (lastControlCode), True);
                     Result := INIT_CONFIGURE_FAILED; return;
                  end if;
                  Log ("slot " & D (Natural (Slot)) & " mouse protocol=" &
                       (if mouseLayout.Valid then "report (wheel=1 min=" & D (mouseLayout.Min_Bytes) & ")"
                        else "boot"));
               end;
            elsif K = Keyboard_Pipe then
               Control_Request (Slot, TYPE_CLASS_INTERFACE_OUT, HID_SET_PROTOCOL, HID_BOOT_PROTOCOL,
                                Unsigned_16 (pipes (K).Interface_Number), 0, 0, Actual, OK);
               if not OK then
                  Log ("slot " & D (Natural (Slot)) & " set-protocol fail " & Pipe_Name (K) &
                       " cc=" & Code_Name (lastControlCode), True);
                  Result := INIT_CONFIGURE_FAILED; return;
               end if;
            end if;
         end if;
      end loop;
      Log ("slot " & D (Natural (Slot)) & " configured roles=" &
           (if Roles.Mouse then "mouse" else "") & (if Roles.Mouse and Roles.Keyboard then "+" else "") &
           (if Roles.Keyboard then "keyboard" else ""));
      Result := INIT_OK;
   end Configure_HID;

   procedure Enumerate_Device
     (Path : XHCI_Topology.Path; Result : out Init_Result;
      Allocated_Slot : out Slot_Or_None) is
      Code : Completion_Code;
      Slot_Id : Natural;
      Done : Boolean;
      Slot : Device_Index;
      S : constant XHCI_Topology.Speed := XHCI_Topology.Device_Speed (Path);
      Actual, Total : Natural;
      Vendor_ID, Product_ID : Unsigned_16 := 0;
      OK : Boolean;
      Ignore : Unsigned_64;
      Configuration : USB_Configurations.Configuration;
      Decoded : USB_Configurations.Decode_Result;
      Roles : USB_Device_Roles.Selection;
      use type USB_Configurations.Decode_Result;
      procedure Fail (Why : Init_Result; Text : String) is
      begin
         Log ("slot " & D (Natural (Slot)) & " " & Text, True);
         Result := Why;
      end Fail;
   begin
      Allocated_Slot := 0;
      Submit_Command (Command_TRB (TRB_ENABLE_SLOT, 0), Code, Slot_Id, Done);
      if not Done then
         Stage ("enable-slot", False, "timeout usbsts=" & H32 (Read32 (operational, OP_USBSTS)) &
                " crcr=" & H32 (Read32 (operational, OP_CRCR)));
         Result := INIT_COMMAND_TIMEOUT; return;
      elsif Code /= CC_SUCCESS or else not Live_Slot (Slot_Id) then
         Stage ("enable-slot", False, "cc=" & Code_Name (Code) & " slot=" & D (Slot_Id));
         Result := INIT_COMMAND_FAILED; return;
      end if;
      Slot := Slot_Id;
      activeSlot := Slot;
      slotPort (Slot) := XHCI_Topology.Root_Port (Path);
      Clear_Slot_DMA (Slot);
      Log ("slot " & D (Natural (Slot)) & " enable ok port=" & D (Natural (slotPort (Slot))) &
           " route=" & H32 (XHCI_Topology.Route_String (Path)));
      Build_Address_Input (Slot, Path);
      Submit_Command (Address_Device_TRB (Slot), Code, Slot_Id, Done);
      if not Done or else Code /= CC_SUCCESS then
         Fail (INIT_ADDRESS_FAILED, "address fail cc=" & Code_Name (Code));
         Disable_Slot_Now (Slot);
         return;
      end if;
      Ignore := CuBit.Waits.Sleep_For (SetAddress_Recovery_Ms);
      --  Learn EP0's packet size before a multi-packet descriptor read.
      Control_Request (Slot, TYPE_DEVICE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_DEVICE, 0,
                       EP0_PROBE_BYTES, Descriptor_Buffer (Slot), Actual, OK);
      if not OK or else Actual /= EP0_PROBE_BYTES or else
        deviceDMA (Slot).descriptorBytes (0) /= DEVICE_DESCRIPTOR_BYTES or else
        deviceDMA (Slot).descriptorBytes (1) /= DEVICE_DESCRIPTOR_TYPE
      then
         Fail (INIT_DESCRIPTOR_FAILED, "device8 fail cc=" & Code_Name (lastControlCode) &
               " len=" & D (Actual));
         Disable_Slot_Now (Slot);
         return;
      end if;
      declare
         Packet : constant Unsigned_32 := EP0_Packet (S, deviceDMA (Slot).descriptorBytes (7));
      begin
         Log ("slot " & D (Natural (Slot)) & " address ok addr=" &
              D (Unsigned_64 (deviceDMA (Slot).deviceContext (3) and 16#FF#)) & " mps0=" &
              D (Unsigned_64 (Packet)));
         if Packet = 0 then
            Fail (INIT_DESCRIPTOR_FAILED, "device8 fail mps0-code=" &
                  D (Natural (deviceDMA (Slot).descriptorBytes (7))));
            Disable_Slot_Now (Slot);
            return;
         elsif Packet /= Default_Packet (S) then
            Build_Evaluate_Packet (Slot, Packet);
            Submit_Command (Input_Command (TRB_EVALUATE_CONTEXT, Slot), Code, Slot_Id, Done);
            if not Done or else Code /= CC_SUCCESS then
               Fail (INIT_CONFIGURE_FAILED, "evaluate fail cc=" & Code_Name (Code));
               Disable_Slot_Now (Slot);
               return;
            end if;
         end if;
      end;
      Control_Request (Slot, TYPE_DEVICE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_DEVICE, 0,
                       DEVICE_DESCRIPTOR_BYTES, Descriptor_Buffer (Slot), Actual, OK);
      if not OK or else Actual < DEVICE_DESCRIPTOR_BYTES then
         Fail (INIT_DESCRIPTOR_FAILED, "device fail cc=" & Code_Name (lastControlCode));
         Disable_Slot_Now (Slot);
         return;
      end if;
      Vendor_ID := Unsigned_16 (deviceDMA (Slot).descriptorBytes (8)) or
        Shift_Left (Unsigned_16 (deviceDMA (Slot).descriptorBytes (9)), 8);
      Product_ID := Unsigned_16 (deviceDMA (Slot).descriptorBytes (10)) or
        Shift_Left (Unsigned_16 (deviceDMA (Slot).descriptorBytes (11)), 8);
      Record_Slot_Device_Desc (Slot, Path, 0);
      Log ("slot " & D (Natural (Slot)) & " device ok id=" &
           H8 (deviceDMA (Slot).descriptorBytes (9)) & H8 (deviceDMA (Slot).descriptorBytes (8)) & ":" &
           H8 (deviceDMA (Slot).descriptorBytes (11)) & H8 (deviceDMA (Slot).descriptorBytes (10)) &
           " class=" & H8 (deviceDMA (Slot).descriptorBytes (4)) & " usb=" &
           H8 (deviceDMA (Slot).descriptorBytes (3)) & H8 (deviceDMA (Slot).descriptorBytes (2)));
      Control_Request (Slot, TYPE_DEVICE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_CONFIGURATION, 0,
                       CONFIG_HEADER_BYTES, Descriptor_Buffer (Slot), Actual, OK);
      if not OK or else Actual < CONFIG_HEADER_BYTES or else
        deviceDMA (Slot).descriptorBytes (1) /= CONFIG_DESCRIPTOR_TYPE
      then
         Fail (INIT_DESCRIPTOR_FAILED, "config fail cc=" & Code_Name (lastControlCode));
         Disable_Slot_Now (Slot);
         return;
      end if;
      Total := Natural (deviceDMA (Slot).descriptorBytes (2)) +
        Natural (deviceDMA (Slot).descriptorBytes (3)) * 256;
      if Total < CONFIG_HEADER_BYTES or else Total > USB_Configurations.Maximum_Descriptor_Bytes then
         Fail (INIT_DESCRIPTOR_FAILED, "config fail total=" & D (Total));
         Disable_Slot_Now (Slot);
         return;
      end if;
      Control_Request (Slot, TYPE_DEVICE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_CONFIGURATION, 0,
                       Total, Descriptor_Buffer (Slot), Actual, OK);
      if not OK or else Actual < Total then
         Fail (INIT_DESCRIPTOR_FAILED, "config fail cc=" & Code_Name (lastControlCode) &
               " len=" & D (Actual) & "/" & D (Total));
         Disable_Slot_Now (Slot);
         return;
      end if;
      declare
         Data : USB_Configurations.Bytes (1 .. Total);
      begin
         for I in Data'Range loop
            Data (I) := deviceDMA (Slot).descriptorBytes (I - 1);
         end loop;
         USB_Configurations.Decode
           (Data, Configuration, Decoded,
            Vendor_ID => Vendor_ID, Product_ID => Product_ID);
      end;
      if Decoded /= USB_Configurations.Decoded then
         Fail (INIT_DESCRIPTOR_FAILED, "config fail malformed len=" & D (Total));
         Disable_Slot_Now (Slot);
         return;
      end if;
      Roles := USB_Device_Roles.Select_Roles
        (Configuration, Mouse_Free => pipes (Mouse_Pipe).Slot = 0,
         Keyboard_Free => pipes (Keyboard_Pipe).Slot = 0, Storage_Free => True,
         CCID_Free => ccidSlot = 0, FIDO_Free => fidoSlot = 0,
         Audio_Free => audioSlot = 0, MIDI_Free => midiSlot = 0,
         HID_Power_Free => hidPowerSlot = 0, Video_Free => videoSlot = 0,
         Bluetooth_Free => btSlot = 0);
      Log ("slot " & D (Natural (Slot)) & " config ok len=" & D (Total) & " mouse-if=" &
           (if Configuration.Mouse.Present then "1" else "0") & " keyboard-if=" &
           (if Configuration.Keyboard.Present then "1" else "0") & " storage-if=" &
           (if Configuration.Storage.Present then "1" else "0") & " ccid-if=" &
           (if Configuration.CCID.Present then "1" else "0") & " fido-if=" &
           (if Configuration.FIDO.Present then "1" else "0") & " hid-raw-if=" &
           (if Configuration.HID_Raw.Present then "1" else "0") & " video-if=" &
           (if Configuration.Video.Present then "1" else "0") & " audio-if=" &
           (if Configuration.Audio.Present then "1" else "0") & " midi-if=" &
           (if Configuration.MIDI.Present then "1" else "0") & " bt-if=" &
           (if Configuration.Bluetooth.Present then "1" else "0") & " hub=" &
           (if Configuration.Hub.Present then "1" else "0") & " role=" &
           USB_Device_Roles.Role_Name (Roles.Kind));
      case Roles.Kind is
         when USB_Device_Roles.Hub_Role =>
            Enumerate_Hub (Slot, Path, Configuration, Result);
         when USB_Device_Roles.Storage_Role =>
            Configure_Storage (Slot, S, Configuration, Result);
         when USB_Device_Roles.CCID_Role =>
            Configure_CCID (Slot, S, Configuration, Roles, Result);
         when USB_Device_Roles.Video_Role =>
            Configure_Video (Slot, S, Vendor_ID, Product_ID, Total, Configuration, Result);
         when USB_Device_Roles.Audio_MIDI_Role =>
            Configure_Audio_MIDI (Slot, S, Configuration, Roles, Result);
         when USB_Device_Roles.Bluetooth_Role =>
            Configure_Bluetooth (Slot, S, Vendor_ID, Product_ID, Configuration, Result);
         when USB_Device_Roles.HID_Role =>
            Configure_HID (Slot, S, Configuration, Roles, Result);
         when USB_Device_Roles.HID_Power_Role =>
            Configure_HID_Power (Slot, S, Vendor_ID, Product_ID, Configuration, Result);
         when USB_Device_Roles.Unsupported =>
            Result := INIT_NOT_BOOT_MOUSE;
      end case;
      if Result /= INIT_OK and then Result not in INIT_COMMAND_TIMEOUT | INIT_COMMAND_FAILED then
         for K in Pipe_Kind loop
            if pipes (K).Slot = Slot then
               pipes (K) := (others => <>);
            end if;
         end loop;
         Disable_Slot_Now (Slot);
      elsif Result = INIT_OK then
         Mark_Slot_Published (Slot, Roles, Configuration);
         Allocated_Slot := Slot;
      end if;
   end Enumerate_Device;

   --  Boot: every storage unit, in slot order, as the optical medium
   --  first (its own read-only probe, unchanged since the optical-only
   --  driver); the first with ISO 9660 content is the boot medium. Every
   --  other unit is then probed as a disk (Probe_Disks).
   procedure Probe_Optical is
      Actual : Natural;
      OK, Valid : Boolean;
      Last_LUN : USB_Optical.Logical_Unit;
      Outcome : USB_Optical.Control_Result;
      Count : Unsigned_64 := 0;
      Capacity : USB_Optical.Capacity_Result;
      Format : USB_Optical.Sector_Format;
      Unit : Slot_Or_None := 0;
      use type USB_Optical.Status_Result;
      use type USB_Optical.Capacity_Result;
      function Wait return USB_Optical.Status_Result is
         Done, Progressed : Boolean;
         Result : USB_Optical.Status_Result;
         Ignore : Unsigned_64;
      begin
         loop
            Poll_Optical_Read (Done, Result, Progressed);
            exit when Done;
            if not Progressed then Ignore := CuBit.Waits.Sleep_For (1); end if;
         end loop;
         return Result;
      end Wait;
      function Run (Kind : USB_Optical.Probe_Kind; LUN : USB_Optical.Logical_Unit) return Boolean is
         Accepted : Boolean;
      begin
         Begin_Bulk (Unit, USB_Optical.Probe (Kind), LUN, Accepted);
         if not Accepted then return False; end if;
         return Wait = USB_Optical.Command_Passed;
      end Run;
      ISO_Primary_Sector : constant := 16;
      function Has_ISO (LUN : USB_Optical.Logical_Unit) return Boolean is
         Accepted : Boolean;
         Result : USB_Optical.Status_Result;
      begin
         if Count <= ISO_Primary_Sector then return False; end if;
         Begin_Bulk (Unit, USB_Optical.Read_Request (ISO_Primary_Sector, 1, Format), LUN, Accepted);
         if not Accepted then return False; end if;
         Result := Wait;
         --  Admission signature only ("CD001", version 1); the filesystem
         --  validates the descriptor with its hostile-input decoder.
         return Result = USB_Optical.Command_Passed and then
           bulkData (1) in 0 | 1 and then
           bulkData (2) = Character'Pos ('C') and then bulkData (3) = Character'Pos ('D') and then
           bulkData (4) = Character'Pos ('0') and then bulkData (5) = Character'Pos ('0') and then
           bulkData (6) = Character'Pos ('1') and then bulkData (7) = 1;
      end Has_ISO;
      --  Unit's LUNs; True when one holds the boot medium.
      function Probe_Unit return Boolean is
      begin
         Control_Request (Unit, TYPE_CLASS_INTERFACE_IN, BOT_GET_MAX_LUN, 0,
                          Unsigned_16 (units (Unit).Interface_Number), 1,
                          Descriptor_Buffer (Unit), Actual, OK);
         Outcome := (if OK then USB_Optical.Control_Success else USB_Optical.Control_Error);
         if not OK and then lastControlCode = CC_STALL and then Recover_Control_Stall (Unit) then
            Outcome := USB_Optical.Control_Stall;
         end if;
         declare
            Data : USB_Optical.Bytes (1 .. Actual);
         begin
            for I in Data'Range loop
               Data (I) := deviceDMA (Unit).descriptorBytes (I - 1);
            end loop;
            USB_Optical.Decode_Max_LUN (Outcome, Data, Last_LUN, Valid);
         end;
         if not Valid then
            Log ("slot " & D (Natural (Unit)) & " storage fail invalid LUN discovery", True);
            return False;
         end if;
         units (Unit).Last_LUN := Last_LUN;
         for LUN in USB_Optical.Logical_Unit range 0 .. Last_LUN loop
            if Run (USB_Optical.Inquiry, LUN) then
               declare
                  Inquiry : constant USB_Optical.Bytes (1 .. 36) := bulkData (1 .. 36);
               begin
                  if USB_Optical.Is_Supported_Inquiry (Inquiry) then
                     for Attempt in 1 .. 5 loop
                        exit when Run (USB_Optical.Test_Unit_Ready, LUN);
                        OK := Run (USB_Optical.Request_Sense, LUN);
                     end loop;
                     if Run (USB_Optical.Read_Capacity, LUN) then
                        declare
                           Response : constant USB_Optical.Bytes (1 .. 8) := bulkData (1 .. 8);
                        begin
                           USB_Optical.Decode_Capacity (Response, Count, Capacity, Format);
                        end;
                        if Capacity = USB_Optical.Capacity_Valid and then Has_ISO (LUN) then
                           opticalLUN := LUN;
                           opticalBlocks := Count;
                           storageFormat := Format;
                           Log ("slot " & D (Natural (Unit)) & " optical ok lun=" &
                                D (Natural (LUN)) & " blocks=" & D (Count) & " sector=" &
                                D (Natural (2048 / USB_Optical.Sectors_Per_Block (Format))));
                           --  The live-boot regression's marker.
                           Trace ("optical LUN=" & D (Natural (LUN)));
                           return True;
                        end if;
                     end if;
                  end if;
               end;
            end if;
         end loop;
         Log ("slot " & D (Natural (Unit)) & " optical fail no supported medium", True);
         return False;
      end Probe_Unit;
   begin
      for S in 1 .. enabledSlots loop
         if units (S).Present then
            Unit := S;
            if not opticalSelected and then Probe_Unit then
               storageSlot := S;
               opticalSelected := True;
            else
               units (S).Needs_Probe := True;
            end if;
            Release_Optical_Read;
         end if;
      end loop;
   end Probe_Optical;

   --  Boot: the disk probes Probe_Optical left, to their end (bounded by
   --  Probe_Deadline_Ms each), before devmgr's configure reply.
   procedure Probe_Disks is
      Progressed : Boolean;
      Ignore : Unsigned_64;
   begin
      while Storage_Busy loop
         if Collect_Event then
            null;
         end if;
         Poll_Command;
         Run_Storage (Progressed);
         if not Progressed then
            Ignore := CuBit.Waits.Sleep_For (1);
         end if;
      end loop;
   end Probe_Disks;

   function Optical_Block_Count return Unsigned_64 is (opticalBlocks);
   function Optical_Read_Buffer return System.Address is
     (To_Address (Integer_Address (DMA_VIRT_BASE + BULK_DATA_OFFSET)));
   function Optical_Deadline return Unsigned_64 is
     (if opticalQueued then PM.Plus (Now_Ms, 1)
      elsif bulkOwner = Optical_Owner and then Bulk_Active then bulkDeadline
      else Unsigned_64'Last);
   procedure Start_Optical_Read
     (First : Unsigned_32; Count : USB_Optical.Read_Block_Count; Accepted : out Boolean) is
   begin
      Accepted := False;
      if not USB_Optical.Read_Fits (First, Count, opticalBlocks) then return; end if;
      if First > Unsigned_32'Last / USB_Optical.Sectors_Per_Block (storageFormat) then return; end if;
      Begin_Bulk (storageSlot, USB_Optical.Read_Request (First, Count, storageFormat), opticalLUN, Accepted);
      if not Accepted and then storageSlot /= 0 and then not units (storageSlot).Broken then
         --  The disk holds the bulk buffers: this read follows it.
         opticalQueued := True;
         opticalQueuedFirst := First;
         opticalQueuedCount := Count;
         Accepted := True;
      end if;
   end Start_Optical_Read;

   ---------------------------------------------------------------------------
   --  Controller bring-up
   ---------------------------------------------------------------------------
   procedure Set_Identity
     (Location : String; Identity : XHCI_Controller_Identity.Identity;
      Mode : Runtime_Interrupt_Mode) is
   begin
      if Location'Length = Location_Length then
         locationText := Location;
      end if;
      XHCI.identity := Identity;
      interruptMode := Mode;
   end Set_Identity;

   --  Poll a register until (value and Mask) = Expected, at most Limit_Ms
   --  milliseconds; Elapsed is how long it took (or the limit).
   function Wait_For_Bits
     (Base : System.Address; Offset : Storage_Offset; Mask, Expected : Unsigned_32;
      Limit_Ms : Natural; Elapsed : out Unsigned_64) return Boolean
   is
      Started : constant Unsigned_64 := Now_Ms;
      Ignore : Unsigned_64;
   begin
      Elapsed := 0;
      for Attempt in 0 .. Limit_Ms loop
         if (Read32 (Base, Offset) and Mask) = Expected then
            Elapsed := PM.Since (Now_Ms, Started);
            return True;
         end if;
         exit when PM.Since (Now_Ms, Started) >= Unsigned_64 (Limit_Ms);
         Ignore := CuBit.Waits.Sleep_For (1);
      end loop;
      Elapsed := PM.Since (Now_Ms, Started);
      --  A terminal observation at the timeout boundary.
      return (Read32 (Base, Offset) and Mask) = Expected;
   end Wait_For_Bits;

   function Firmware_Handoff (HCC : Unsigned_32) return Boolean is
      Offset : Unsigned_64 := XHCI_Legacy.First_Offset (HCC);
      Header, Before : Unsigned_32;
      Distance, Waited : Unsigned_64;
      Capability_Id_Mask : constant Unsigned_32 := 16#FF#;
   begin
      for Entry_Number in 1 .. Natural (barMappedBytes / 4) loop
         if Offset = 0 then
            Stage ("handoff", True, "legacy=absent");
            return True;
         elsif not XHCI_Legacy.Fits (Offset, 4, barMappedBytes) then
            Stage ("handoff", False, "xecp-out-of-range offset=" & H32 (Unsigned_32 (Offset)));
            return False;
         end if;
         Header := Read32 (barBase, Storage_Offset (Offset));
         if Header = Unsigned_32'Last or else (Header and Capability_Id_Mask) = 0 then
            Stage ("handoff", False, "xecp-invalid header=" & H32 (Header));
            return False;
         end if;
         if (Header and Capability_Id_Mask) = XHCI_Legacy.LEGACY_ID then
            if not XHCI_Legacy.Fits (Offset, 8, barMappedBytes) then
               return False;
            end if;
            Before := Header;
            --  7.1.1: request OS ownership; never forcibly clear BIOS's.
            Write32 (barBase, Storage_Offset (Offset), Header or XHCI_Legacy.OS_OWNED);
            if not Wait_For_Bits (barBase, Storage_Offset (Offset),
              XHCI_Legacy.BIOS_OWNED or XHCI_Legacy.OS_OWNED, XHCI_Legacy.OS_OWNED,
              Register_Wait_Ms, Waited)
            then
               Stage ("handoff", False, "timeout before=" & H32 (Before) & " now=" &
                      H32 (Read32 (barBase, Storage_Offset (Offset))));
               return False;
            end if;
            Write32 (barBase, Storage_Offset (Offset + 4),
                     XHCI_Legacy.Disable_SMIs (Read32 (barBase, Storage_Offset (Offset + 4))));
            Stage ("handoff", True, "legacy=acquired before=" & H32 (Before) & " after=" &
                   H32 (Read32 (barBase, Storage_Offset (Offset))) & " ms=" & D (Waited));
            --  The live-boot regression's marker.
            Trace ("firmware ownership acquired=" & H32 (Read32 (barBase, Storage_Offset (Offset))));
            return True;
         end if;
         Distance := XHCI_Legacy.Next_Distance (Header);
         Offset := (if Distance = 0 then 0 else Offset + Distance);
      end loop;
      Stage ("handoff", False, "xecp-walk-exhausted");
      return False;
   end Firmware_Handoff;

   procedure Enumerate_Root_Port (Port : Root_Port_Number; Result : out Init_Result) is
      Status : Unsigned_32 := Read_Port (Port);
      Path : XHCI_Topology.Path;
      Waited : Unsigned_64 := 0;
      Ignore : Unsigned_64;
   begin
      case XHCI_Ports.Before_Enumeration (Status) is
         when XHCI_Ports.Disconnected =>
            Result := INIT_NO_DEVICE;
            return;
         when XHCI_Ports.Start_Reset =>
            Write32 (operational, PORTSC (Port), XHCI_Ports.Reset_Write (Status));
         when XHCI_Ports.Wait_For_Reset | XHCI_Ports.Already_Enabled =>
            null;
      end case;
      if not Wait_For_Bits (operational, PORTSC (Port), PORTSC_WPR or PORTSC_PR or PORTSC_PED,
                            PORTSC_PED, Port_Reset_Wait_Ms, Waited)
      then
         Log ("port " & D (Natural (Port)) & " reset fail ms=" & D (Waited) & " " &
              Port_Text (Read_Port (Port)), True);
         Result := INIT_PORT_RESET_TIMEOUT;
         return;
      end if;
      --  USB 2.0 7.1.7.5: reset recovery before the first request.
      Ignore := CuBit.Waits.Sleep_For (PM.Reset_Recovery_Ms);
      Status := Read_Port (Port);
      Log ("port " & D (Natural (Port)) & " reset ok ms=" & D (Waited) & " " & Port_Text (Status));
      case Speed (Status) is
         when SPEED_FULL => Path := XHCI_Topology.Root (Port, XHCI_Topology.Full_Speed);
         when SPEED_LOW => Path := XHCI_Topology.Root (Port, XHCI_Topology.Low_Speed);
         when SPEED_HIGH => Path := XHCI_Topology.Root (Port, XHCI_Topology.High_Speed);
         when SPEED_SUPER | SPEED_SUPER_PLUS => Path := XHCI_Topology.Root (Port, XHCI_Topology.Super_Speed);
         when others =>
            Log ("port " & D (Natural (Port)) & " speed fail " & Port_Text (Status), True);
            Result := INIT_ADDRESS_FAILED;
            return;
      end case;
      declare
         Ignore_Slot : Slot_Or_None;
      begin
         Enumerate_Device (Path, Result, Ignore_Slot);
      end;
   end Enumerate_Root_Port;

   procedure Initialize
     (barPhys  : Unsigned_64;
      barPages : Unsigned_64;
      dmaPhys  : Unsigned_64;
      expectedScratchpads : XHCI_Capabilities.Scratchpad_Buffer_Count;
      expectedSlots : XHCI_DMA_Layout.Slot_Count;
      result   : out Init_Result)
   is
      Cap_Dword, HCS1, HCS2, HCC1, Page_Sizes : Unsigned_32;
      Max_Slots_Value : Natural;
      Scratchpads : XHCI_Capabilities.Scratchpad_Buffer_Count;
      Layout : constant Allocation := Plan (expectedScratchpads, expectedSlots);
      Halt_Ms, Reset_Ms, Ready_Ms, Run_Ms : Unsigned_64 := 0;
      Settle_Events : Natural := 0;
      Settle_Ms : Unsigned_64 := 0;
      Settle_End : Settle.Verdict := Settle.Keep_Waiting;
      Ignore : Unsigned_64;
      Quirk_Set : CI.Quirk_Set;
      Quirk_Text : String (1 .. 80) := [others => ' '];
      Quirk_Length : Natural := 0;
      Port_Result : Init_Result;
   begin
      result := INIT_BAD_CAPABILITY;
      maxPorts := 0;
      connectedPorts := 0;
      activeSlot := 0;
      enabledSlots := 0;
      dmaPhysical := dmaPhys;
      commands := R.Fresh_Producer;
      events := R.Fresh_Consumer;
      command := (others => <>);
      ep0State := [others => (others => <>)];
      pipes := [others => (others => <>)];
      storageSlot := 0;
      mouseDiagnostics := (others => <>);
      barMappedBytes := 0;

      if barPhys = 0 or else barPages = 0 or else barPages > 256 or else dmaPhys = 0 then
         Stage ("identify", False, "configure bar=" & H32 (Low (barPhys)) & " pages=" & D (barPages));
         return;
      end if;
      --  Through its register handle (its manifest's "registers" binding).
      if not CuBit.Handles.Devices.Map_Device
        (Startup.Registers, barPhys, BAR_VIRT_BASE, barPages, Read_Only => False)
      then
         Stage ("identify", False, "map refused bar=" & H32 (Low (barPhys)));
         result := INIT_MAP_FAILED;
         return;
      end if;
      barBase := To_Address (Integer_Address (BAR_VIRT_BASE));
      barMappedBytes := barPages * PAGE_SIZE;
      Cap_Dword := Read32 (barBase, REG_CAPLENGTH);
      if Read8 (barBase, REG_CAPLENGTH) < MINIMUM_CAPLENGTH then
         Stage ("identify", False, "caplength=" & H32 (Cap_Dword));
         return;
      end if;
      operational := barBase + Storage_Offset (Read8 (barBase, REG_CAPLENGTH));
      HCS1 := Read32 (barBase, REG_HCSPARAMS1);
      HCS2 := Read32 (barBase, REG_HCSPARAMS2);
      HCC1 := Read32 (barBase, REG_HCCPARAMS1);
      Page_Sizes := Read32 (operational, OP_PAGESIZE);
      doorbellBase := barBase + Storage_Offset (Read32 (barBase, REG_DBOFF) and DBOFF_MASK);
      runtimeBase := barBase + Storage_Offset (Read32 (barBase, REG_RTSOFF) and RTSOFF_MASK);
      Max_Slots_Value := Natural (Max_Slots (HCS1));
      maxPorts := Natural'Min (Natural (Max_Ports (HCS1)), MAX_ROOT_PORTS);
      contextStride := (if (HCC1 and HCCPARAMS1_CSZ) = 0 then CONTEXT_DWORDS_32 else CONTEXT_DWORDS_64);
      Scratchpads := XHCI_Capabilities.Scratchpad_Count (HCS2);
      Stage ("identify", True,
             "pci=" & H16 (identity.Vendor) & ":" & H16 (identity.Device) & " rev=" &
             H8 (identity.Revision) & " hci=" & H16 (HCI_Version (Cap_Dword)) & " ports=" &
             D (maxPorts) & " slots=" & D (Max_Slots_Value) & " intrs=" &
             D (Unsigned_64 (Max_Interrupters (HCS1))) & " ctx=" & D (contextStride * 4) &
             " scratch=" & D (Natural (Scratchpads)) & " irq=" &
             (case interruptMode is
                 when INTERRUPT_POLLING => "polled", when INTERRUPT_MSI => "msi",
                 when INTERRUPT_MSIX => "msix"));
      Trace ("hcsparams1=" & H32 (HCS1) & " hcsparams2=" & H32 (HCS2) & " hccparams1=" &
             H32 (HCC1) & " pagesize=" & H32 (Page_Sizes));
      Quirk_Set := CI.Quirks (identity, HCI_Version (Cap_Dword));
      for Q in CI.Quirk loop
         if Quirk_Set (Q) then
            declare
               Name : constant String := (if Quirk_Length = 0 then "" else ",") & CI.Quirk_Name (Q);
            begin
               if Quirk_Length + Name'Length <= Quirk_Text'Length then
                  Quirk_Text (Quirk_Length + 1 .. Quirk_Length + Name'Length) := Name;
                  Quirk_Length := Quirk_Length + Name'Length;
               end if;
            end;
         end if;
      end loop;
      Stage ("quirks", True, (if Quirk_Length = 0 then "none" else Quirk_Text (1 .. Quirk_Length)) &
             " runtime-effect=" & (if CI.Changes_Runtime (Quirk_Set) then "yes" else "none"));

      if Max_Slots_Value = 0 or else maxPorts = 0 or else (HCC1 and HCCPARAMS1_AC64) = 0 then
         Stage ("identify", False, "unsupported slots/ports/ac64 hccparams1=" & H32 (HCC1));
         return;
      end if;
      if (Page_Sizes and PAGESIZE_4K) = 0 then
         Stage ("identify", False, "no 4k pages pagesize=" & H32 (Page_Sizes));
         result := INIT_PAGE_SIZE_UNSUPPORTED;
         return;
      end if;
      --  devmgr sized the device areas from the same register; it may have
      --  allocated fewer (a DMA ceiling), never more.
      if expectedSlots > Max_Slots_Value then
         Stage ("identify", False, "slots=" & D (Max_Slots_Value) & " allocated-for=" &
                D (Natural (expectedSlots)));
         result := INIT_DMA_LAYOUT_MISMATCH;
         return;
      end if;
      if Scratchpads /= expectedScratchpads then
         Stage ("identify", False, "scratchpads=" & D (Natural (Scratchpads)) & " allocated-for=" &
                D (Natural (expectedScratchpads)));
         result := INIT_DMA_LAYOUT_MISMATCH;
         return;
      end if;

      if not Firmware_Handoff (HCC1) then
         result := INIT_FIRMWARE_HANDOFF_FAILED;
         return;
      end if;

      --  5.4.1: clear R/S and wait for HCH before HCRST.
      if (Read32 (operational, OP_USBSTS) and USBSTS_HCH) = 0 then
         Write32 (operational, OP_USBCMD, Read32 (operational, OP_USBCMD) and not USBCMD_RUN);
         if not Wait_For_Bits (operational, OP_USBSTS, USBSTS_HCH, USBSTS_HCH, Register_Wait_Ms, Halt_Ms) then
            Stage ("reset", False, "halt-timeout usbsts=" & H32 (Read32 (operational, OP_USBSTS)));
            result := INIT_STOP_TIMEOUT;
            return;
         end if;
      end if;
      Write32 (operational, OP_USBCMD, USBCMD_HCRST);
      if not Wait_For_Bits (operational, OP_USBCMD, USBCMD_HCRST, 0, Register_Wait_Ms, Reset_Ms) or else
         not Wait_For_Bits (operational, OP_USBSTS, USBSTS_CNR, 0, Register_Wait_Ms, Ready_Ms)
      then
         Stage ("reset", False, "hcrst-timeout usbcmd=" & H32 (Read32 (operational, OP_USBCMD)) &
                " usbsts=" & H32 (Read32 (operational, OP_USBSTS)));
         result := INIT_RESET_TIMEOUT;
         return;
      end if;

      --  The completion mailboxes for exactly the slots enabled below.
      if mailboxStore = null or else mailboxStore.Slots /= expectedSlots then
         mailboxStore := new XHCI_Completions.Mailboxes (Slots => expectedSlots);
      end if;
      XHCI_Completions.Clear (mailboxStore.all);
      enabledSlots := expectedSlots;
      declare
         Bytes : array (Natural range 0 .. Pages (Layout) * 4096 - 1) of Unsigned_8
           with Import, Address => DMA (0);
      begin
         for I in Bytes'Range loop
            Bytes (I) := 0;
         end loop;
      end;
      if Scratchpads > 0 then
         declare
            Pointers : Address_Array (0 .. Scratchpads - 1)
              with Import, Address => DMA (Layout.Scratch_Array);
         begin
            for I in Pointers'Range loop
               Pointers (I) := dmaPhys + Layout.Scratch_First + Unsigned_64 (I) * PAGE_SIZE;
            end loop;
         end;
         dcbaa (0) := Phys (Layout.Scratch_Array);
      end if;
      Init_Ring (COMMAND_RING_OFFSET);
      erst := (ringBase => Phys (EVENT_RING_OFFSET), ringSize => R.Event_Entries, reserved => 0);
      Write64 (operational, OP_DCBAAP, Phys (DCBAA_OFFSET));
      Write64 (operational, OP_CRCR, Phys (COMMAND_RING_OFFSET) or Unsigned_64 (CRCR_RCS));
      Write32 (runtimeBase + RT_INTR0, INTR_IMAN, 0);
      Write32 (runtimeBase + RT_INTR0, INTR_IMOD, 0);
      Write32 (runtimeBase + RT_INTR0, INTR_ERSTSZ, ONE_SEGMENT);
      Write64 (runtimeBase + RT_INTR0, INTR_ERDP, Phys (EVENT_RING_OFFSET));
      Write64 (runtimeBase + RT_INTR0, INTR_ERSTBA, Phys (ERST_OFFSET));
      Write32 (operational, OP_CONFIG, Unsigned_32 (enabledSlots));
      Write32 (operational, OP_USBCMD, USBCMD_RUN);
      if not Wait_For_Bits (operational, OP_USBSTS, USBSTS_HCH, 0, Register_Wait_Ms, Run_Ms) then
         Stage ("reset", False, "run-timeout usbsts=" & H32 (Read32 (operational, OP_USBSTS)));
         result := INIT_START_TIMEOUT;
         return;
      end if;
      Stage ("reset", True, "halt-ms=" & D (Halt_Ms) & " reset-ms=" & D (Reset_Ms) & " cnr-ms=" &
             D (Ready_Ms) & " run-ms=" & D (Run_Ms) & " usbsts=" & H32 (Read32 (operational, OP_USBSTS)));
      Stage ("interrupter", True,
             "iman=" & H32 (Read32 (runtimeBase + RT_INTR0, INTR_IMAN)) & " imod=" &
             H32 (Read32 (runtimeBase + RT_INTR0, INTR_IMOD)) & " erstsz=" &
             D (Unsigned_64 (Read32 (runtimeBase + RT_INTR0, INTR_ERSTSZ))) & " erdp=" &
             H32 (Read32 (runtimeBase + RT_INTR0, INTR_ERDP)) & " events=" & D (Natural (R.Event_Entries)) &
             " slots-enabled=" & D (Unsigned_64 (Read32 (operational, OP_CONFIG))));

      --  The boot discovery window (XHCI_Boot_Settle): until every root
      --  port has held still for Settle.Quiet_Ms, at most Settle.Limit_Ms.
      --  The event ring is drained so port-change events cannot fill it.
      declare
         Started : constant Unsigned_64 := Now_Ms;
         Still_Since : Unsigned_64 := Started;
         Seen : array (1 .. maxPorts) of Unsigned_32;
         Status : Unsigned_32;
         Any_Moving : Boolean;
      begin
         for Port in Seen'Range loop
            Seen (Port) := Settle.Attachment (Read_Port (Port));
         end loop;
         loop
            while Collect_Event loop
               Settle_Events := Settle_Events + 1;
               Still_Since := Now_Ms;
            end loop;
            Any_Moving := False;
            for Port in Seen'Range loop
               Status := Read_Port (Port);
               if Settle.Attachment (Status) /= Seen (Port) then
                  Seen (Port) := Settle.Attachment (Status);
                  Still_Since := Now_Ms;
               end if;
               Any_Moving := Any_Moving or else Settle.Moving (Status);
            end loop;
            Settle_End := Settle.Decide
              (PM.Since (Now_Ms, Started), PM.Since (Now_Ms, Still_Since), Any_Moving);
            exit when Settle_End /= Settle.Keep_Waiting;
            Ignore := CuBit.Waits.Sleep_For (Boot_Settle_Step_Ms);
         end loop;
         Settle_Ms := PM.Since (Now_Ms, Started);
      end;
      connectedPorts := 0;
      declare
         Empty_Ports : Natural := 0;
      begin
         for Port in 1 .. maxPorts loop
            if Connected (Read_Port (Port)) then
               connectedPorts := connectedPorts + 1;
               Log ("port " & D (Port) & " start " & Port_Text (Read_Port (Port)));
            else
               Empty_Ports := Empty_Ports + 1;
               Trace ("port " & D (Port) & " start " & Port_Text (Read_Port (Port)));
            end if;
         end loop;
         Stage ("settle", True, "ms=" & D (Settle_Ms) & " ended=" & Settle.Verdict_Name (Settle_End) &
                " quiet-ms=" & D (Unsigned_64 (Settle.Quiet_Ms)) & " events=" & D (Settle_Events) &
                " connected=" & D (connectedPorts) & " empty=" & D (Empty_Ports));
      end;

      for Port in 1 .. maxPorts loop
         if Connected (Read_Port (Port)) then
            Enumerate_Root_Port (Port, Port_Result);
            if Port_Result in INIT_COMMAND_TIMEOUT | INIT_COMMAND_FAILED then
               result := Port_Result;
               return;
            end if;
         end if;
      end loop;
      activeSlot := (if pipes (Mouse_Pipe).Slot /= 0 then pipes (Mouse_Pipe).Slot
                     elsif pipes (Keyboard_Pipe).Slot /= 0 then pipes (Keyboard_Pipe).Slot
                     else storageSlot);
      result := INIT_OK;
   end Initialize;

   function Port_Count return Natural is (maxPorts);
   function Connected_Port_Count return Natural is (connectedPorts);
   function Device_Slot return Natural is (activeSlot);
   function Has_Keyboard return Boolean is (pipes (Keyboard_Pipe).Slot /= 0);
   function Has_Mouse return Boolean is (pipes (Mouse_Pipe).Slot /= 0);
   function Has_Storage return Boolean is (opticalSelected);
   function Has_Disk return Boolean is
     (for some S in Device_Index => disks (S).Status.Presence = Disk_Ready);

   procedure Start_Boot_Mouse_Transfers is
   begin
      Start_Pipe (Mouse_Pipe);
   end Start_Boot_Mouse_Transfers;

   procedure Start_Boot_Keyboard_Transfers is
   begin
      Start_Pipe (Keyboard_Pipe);
   end Start_Boot_Keyboard_Transfers;

   procedure Start_Consumer_Transfers is
   begin
      Start_Pipe (Consumer_Pipe);
   end Start_Consumer_Transfers;

   ---------------------------------------------------------------------------
   --  Ports (hotplug): Port Status Change events and deadlines
   ---------------------------------------------------------------------------
   type Engine_Step is
     (Engine_Idle, Engine_Enable, Engine_Address, Engine_Address_Recovery,
      Engine_Device8, Engine_Evaluate, Engine_Device18, Engine_Config9,
      Engine_Config_Full, Engine_Set_Config, Engine_Hub_Desc, Engine_Hub_Depth,
      Engine_FIDO_Report, Engine_HID_Power_Report, Engine_Configure, Engine_Hub_Power, Engine_Hub_Wait,
      Engine_Audio_Alt_In, Engine_Audio_Alt_Out, Engine_Audio_Rate, Engine_Audio_Rate_Out,
      Engine_Mouse_Report_Desc, Engine_Protocol_Mouse, Engine_Protocol_Keyboard);
   type Engine_State is record
      Step      : Engine_Step := Engine_Idle;
      Port      : Port_Or_None := 0;
      Parent_Hub : Hub_Or_None := 0;
      Parent_Port : Natural range 0 .. MAX_HUB_PORTS := 0;
      Slot      : Slot_Or_None := 0;
      Path      : XHCI_Topology.Path;
      Issued    : Boolean := False;
      Cancelled : Boolean := False;
      Wait_Until, Started_At : Unsigned_64 := 0;
      Total     : Natural := 0;
      Vendor_ID, Product_ID : Unsigned_16 := 0;
      Packet0   : Unsigned_32 := 0;
      Configuration : USB_Configurations.Configuration;
      Hub       : USB_Hubs.Descriptor;
      Hub_Port  : Natural range 0 .. 255 := 0;
      Roles     : USB_Device_Roles.Selection;
      Control   : Control_Transfer;
   end record;
   engine : Engine_State;

   procedure Try_Complete_Release (Port : Root_Port_Number) is
   begin
      if ports (Port).Current = PM.Releasing and then Slots_Of (Port) = 0 and then
        not (engine.Step /= Engine_Idle and then engine.Port = Port)
      then
         PM.Released (ports (Port), Connected (Read_Port (Port)), Now_Ms);
         Log ("port " & D (Natural (Port)) & " released next=" & PM.Phase_Name (ports (Port).Current));
      end if;
   end Try_Complete_Release;

   procedure Execute (Port : Root_Port_Number; A : PM.Action; Status : Unsigned_32; Was : PM.Phase) is
      Count : Natural := 0;
   begin
      case A is
         when PM.No_Action => null;
         when PM.Start_Reset =>
            portResetStarted (Port) := Now_Ms;
            Write32 (operational, PORTSC (Port), XHCI_Ports.Reset_Write (Status));
            Log ("port " & D (Natural (Port)) & " debounce ok ms=" & D (PM.Debounce_Stable_Ms) &
                 " reset start " & Port_Text (Status));
         when PM.Give_Up =>
            Log ("port " & D (Natural (Port)) & " " & PM.Phase_Name (Was) & " fail gave up " &
                 Port_Text (Status), True);
         when PM.Release_Slots =>
            for S in 1 .. enabledSlots loop
               if slotPort (S) = Port and then not slotRetired (S) then
                  Retire_Slot (S);
                  Count := Count + 1;
               end if;
            end loop;
            if engine.Step /= Engine_Idle and then engine.Port = Port then
               engine.Cancelled := True;
            end if;
            health.Detaches := health.Detaches + 1;
            Log ("port " & D (Natural (Port)) & " detach slots=" & D (Count) & " " & Port_Text (Status));
      end case;
   end Execute;

   --  Read PORTSC, acknowledge its change bits, step the port's machine;
   --  repeat while new change bits appear (bounded).
   procedure Port_Step (Port : Root_Port_Number; Changed : Boolean) is
      Status : Unsigned_32;
      A : PM.Action;
      Was : PM.Phase;
   begin
      for Reading in 1 .. Port_Change_Rereads loop
         Status := Read_Port (Port);
         exit when Reading > 1 and then Changes (Status) = 0;
         if Changes (Status) /= 0 then
            --  5.4.8 / 4.19.2: RW1C, so further changes raise new events.
            Write32 (operational, PORTSC (Port), Acknowledge_Changes (Status));
         end if;
         Was := ports (Port).Current;
         PM.Step (ports (Port), PM.Observe (Status), Now_Ms, A);
         if Was /= ports (Port).Current or else A /= PM.No_Action then
            if Was = PM.Empty and then ports (Port).Current = PM.Debouncing then
               Log ("port " & D (Natural (Port)) & " connect " & Port_Text (Status));
            elsif Was = PM.Resetting and then ports (Port).Current = PM.Recovering then
               Log ("port " & D (Natural (Port)) & " reset ok ms=" &
                    D (PM.Since (Now_Ms, portResetStarted (Port))) & " " & Port_Text (Status));
            elsif Was = PM.Debouncing and then ports (Port).Current = PM.Recovering then
               Log ("port " & D (Natural (Port)) & " debounce ok enabled " & Port_Text (Status));
            elsif ports (Port).Current = PM.Empty and then Was /= PM.Releasing then
               Log ("port " & D (Natural (Port)) & " disconnect during " & PM.Phase_Name (Was));
            end if;
            Execute (Port, A, Status, Was);
         end if;
         Try_Complete_Release (Port);
         exit when not Changed and then Changes (Status) = 0;
      end loop;
   end Port_Step;

   procedure Handle_Port_Event (Port : Natural) is
   begin
      if Port in 1 .. maxPorts then
         Port_Step (Port, True);
      end if;
   end Handle_Port_Event;

   ---------------------------------------------------------------------------
   --  The enumeration engine: one hot-plugged root-port device at a time,
   --  one command or control transfer per step, never waiting.
   ---------------------------------------------------------------------------
   procedure Engine_Done (Success : Boolean; Text : String) is
      Port : constant Port_Or_None := engine.Port;
   begin
      if not Success then
         health.Enumeration_Failures := health.Enumeration_Failures + 1;
         Log ("slot " & D (Natural (engine.Slot)) & " " & Text, True);
         for K in Pipe_Kind loop
            if engine.Slot /= 0 and then pipes (K).Slot = engine.Slot then
               pipes (K) := (others => <>);
            end if;
         end loop;
         if engine.Slot /= 0 then
            Retire_Slot (engine.Slot);
         end if;
      end if;
      engine.Step := Engine_Idle;
      if engine.Parent_Hub /= 0 then
         if Success and then hubs (engine.Parent_Hub).Active
           and then engine.Parent_Port in Hub_Port_Slot_Index
         then
            hubs (engine.Parent_Hub).Child_Slot (engine.Parent_Port) := engine.Slot;
            health.Attaches := health.Attaches + 1;
            Log ("hub slot " & D (Natural (hubs (engine.Parent_Hub).Slot)) &
                 " port " & D (Natural (engine.Parent_Port)) & " attached slot=" &
                 D (Natural (engine.Slot)) & " ms=" &
                 D (PM.Since (Now_Ms, engine.Started_At)) & " " & Text);
         end if;
         if Port /= 0 and then ports (Port).Current = PM.Releasing then
            Try_Complete_Release (Port);
         end if;
      elsif Port /= 0 then
         if ports (Port).Current = PM.Enumerating then
            if Success then
               PM.Finished (ports (Port), True);
               health.Attaches := health.Attaches + 1;
               Log ("port " & D (Natural (Port)) & " attached slot=" & D (Natural (engine.Slot)) &
                    " ms=" & D (PM.Since (Now_Ms, engine.Started_At)) & " " & Text);
            elsif engine.Cancelled then
               PM.Finished (ports (Port), False);
            else
               declare
                  Retrying : Boolean;
               begin
                  PM.Retry_Or_Fail (ports (Port), Connected (Read_Port (Port)), Retrying);
                  if Retrying then
                     Log ("port " & D (Natural (Port)) & " enumerate retry " &
                          D (Natural (ports (Port).Enum_Retries)) & "/" &
                          D (Natural (PM.Enum_Retry_Limit)) & " (resetting)");
                     Try_Complete_Release (Port);
                  end if;
               end;
            end if;
         else
            Try_Complete_Release (Port);
         end if;
      end if;
   end Engine_Done;

   --  Begin step Next: commands and controls are issued by Run_Engine.
   procedure Engine_Next (Next : Engine_Step) is
   begin
      engine.Step := Next;
      engine.Issued := False;
   end Engine_Next;

   procedure Engine_Control (Request_Type, Request : Unsigned_8; Value, Index : Unsigned_16;
                             Length : Natural; Buffer : Unsigned_64) is
   begin
      if not engine.Issued then
         if not ep0State (engine.Slot).Busy then
            Start_Control (engine.Control, engine.Slot, Request_Type, Request, Value, Index,
                           Length, Buffer);
            engine.Issued := True;
         end if;
      else
         Poll_Control (engine.Control);
      end if;
   end Engine_Control;

   function Engine_Control_Finished return Boolean is
     (engine.Issued and then not engine.Control.Active);
   function Engine_Control_OK return Boolean is
     (engine.Control.Result = Control_OK);

   procedure Engine_Command (Item : TRB) is
   begin
      if not engine.Issued and then Command_Free then
         Issue_Command (Item, Engine_Owner);
         engine.Issued := True;
      end if;
   end Engine_Command;

   function Engine_Command_Finished return Boolean is (Command_Done_For (Engine_Owner));

   procedure Run_Engine is
      Now : constant Unsigned_64 := Now_Ms;
      Code : Completion_Code;
      Slot_Id : Natural;
      Status : Unsigned_32;
      Desc : Unsigned_64;
      Decoded : USB_Configurations.Decode_Result;
      use type USB_Configurations.Decode_Result;
   begin
      if engine.Step = Engine_Idle then
         for Port in 1 .. maxPorts loop
            if ports (Port).Current = PM.Ready then
               Status := Read_Port (Port);
               PM.Claim (ports (Port));
               engine := (Step => Engine_Enable, Port => Port, Started_At => Now, others => <>);
               case Speed (Status) is
                  when SPEED_FULL => engine.Path := XHCI_Topology.Root (Port, XHCI_Topology.Full_Speed);
                  when SPEED_LOW => engine.Path := XHCI_Topology.Root (Port, XHCI_Topology.Low_Speed);
                  when SPEED_HIGH => engine.Path := XHCI_Topology.Root (Port, XHCI_Topology.High_Speed);
                  when SPEED_SUPER | SPEED_SUPER_PLUS =>
                     engine.Path := XHCI_Topology.Root (Port, XHCI_Topology.Super_Speed);
                  when others =>
                     Engine_Done (False, "speed fail " & Port_Text (Status));
                     return;
               end case;
               Log ("port " & D (Natural (Port)) & " enumerate start " & Port_Text (Status));
               exit;
            end if;
         end loop;
         if engine.Step = Engine_Idle then
            return;
         end if;
      end if;

      --  A detach while enumerating (root port or parent hub): finish the
      --  outstanding operation, then give the slot back.
      if engine.Step /= Engine_Idle and then engine.Parent_Hub /= 0
        and then not hubs (engine.Parent_Hub).Active
      then
         engine.Cancelled := True;
      end if;
      if engine.Cancelled then
         if engine.Issued and then
           ((engine.Step in Engine_Enable | Engine_Address | Engine_Evaluate | Engine_Configure
             and then not Engine_Command_Finished)
            or else (engine.Step in Engine_Device8 | Engine_Device18 | Engine_Config9 |
                       Engine_Config_Full | Engine_Set_Config | Engine_Hub_Desc |
                       Engine_Hub_Depth | Engine_Hub_Power | Engine_FIDO_Report |
                       Engine_Audio_Alt_In | Engine_Audio_Alt_Out | Engine_Audio_Rate |
                       Engine_Audio_Rate_Out |
                       Engine_Mouse_Report_Desc | Engine_Protocol_Mouse |
                       Engine_Protocol_Keyboard and then engine.Control.Active))
         then
            if engine.Control.Active then
               Poll_Control (engine.Control);
            end if;
            return;
         end if;
         if Engine_Command_Finished then
            if engine.Step = Engine_Enable and then command.Code = CC_SUCCESS and then
              Live_Slot (command.Slot)
            then
               engine.Slot := command.Slot;
               slotPort (engine.Slot) := engine.Port;
            end if;
            Release_Command;
         end if;
         Engine_Done (False, "enumerate cancelled by detach");
         return;
      end if;

      Desc := (if Live_Slot (engine.Slot) then Descriptor_Buffer (engine.Slot) else 0);
      case engine.Step is
         when Engine_Idle => null;

         when Engine_Enable =>
            Engine_Command (Command_TRB (TRB_ENABLE_SLOT, 0));
            if Engine_Command_Finished then
               Code := command.Code;
               Slot_Id := command.Slot;
               Release_Command;
               if Code /= CC_SUCCESS or else not Live_Slot (Slot_Id) then
                  Engine_Done (False, "enable fail cc=" & Code_Name (Code));
                  return;
               end if;
               engine.Slot := Slot_Id;
               slotPort (engine.Slot) := engine.Port;
               Clear_Slot_DMA (engine.Slot);
               Log ("slot " & D (Slot_Id) & " enable ok port=" & D (Natural (engine.Port)));
               Build_Address_Input (engine.Slot, engine.Path);
               Engine_Next (Engine_Address);
            end if;

         when Engine_Address =>
            Engine_Command (Address_Device_TRB (engine.Slot));
            if Engine_Command_Finished then
               Code := command.Code;
               Release_Command;
               if Code /= CC_SUCCESS then
                  Engine_Done (False, "address fail cc=" & Code_Name (Code));
                  return;
               end if;
               engine.Wait_Until := PM.Plus (Now, SetAddress_Recovery_Ms);
               Engine_Next (Engine_Address_Recovery);
            end if;

         when Engine_Address_Recovery =>
            if Now >= engine.Wait_Until then
               Engine_Next (Engine_Device8);
            end if;

         when Engine_Device8 =>
            Engine_Control (TYPE_DEVICE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_DEVICE, 0,
                            EP0_PROBE_BYTES, Desc);
            if Engine_Control_Finished then
               if not Engine_Control_OK or else engine.Control.Actual /= EP0_PROBE_BYTES or else
                 deviceDMA (engine.Slot).descriptorBytes (0) /= DEVICE_DESCRIPTOR_BYTES or else
                 deviceDMA (engine.Slot).descriptorBytes (1) /= DEVICE_DESCRIPTOR_TYPE
               then
                  Engine_Done (False, "device8 fail cc=" & Code_Name (engine.Control.Code));
                  return;
               end if;
               engine.Packet0 := EP0_Packet (XHCI_Topology.Device_Speed (engine.Path),
                                             deviceDMA (engine.Slot).descriptorBytes (7));
               Log ("slot " & D (Natural (engine.Slot)) & " address ok addr=" &
                    D (Unsigned_64 (deviceDMA (engine.Slot).deviceContext (3) and 16#FF#)) &
                    " mps0=" & D (Unsigned_64 (engine.Packet0)));
               if engine.Packet0 = 0 then
                  Engine_Done (False, "device8 fail mps0");
               elsif engine.Packet0 /= Default_Packet (XHCI_Topology.Device_Speed (engine.Path)) then
                  Build_Evaluate_Packet (engine.Slot, engine.Packet0);
                  Engine_Next (Engine_Evaluate);
               else
                  Engine_Next (Engine_Device18);
               end if;
            end if;

         when Engine_Evaluate =>
            Engine_Command (Input_Command (TRB_EVALUATE_CONTEXT, engine.Slot));
            if Engine_Command_Finished then
               Code := command.Code;
               Release_Command;
               if Code /= CC_SUCCESS then
                  Engine_Done (False, "evaluate fail cc=" & Code_Name (Code));
                  return;
               end if;
               Engine_Next (Engine_Device18);
            end if;

         when Engine_Device18 =>
            Engine_Control (TYPE_DEVICE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_DEVICE, 0,
                            DEVICE_DESCRIPTOR_BYTES, Desc);
            if Engine_Control_Finished then
               if not Engine_Control_OK or else engine.Control.Actual < DEVICE_DESCRIPTOR_BYTES then
                  Engine_Done (False, "device fail cc=" & Code_Name (engine.Control.Code));
                  return;
               end if;
               engine.Vendor_ID := Unsigned_16 (deviceDMA (engine.Slot).descriptorBytes (8)) or
                 Shift_Left (Unsigned_16 (deviceDMA (engine.Slot).descriptorBytes (9)), 8);
               engine.Product_ID := Unsigned_16 (deviceDMA (engine.Slot).descriptorBytes (10)) or
                 Shift_Left (Unsigned_16 (deviceDMA (engine.Slot).descriptorBytes (11)), 8);
               Record_Slot_Device_Desc (engine.Slot, engine.Path, 0);
               Log ("slot " & D (Natural (engine.Slot)) & " device ok id=" &
                    H8 (deviceDMA (engine.Slot).descriptorBytes (9)) &
                    H8 (deviceDMA (engine.Slot).descriptorBytes (8)) & ":" &
                    H8 (deviceDMA (engine.Slot).descriptorBytes (11)) &
                    H8 (deviceDMA (engine.Slot).descriptorBytes (10)) & " class=" &
                    H8 (deviceDMA (engine.Slot).descriptorBytes (4)));
               Engine_Next (Engine_Config9);
            end if;

         when Engine_Config9 =>
            Engine_Control (TYPE_DEVICE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_CONFIGURATION, 0,
                            CONFIG_HEADER_BYTES, Desc);
            if Engine_Control_Finished then
               engine.Total := Natural (deviceDMA (engine.Slot).descriptorBytes (2)) +
                 Natural (deviceDMA (engine.Slot).descriptorBytes (3)) * 256;
               if not Engine_Control_OK or else engine.Control.Actual < CONFIG_HEADER_BYTES or else
                 deviceDMA (engine.Slot).descriptorBytes (1) /= CONFIG_DESCRIPTOR_TYPE or else
                 engine.Total not in CONFIG_HEADER_BYTES .. USB_Configurations.Maximum_Descriptor_Bytes
               then
                  Engine_Done (False, "config fail cc=" & Code_Name (engine.Control.Code) &
                               " total=" & D (engine.Total));
                  return;
               end if;
               Engine_Next (Engine_Config_Full);
            end if;

         when Engine_Config_Full =>
            Engine_Control (TYPE_DEVICE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_CONFIGURATION, 0,
                            engine.Total, Desc);
            if Engine_Control_Finished then
               if not Engine_Control_OK or else engine.Control.Actual < engine.Total then
                  Engine_Done (False, "config fail cc=" & Code_Name (engine.Control.Code));
                  return;
               end if;
               declare
                  Data : USB_Configurations.Bytes (1 .. engine.Total);
               begin
                  for I in Data'Range loop
                     Data (I) := deviceDMA (engine.Slot).descriptorBytes (I - 1);
                  end loop;
                  USB_Configurations.Decode
                    (Data, engine.Configuration, Decoded,
                     Vendor_ID => engine.Vendor_ID, Product_ID => engine.Product_ID);
               end;
               if Decoded /= USB_Configurations.Decoded then
                  Engine_Done (False, "config fail malformed");
                  return;
               end if;
               engine.Roles := USB_Device_Roles.Select_Roles
                 (engine.Configuration, Mouse_Free => pipes (Mouse_Pipe).Slot = 0,
                  Keyboard_Free => pipes (Keyboard_Pipe).Slot = 0, Storage_Free => True,
                  CCID_Free => ccidSlot = 0, FIDO_Free => fidoSlot = 0,
                  Audio_Free => audioSlot = 0, MIDI_Free => midiSlot = 0,
                  HID_Power_Free => hidPowerSlot = 0, Video_Free => videoSlot = 0,
                  Bluetooth_Free => btSlot = 0);
               Log ("slot " & D (Natural (engine.Slot)) & " config ok len=" & D (engine.Total) &
                    " mouse-if=" & (if engine.Configuration.Mouse.Present then "1" else "0") &
                    " keyboard-if=" & (if engine.Configuration.Keyboard.Present then "1" else "0") &
                    " storage-if=" & (if engine.Configuration.Storage.Present then "1" else "0") &
                    " ccid-if=" & (if engine.Configuration.CCID.Present then "1" else "0") &
                    " fido-if=" & (if engine.Configuration.FIDO.Present then "1" else "0") &
                    " hid-raw-if=" & (if engine.Configuration.HID_Raw.Present then "1" else "0") &
                    " video-if=" & (if engine.Configuration.Video.Present then "1" else "0") &
                    " audio-if=" & (if engine.Configuration.Audio.Present then "1" else "0") &
                    " midi-if=" & (if engine.Configuration.MIDI.Present then "1" else "0") &
                    " bt-if=" & (if engine.Configuration.Bluetooth.Present then "1" else "0") &
                    " hub=" & (if engine.Configuration.Hub.Present then "1" else "0") &
                    " role=" & USB_Device_Roles.Role_Name (engine.Roles.Kind));
               if engine.Roles.Kind not in
                 USB_Device_Roles.Hub_Role | USB_Device_Roles.HID_Role |
                 USB_Device_Roles.Storage_Role | USB_Device_Roles.CCID_Role |
                 USB_Device_Roles.Video_Role |
                 USB_Device_Roles.Audio_MIDI_Role | USB_Device_Roles.Bluetooth_Role |
                 USB_Device_Roles.HID_Power_Role
               then
                  Engine_Done (False, "config fail unsupported on hotplug (no free role)");
                  return;
               end if;
               Mark_Slot_Published (engine.Slot, engine.Roles, engine.Configuration);
               Engine_Next (Engine_Set_Config);
            end if;

         when Engine_Set_Config =>
            Engine_Control (TYPE_DEVICE_OUT, REQUEST_SET_CONFIGURATION,
                            Unsigned_16 (engine.Configuration.Value), 0, 0, 0);
            if Engine_Control_Finished then
               if not Engine_Control_OK then
                  Engine_Done (False, "set-config fail cc=" & Code_Name (engine.Control.Code));
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.Hub_Role then
                  Engine_Next (Engine_Hub_Desc);
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.Hub_Role then
                  declare
                     use type USB_Hubs.Hub_Kind;
                     use type USB_Hubs.Power_Mode;
                     Is_SS : constant Boolean := engine.Hub.Kind = USB_Hubs.SuperSpeed_Hub;
                  begin
                     Log ("slot " & D (Natural (engine.Slot)) & " hub ok kind=" &
                          (if Is_SS then "ss" else "usb2") & " ports=" & D (engine.Hub.Ports) &
                          " depth=" & D (Natural (XHCI_Topology.Depth (engine.Path))) &
                          " ep=0x" & H8 (engine.Configuration.Hub.Input.Address) &
                          " mps=" & D (engine.Configuration.Hub.Input.Packet_Bytes));
                     if engine.Hub.Power /= USB_Hubs.Always_On or else Is_SS then
                        engine.Hub_Port := 1;
                        Engine_Next (Engine_Hub_Power);
                     else
                        engine.Wait_Until := PM.Plus
                          (Now, Unsigned_64 (Natural'Max (engine.Hub.Power_Delay_MS, Hub_Power_Good_Ms)));
                        Engine_Next (Engine_Hub_Wait);
                     end if;
                  end;
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.Storage_Role then
                  if not Build_Storage_Configure
                    (engine.Slot, XHCI_Topology.Device_Speed (engine.Path), engine.Configuration.Storage)
                  then
                     Engine_Done (False, "storage fail unsupported speed or packet size");
                     return;
                  end if;
                  Engine_Next (Engine_Configure);
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.CCID_Role then
                  if engine.Roles.FIDO then
                     Engine_Next (Engine_FIDO_Report);
                     return;
                  end if;
                  if not Build_Security_Key_Configure
                    (engine.Slot, XHCI_Topology.Device_Speed (engine.Path),
                     engine.Configuration, engine.Roles.CCID, False)
                  then
                     Engine_Done (False, "ccid fail unsupported speed or packet size");
                     return;
                  end if;
                  Engine_Next (Engine_Configure);
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.Video_Role then
                  Commit_Video
                    (engine.Slot, XHCI_Topology.Device_Speed (engine.Path),
                     engine.Vendor_ID, engine.Product_ID, engine.Total,
                     engine.Configuration);
                  Engine_Done (True, "role=video");
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.Audio_MIDI_Role then
                  if not Build_Audio_MIDI_Configure
                    (engine.Slot, XHCI_Topology.Device_Speed (engine.Path),
                     engine.Configuration, engine.Roles.Audio, engine.Roles.MIDI)
                  then
                     Engine_Done (False, "audio-midi fail unsupported speed or endpoint");
                     return;
                  end if;
                  Engine_Next (Engine_Configure);
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.Bluetooth_Role then
                  if not Build_Bluetooth_Configure
                    (engine.Slot, XHCI_Topology.Device_Speed (engine.Path),
                     engine.Configuration)
                  then
                     Engine_Done (False, "bluetooth fail unsupported endpoint");
                     return;
                  end if;
                  Engine_Next (Engine_Configure);
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.HID_Power_Role then
                  Engine_Next (Engine_HID_Power_Report);
                  return;
               end if;
               if engine.Roles.Mouse then
                  Assign_Pipe (Mouse_Pipe, engine.Slot, engine.Configuration.Mouse, Primary_Area);
               end if;
               if engine.Roles.Keyboard then
                  Assign_Pipe (Keyboard_Pipe, engine.Slot, engine.Configuration.Keyboard,
                               (if engine.Roles.Mouse then Secondary_Area else Primary_Area));
               end if;
               Build_Pipe_Configure (engine.Slot, XHCI_Topology.Device_Speed (engine.Path));
               Engine_Next (Engine_Configure);
            end if;

         when Engine_Hub_Desc =>
            declare
               use type USB_Hubs.Decode_Result;
               use type USB_Hubs.Hub_Kind;
               Is_SS : constant Boolean :=
                 XHCI_Topology.Device_Speed (engine.Path) = XHCI_Topology.Super_Speed;
               Hub_Decoded : USB_Hubs.Decode_Result;
            begin
               Engine_Control
                 (TYPE_CLASS_DEVICE_IN, REQUEST_GET_DESCRIPTOR,
                  (if Is_SS then DESCRIPTOR_SS_HUB else DESCRIPTOR_HUB), 0,
                  (if Is_SS then SS_HUB_DESCRIPTOR_BYTES else HUB_DESCRIPTOR_MAXIMUM), Desc);
               if Engine_Control_Finished then
                  if not Engine_Control_OK
                    or else engine.Control.Actual not in HUB_DESCRIPTOR_MINIMUM .. HUB_DESCRIPTOR_MAXIMUM
                  then
                     Engine_Done (False, "hub desc fail cc=" & Code_Name (engine.Control.Code));
                     return;
                  end if;
                  declare
                     Data : USB_Hubs.Bytes (1 .. engine.Control.Actual);
                  begin
                     for I in Data'Range loop
                        Data (I) := deviceDMA (engine.Slot).descriptorBytes (I - 1);
                     end loop;
                     USB_Hubs.Decode (Data, engine.Hub, Hub_Decoded);
                  end;
                  if Hub_Decoded /= USB_Hubs.Decoded
                    or else (engine.Hub.Kind = USB_Hubs.SuperSpeed_Hub) /= Is_SS
                    or else (not Is_SS and then engine.Configuration.Hub.Protocol = HUB_PROTOCOL_MULTI_TT)
                    or else (Is_SS and then XHCI_Topology.Depth (engine.Path) > HUB_MAX_SS_DEPTH)
                  then
                     Engine_Done (False, "hub desc unsupported");
                     return;
                  end if;
                  if Is_SS then
                     Engine_Next (Engine_Hub_Depth);
                  else
                     if not Build_Hub_Configure
                       (engine.Slot, engine.Path, engine.Hub, engine.Configuration.Hub)
                     then
                        Engine_Done (False, "hub configure build fail");
                        return;
                     end if;
                     Engine_Next (Engine_Configure);
                  end if;
               end if;
            end;

         when Engine_Hub_Depth =>
            Engine_Control
              (TYPE_CLASS_DEVICE_OUT, HUB_REQUEST_SET_DEPTH,
               Unsigned_16 (XHCI_Topology.Depth (engine.Path)), 0, 0, 0);
            if Engine_Control_Finished then
               if not Engine_Control_OK then
                  Engine_Done (False, "hub set-depth fail cc=" & Code_Name (engine.Control.Code));
                  return;
               end if;
               if not Build_Hub_Configure
                 (engine.Slot, engine.Path, engine.Hub, engine.Configuration.Hub)
               then
                  Engine_Done (False, "hub configure build fail");
                  return;
               end if;
               Engine_Next (Engine_Configure);
            end if;

         when Engine_FIDO_Report =>
            Engine_Control
              (TYPE_INTERFACE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_HID_REPORT,
               Unsigned_16 (engine.Configuration.FIDO.Number), 64,
               Descriptor_Buffer (engine.Slot));
            if Engine_Control_Finished then
               if Engine_Control_OK and then engine.Control.Actual >= 3 then
                  declare
                     Desc : USB_Configurations.Bytes (1 .. engine.Control.Actual);
                  begin
                     for I in Desc'Range loop
                        Desc (I) := deviceDMA (engine.Slot).descriptorBytes (I - 1);
                     end loop;
                     engine.Roles.FIDO := USB_Configurations.Is_FIDO_Report_Descriptor (Desc);
                  end;
               else
                  engine.Roles.FIDO := False;
               end if;
               if not engine.Roles.CCID and then not engine.Roles.FIDO then
                  Engine_Done (False, "hid interface not FIDO Usage Page 0xF1D0");
                  return;
               end if;
               if not Build_Security_Key_Configure
                 (engine.Slot, XHCI_Topology.Device_Speed (engine.Path),
                  engine.Configuration, engine.Roles.CCID, engine.Roles.FIDO)
               then
                  Engine_Done (False, "security-key fail unsupported speed or packet size");
                  return;
               end if;
               Engine_Next (Engine_Configure);
            end if;

         when Engine_HID_Power_Report =>
            Engine_Control
              (TYPE_INTERFACE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_HID_REPORT,
               Unsigned_16 (engine.Configuration.HID_Raw.Number), 64,
               Descriptor_Buffer (engine.Slot));
            if Engine_Control_Finished then
               declare
                  Is_Power : Boolean := False;
               begin
                  if Engine_Control_OK and then engine.Control.Actual >= 2 then
                     declare
                        Desc : USB_Configurations.Bytes (1 .. engine.Control.Actual);
                     begin
                        for I in Desc'Range loop
                           Desc (I) := deviceDMA (engine.Slot).descriptorBytes (I - 1);
                        end loop;
                        Is_Power := USB_Configurations.Is_HID_Power_Report_Descriptor (Desc);
                     end;
                  end if;
                  if not Is_Power then
                     Engine_Done (False, "hid interface not HID Power Device Usage Page 0x84/0x85");
                     return;
                  end if;
               end;
               if not Build_HID_Power_Configure
                 (engine.Slot, XHCI_Topology.Device_Speed (engine.Path),
                  engine.Configuration)
               then
                  Engine_Done (False, "hid-power fail unsupported endpoint");
                  return;
               end if;
               Engine_Next (Engine_Configure);
            end if;

         when Engine_Configure =>
            Engine_Command (Input_Command (TRB_CONFIGURE_ENDPOINT, engine.Slot));
            if Engine_Command_Finished then
               Code := command.Code;
               Release_Command;
               if Code /= CC_SUCCESS then
                  Engine_Done (False, "configure-ep fail cc=" & Code_Name (Code));
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.Hub_Role then
                  declare
                     use type USB_Hubs.Hub_Kind;
                     use type USB_Hubs.Power_Mode;
                     Is_SS : constant Boolean := engine.Hub.Kind = USB_Hubs.SuperSpeed_Hub;
                  begin
                     Log ("slot " & D (Natural (engine.Slot)) & " hub ok kind=" &
                          (if Is_SS then "ss" else "usb2") & " ports=" & D (engine.Hub.Ports) &
                          " depth=" & D (Natural (XHCI_Topology.Depth (engine.Path))) &
                          " ep=0x" & H8 (engine.Configuration.Hub.Input.Address) &
                          " mps=" & D (engine.Configuration.Hub.Input.Packet_Bytes));
                     if engine.Hub.Power /= USB_Hubs.Always_On or else Is_SS then
                        engine.Hub_Port := 1;
                        Engine_Next (Engine_Hub_Power);
                     else
                        engine.Wait_Until := PM.Plus
                          (Now, Unsigned_64 (Natural'Max (engine.Hub.Power_Delay_MS, Hub_Power_Good_Ms)));
                        Engine_Next (Engine_Hub_Wait);
                     end if;
                  end;
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.Storage_Role then
                  Commit_Storage (engine.Slot, engine.Configuration.Storage);
                  --  Run_Storage probes it (USB_Disk_Probe, LUN 0 on
                  --  hotplug), never as the boot medium.
                  units (engine.Slot).Needs_Probe := True;
                  Engine_Done (True, "role=storage");
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.CCID_Role then
                  Commit_Security_Key
                    (engine.Slot, engine.Configuration, engine.Roles.CCID, engine.Roles.FIDO);
                  Engine_Done (True, "role=security-key");
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.Video_Role then
                  Commit_Video
                    (engine.Slot, XHCI_Topology.Device_Speed (engine.Path),
                     engine.Vendor_ID, engine.Product_ID, engine.Total,
                     engine.Configuration);
                  Engine_Done (True, "role=video");
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.Audio_MIDI_Role then
                  if engine.Roles.Audio and then engine.Configuration.Audio.Present then
                     if engine.Configuration.Audio.Capture.Present then
                        Engine_Next (Engine_Audio_Alt_In);
                     elsif engine.Configuration.Audio.Playback.Present then
                        Engine_Next (Engine_Audio_Alt_Out);
                     else
                        Commit_Audio_MIDI (engine.Slot, engine.Configuration, engine.Roles.Audio, engine.Roles.MIDI);
                        Engine_Done (True, "role=audio-midi");
                     end if;
                  else
                     Commit_Audio_MIDI (engine.Slot, engine.Configuration, False, engine.Roles.MIDI);
                     Engine_Done (True, "role=audio-midi");
                  end if;
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.Bluetooth_Role then
                  Commit_Bluetooth
                    (engine.Slot, engine.Vendor_ID, engine.Product_ID, engine.Configuration);
                  Engine_Done (True, "role=bluetooth");
                  return;
               end if;
               if engine.Roles.Kind = USB_Device_Roles.HID_Power_Role then
                  Commit_HID_Power
                    (engine.Slot, engine.Vendor_ID, engine.Product_ID, engine.Configuration);
                  Engine_Done (True, "role=hid-power");
                  return;
               end if;
               Engine_Next (if engine.Roles.Mouse then Engine_Mouse_Report_Desc else Engine_Protocol_Keyboard);
            end if;

         when Engine_Hub_Power =>
            Engine_Control
              (TYPE_CLASS_OTHER_OUT, REQUEST_SET_FEATURE, HUB_PORT_POWER,
               Unsigned_16 (engine.Hub_Port), 0, 0);
            if Engine_Control_Finished then
               if not Engine_Control_OK then
                  Engine_Done (False, "hub power fail cc=" & Code_Name (engine.Control.Code));
                  return;
               end if;
               if engine.Hub_Port < engine.Hub.Ports then
                  engine.Hub_Port := engine.Hub_Port + 1;
                  engine.Issued := False;
               else
                  engine.Wait_Until := PM.Plus
                    (Now, Unsigned_64 (Natural'Max (engine.Hub.Power_Delay_MS, Hub_Power_Good_Ms)));
                  Engine_Next (Engine_Hub_Wait);
               end if;
            end if;

         when Engine_Hub_Wait =>
            if Now >= engine.Wait_Until then
               declare
                  Hub_Idx : Hub_Or_None;
                  Limit : constant Natural := Natural'Min (engine.Hub.Ports, MAX_HUB_PORTS);
               begin
                  Register_Hub
                    (engine.Slot, engine.Path, engine.Hub, engine.Configuration.Hub, Hub_Idx);
                  if Hub_Idx /= 0 then
                     Arm_Hub_Interrupt (Hub_Idx);
                     for P in 1 .. Limit loop
                        hubs (Hub_Idx).Pending_Ports :=
                          hubs (Hub_Idx).Pending_Ports or Shift_Left (Unsigned_32 (1), P);
                     end loop;
                  end if;
               end;
               Engine_Done (True, "role=hub");
            end if;

         when Engine_Audio_Alt_In =>
            Engine_Control
              (TYPE_INTERFACE_OUT, REQUEST_SET_INTERFACE,
               Unsigned_16 (engine.Configuration.Audio.Capture.Alt_Setting),
               Unsigned_16 (engine.Configuration.Audio.Capture.Number), 0, 0);
            if Engine_Control_Finished then
               if engine.Configuration.Audio.Playback.Present then
                  Engine_Next (Engine_Audio_Alt_Out);
               else
                  Engine_Next (Engine_Audio_Rate);
               end if;
            end if;

         when Engine_Audio_Alt_Out =>
            Engine_Control
              (TYPE_INTERFACE_OUT, REQUEST_SET_INTERFACE,
               Unsigned_16 (engine.Configuration.Audio.Playback.Alt_Setting),
               Unsigned_16 (engine.Configuration.Audio.Playback.Number), 0, 0);
            if Engine_Control_Finished then
               Engine_Next (Engine_Audio_Rate);
            end if;

         when Engine_Audio_Rate =>
            if engine.Configuration.Audio.Protocol = 16#20#
              and then engine.Configuration.Audio.Clock_ID /= 0
            then
               if not engine.Issued then
                  Write8 (DMA (Descriptor_Buffer (engine.Slot)), 0, 16#80#);
                  Write8 (DMA (Descriptor_Buffer (engine.Slot)), 1, 16#BB#);
                  Write8 (DMA (Descriptor_Buffer (engine.Slot)), 2, 16#00#);
                  Write8 (DMA (Descriptor_Buffer (engine.Slot)), 3, 16#00#);
               end if;
               Engine_Control
                 (TYPE_CLASS_INTERFACE_OUT, UAC_SET_CUR, UAC_SAM_FREQ_VALUE,
                  Shift_Left (Unsigned_16 (engine.Configuration.Audio.Clock_ID), 8)
                    or Unsigned_16 (engine.Configuration.Audio.Control_Number),
                  4, Descriptor_Buffer (engine.Slot));
               if Engine_Control_Finished then
                  Commit_Audio_MIDI (engine.Slot, engine.Configuration, engine.Roles.Audio, engine.Roles.MIDI);
                  Engine_Done (True, "role=audio-midi");
               end if;
            elsif engine.Configuration.Audio.Capture.Present then
               if not engine.Issued then
                  Write8 (DMA (Descriptor_Buffer (engine.Slot)), 0, 16#80#);
                  Write8 (DMA (Descriptor_Buffer (engine.Slot)), 1, 16#BB#);
                  Write8 (DMA (Descriptor_Buffer (engine.Slot)), 2, 16#00#);
               end if;
               Engine_Control
                 (TYPE_CLASS_ENDPOINT_OUT, UAC_SET_CUR, UAC_SAM_FREQ_VALUE,
                  Unsigned_16 (engine.Configuration.Audio.Capture.Data.Address),
                  3, Descriptor_Buffer (engine.Slot));
               if Engine_Control_Finished then
                  if engine.Configuration.Audio.Playback.Present then
                     Engine_Next (Engine_Audio_Rate_Out);
                  else
                     Commit_Audio_MIDI (engine.Slot, engine.Configuration, engine.Roles.Audio, engine.Roles.MIDI);
                     Engine_Done (True, "role=audio-midi");
                  end if;
               end if;
            elsif engine.Configuration.Audio.Playback.Present then
               Engine_Next (Engine_Audio_Rate_Out);
            else
               Commit_Audio_MIDI (engine.Slot, engine.Configuration, engine.Roles.Audio, engine.Roles.MIDI);
               Engine_Done (True, "role=audio-midi");
            end if;

         when Engine_Audio_Rate_Out =>
            if not engine.Issued then
               Write8 (DMA (Descriptor_Buffer (engine.Slot)), 0, 16#80#);
               Write8 (DMA (Descriptor_Buffer (engine.Slot)), 1, 16#BB#);
               Write8 (DMA (Descriptor_Buffer (engine.Slot)), 2, 16#00#);
            end if;
            Engine_Control
              (TYPE_CLASS_ENDPOINT_OUT, UAC_SET_CUR, UAC_SAM_FREQ_VALUE,
               Unsigned_16 (engine.Configuration.Audio.Playback.Data.Address),
               3, Descriptor_Buffer (engine.Slot));
            if Engine_Control_Finished then
               Commit_Audio_MIDI (engine.Slot, engine.Configuration, engine.Roles.Audio, engine.Roles.MIDI);
               Engine_Done (True, "role=audio-midi");
            end if;

         when Engine_Mouse_Report_Desc =>
            Engine_Control
              (TYPE_INTERFACE_IN, REQUEST_GET_DESCRIPTOR, DESCRIPTOR_HID_REPORT,
               Unsigned_16 (pipes (Mouse_Pipe).Interface_Number),
               USB_Mouse_Report.Max_Descriptor_Bytes, Descriptor_Buffer (engine.Slot));
            if Engine_Control_Finished then
               mouseLayout := USB_Mouse_Report.Boot_Fallback;
               if Engine_Control_OK and then engine.Control.Actual > 0 then
                  declare
                     Len : constant Natural :=
                       Natural'Min (engine.Control.Actual, USB_Mouse_Report.Max_Descriptor_Bytes);
                     Raw : USB_Mouse_Report.Byte_Array (0 .. Len - 1);
                  begin
                     for I in Raw'Range loop
                        Raw (I) := Read8 (DMA (Descriptor_Buffer (engine.Slot)), Storage_Offset (I));
                     end loop;
                     USB_Mouse_Report.Parse (Raw, mouseLayout);
                  end;
               end if;
               Engine_Next (Engine_Protocol_Mouse);
            end if;

         when Engine_Protocol_Mouse | Engine_Protocol_Keyboard =>
            declare
               K : constant Pipe_Kind :=
                 (if engine.Step = Engine_Protocol_Mouse then Mouse_Pipe else Keyboard_Pipe);
               Proto : constant Unsigned_16 :=
                 (if K = Mouse_Pipe and then mouseLayout.Valid
                  then HID_REPORT_PROTOCOL else HID_BOOT_PROTOCOL);
            begin
               Engine_Control (TYPE_CLASS_INTERFACE_OUT, HID_SET_PROTOCOL, Proto,
                               Unsigned_16 (pipes (K).Interface_Number), 0, 0);
               if Engine_Control_Finished then
                  if not Engine_Control_OK and then not (K = Mouse_Pipe and then mouseLayout.Valid) then
                     Engine_Done (False, "set-protocol fail " & Pipe_Name (K) & " cc=" &
                                  Code_Name (engine.Control.Code));
                     return;
                  end if;
                  if K = Mouse_Pipe and then engine.Roles.Keyboard then
                     Engine_Next (Engine_Protocol_Keyboard);
                  else
                     for P in Pipe_Kind loop
                        if pipes (P).Slot = engine.Slot then
                           Start_Pipe (P);
                        end if;
                     end loop;
                     Engine_Done (True, "roles=" & (if engine.Roles.Mouse then "mouse" else "") &
                                  (if engine.Roles.Mouse and engine.Roles.Keyboard then "+" else "") &
                                  (if engine.Roles.Keyboard then "keyboard" else "") &
                                  (if engine.Roles.Mouse and then mouseLayout.Valid then " (report)" else ""));
                  end if;
               end if;
            end;
      end case;
   end Run_Engine;

   ---------------------------------------------------------------------------
   --  Runtime hub status-change interrupt polling and non-blocking port worker
   ---------------------------------------------------------------------------
   procedure Poll_Hub_Interrupts (Progressed : out Boolean) is
      Item : TRB;
      Found : Boolean;
      Code : Completion_Code;
      Base, Pointer, Buffer : Unsigned_64;
      Residual, Actual : Natural;
      Limit, Byte_Idx, Bit_Idx : Natural;
   begin
      Progressed := False;
      for I in Hub_Index loop
         if hubs (I).Active and then hubs (I).Intr_Armed and then Live_Slot (hubs (I).Slot) then
            loop
               XHCI_Completions.Take (mailboxStore.all, hubs (I).Slot, hubs (I).Intr_DCI, Item, Found);
               exit when not Found;
               Progressed := True;
               Code := Code_Of (Item.Status);
               Base := Phys (Device_Offset (hubs (I).Slot, HID_RING_OFFSET));
               Pointer := (Unsigned_64 (Item.ParameterLo) or Shift_Left (Unsigned_64 (Item.ParameterHi), 32))
                 and not Unsigned_64 (R.TRB_Bytes - 1);
               if Code in CC_SUCCESS | CC_SHORT_PACKET and then R.Names_TRB (Base, Pointer) then
                  Buffer := Device_Offset (hubs (I).Slot, HID_REPORT_OFFSET) +
                    Unsigned_64 (R.Index_Of (Base, Pointer)) * HID_REPORT_STRIDE;
                  Residual := Natural (Residual_Of (Item.Status));
                  Actual := (if Residual <= hubs (I).Intr_Packet then hubs (I).Intr_Packet - Residual else 0);
                  Limit := Natural'Min (hubs (I).Ports, MAX_HUB_PORTS);
                  for P in 1 .. Limit loop
                     Byte_Idx := P / 8;
                     Bit_Idx := P mod 8;
                     if Byte_Idx < Actual and then
                       (Read8 (DMA (Buffer), Storage_Offset (Byte_Idx)) and Shift_Left (Unsigned_8 (1), Bit_Idx)) /= 0
                     then
                        hubs (I).Pending_Ports :=
                          hubs (I).Pending_Ports or Shift_Left (Unsigned_32 (1), P);
                     end if;
                  end loop;
                  Queue_Hub_Interrupt (I);
               elsif State_Of (deviceDMA (hubs (I).Slot).deviceContext
                                 (hubs (I).Intr_DCI * contextStride)) = EP_HALTED
               then
                  hubs (I).Intr_Armed := False;
                  Log ("slot " & D (Natural (hubs (I).Slot)) & " hub intr halted cc=" &
                       Code_Name (Code), True);
                  exit;
               else
                  Count_Error (Code);
                  Queue_Hub_Interrupt (I);
               end if;
            end loop;
         end if;
      end loop;
   end Poll_Hub_Interrupts;

   procedure Run_Hub_Work (Progressed : out Boolean) is
      use type USB_Hubs.Port_Action;
      use type XHCI_Topology.Attach_Result;
      Now : constant Unsigned_64 := Now_Ms;

      procedure Hub_Control
        (Slot : Device_Index; Request_Type, Request : Unsigned_8;
         Value, Index : Unsigned_16; Length : Natural; Buffer : Unsigned_64)
      is
      begin
         if not hubWork.Issued then
            if not ep0State (Slot).Busy then
               Start_Control (hubWork.Control, Slot, Request_Type, Request, Value, Index,
                              Length, Buffer);
               hubWork.Issued := True;
            end if;
         else
            Poll_Control (hubWork.Control);
         end if;
      end Hub_Control;

      procedure Evaluate_Hub_Port (H : in out Hub_State) is
         P : constant Hub_Port_Slot_Index := hubWork.Port;
         Act : constant USB_Hubs.Port_Action := USB_Hubs.Action (hubWork.Status, H.Kind);
      begin
         if H.Child_Slot (P) /= 0
           and then ((hubWork.Change and 16#0001#) /= 0 or else Act /= USB_Hubs.Ready)
         then
            declare
               Child : constant Device_Index := H.Child_Slot (P);
            begin
               H.Child_Slot (P) := 0;
               if not slotRetired (Child) then
                  Retire_Slot (Child);
               end if;
               health.Detaches := health.Detaches + 1;
               Log ("hub slot " & D (Natural (H.Slot)) & " port " & D (Natural (P)) &
                    " detach slot=" & D (Natural (Child)));
            end;
         end if;

         case Act is
            when USB_Hubs.Disconnected | USB_Hubs.Overcurrent | USB_Hubs.Invalid_Status =>
               hubWork := (others => <>);
            when USB_Hubs.Power_Required =>
               if not hubWork.Powered_Once then
                  hubWork.Powered_Once := True;
                  hubWork.Step := Hub_Work_Power;
                  hubWork.Issued := False;
               else
                  hubWork := (others => <>);
               end if;
            when USB_Hubs.Resetting =>
               if hubWork.Polls < Hub_Reset_Polls then
                  hubWork.Polls := hubWork.Polls + 1;
                  hubWork.Wait_Until := PM.Plus (Now, Hub_Reset_Poll_Ms);
                  hubWork.Step := Hub_Work_Reset_Wait;
                  hubWork.Issued := False;
               else
                  Log ("hub slot " & D (Natural (H.Slot)) & " port " & D (Natural (P)) &
                       " reset timeout status=0x" & H16 (hubWork.Status), True);
                  hubWork := (others => <>);
               end if;
            when USB_Hubs.Warm_Reset_Required =>
               if not hubWork.Warm_Reset_Done then
                  hubWork.Warm_Reset_Done := True;
                  hubWork.Reset_Feature := HUB_BH_PORT_RESET;
                  hubWork.Polls := 0;
                  hubWork.Step := Hub_Work_Reset;
                  hubWork.Issued := False;
               else
                  hubWork := (others => <>);
               end if;
            when USB_Hubs.Reset_Required =>
               if not hubWork.Debounced and then (hubWork.Change and 16#0001#) /= 0 then
                  hubWork.Debounced := True;
                  hubWork.Wait_Until := PM.Plus (Now, PM.Debounce_Stable_Ms);
                  hubWork.Step := Hub_Work_Debounce;
                  hubWork.Issued := False;
               elsif not hubWork.Reset_Done then
                  hubWork.Reset_Done := True;
                  hubWork.Reset_Feature := HUB_PORT_RESET;
                  hubWork.Polls := 0;
                  hubWork.Step := Hub_Work_Reset;
                  hubWork.Issued := False;
               else
                  hubWork := (others => <>);
               end if;
            when USB_Hubs.Ready =>
               if H.Child_Slot (P) /= 0 then
                  hubWork := (others => <>);
               else
                  hubWork.Wait_Until := PM.Plus (Now, PM.Reset_Recovery_Ms);
                  hubWork.Step := Hub_Work_Recovery_Wait;
                  hubWork.Issued := False;
               end if;
         end case;
      end Evaluate_Hub_Port;

   begin
      Progressed := False;
      if hubWork.Step = Hub_Work_Idle then
         if engine.Step /= Engine_Idle then
            return;
         end if;
         for I in Hub_Index loop
            if hubs (I).Active and then hubs (I).Pending_Ports /= 0 then
               declare
                  Limit : constant Natural := Natural'Min (hubs (I).Ports, MAX_HUB_PORTS);
               begin
                  for P in 1 .. Limit loop
                     if (hubs (I).Pending_Ports and Shift_Left (Unsigned_32 (1), P)) /= 0 then
                        hubs (I).Pending_Ports :=
                          hubs (I).Pending_Ports and not Shift_Left (Unsigned_32 (1), P);
                        hubWork := (Step => Hub_Work_Status, Hub => I, Port => P, others => <>);
                        Progressed := True;
                        exit;
                     end if;
                  end loop;
               end;
               exit when hubWork.Step /= Hub_Work_Idle;
               hubs (I).Pending_Ports := 0;
            end if;
         end loop;
         if hubWork.Step = Hub_Work_Idle then
            return;
         end if;
      end if;

      if hubWork.Hub = 0 or else not hubs (hubWork.Hub).Active
        or else not Live_Slot (hubs (hubWork.Hub).Slot)
      then
         hubWork := (others => <>);
         return;
      end if;

      declare
         H : Hub_State renames hubs (hubWork.Hub);
         Slot : constant Device_Index := H.Slot;
         Found : Boolean;
         Child_Path : XHCI_Topology.Path;
         Attached : XHCI_Topology.Attach_Result;
      begin
         case hubWork.Step is
            when Hub_Work_Idle => null;

            when Hub_Work_Status =>
               Hub_Control (Slot, TYPE_CLASS_OTHER_IN, REQUEST_GET_STATUS, 0,
                            Unsigned_16 (hubWork.Port), HUB_PORT_STATUS_BYTES,
                            Descriptor_Buffer (Slot));
               if hubWork.Issued and then not hubWork.Control.Active then
                  Progressed := True;
                  if hubWork.Control.Result /= Control_OK
                    or else hubWork.Control.Actual /= HUB_PORT_STATUS_BYTES
                  then
                     Log ("hub slot " & D (Natural (Slot)) & " port " & D (Natural (hubWork.Port)) &
                          " get-status fail cc=" & Code_Name (hubWork.Control.Code), True);
                     hubWork := (others => <>);
                     return;
                  end if;
                  hubWork.Status := Unsigned_16 (deviceDMA (Slot).descriptorBytes (0)) or
                    Shift_Left (Unsigned_16 (deviceDMA (Slot).descriptorBytes (1)), 8);
                  hubWork.Change := Unsigned_16 (deviceDMA (Slot).descriptorBytes (2)) or
                    Shift_Left (Unsigned_16 (deviceDMA (Slot).descriptorBytes (3)), 8);
                  hubWork.Clear_Mask := hubWork.Change;
                  USB_Hubs.Next_Change_Feature (hubWork.Clear_Mask, H.Kind, hubWork.Clear_Feature, Found);
                  if Found then
                     hubWork.Step := Hub_Work_Clear;
                     hubWork.Issued := False;
                  else
                     Evaluate_Hub_Port (H);
                  end if;
               end if;

            when Hub_Work_Clear =>
               Hub_Control (Slot, TYPE_CLASS_OTHER_OUT, REQUEST_CLEAR_FEATURE,
                            hubWork.Clear_Feature, Unsigned_16 (hubWork.Port), 0, 0);
               if hubWork.Issued and then not hubWork.Control.Active then
                  Progressed := True;
                  if hubWork.Control.Result /= Control_OK then
                     hubWork := (others => <>);
                     return;
                  end if;
                  USB_Hubs.Next_Change_Feature (hubWork.Clear_Mask, H.Kind, hubWork.Clear_Feature, Found);
                  if Found then
                     hubWork.Issued := False;
                  else
                     Evaluate_Hub_Port (H);
                  end if;
               end if;

            when Hub_Work_Debounce | Hub_Work_Power_Wait | Hub_Work_Reset_Wait =>
               if Now >= hubWork.Wait_Until then
                  Progressed := True;
                  hubWork.Step := Hub_Work_Status;
                  hubWork.Issued := False;
               end if;

            when Hub_Work_Power =>
               Hub_Control (Slot, TYPE_CLASS_OTHER_OUT, REQUEST_SET_FEATURE,
                            HUB_PORT_POWER, Unsigned_16 (hubWork.Port), 0, 0);
               if hubWork.Issued and then not hubWork.Control.Active then
                  Progressed := True;
                  if hubWork.Control.Result /= Control_OK then
                     hubWork := (others => <>);
                     return;
                  end if;
                  hubWork.Wait_Until := PM.Plus
                    (Now, Unsigned_64 (Natural'Max (H.Power_Delay_MS, Hub_Power_Good_Ms)));
                  hubWork.Step := Hub_Work_Power_Wait;
                  hubWork.Issued := False;
               end if;

            when Hub_Work_Reset =>
               Hub_Control (Slot, TYPE_CLASS_OTHER_OUT, REQUEST_SET_FEATURE,
                            hubWork.Reset_Feature, Unsigned_16 (hubWork.Port), 0, 0);
               if hubWork.Issued and then not hubWork.Control.Active then
                  Progressed := True;
                  if hubWork.Control.Result /= Control_OK then
                     hubWork := (others => <>);
                     return;
                  end if;
                  hubWork.Wait_Until := PM.Plus (Now, Hub_Reset_Poll_Ms);
                  hubWork.Step := Hub_Work_Reset_Wait;
                  hubWork.Issued := False;
               end if;

            when Hub_Work_Recovery_Wait =>
               if Now >= hubWork.Wait_Until and then engine.Step = Engine_Idle then
                  Progressed := True;
                  if USB_Hubs.Action (hubWork.Status, H.Kind) = USB_Hubs.Ready then
                     XHCI_Topology.Child
                       (H.Path, Slot, hubWork.Port, USB_Hubs.Rate (hubWork.Status, H.Kind),
                        Child_Path, Attached);
                     if Attached = XHCI_Topology.Attached then
                        engine :=
                          (Step        => Engine_Enable,
                           Port        => XHCI_Topology.Root_Port (Child_Path),
                           Parent_Hub  => hubWork.Hub,
                           Parent_Port => hubWork.Port,
                           Path        => Child_Path,
                           Started_At  => Now,
                           others      => <>);
                        Log ("hub slot " & D (Natural (Slot)) & " port " &
                             D (Natural (hubWork.Port)) & " enumerate start route=" &
                             H32 (XHCI_Topology.Route_String (Child_Path)));
                     end if;
                  end if;
                  hubWork := (others => <>);
               end if;
         end case;
      end;
   end Run_Hub_Work;

   --  Stop runaway hardware endpoints that triggered mailbox quarantine, one
   --  command at a time without blocking the event ring or healthy devices.
   procedure Run_Quarantine_Stops is
      Code : Completion_Code;
   begin
      if stoppingQuarantineIdx /= 0 then
         if Command_Done_For (Quarantine_Owner) then
            Code := command.Code;
            Release_Command;
            declare
               E : Quarantine_Stop_Entry renames quarantineStops (stoppingQuarantineIdx);
            begin
               Log ("quarantine stop-endpoint slot=" & D (Natural (E.Slot)) &
                    " dci=" & D (E.DCI) & " cc=" & Code_Name (Code),
                    Code /= CC_SUCCESS);
               E := (others => <>);
            end;
            stoppingQuarantineIdx := 0;
         end if;
         return;
      end if;
      if not Command_Free then
         return;
      end if;
      for I in quarantineStops'Range loop
         if quarantineStops (I).Active then
            if not Live_Slot (Natural (quarantineStops (I).Slot))
              or else slotRetired (quarantineStops (I).Slot)
            then
               quarantineStops (I) := (others => <>);
            else
               stoppingQuarantineIdx := I;
               Issue_Command
                 (Command_TRB (TRB_STOP_ENDPOINT, Natural (quarantineStops (I).Slot),
                               Extra => Endpoint_Field (Unsigned_32 (quarantineStops (I).DCI))),
                  Quarantine_Owner);
               return;
            end if;
         end if;
      end loop;
   end Run_Quarantine_Stops;

   --  Disable retired slots, one command at a time.
   procedure Run_Releases is
      Code : Completion_Code;
      Slot : Device_Index;
   begin
      if disablingSlot /= 0 then
         if Command_Done_For (Release_Owner) then
            Code := command.Code;
            Release_Command;
            Slot := disablingSlot;
            disablingSlot := 0;
            Log ("slot " & D (Natural (Slot)) & " disable " &
                 (if Code = CC_SUCCESS then "ok" else "fail") & " cc=" & Code_Name (Code),
                 Code /= CC_SUCCESS);
            declare
               Port : constant Port_Or_None := slotPort (Slot);
            begin
               Free_Slot (Slot);
               if Port /= 0 then
                  Try_Complete_Release (Port);
               end if;
            end;
         end if;
         return;
      end if;
      if not Command_Free then
         return;
      end if;
      for S in 1 .. enabledSlots loop
         if slotRetired (S) and then not (engine.Step /= Engine_Idle and then engine.Slot = S) then
            disablingSlot := S;
            Issue_Command (Command_TRB (TRB_DISABLE_SLOT, S), Release_Owner);
            return;
         end if;
      end loop;
   end Run_Releases;

   ---------------------------------------------------------------------------
   --  The ladder's last rung: reset and re-enumerate the port (software
   --  replug), Port_Reset_Limit times per port with backoff.
   ---------------------------------------------------------------------------
   portResets : array (Root_Port_Number) of ER.Port_Reset_Count := [others => 0];
   portResetAt : array (Root_Port_Number) of Unsigned_64 := [others => 0];
   portRecoveryDue : Unsigned_64 := Unsigned_64'Last;

   procedure Run_Port_Recovery is
      Now : constant Unsigned_64 := Now_Ms;
      Port : Port_Or_None;
      Count : Natural;
   begin
      portRecoveryDue := Unsigned_64'Last;
      for K in Pipe_Kind loop
         if pipes (K).Slot /= 0 and then pipes (K).Recovery.Current = ER.Need_Port_Reset then
            Port := slotPort (pipes (K).Slot);
            if Port /= 0 then
               if portResets (Port) > 0 and then
                 PM.Since (Now, portResetAt (Port)) >= ER.Port_Reset_Forget_Ms
               then
                  portResets (Port) := 0;
               end if;
               if portResets (Port) = ER.Port_Reset_Limit then
                  if not pipes (K).Gave_Up then
                     pipes (K).Gave_Up := True;
                     health.Given_Up := health.Given_Up + 1;
                     Log ("port " & D (Natural (Port)) & " " & Pipe_Name (K) &
                          " recovery gave up after" & Natural'Image (ER.Port_Reset_Limit) &
                          " port resets; replug the device", True);
                  end if;
               elsif portResets (Port) > 0 and then
                 Now < portResetAt (Port) + ER.Port_Reset_Delay (portResets (Port) - 1)
               then
                  portRecoveryDue := Unsigned_64'Min
                    (portRecoveryDue, portResetAt (Port) + ER.Port_Reset_Delay (portResets (Port) - 1));
               elsif ports (Port).Current = PM.Attached then
                  portResets (Port) := portResets (Port) + 1;
                  portResetAt (Port) := Now;
                  health.Port_Resets := health.Port_Resets + 1;
                  Count := 0;
                  PM.Recover (ports (Port));
                  for S in 1 .. enabledSlots loop
                     if slotPort (S) = Port and then not slotRetired (S) then
                        Retire_Slot (S);
                        Count := Count + 1;
                     end if;
                  end loop;
                  Log ("port " & D (Natural (Port)) & " recovery port-reset " &
                       D (Natural (portResets (Port))) & "/" & D (Natural (ER.Port_Reset_Limit)) &
                       " (software replug) slots=" & D (Count) & " " & Port_Text (Read_Port (Port)), True);
                  Try_Complete_Release (Port);
               end if;
            end if;
         end if;
      end loop;
   end Run_Port_Recovery;

   ---------------------------------------------------------------------------
   --  Interrupts and service
   ---------------------------------------------------------------------------
   procedure Enable_Runtime_Interrupts
     (mode    : Runtime_Interrupt_Mode;
      enabled : out Boolean)
   is
      Now : constant Unsigned_64 := Now_Ms;
   begin
      enabled := False;
      --  Port machines from what boot enumeration left; acknowledge every
      --  change bit so the next change raises a Port Status Change event
      --  (4.19.2). A connected port without a slot (it arrived late, or its
      --  boot enumeration failed and released the slot) starts debouncing.
      for Port in 1 .. maxPorts loop
         declare
            Status : constant Unsigned_32 := Read_Port (Port);
         begin
            if Changes (Status) /= 0 then
               Write32 (operational, PORTSC (Port), Acknowledge_Changes (Status));
            end if;
            ports (Port) := PM.Booted (Connected (Status), Slots_Of (Port) > 0, Now);
         end;
      end loop;
      hotplugArmed := True;
      for I in Hub_Index loop
         if hubs (I).Active then
            Arm_Hub_Interrupt (I);
         end if;
      end loop;
      healthDue := PM.Plus (Now, Health_Interval_Ms);
      healthWindowStart := Now;
      tickDue := PM.Plus (Now, Tick_Interval_Ms);
      healthBefore := health;
      if mode /= INTERRUPT_POLLING then
         --  Clear a pending indication while enabling the interrupter, then
         --  let the controller signal (5.5.2.1, 5.4.1 INTE).
         Write32 (runtimeBase + RT_INTR0, INTR_IMAN, IMAN_IP or IMAN_IE);
         Write32 (operational, OP_USBCMD, Read32 (operational, OP_USBCMD) or USBCMD_INTE);
         enabled := True;
      end if;
      ehbPending := True;
      Stage ("irq", True, "mode=" &
             (case mode is when INTERRUPT_POLLING => "polled", when INTERRUPT_MSI => "msi",
                           when INTERRUPT_MSIX => "msix") &
             " iman=" & H32 (Read32 (runtimeBase + RT_INTR0, INTR_IMAN)) & " imod=" &
             H32 (Read32 (runtimeBase + RT_INTR0, INTR_IMOD)) & " usbcmd=" &
             H32 (Read32 (operational, OP_USBCMD)) & " hotplug=armed");
   end Enable_Runtime_Interrupts;

   procedure Acknowledge_Runtime_Interrupt is
   begin
      --  Linux's order (xhci_irq): USBSTS.EINT, then IMAN.IP (both RW1C;
      --  with MSI the controller clears IP itself, 5.5.2.1, and writing one
      --  to a clear bit does nothing), then the events, then ERDP with EHB.
      Write32 (operational, OP_USBSTS, USBSTS_EINT);
      Write32 (runtimeBase + RT_INTR0, INTR_IMAN, IMAN_IP or IMAN_IE);
      health.Interrupts := health.Interrupts + 1;
      ehbPending := True;
   end Acknowledge_Runtime_Interrupt;

   function Per_Second (Delta_Value, Window : Unsigned_64) return Unsigned_64 is
     (if Window = 0 then 0 else Delta_Value * 1000 / Window);

   procedure Health_Line (Now : Unsigned_64) is
      Window : constant Unsigned_64 := PM.Since (Now, healthWindowStart);
      Status : constant Unsigned_32 := Read32 (operational, OP_USBSTS);
   begin
      Log ("health ev/s=" & D (Per_Second (health.Events - healthBefore.Events, Window)) &
           " irq/s=" & D (Per_Second (health.Interrupts - healthBefore.Interrupts, Window)) &
           " xfer=" & D (health.Transfers) & " cc=" & Code_Name (health.Last_Code) &
           " err=" & D (health.Stalls) & "/" & D (health.Babbles) & "/" &
           D (health.Transaction_Errors) & "/" & D (health.Other_Errors) &
           " rec=" & D (health.Recoveries) & " port-resets=" & D (health.Port_Resets) & " gaveup=" & D (health.Given_Up) &
           " psc=" & D (health.Port_Changes) & " att=" & D (health.Attaches) &
           " det=" & D (health.Detaches) & " full=" & D (health.Ring_Full) &
           " ehb=" & D (health.EHB_Stuck) & " late=" & D (health.Late_Events) &
           " ovr=" & D (health.Mailbox_Overruns) & " quar=" & D (health.Quarantines) &
           " deq=" & D (events.Head) &
           (if (Status and (USBSTS_HSE or USBSTS_HCE or USBSTS_HCH)) /= 0
            then " usbsts=" & H32 (Status) else ""),
           (Status and (USBSTS_HSE or USBSTS_HCE)) /= 0);
      healthBefore := health;
      healthWindowStart := Now;
   end Health_Line;

   procedure Service (Progressed : out Boolean) is
      Now : constant Unsigned_64 := Now_Ms;
      Storage_Progress : Boolean := False;
      CCID_Progress : Boolean := False;
      FIDO_Progress : Boolean := False;
      HID_Power_Progress : Boolean := False;
      Video_Progress : Boolean := False;
      Hub_Intr_Progress : Boolean := False;
      Hub_Work_Progress : Boolean := False;
      Consumed : Natural;
      Interrupted : constant Boolean := ehbPending;
      Before : constant Unsigned_64 := health.Events;
   begin
      Progressed := False;
      if not hotplugArmed then
         return;
      end if;
      if Now >= tickDue then
         --  Safety net, once per tick: an interrupt-driven loop that finds
         --  events nobody signalled, or EHB still set with nothing pending,
         --  is evidence of a lost interrupt; servicing recovers it.
         if interruptMode /= INTERRUPT_POLLING and then not Interrupted then
            if (Read32 (runtimeBase + RT_INTR0, INTR_ERDP) and Low (R.EHB_Clear)) /= 0 then
               health.EHB_Stuck := health.EHB_Stuck + 1;
               ehbPending := True;
            end if;
            if R.Owned (events, Read32 (DMA (EVENT_RING_OFFSET + Unsigned_64 (events.Head) *
                                             R.TRB_Bytes), 12))
            then
               health.Late_Events := health.Late_Events + 1;
               --  Events waiting and not one interrupt since the last tick.
               if interruptsTrusted and then health.Interrupts = interruptsAtTick then
                  silentTicks := silentTicks + 1;
                  if silentTicks >= Silent_Ticks_Limit then
                     interruptsTrusted := False;
                     Stage ("irq", False, "no interrupt for" & Natural'Image (Silent_Ticks_Limit) &
                            " ticks with events pending; polling every 1 ms iman=" &
                            H32 (Read32 (runtimeBase + RT_INTR0, INTR_IMAN)) & " usbsts=" &
                            H32 (Read32 (operational, OP_USBSTS)) & " irqs=" & D (health.Interrupts));
                  end if;
               end if;
            elsif health.Interrupts /= interruptsAtTick then
               silentTicks := 0;
            end if;
         end if;
         interruptsAtTick := health.Interrupts;
         tickDue := PM.Plus (Now, Tick_Interval_Ms);
      end if;
      Drain (R.Event_Entries, Consumed);
      Poll_Command;
      Run_Releases;
      Run_Quarantine_Stops;
      for K in Pipe_Kind loop
         Run_Recovery (K);
      end loop;
      Run_Port_Recovery;
      Poll_Hub_Interrupts (Hub_Intr_Progress);
      Run_Hub_Work (Hub_Work_Progress);
      Run_Engine;
      Run_Storage (Storage_Progress);
      Pump_CCID (CCID_Progress);
      Pump_FIDO (FIDO_Progress);
      Pump_HID_Power_Ctrl (HID_Power_Progress);
      Pump_Video_Ctrl (Video_Progress);
      for Port in 1 .. maxPorts loop
         if PM.Next_Deadline (ports (Port)) <= Now then
            Port_Step (Port, False);
         end if;
      end loop;
      Poll_Command;
      if Now >= healthDue then
         if health /= healthBefore or else PM.Since (Now, healthWindowStart) >= Quiet_Health_Interval_Ms then
            Health_Line (Now);
         end if;
         healthDue := PM.Plus (Now, Health_Interval_Ms);
      end if;
      Progressed := Consumed > 0 or else health.Events /= Before
        or else Storage_Progress or else CCID_Progress or else FIDO_Progress
        or else HID_Power_Progress or else Video_Progress
        or else Hub_Intr_Progress or else Hub_Work_Progress;
   end Service;

   function Interrupts_Trusted return Boolean is (interruptsTrusted);

   function Next_Deadline return Unsigned_64 is
      Deadline : Unsigned_64 := Unsigned_64'Min (healthDue, tickDue);
      --  Work waiting for the command ring or EP0: look again in a tick.
      Soon : constant Unsigned_64 := PM.Plus (Now_Ms, 1);
   begin
      if not hotplugArmed then
         return Unsigned_64'Last;
      end if;
      for Port in 1 .. maxPorts loop
         Deadline := Unsigned_64'Min (Deadline, PM.Next_Deadline (ports (Port)));
      end loop;
      if command.Busy then
         Deadline := Unsigned_64'Min (Deadline, command.Deadline);
      end if;
      Deadline := Unsigned_64'Min (Deadline, portRecoveryDue);
      Deadline := Unsigned_64'Min (Deadline, Storage_Deadline);
      Deadline := Unsigned_64'Min (Deadline, CCID_Deadline);
      Deadline := Unsigned_64'Min (Deadline, FIDO_Deadline);
      Deadline := Unsigned_64'Min (Deadline, HID_Power_Deadline);
      Deadline := Unsigned_64'Min (Deadline, BT_Deadline);
      if videoCtrlPhase in VC_Running | VC_Recover_Reset | VC_Recover_Dequeue then
         Deadline := Unsigned_64'Min (Deadline, videoCtrlDeadline);
      end if;
      if engine.Step in Engine_Address_Recovery | Engine_Hub_Wait then
         Deadline := Unsigned_64'Min (Deadline, engine.Wait_Until);
      end if;
      if engine.Control.Active then
         Deadline := Unsigned_64'Min (Deadline, engine.Control.Deadline);
      end if;
      if hubWork.Step in Hub_Work_Debounce | Hub_Work_Power_Wait | Hub_Work_Reset_Wait | Hub_Work_Recovery_Wait then
         Deadline := Unsigned_64'Min (Deadline, hubWork.Wait_Until);
      elsif hubWork.Control.Active then
         Deadline := Unsigned_64'Min (Deadline, hubWork.Control.Deadline);
      elsif hubWork.Step /= Hub_Work_Idle and then not hubWork.Issued then
         Deadline := Unsigned_64'Min (Deadline, Soon);
      end if;
      if hubWork.Step = Hub_Work_Idle and then engine.Step = Engine_Idle then
         for I in Hub_Index loop
            if hubs (I).Active and then hubs (I).Pending_Ports /= 0 then
               Deadline := Unsigned_64'Min (Deadline, Soon);
               exit;
            end if;
         end loop;
      end if;
      if (engine.Step /= Engine_Idle and then not engine.Issued) or else
        (disablingSlot = 0 and then (for some S in 1 .. enabledSlots => slotRetired (S)))
      then
         Deadline := Unsigned_64'Min (Deadline, Soon);
      end if;
      for K in Pipe_Kind loop
         if ER.Issuing (pipes (K).Recovery) or else
           pipes (K).Recovery.Current in ER.Need_Doorbell | ER.Need_Requeue
         then
            Deadline := Unsigned_64'Min (Deadline, Soon);
         elsif pipes (K).Control.Active then
            Deadline := Unsigned_64'Min (Deadline, pipes (K).Control.Deadline);
         end if;
      end loop;
      for Port in 1 .. maxPorts loop
         if ports (Port).Current = PM.Ready and then engine.Step = Engine_Idle then
            Deadline := Unsigned_64'Min (Deadline, Soon);
         end if;
      end loop;
      return Deadline;
   end Next_Deadline;

   ---------------------------------------------------------------------------
   --  HID reports
   ---------------------------------------------------------------------------
   kbdLedControl : Control_Transfer;

   procedure Set_Keyboard_LEDs (Mask : Unsigned_8) is
   begin
      kbdLedMask := Mask and 16#07#;
      kbdLedPending := True;
   end Set_Keyboard_LEDs;

   procedure Service_Keyboard_LEDs is
      Slot : constant Slot_Or_None := pipes (Keyboard_Pipe).Slot;
   begin
      if kbdLedControl.Active then
         Poll_Control (kbdLedControl);
         if kbdLedControl.Active then
            return;
         end if;
      end if;
      if kbdLedPending and then Slot /= 0 and then not ep0State (Slot).Busy
        and then not ep0State (Slot).Failed
      then
         kbdLedPending := False;
         Write8 (DMA (Descriptor_Buffer (Slot)), 0, kbdLedMask);
         Start_Control
           (kbdLedControl, Slot, TYPE_CLASS_INTERFACE_OUT, HID_SET_REPORT,
            HID_REPORT_OUTPUT_0, Unsigned_16 (pipes (Keyboard_Pipe).Interface_Number),
            1, Descriptor_Buffer (Slot));
      end if;
   end Service_Keyboard_LEDs;

   procedure Poll_Boot_Keyboard
     (Data : out USB_Keyboards.Report; Ready, Progressed : out Boolean)
   is
      Found : Boolean;
      Disposition : ER.Disposition;
      Buffer : Unsigned_64;
      Actual : Natural;
      Code : Completion_Code;
   begin
      Service_Keyboard_LEDs;
      Data := [others => 0];
      Ready := False;
      Take_Pipe_Event (Keyboard_Pipe, Found, Disposition, Buffer, Actual, Code);
      Progressed := Found;
      if Found and then Disposition = ER.Deliver then
         ER.Delivered (pipes (Keyboard_Pipe).Recovery);
         if Actual = BOOT_KEYBOARD_REPORT then
            for I in Data'Range loop
               Data (I) := Read8 (DMA (Buffer), Storage_Offset (I - 1));
            end loop;
            Ready := True;
         end if;
      end if;
   end Poll_Boot_Keyboard;

   procedure Poll_Consumer_Keys
     (Mute       : out Boolean;
      Vol_Up     : out Boolean;
      Vol_Down   : out Boolean;
      Ready      : out Boolean;
      Progressed : out Boolean)
   is
      Found       : Boolean;
      Disposition : ER.Disposition;
      Buffer      : Unsigned_64;
      Actual      : Natural;
      Code        : Completion_Code;
   begin
      Mute := False;
      Vol_Up := False;
      Vol_Down := False;
      Ready := False;
      Progressed := False;
      if pipes (Consumer_Pipe).Slot = 0 or else not consumerLayout.Valid then
         return;
      end if;
      Take_Pipe_Event (Consumer_Pipe, Found, Disposition, Buffer, Actual, Code);
      Progressed := Found;
      if Found and then Disposition = ER.Deliver then
         ER.Delivered (pipes (Consumer_Pipe).Recovery);
         declare
            Len    : constant Natural :=
              Natural'Min (Actual, USB_Consumer_Report.Max_Report_Bytes);
            Packet : USB_Consumer_Report.Byte_Array (0 .. (if Len > 0 then Len - 1 else 0));
            OK     : Boolean := False;
         begin
            if Len > 0 then
               for I in 0 .. Len - 1 loop
                  Packet (I) := Read8 (DMA (Buffer), Storage_Offset (I));
               end loop;
               USB_Consumer_Report.Decode (consumerLayout, Packet, Mute, Vol_Up, Vol_Down, OK);
               Ready := OK;
            end if;
         end;
      end if;
   end Poll_Consumer_Keys;

   function Mouse_Diagnostics return Boot_Mouse_Diagnostics is (mouseDiagnostics);

   function Signed (Value : Unsigned_8) return Integer is
     (if Value < 128 then Integer (Value) else Integer (Value) - 256);

   procedure Poll_Boot_Mouse
     (buttons : out Unsigned_8;
      deltaX  : out Integer;
      deltaY  : out Integer;
      deltaZ  : out Integer;
      ready   : out Boolean;
      eventAvailable : out Boolean)
   is
      Found : Boolean;
      Disposition : ER.Disposition;
      Buffer : Unsigned_64;
      Actual : Natural;
      Code : Completion_Code;
      Button_Mask : constant Unsigned_8 := 7;
      function Byte (I : Natural) return Unsigned_8 is (Read8 (DMA (Buffer), Storage_Offset (I)));
   begin
      buttons := 0;
      deltaX := 0;
      deltaY := 0;
      deltaZ := 0;
      ready := False;
      Take_Pipe_Event (Mouse_Pipe, Found, Disposition, Buffer, Actual, Code);
      eventAvailable := Found;
      if not Found then
         return;
      end if;
      mouseDiagnostics.transferEvents := mouseDiagnostics.transferEvents + 1;
      mouseDiagnostics.lastCompletion := Unsigned_8 (Code);
      if Disposition /= ER.Deliver then
         if Code /= CC_SUCCESS then
            mouseDiagnostics.completionErrors := mouseDiagnostics.completionErrors + 1;
         end if;
         return;
      end if;
      ER.Delivered (pipes (Mouse_Pipe).Recovery);
      mouseDiagnostics.lastLength := Unsigned_8 (Natural'Min (Actual, Natural (Unsigned_8'Last)));
      mouseDiagnostics.lastReport :=
        Unsigned_32 (Byte (0)) or Shift_Left (Unsigned_32 (Byte (1)), 8) or
        Shift_Left (Unsigned_32 (Byte (2)), 16) or Shift_Left (Unsigned_32 (Byte (3)), 24);
      if mouseLayout.Valid then
         declare
            Len : constant Natural :=
              Natural'Min (Actual, USB_Mouse_Report.Max_Report_Bytes);
            Packet : USB_Mouse_Report.Byte_Array (0 .. Len - 1);
            Decoded_OK : Boolean;
         begin
            for I in Packet'Range loop
               Packet (I) := Byte (I);
            end loop;
            USB_Mouse_Report.Decode (mouseLayout, Packet, buttons, deltaX, deltaY, deltaZ, Decoded_OK);
            if not Decoded_OK then
               return;
            end if;
         end;
      else
         if Actual < BOOT_MOUSE_MINIMUM_REPORT then
            mouseDiagnostics.shortReports := mouseDiagnostics.shortReports + 1;
            return;
         end if;
         buttons := Byte (0) and Button_Mask;
         deltaX := Signed (Byte (1));
         deltaY := Signed (Byte (2));
         --  Wheel mice commonly append one signed byte to the boot report.
         if Actual > BOOT_MOUSE_MINIMUM_REPORT then
            deltaZ := Signed (Byte (3));
         end if;
      end if;
      mouseDiagnostics.decodedReports := mouseDiagnostics.decodedReports + 1;
      if deltaX /= 0 or else deltaY /= 0 then
         mouseDiagnostics.motionReports := mouseDiagnostics.motionReports + 1;
      end if;
      if buttons /= diagnosticButtons then
         mouseDiagnostics.buttonTransitions := mouseDiagnostics.buttonTransitions + 1;
         diagnosticButtons := buttons;
      end if;
      ready := True;
   end Poll_Boot_Mouse;

end XHCI;
