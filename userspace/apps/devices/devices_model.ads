------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure hardware inventory model for devices.app (lspci + lsusb + ACPI).
--  Zero IPC or native UI dependencies — fully host-testable.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Devices;

package Devices_Model is
   MAX_LOCAL_DEVICES : constant Positive := CuBit.Devices.MAX_PCI_DEVICES;
   MAX_USB_DEVICES   : constant Positive := CuBit.Devices.MAX_USB_DEVICES;
   MAX_ACPI_DEVICES  : constant Positive := CuBit.Devices.MAX_ACPI_DEVICES;

   NODE_COMPUTER   : constant Natural := 1;
   NODE_PLATFORM   : constant Natural := 2;
   NODE_CPU        : constant Natural := 3;
   NODE_MEMORY     : constant Natural := 4;
   NODE_PCI        : constant Natural := 5;
   NODE_USB_ROOT   : constant Natural := 6;
   NODE_ACPI_ROOT  : constant Natural := 7;
   NODE_INPUT      : constant Natural := 8;
   NODE_PS2        : constant Natural := 9;
   NODE_PCI_FIRST  : constant Natural := 100;  --  100 .. 227
   NODE_USB_FIRST  : constant Natural := 300;  --  300 .. 363
   NODE_USB_MOUSE  : constant Natural := 399;  --  fallback boot mouse when no USB list
   NODE_ACPI_FIRST : constant Natural := 400;  --  400 .. 463

   type Architecture_Kind is (Arch_Unknown, Arch_X86_64, Arch_AArch64);

   type System_Info is record
      Processor_Count    : Unsigned_64 := 0;
      Arch               : Architecture_Kind := Arch_Unknown;
      Total_Memory_Bytes : Unsigned_64 := 0;
      Free_Memory_Bytes  : Unsigned_64 := 0;
   end record;

   type BAR_Info is record
      Present      : Boolean := False;
      Is_IO        : Boolean := False;
      Is_64Bit     : Boolean := False;
      Prefetchable : Boolean := False;
      Base         : Unsigned_64 := 0;
      Size         : Unsigned_64 := 0;
   end record;
   type BAR_Array is array (0 .. 5) of BAR_Info;

   type Short_Name is record
      Data : String (1 .. 16) := [others => ' '];
      Len  : Natural range 0 .. 16 := 0;
   end record;

   function Make_Name (S : String) return Short_Name;
   function Name_Text (N : Short_Name) return String is (N.Data (1 .. N.Len));
   function Unpack_Name8 (W : Unsigned_64) return Short_Name;

   type Device_Record is record
      Valid            : Boolean := False;
      Bus              : Unsigned_8 := 0;
      Slot             : Unsigned_8 := 0;
      Function_Num     : Unsigned_8 := 0;
      Kind             : CuBit.Devices.Device_Kind := CuBit.Devices.Other_Device;
      State            : CuBit.Devices.Driver_State := CuBit.Devices.Unclaimed;
      Vendor_ID        : Unsigned_16 := 0;
      Device_ID        : Unsigned_16 := 0;
      Class_Code       : Unsigned_16 := 0;
      Prog_IF          : Unsigned_8 := 0;
      Revision_ID      : Unsigned_8 := 0;
      Header_Type      : Unsigned_8 := 0;
      Sub_Vendor_ID    : Unsigned_16 := 0;
      Sub_Device_ID    : Unsigned_16 := 0;
      Command_Reg      : Unsigned_16 := 0;
      Status_Reg       : Unsigned_16 := 0;
      IRQ_Line         : Unsigned_8 := 0;
      IRQ_Pin          : Unsigned_8 := 0;
      Has_MSI_Cap      : Boolean := False;
      Has_MSIX_Cap     : Boolean := False;
      MSI_Cap_Vectors  : Natural := 0;
      MSIX_Cap_Vectors : Natural := 0;
      Is_Platform_MMIO : Boolean := False;
      DMA_Non_Coherent : Boolean := False;
      Driver_Name      : Short_Name;
      Driver_PID       : Unsigned_64 := 0;
      BARs             : BAR_Array := [others => (others => <>)];
      Interrupts       : CuBit.Devices.Interrupt_Mode := CuBit.Devices.Interrupt_Polling;
      First_Vector     : Unsigned_64 := 0;
      Vector_Count     : Unsigned_64 := 0;
      Delivered        : Unsigned_64 := 0;
   end record;

   type Device_Array is array (Positive range 1 .. MAX_LOCAL_DEVICES) of Device_Record;

   type USB_Device_Record is record
      Valid          : Boolean := False;
      Controller_Idx : Natural := 0;
      Slot           : Unsigned_8 := 0;
      Port           : Unsigned_8 := 0;
      Parent_Slot    : Unsigned_8 := 0;
      Speed          : CuBit.Devices.USB_Speed := CuBit.Devices.USB_Speed_Unknown;
      Role           : CuBit.Devices.USB_Role := CuBit.Devices.USB_Role_Unknown;
      Vendor_ID      : Unsigned_16 := 0;
      Product_ID     : Unsigned_16 := 0;
      BCD_USB        : Unsigned_16 := 0;
      BCD_Device     : Unsigned_16 := 0;
      Dev_Class      : Unsigned_8 := 0;
      Dev_Sub_Class  : Unsigned_8 := 0;
      Dev_Protocol   : Unsigned_8 := 0;
      Max_Packet     : Unsigned_16 := 0;
      Iface_Mask     : Unsigned_64 := 0;
   end record;

   type USB_Device_Array is array (Positive range 1 .. MAX_USB_DEVICES) of USB_Device_Record;

   type ACPI_Device_Record is record
      Valid          : Boolean := False;
      HID            : Short_Name;
      Path_Tail      : Short_Name;
      Span0_Base     : Unsigned_64 := 0;
      Span0_Size     : Unsigned_64 := 0;
      Span_Count     : Natural := 0;
      State          : CuBit.Devices.ACPI_State := CuBit.Devices.ACPI_Awaiting_Init;
      P2SB_Verified  : Boolean := False;
      Driver_PID     : Unsigned_64 := 0;
   end record;

   type ACPI_Device_Array is array (Positive range 1 .. MAX_ACPI_DEVICES) of ACPI_Device_Record;

   type Diagnostic_Record is record
      Valid              : Boolean := False;
      Decoded_Reports    : Unsigned_64 := 0;
      Motion_Reports     : Unsigned_64 := 0;
      Button_Transitions : Unsigned_32 := 0;
      Completion_Errors  : Unsigned_32 := 0;
      Last_Report        : Unsigned_32 := 0;
      Last_Length        : Unsigned_8 := 0;
      Last_Completion    : Unsigned_8 := 0;
      Interrupt_Mode     : CuBit.Devices.Interrupt_Mode := CuBit.Devices.Interrupt_Polling;
   end record;

   MAX_VISIBLE_KEYS : constant Positive := MAX_LOCAL_DEVICES + MAX_USB_DEVICES + MAX_ACPI_DEVICES + 16;
   type Key_Array is array (Positive range 1 .. MAX_VISIBLE_KEYS) of Natural;

   MAX_FILTER_LEN : constant Positive := 48;

   type Model_State is record
      System              : System_Info;
      Devices             : Device_Array := [others => (others => <>)];
      Device_Count        : Natural range 0 .. MAX_LOCAL_DEVICES := 0;
      USB_Devices         : USB_Device_Array := [others => (others => <>)];
      USB_Count           : Natural range 0 .. MAX_USB_DEVICES := 0;
      ACPI_Devices        : ACPI_Device_Array := [others => (others => <>)];
      ACPI_Count          : Natural range 0 .. MAX_ACPI_DEVICES := 0;
      Inventory_Overflow  : Boolean := False;
      Inventory_Available : Boolean := False;
      Diagnostic          : Diagnostic_Record;
      Selected_Node       : Natural := NODE_COMPUTER;
      Computer_Expanded   : Boolean := True;
      Platform_Expanded   : Boolean := True;
      PCI_Expanded        : Boolean := True;
      USB_Expanded        : Boolean := True;
      ACPI_Expanded       : Boolean := True;
      Input_Expanded      : Boolean := True;
      Filter              : String (1 .. MAX_FILTER_LEN) := [others => ' '];
      Filter_Len          : Natural range 0 .. MAX_FILTER_LEN := 0;
      Visible_Keys        : Key_Array := [others => 0];
      Visible_Key_Count   : Natural range 0 .. Key_Array'Length := 0;
      Tree_Scroll         : Natural := 0;
      Detail_Scroll       : Natural := 0;
   end record;

   function Hex (Value : Unsigned_64; Width : Positive) return String;
   function Decimal (Value : Unsigned_64) return String;
   function Arch_Name (A : Architecture_Kind) return String;
   function Kind_Name (Kind : CuBit.Devices.Device_Kind) return String;
   function State_Name (State : CuBit.Devices.Driver_State) return String;
   function Interrupt_Name (Mode : CuBit.Devices.Interrupt_Mode) return String;
   function Format_Size_Bytes (Bytes : Unsigned_64) return String;
   function Format_Memory_MiB (Bytes : Unsigned_64) return String;

   --  lspci-grade PCI decoding
   function PCI_Vendor_Name (Vendor_ID : Unsigned_16) return String;
   function PCI_Class_Name (Class_Code : Unsigned_16; Prog_IF : Unsigned_8) return String;
   function PCI_Command_Text (Command : Unsigned_16) return String;
   function PCI_IRQ_Pin_Text (Pin : Unsigned_8) return String;
   function Format_BAR (B : BAR_Info) return String;
   function Has_Any_BAR (D : Device_Record) return Boolean;
   function Device_Tree_Label (Item : Device_Record) return String;
   function Device_Heading (Item : Device_Record) return String;

   --  lsusb-grade USB decoding
   function USB_Vendor_Name (Vendor_ID : Unsigned_16) return String;
   function USB_Speed_Text (S : CuBit.Devices.USB_Speed) return String;
   function USB_Role_Text (Item : USB_Device_Record) return String;
   function USB_Class_Text (Class_Code, Sub_Class, Protocol : Unsigned_8) return String;
   function USB_Interfaces_Text (Mask : Unsigned_64) return String;
   function Format_BCD (BCD : Unsigned_16) return String;
   function USB_Tree_Label (Item : USB_Device_Record) return String;
   function USB_Heading (Item : USB_Device_Record) return String;

   --  ACPI decoding
   function ACPI_HID_Description (HID : String) return String;
   function ACPI_State_Text (S : CuBit.Devices.ACPI_State) return String;
   function ACPI_Tree_Label (Item : ACPI_Device_Record) return String;
   function ACPI_Heading (Item : ACPI_Device_Record) return String;

   --  Aggregate summaries & filter helpers
   function Active_Device_Count (M : Model_State) return Natural;
   function Failed_Device_Count (M : Model_State) return Natural;
   function Unclaimed_Device_Count (M : Model_State) return Natural;
   function Summary_Text (M : Model_State) return String;
   function Bus_Summary_Text (M : Model_State) return String;
   function Driver_Health_Text (M : Model_State) return String;

   function Filter_Text (M : Model_State) return String is (M.Filter (1 .. M.Filter_Len));
   function Matches_PCI (M : Model_State; Idx : Positive) return Boolean;
   function Matches_USB (M : Model_State; Idx : Positive) return Boolean;
   function Matches_ACPI (M : Model_State; Idx : Positive) return Boolean;

   function Selected_PCI_Index (M : Model_State) return Natural;
   function Selected_USB_Index (M : Model_State) return Natural;
   function Selected_ACPI_Index (M : Model_State) return Natural;
   function XHCI_Index (M : Model_State) return Natural;

   procedure Rebuild_Visible_Keys (M : in out Model_State);
   procedure Toggle_Selected (M : in out Model_State);
   procedure Expand_Selected (M : in out Model_State);
   procedure Collapse_Or_Select_Parent (M : in out Model_State);
   procedure Move_Selection (M : in out Model_State; Downward : Boolean);
   procedure Ensure_Selected_Visible (M : in out Model_State; Visible_Rows : Natural);
end Devices_Model;
