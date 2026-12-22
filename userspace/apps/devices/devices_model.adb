------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure hardware inventory model for devices.app (lspci + lsusb + ACPI).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Devices_Model is
   use type CuBit.Devices.Device_Kind, CuBit.Devices.Driver_State,
            CuBit.Devices.USB_Speed, CuBit.Devices.USB_Role,
            CuBit.Devices.ACPI_State;

   function Make_Name (S : String) return Short_Name is
      R : Short_Name;
      N : constant Natural := Natural'Min (S'Length, R.Data'Length);
   begin
      R.Len := N;
      if N > 0 then
         R.Data (1 .. N) := S (S'First .. S'First + N - 1);
      end if;
      return R;
   end Make_Name;

   function Unpack_Name8 (W : Unsigned_64) return Short_Name is
      R : Short_Name;
   begin
      for K in 0 .. 7 loop
         declare
            B : constant Unsigned_8 := Unsigned_8 (Shift_Right (W, K * 8) and 16#FF#);
         begin
            exit when B = 0;
            if B in 32 .. 126 then
               R.Len := R.Len + 1;
               R.Data (R.Len) := Character'Val (B);
            end if;
         end;
      end loop;
      return R;
   end Unpack_Name8;

   function Hex_Digit (Value : Unsigned_64) return Character is
      Symbols : constant String := "0123456789ABCDEF";
   begin
      return Symbols (Natural (Value and 16#F#) + 1);
   end Hex_Digit;

   function Hex (Value : Unsigned_64; Width : Positive) return String is
      Result : String (1 .. Width);
   begin
      for I in Result'Range loop
         Result (I) := Hex_Digit (Shift_Right (Value, (Result'Last - I) * 4));
      end loop;
      return Result;
   end Hex;

   function Decimal (Value : Unsigned_64) return String is
      Raw : constant String := Unsigned_64'Image (Value);
   begin
      return Raw (Raw'First + 1 .. Raw'Last);
   end Decimal;

   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then
         return True;
      elsif Needle'Length > Haystack'Length then
         return False;
      end if;
      for Start in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for Off in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (Start + Off)) /= To_Lower (Needle (Needle'First + Off)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   function Arch_Name (A : Architecture_Kind) return String is
   begin
      case A is
         when Arch_X86_64  => return "x86-64";
         when Arch_AArch64 => return "AArch64";
         when Arch_Unknown => return "Unknown";
      end case;
   end Arch_Name;

   function Kind_Name (Kind : CuBit.Devices.Device_Kind) return String is
   begin
      case Kind is
         when CuBit.Devices.Storage_Controller => return "Storage controller";
         when CuBit.Devices.Network_Controller => return "Network controller";
         when CuBit.Devices.Display_Controller => return "Display controller";
         when CuBit.Devices.Audio_Controller   => return "Audio controller";
         when CuBit.Devices.USB_Controller     => return "USB controller";
         when CuBit.Devices.Other_Device       => return "PCI device";
      end case;
   end Kind_Name;

   function State_Name (State : CuBit.Devices.Driver_State) return String is
   begin
      case State is
         when CuBit.Devices.Unclaimed       => return "Unclaimed";
         when CuBit.Devices.Driver_Starting => return "Starting";
         when CuBit.Devices.Driver_Active   => return "Active";
         when CuBit.Devices.Driver_Failed   => return "Failed";
      end case;
   end State_Name;

   function Interrupt_Name (Mode : CuBit.Devices.Interrupt_Mode) return String is
   begin
      case Mode is
         when CuBit.Devices.Interrupt_Polling => return "Polling";
         when CuBit.Devices.Interrupt_MSI     => return "MSI";
         when CuBit.Devices.Interrupt_MSIX    => return "MSI-X";
      end case;
   end Interrupt_Name;

   function Format_Size_Bytes (Bytes : Unsigned_64) return String is
   begin
      if Bytes = 0 then
         return "0 B";
      elsif Bytes >= 1024 * 1024 * 1024 and then Bytes mod (1024 * 1024 * 1024) = 0 then
         return Decimal (Bytes / (1024 * 1024 * 1024)) & " GiB";
      elsif Bytes >= 1024 * 1024 and then Bytes mod (1024 * 1024) = 0 then
         return Decimal (Bytes / (1024 * 1024)) & " MiB";
      elsif Bytes >= 1024 and then Bytes mod 1024 = 0 then
         return Decimal (Bytes / 1024) & " KiB";
      elsif Bytes >= 1024 * 1024 then
         return Decimal (Bytes / (1024 * 1024)) & " MiB";
      elsif Bytes >= 1024 then
         return Decimal (Bytes / 1024) & " KiB";
      else
         return Decimal (Bytes) & " B";
      end if;
   end Format_Size_Bytes;

   function Format_Memory_MiB (Bytes : Unsigned_64) return String is
      MiB : constant Unsigned_64 := Bytes / (1024 * 1024);
   begin
      if MiB >= 1024 then
         declare
            GiB_Tenths : constant Unsigned_64 := (MiB * 10 + 512) / 1024;
            Whole      : constant Unsigned_64 := GiB_Tenths / 10;
            Frac       : constant Unsigned_64 := GiB_Tenths mod 10;
         begin
            return Decimal (Whole) & "." & Decimal (Frac) & " GiB (" & Decimal (MiB) & " MiB)";
         end;
      end if;
      return Decimal (MiB) & " MiB";
   end Format_Memory_MiB;

   function PCI_Vendor_Name (Vendor_ID : Unsigned_16) return String is
   begin
      case Vendor_ID is
         when 16#1002# | 16#1022# => return "AMD";
         when 16#8086#            => return "Intel";
         when 16#10DE#            => return "NVIDIA";
         when 16#10EC#            => return "Realtek";
         when 16#14E4#            => return "Broadcom";
         when 16#168C# | 16#17CB# => return "Qualcomm";
         when 16#14C3#            => return "MediaTek";
         when 16#144D#            => return "Samsung";
         when 16#1987#            => return "Phison";
         when 16#1C5C#            => return "SK hynix";
         when 16#15B7#            => return "WD / SanDisk";
         when 16#2646#            => return "Kingston";
         when 16#1912#            => return "Renesas";
         when 16#17AA#            => return "Lenovo";
         when 16#1028#            => return "Dell";
         when 16#103C#            => return "HP";
         when 16#1043#            => return "ASUS";
         when 16#1AF4#            => return "VirtIO";
         when 16#1234#            => return "QEMU";
         when 16#1B36#            => return "Red Hat";
         when 16#80EE#            => return "VirtualBox";
         when 16#1DE4#            => return "Raspberry Pi";
         when others              => return "";
      end case;
   end PCI_Vendor_Name;

   function PCI_Class_Name (Class_Code : Unsigned_16; Prog_IF : Unsigned_8) return String is
      Base : constant Unsigned_8 := Unsigned_8 (Shift_Right (Class_Code, 8));
      Sub  : constant Unsigned_8 := Unsigned_8 (Class_Code and 16#FF#);
   begin
      case Base is
         when 16#01# =>
            case Sub is
               when 16#01# => return "IDE storage controller";
               when 16#06# => return (if Prog_IF = 1 then "AHCI SATA controller" else "SATA controller");
               when 16#08# => return (if Prog_IF = 2 then "NVMe storage controller" else "NVM controller");
               when others => return "Mass storage controller";
            end case;
         when 16#02# =>
            case Sub is
               when 16#00# => return "Ethernet controller";
               when 16#80# => return "Wireless network controller";
               when others => return "Network controller";
            end case;
         when 16#03# =>
            case Sub is
               when 16#00# => return "VGA graphics controller";
               when 16#02# => return "3D graphics controller";
               when others => return "Display controller";
            end case;
         when 16#04# =>
            case Sub is
               when 16#01# => return "Multimedia audio controller";
               when 16#03# => return "HD Audio controller";
               when others => return "Multimedia controller";
            end case;
         when 16#05# =>
            return "Memory controller";
         when 16#06# =>
            case Sub is
               when 16#00# => return "Host bridge";
               when 16#01# => return "ISA bridge";
               when 16#04# => return "PCI-to-PCI bridge";
               when others => return "Bridge device";
            end case;
         when 16#07# =>
            return "Communication controller";
         when 16#08# =>
            case Sub is
               when 16#05# => return "SD Host controller";
               when 16#06# => return "IOMMU";
               when others => return "System peripheral";
            end case;
         when 16#0C# =>
            case Sub is
               when 16#03# =>
                  case Prog_IF is
                     when 16#00# => return "UHCI USB 1.1 controller";
                     when 16#10# => return "OHCI USB 1.1 controller";
                     when 16#20# => return "EHCI USB 2.0 controller";
                     when 16#30# => return "xHCI USB 3.x controller";
                     when 16#40# => return "USB4 Host Interface";
                     when others => return "USB controller";
                  end case;
               when 16#05# => return "SMBus controller";
               when 16#80# => return "Serial bus controller";
               when others => return "Serial bus controller";
            end case;
         when 16#0D# =>
            return "Wireless controller";
         when 16#10# =>
            return "Encryption / security processor";
         when 16#11# =>
            return "Signal processing controller";
         when others =>
            return "PCI device";
      end case;
   end PCI_Class_Name;

   function PCI_Command_Text (Command : Unsigned_16) return String is
      Buf : String (1 .. 64) := [others => ' '];
      Len : Natural := 0;
      procedure Add (S : String) is
      begin
         if Len > 0 and then Len + 2 <= Buf'Last then
            Buf (Len + 1 .. Len + 2) := ", ";
            Len := Len + 2;
         end if;
         declare
            K : constant Natural := Natural'Min (S'Length, Buf'Last - Len);
         begin
            if K > 0 then
               Buf (Len + 1 .. Len + K) := S (S'First .. S'First + K - 1);
               Len := Len + K;
            end if;
         end;
      end Add;
   begin
      if (Command and 16#0001#) /= 0 then Add ("I/O"); end if;
      if (Command and 16#0002#) /= 0 then Add ("Memory"); end if;
      if (Command and 16#0004#) /= 0 then Add ("BusMaster"); end if;
      if (Command and 16#0400#) /= 0 then Add ("IntX-Disabled"); end if;
      if Len = 0 then
         return "None (0x" & Hex (Unsigned_64 (Command), 4) & ")";
      end if;
      return Buf (1 .. Len);
   end PCI_Command_Text;

   function PCI_IRQ_Pin_Text (Pin : Unsigned_8) return String is
   begin
      case Pin is
         when 1 => return "INTA#";
         when 2 => return "INTB#";
         when 3 => return "INTC#";
         when 4 => return "INTD#";
         when others => return "None";
      end case;
   end PCI_IRQ_Pin_Text;

   function Format_BAR (B : BAR_Info) return String is
   begin
      if not B.Present then
         return "Unused";
      elsif B.Is_IO then
         return "I/O 0x" & Hex (B.Base, 4)
           & (if B.Size > 0 then " (" & Format_Size_Bytes (B.Size) & ")" else "");
      else
         return "0x" & Hex (B.Base, (if B.Is_64Bit then 16 else 8))
           & " (" & Format_Size_Bytes (B.Size)
           & (if B.Is_64Bit then ", 64-bit" else ", 32-bit")
           & (if B.Prefetchable then ", prefetchable" else "") & ")";
      end if;
   end Format_BAR;

   function Has_Any_BAR (D : Device_Record) return Boolean is
   begin
      for B of D.BARs loop
         if B.Present then
            return True;
         end if;
      end loop;
      return False;
   end Has_Any_BAR;

   function PCI_Short_Class (Class_Code : Unsigned_16; Prog_IF : Unsigned_8) return String is
      Base : constant Unsigned_8 := Unsigned_8 (Shift_Right (Class_Code, 8));
      Sub  : constant Unsigned_8 := Unsigned_8 (Class_Code and 16#FF#);
   begin
      case Base is
         when 16#01# =>
            case Sub is
               when 16#01# => return "IDE Storage";
               when 16#06# => return "SATA";
               when 16#08# => return "NVMe";
               when others => return "Storage";
            end case;
         when 16#02# =>
            case Sub is
               when 16#00# => return "Ethernet";
               when 16#80# => return "Wi-Fi";
               when others => return "Network";
            end case;
         when 16#03# =>
            return "Graphics";
         when 16#04# =>
            return (if Sub = 16#03# then "HD Audio" else "Audio");
         when 16#05# =>
            return "Memory";
         when 16#06# =>
            case Sub is
               when 16#00# => return "Host Bridge";
               when 16#01# => return "ISA Bridge";
               when 16#04# => return "PCI Bridge";
               when others => return "Bridge";
            end case;
         when 16#08# =>
            return (if Sub = 16#05# then "SD Host" elsif Sub = 16#06# then "IOMMU" else "System");
         when 16#0C# =>
            case Sub is
               when 16#03# =>
                  return (if Prog_IF = 16#30# then "xHCI USB"
                          elsif Prog_IF = 16#40# then "USB4"
                          else "USB");
               when 16#05# => return "SMBus";
               when others => return "Serial Bus";
            end case;
         when 16#10# =>
            return "Security";
         when others =>
            return "PCI Device";
      end case;
   end PCI_Short_Class;

   function Device_Tree_Label (Item : Device_Record) return String is
      V   : constant String := PCI_Vendor_Name (Item.Vendor_ID);
      Cls : constant String := PCI_Short_Class (Item.Class_Code, Item.Prog_IF);
   begin
      if V'Length > 0 then
         return V & " " & Cls;
      end if;
      return Cls & " " &
        Hex (Unsigned_64 (Item.Vendor_ID), 4) & ":" &
        Hex (Unsigned_64 (Item.Device_ID), 4);
   end Device_Tree_Label;

   function Device_Heading (Item : Device_Record) return String is
      V   : constant String := PCI_Vendor_Name (Item.Vendor_ID);
      Cls : constant String := PCI_Class_Name (Item.Class_Code, Item.Prog_IF);
   begin
      if V'Length > 0 then
         return V & " " & Cls;
      end if;
      return Cls;
   end Device_Heading;

   function USB_Vendor_Name (Vendor_ID : Unsigned_16) return String is
   begin
      case Vendor_ID is
         when 16#1050# => return "Yubico";
         when 16#046D# => return "Logitech";
         when 16#05AC# => return "Apple";
         when 16#045E# => return "Microsoft";
         when 16#0781# => return "SanDisk";
         when 16#0951# => return "Kingston";
         when 16#090C# => return "Silicon Motion";
         when 16#04E8# => return "Samsung";
         when 16#0BDA# => return "Realtek";
         when 16#8087# => return "Intel";
         when 16#1022# => return "AMD";
         when 16#17EF# => return "Lenovo";
         when 16#0627# => return "QEMU";
         when 16#1D6B# => return "Linux Foundation";
         when 16#1235# => return "Focusrite";
         when 16#051D# => return "APC";
         when 16#0764# => return "CyberPower";
         when 16#1B1C# => return "Corsair";
         when 16#1532# => return "Razer";
         when 16#2109# => return "VIA Labs";
         when 16#0424# => return "Microchip";
         when 16#05E3# => return "Genesys Logic";
         when others   => return "";
      end case;
   end USB_Vendor_Name;

   function USB_Speed_Text (S : CuBit.Devices.USB_Speed) return String is
   begin
      case S is
         when CuBit.Devices.USB_Low_Speed   => return "Low-Speed (1.5 Mbps)";
         when CuBit.Devices.USB_Full_Speed  => return "Full-Speed (12 Mbps)";
         when CuBit.Devices.USB_High_Speed  => return "High-Speed (480 Mbps)";
         when CuBit.Devices.USB_Super_Speed => return "SuperSpeed (5 Gbps)";
         when CuBit.Devices.USB_Super_Plus  => return "SuperSpeed+ (10 Gbps)";
         when CuBit.Devices.USB_Speed_Unknown => return "Unknown";
      end case;
   end USB_Speed_Text;

   function USB_Role_Text (Item : USB_Device_Record) return String is
      M : constant Unsigned_64 := Item.Iface_Mask;
   begin
      if (M and CuBit.Devices.USB_IF_FIDO) /= 0 and then (M and CuBit.Devices.USB_IF_CCID) /= 0 then
         return "Security Key (FIDO2 + CCID)";
      elsif (M and CuBit.Devices.USB_IF_FIDO) /= 0 then
         return "Security Key (FIDO2)";
      elsif (M and CuBit.Devices.USB_IF_CCID) /= 0 then
         return "Smart Card Reader (CCID)";
      elsif (M and CuBit.Devices.USB_IF_KEYBOARD) /= 0 and then (M and CuBit.Devices.USB_IF_MOUSE) /= 0 then
         return "USB Keyboard & Mouse";
      elsif (M and CuBit.Devices.USB_IF_KEYBOARD) /= 0 then
         return "USB Keyboard";
      elsif (M and CuBit.Devices.USB_IF_MOUSE) /= 0 then
         return "USB Mouse";
      elsif (M and CuBit.Devices.USB_IF_STORAGE) /= 0 then
         return "USB Mass Storage";
      elsif (M and CuBit.Devices.USB_IF_AUDIO) /= 0 and then (M and CuBit.Devices.USB_IF_MIDI) /= 0 then
         return "USB Audio & MIDI";
      elsif (M and CuBit.Devices.USB_IF_AUDIO) /= 0 then
         return "USB Audio";
      elsif (M and CuBit.Devices.USB_IF_MIDI) /= 0 then
         return "USB MIDI";
      elsif (M and CuBit.Devices.USB_IF_VIDEO) /= 0 then
         return "USB Camera (UVC)";
      elsif (M and CuBit.Devices.USB_IF_HID_POWER) /= 0 then
         return "USB UPS / Power";
      elsif (M and CuBit.Devices.USB_IF_BLUETOOTH) /= 0 then
         return "Bluetooth HCI";
      elsif (M and CuBit.Devices.USB_IF_HUB) /= 0 then
         return "USB Hub";
      end if;
      case Item.Role is
         when CuBit.Devices.USB_Role_Hub        => return "USB Hub";
         when CuBit.Devices.USB_Role_HID        => return "USB HID Device";
         when CuBit.Devices.USB_Role_Storage    => return "USB Mass Storage";
         when CuBit.Devices.USB_Role_CCID       => return "Smart Card / Security Key";
         when CuBit.Devices.USB_Role_Audio_MIDI => return "USB Audio / MIDI";
         when CuBit.Devices.USB_Role_HID_Power  => return "USB UPS / Power";
         when CuBit.Devices.USB_Role_Video      => return "USB Camera (UVC)";
         when CuBit.Devices.USB_Role_Bluetooth  => return "Bluetooth HCI";
         when CuBit.Devices.USB_Role_Unknown    => return "USB Device";
      end case;
   end USB_Role_Text;

   function USB_Class_Text (Class_Code, Sub_Class, Protocol : Unsigned_8) return String is
      Name : constant String :=
        (case Class_Code is
           when 16#00# => "Per-interface",
           when 16#01# => "Audio",
           when 16#02# => "Communications (CDC)",
           when 16#03# => "Human Interface (HID)",
           when 16#07# => "Printer",
           when 16#08# => "Mass Storage",
           when 16#09# => "Hub",
           when 16#0B# => "Smart Card (CCID)",
           when 16#0E# => "Video (UVC)",
           when 16#E0# => "Wireless Controller",
           when 16#EF# => "Miscellaneous (IAD)",
           when 16#FF# => "Vendor Specific",
           when others => "Class 0x" & Hex (Unsigned_64 (Class_Code), 2));
   begin
      return Name & " [" & Hex (Unsigned_64 (Class_Code), 2) & ":"
        & Hex (Unsigned_64 (Sub_Class), 2) & ":"
        & Hex (Unsigned_64 (Protocol), 2) & "]";
   end USB_Class_Text;

   function USB_Interfaces_Text (Mask : Unsigned_64) return String is
      Buf : String (1 .. 96) := [others => ' '];
      Len : Natural := 0;
      procedure Add (S : String) is
      begin
         if Len > 0 and then Len + 2 <= Buf'Last then
            Buf (Len + 1 .. Len + 2) := ", ";
            Len := Len + 2;
         end if;
         declare
            K : constant Natural := Natural'Min (S'Length, Buf'Last - Len);
         begin
            if K > 0 then
               Buf (Len + 1 .. Len + K) := S (S'First .. S'First + K - 1);
               Len := Len + K;
            end if;
         end;
      end Add;
   begin
      if (Mask and CuBit.Devices.USB_IF_HUB) /= 0       then Add ("Hub"); end if;
      if (Mask and CuBit.Devices.USB_IF_KEYBOARD) /= 0  then Add ("HID Keyboard"); end if;
      if (Mask and CuBit.Devices.USB_IF_MOUSE) /= 0     then Add ("HID Pointer"); end if;
      if (Mask and CuBit.Devices.USB_IF_STORAGE) /= 0   then Add ("Mass Storage"); end if;
      if (Mask and CuBit.Devices.USB_IF_CCID) /= 0      then Add ("CCID"); end if;
      if (Mask and CuBit.Devices.USB_IF_FIDO) /= 0      then Add ("FIDO2"); end if;
      if (Mask and CuBit.Devices.USB_IF_AUDIO) /= 0     then Add ("Audio"); end if;
      if (Mask and CuBit.Devices.USB_IF_MIDI) /= 0      then Add ("MIDI"); end if;
      if (Mask and CuBit.Devices.USB_IF_HID_POWER) /= 0 then Add ("HID Power"); end if;
      if (Mask and CuBit.Devices.USB_IF_VIDEO) /= 0     then Add ("Video (UVC)"); end if;
      if (Mask and CuBit.Devices.USB_IF_BLUETOOTH) /= 0 then Add ("Bluetooth HCI"); end if;
      if Len = 0 then
         return "None matched";
      end if;
      return Buf (1 .. Len);
   end USB_Interfaces_Text;

   function Format_BCD (BCD : Unsigned_16) return String is
      Maj : constant Unsigned_64 := Unsigned_64 (Shift_Right (BCD, 8));
      Min_Hi : constant Unsigned_64 := Unsigned_64 (Shift_Right (BCD, 4) and 16#F#);
      Min_Lo : constant Unsigned_64 := Unsigned_64 (BCD and 16#F#);
   begin
      if Min_Lo = 0 then
         return Hex (Maj, 1) & "." & Hex (Min_Hi, 1);
      end if;
      return Hex (Maj, 1) & "." & Hex (Min_Hi, 1) & Hex (Min_Lo, 1);
   end Format_BCD;

   function USB_Short_Role (Item : USB_Device_Record) return String is
      M : constant Unsigned_64 := Item.Iface_Mask;
   begin
      if (M and (CuBit.Devices.USB_IF_FIDO or CuBit.Devices.USB_IF_CCID)) /= 0 then
         return "Security Key";
      elsif (M and CuBit.Devices.USB_IF_KEYBOARD) /= 0 and then (M and CuBit.Devices.USB_IF_MOUSE) /= 0 then
         return "Keyboard & Mouse";
      elsif (M and CuBit.Devices.USB_IF_KEYBOARD) /= 0 then
         return "Keyboard";
      elsif (M and CuBit.Devices.USB_IF_MOUSE) /= 0 then
         return "Mouse";
      elsif (M and CuBit.Devices.USB_IF_STORAGE) /= 0 then
         return "Storage";
      elsif (M and (CuBit.Devices.USB_IF_AUDIO or CuBit.Devices.USB_IF_MIDI)) /= 0 then
         return "Audio / MIDI";
      elsif (M and CuBit.Devices.USB_IF_VIDEO) /= 0 then
         return "Camera";
      elsif (M and CuBit.Devices.USB_IF_HID_POWER) /= 0 then
         return "UPS Power";
      elsif (M and CuBit.Devices.USB_IF_BLUETOOTH) /= 0 then
         return "Bluetooth";
      elsif (M and CuBit.Devices.USB_IF_HUB) /= 0 then
         return "Hub";
      end if;
      return "USB Device";
   end USB_Short_Role;

   function USB_Tree_Label (Item : USB_Device_Record) return String is
      V : constant String := USB_Vendor_Name (Item.Vendor_ID);
      R : constant String := USB_Short_Role (Item);
   begin
      if V'Length > 0 then
         return V & " " & R;
      end if;
      return R & " " & Hex (Unsigned_64 (Item.Vendor_ID), 4) & ":"
        & Hex (Unsigned_64 (Item.Product_ID), 4);
   end USB_Tree_Label;

   function USB_Heading (Item : USB_Device_Record) return String is
      V : constant String := USB_Vendor_Name (Item.Vendor_ID);
      R : constant String := USB_Role_Text (Item);
   begin
      if V'Length > 0 then
         return V & " " & R;
      end if;
      return R;
   end USB_Heading;

   function ACPI_HID_Description (HID : String) return String is
   begin
      if HID = "AMDI0030" or else HID = "AMD0030" then
         return "AMD GPIO Controller";
      elsif HID = "INT34BB" or else HID = "INT34C5" or else HID = "INTC1055" then
         return "Intel GPIO Controller";
      elsif HID = "PNP0D10" then
         return "ACPI xHCI USB Controller";
      elsif HID = "PNP0C0A" then
         return "ACPI Control Method Battery";
      elsif HID = "ACPI0003" then
         return "AC Power Adapter";
      elsif HID = "PNP0C0D" then
         return "ACPI Lid Switch";
      elsif HID = "MSFT0101" then
         return "TPM 2.0 Security Device";
      elsif HID = "PNP0303" then
         return "PS/2 Keyboard";
      elsif HID = "PNP0F13" then
         return "PS/2 Mouse";
      elsif HID = "PNP0A08" then
         return "PCI Express Root Bridge";
      else
         return "";
      end if;
   end ACPI_HID_Description;

   function ACPI_State_Text (S : CuBit.Devices.ACPI_State) return String is
   begin
      case S is
         when CuBit.Devices.ACPI_Awaiting_Init  => return "Awaiting init";
         when CuBit.Devices.ACPI_Launch_Pending => return "Starting";
         when CuBit.Devices.ACPI_Driver_Active  => return "Active";
         when CuBit.Devices.ACPI_Not_Launched   => return "Unclaimed";
      end case;
   end ACPI_State_Text;

   function ACPI_Short_Desc (HID : String) return String is
   begin
      if HID = "AMDI0030" or else HID = "AMD0030" then return "AMD GPIO";
      elsif HID = "INT34BB" or else HID = "INT34C5" or else HID = "INTC1055" then return "Intel GPIO";
      elsif HID = "PNP0D10" then return "ACPI xHCI";
      elsif HID = "PNP0C0A" then return "Battery";
      elsif HID = "ACPI0003" then return "AC Adapter";
      elsif HID = "PNP0C0D" then return "Lid Switch";
      elsif HID = "MSFT0101" then return "TPM 2.0";
      elsif HID = "PNP0303" then return "PS/2 Keyboard";
      elsif HID = "PNP0F13" then return "PS/2 Mouse";
      elsif HID = "PNP0A08" then return "PCIe Root";
      else return "";
      end if;
   end ACPI_Short_Desc;

   function ACPI_Tree_Label (Item : ACPI_Device_Record) return String is
      H : constant String := Name_Text (Item.HID);
      D : constant String := ACPI_Short_Desc (H);
   begin
      if D'Length > 0 then
         return D & " (" & H & ")";
      elsif Item.Path_Tail.Len > 0 then
         return H & " (" & Name_Text (Item.Path_Tail) & ")";
      else
         return H;
      end if;
   end ACPI_Tree_Label;

   function ACPI_Heading (Item : ACPI_Device_Record) return String is
      H : constant String := Name_Text (Item.HID);
      D : constant String := ACPI_HID_Description (H);
   begin
      if D'Length > 0 then
         return D;
      end if;
      return "ACPI Device " & H;
   end ACPI_Heading;

   function Active_Device_Count (M : Model_State) return Natural is
      Count : Natural := 0;
   begin
      for I in 1 .. M.Device_Count loop
         if M.Devices (I).State = CuBit.Devices.Driver_Active then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Active_Device_Count;

   function Failed_Device_Count (M : Model_State) return Natural is
      Count : Natural := 0;
   begin
      for I in 1 .. M.Device_Count loop
         if M.Devices (I).State = CuBit.Devices.Driver_Failed then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Failed_Device_Count;

   function Unclaimed_Device_Count (M : Model_State) return Natural is
      Count : Natural := 0;
   begin
      for I in 1 .. M.Device_Count loop
         if M.Devices (I).State = CuBit.Devices.Unclaimed then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Unclaimed_Device_Count;

   function Bus_Summary_Text (M : Model_State) return String is
      USB_N : constant Natural :=
        (if M.USB_Count > 0 then M.USB_Count
         elsif M.Diagnostic.Valid then 1
         else 0);
   begin
      return Decimal (Unsigned_64 (M.Device_Count)) & " PCI, "
        & Decimal (Unsigned_64 (USB_N)) & " USB, "
        & Decimal (Unsigned_64 (M.ACPI_Count)) & " ACPI";
   end Bus_Summary_Text;

   function Summary_Text (M : Model_State) return String is
   begin
      if not M.Inventory_Available then
         return "Unavailable";
      end if;
      return Bus_Summary_Text (M);
   end Summary_Text;

   function Driver_Health_Text (M : Model_State) return String is
      Act  : constant Natural := Active_Device_Count (M);
      Fail : constant Natural := Failed_Device_Count (M);
      Unc  : constant Natural := Unclaimed_Device_Count (M);
   begin
      if M.Device_Count = 0 then
         return "No PCI devices reported";
      elsif Fail > 0 then
         return Decimal (Unsigned_64 (Act)) & " active, "
           & Decimal (Unsigned_64 (Fail)) & " failed, "
           & Decimal (Unsigned_64 (Unc)) & " unclaimed";
      elsif Unc > 0 then
         return Decimal (Unsigned_64 (Act)) & " active, "
           & Decimal (Unsigned_64 (Unc)) & " unclaimed";
      else
         return "All " & Decimal (Unsigned_64 (Act)) & " active";
      end if;
   end Driver_Health_Text;

   function Matches_PCI (M : Model_State; Idx : Positive) return Boolean is
      F : constant String := Filter_Text (M);
   begin
      if F'Length = 0 or else Idx > M.Device_Count then
         return Idx <= M.Device_Count;
      end if;
      declare
         D : Device_Record renames M.Devices (Idx);
         ID_Str : constant String :=
           Hex (Unsigned_64 (D.Vendor_ID), 4) & ":" & Hex (Unsigned_64 (D.Device_ID), 4);
         BDF    : constant String :=
           Hex (Unsigned_64 (D.Bus), 2) & ":" & Hex (Unsigned_64 (D.Slot), 2)
           & "." & Hex (Unsigned_64 (D.Function_Num), 1);
      begin
         return Contains_CI (Device_Tree_Label (D), F)
           or else Contains_CI (ID_Str, F)
           or else Contains_CI (BDF, F)
           or else Contains_CI (Name_Text (D.Driver_Name), F)
           or else Contains_CI ("pci", F);
      end;
   end Matches_PCI;

   function Matches_USB (M : Model_State; Idx : Positive) return Boolean is
      F : constant String := Filter_Text (M);
   begin
      if F'Length = 0 or else Idx > M.USB_Count then
         return Idx <= M.USB_Count;
      end if;
      declare
         U : USB_Device_Record renames M.USB_Devices (Idx);
         ID_Str : constant String :=
           Hex (Unsigned_64 (U.Vendor_ID), 4) & ":" & Hex (Unsigned_64 (U.Product_ID), 4);
      begin
         return Contains_CI (USB_Tree_Label (U), F)
           or else Contains_CI (ID_Str, F)
           or else Contains_CI (USB_Interfaces_Text (U.Iface_Mask), F)
           or else Contains_CI ("usb", F);
      end;
   end Matches_USB;

   function Matches_ACPI (M : Model_State; Idx : Positive) return Boolean is
      F : constant String := Filter_Text (M);
   begin
      if F'Length = 0 or else Idx > M.ACPI_Count then
         return Idx <= M.ACPI_Count;
      end if;
      declare
         A : ACPI_Device_Record renames M.ACPI_Devices (Idx);
      begin
         return Contains_CI (ACPI_Tree_Label (A), F)
           or else Contains_CI (Name_Text (A.HID), F)
           or else Contains_CI (Name_Text (A.Path_Tail), F)
           or else Contains_CI ("acpi", F);
      end;
   end Matches_ACPI;

   function Selected_PCI_Index (M : Model_State) return Natural is
   begin
      if M.Selected_Node >= NODE_PCI_FIRST
        and then M.Selected_Node < NODE_PCI_FIRST + M.Device_Count
      then
         return M.Selected_Node - NODE_PCI_FIRST + 1;
      end if;
      return 0;
   end Selected_PCI_Index;

   function Selected_USB_Index (M : Model_State) return Natural is
   begin
      if M.Selected_Node >= NODE_USB_FIRST
        and then M.Selected_Node < NODE_USB_FIRST + M.USB_Count
      then
         return M.Selected_Node - NODE_USB_FIRST + 1;
      end if;
      return 0;
   end Selected_USB_Index;

   function Selected_ACPI_Index (M : Model_State) return Natural is
   begin
      if M.Selected_Node >= NODE_ACPI_FIRST
        and then M.Selected_Node < NODE_ACPI_FIRST + M.ACPI_Count
      then
         return M.Selected_Node - NODE_ACPI_FIRST + 1;
      end if;
      return 0;
   end Selected_ACPI_Index;

   function XHCI_Index (M : Model_State) return Natural is
   begin
      for I in 1 .. M.Device_Count loop
         if M.Devices (I).Kind = CuBit.Devices.USB_Controller then
            return I;
         end if;
      end loop;
      return 0;
   end XHCI_Index;

   procedure Rebuild_Visible_Keys (M : in out Model_State) is
      Filtering : constant Boolean := M.Filter_Len > 0;
      procedure Add (Key : Natural) is
      begin
         if M.Visible_Key_Count < M.Visible_Keys'Length then
            M.Visible_Key_Count := M.Visible_Key_Count + 1;
            M.Visible_Keys (M.Visible_Key_Count) := Key;
         end if;
      end Add;
   begin
      M.Visible_Key_Count := 0;
      M.Visible_Keys := [others => 0];
      Add (NODE_COMPUTER);
      if M.Computer_Expanded or else Filtering then
         if not Filtering then
            Add (NODE_PLATFORM);
            if M.Platform_Expanded then
               Add (NODE_CPU);
               Add (NODE_MEMORY);
            end if;
         end if;

         declare
            PCI_Hits : Natural := 0;
         begin
            for I in 1 .. M.Device_Count loop
               if Matches_PCI (M, I) then
                  PCI_Hits := PCI_Hits + 1;
               end if;
            end loop;
            if not Filtering or else PCI_Hits > 0 then
               Add (NODE_PCI);
               if M.PCI_Expanded or else Filtering then
                  for I in 1 .. M.Device_Count loop
                     if Matches_PCI (M, I) then
                        Add (NODE_PCI_FIRST + I - 1);
                     end if;
                  end loop;
               end if;
            end if;
         end;

         declare
            USB_Hits : Natural := 0;
            Has_Fallback_Mouse : constant Boolean :=
              M.USB_Count = 0 and then M.Diagnostic.Valid
              and then (not Filtering or else Contains_CI ("USB boot mouse", Filter_Text (M)));
         begin
            for I in 1 .. M.USB_Count loop
               if Matches_USB (M, I) then
                  USB_Hits := USB_Hits + 1;
               end if;
            end loop;
            if (not Filtering and then (M.USB_Count > 0 or else M.Diagnostic.Valid))
              or else USB_Hits > 0 or else Has_Fallback_Mouse
            then
               Add (NODE_USB_ROOT);
               if M.USB_Expanded or else Filtering then
                  if M.USB_Count > 0 then
                     for I in 1 .. M.USB_Count loop
                        if Matches_USB (M, I) then
                           Add (NODE_USB_FIRST + I - 1);
                        end if;
                     end loop;
                  elsif Has_Fallback_Mouse then
                     Add (NODE_USB_MOUSE);
                  end if;
               end if;
            end if;
         end;

         declare
            ACPI_Hits : Natural := 0;
         begin
            for I in 1 .. M.ACPI_Count loop
               if Matches_ACPI (M, I) then
                  ACPI_Hits := ACPI_Hits + 1;
               end if;
            end loop;
            if (not Filtering and then M.ACPI_Count > 0) or else ACPI_Hits > 0 then
               Add (NODE_ACPI_ROOT);
               if M.ACPI_Expanded or else Filtering then
                  for I in 1 .. M.ACPI_Count loop
                     if Matches_ACPI (M, I) then
                        Add (NODE_ACPI_FIRST + I - 1);
                     end if;
                  end loop;
               end if;
            end if;
         end;

         if not Filtering or else Contains_CI ("PS/2 legacy input", Filter_Text (M)) then
            Add (NODE_INPUT);
            if M.Input_Expanded or else Filtering then
               Add (NODE_PS2);
            end if;
         end if;
      end if;

      if M.USB_Count = 0 and then not M.Diagnostic.Valid and then M.Selected_Node = NODE_USB_MOUSE then
         M.Selected_Node := NODE_COMPUTER;
      end if;
   end Rebuild_Visible_Keys;

   procedure Toggle_Selected (M : in out Model_State) is
   begin
      case M.Selected_Node is
         when NODE_COMPUTER  => M.Computer_Expanded := not M.Computer_Expanded;
         when NODE_PLATFORM  => M.Platform_Expanded := not M.Platform_Expanded;
         when NODE_PCI       => M.PCI_Expanded      := not M.PCI_Expanded;
         when NODE_USB_ROOT  => M.USB_Expanded      := not M.USB_Expanded;
         when NODE_ACPI_ROOT => M.ACPI_Expanded     := not M.ACPI_Expanded;
         when NODE_INPUT     => M.Input_Expanded    := not M.Input_Expanded;
         when others         => null;
      end case;
      Rebuild_Visible_Keys (M);
   end Toggle_Selected;

   procedure Expand_Selected (M : in out Model_State) is
   begin
      case M.Selected_Node is
         when NODE_COMPUTER  => M.Computer_Expanded := True;
         when NODE_PLATFORM  => M.Platform_Expanded := True;
         when NODE_PCI       => M.PCI_Expanded      := True;
         when NODE_USB_ROOT  => M.USB_Expanded      := True;
         when NODE_ACPI_ROOT => M.ACPI_Expanded     := True;
         when NODE_INPUT     => M.Input_Expanded    := True;
         when others         => null;
      end case;
      Rebuild_Visible_Keys (M);
   end Expand_Selected;

   procedure Collapse_Or_Select_Parent (M : in out Model_State) is
   begin
      case M.Selected_Node is
         when NODE_COMPUTER => M.Computer_Expanded := False;
         when NODE_PLATFORM =>
            if M.Platform_Expanded then M.Platform_Expanded := False;
            else M.Selected_Node := NODE_COMPUTER; end if;
         when NODE_PCI =>
            if M.PCI_Expanded then M.PCI_Expanded := False;
            else M.Selected_Node := NODE_COMPUTER; end if;
         when NODE_USB_ROOT =>
            if M.USB_Expanded then M.USB_Expanded := False;
            else M.Selected_Node := NODE_COMPUTER; end if;
         when NODE_ACPI_ROOT =>
            if M.ACPI_Expanded then M.ACPI_Expanded := False;
            else M.Selected_Node := NODE_COMPUTER; end if;
         when NODE_INPUT =>
            if M.Input_Expanded then M.Input_Expanded := False;
            else M.Selected_Node := NODE_COMPUTER; end if;
         when NODE_CPU | NODE_MEMORY => M.Selected_Node := NODE_PLATFORM;
         when NODE_PS2               => M.Selected_Node := NODE_INPUT;
         when NODE_USB_MOUSE         => M.Selected_Node := NODE_USB_ROOT;
         when others =>
            if Selected_PCI_Index (M) > 0 then
               M.Selected_Node := NODE_PCI;
            elsif Selected_USB_Index (M) > 0 then
               M.Selected_Node := NODE_USB_ROOT;
            elsif Selected_ACPI_Index (M) > 0 then
               M.Selected_Node := NODE_ACPI_ROOT;
            end if;
      end case;
      Rebuild_Visible_Keys (M);
   end Collapse_Or_Select_Parent;

   procedure Move_Selection (M : in out Model_State; Downward : Boolean) is
      Pos : Natural := 0;
   begin
      Rebuild_Visible_Keys (M);
      for I in 1 .. M.Visible_Key_Count loop
         if M.Visible_Keys (I) = M.Selected_Node then
            Pos := I;
            exit;
         end if;
      end loop;
      if Pos = 0 and then M.Visible_Key_Count > 0 then
         M.Selected_Node := M.Visible_Keys (1);
      elsif Downward and then Pos < M.Visible_Key_Count then
         M.Selected_Node := M.Visible_Keys (Pos + 1);
      elsif not Downward and then Pos > 1 then
         M.Selected_Node := M.Visible_Keys (Pos - 1);
      end if;
   end Move_Selection;

   procedure Ensure_Selected_Visible (M : in out Model_State; Visible_Rows : Natural) is
      Pos : Natural := 0;
   begin
      for I in 1 .. M.Visible_Key_Count loop
         if M.Visible_Keys (I) = M.Selected_Node then
            Pos := I;
            exit;
         end if;
      end loop;
      if Pos > 0 and then Visible_Rows > 0 then
         if Pos <= M.Tree_Scroll then
            M.Tree_Scroll := Pos - 1;
         elsif Pos > M.Tree_Scroll + Visible_Rows then
            M.Tree_Scroll := Pos - Visible_Rows;
         end if;
      end if;
   end Ensure_Selected_Visible;
end Devices_Model;
