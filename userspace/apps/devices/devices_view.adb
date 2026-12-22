------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view for devices.app (lspci + lsusb + ACPI).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.Devices;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Labels;
with CuBit.UI.Status_Lines;
with CuBit.UI.Stock_Icons;
with CuBit.UI.Symbols;
with CuBit.UI_Metrics;

package body Devices_View is
   package DM    renames Devices_Model;
   package B     renames CuBit.UI.Boxes;
   package BR    renames CuBit.UI.Boxes.Render;
   package Ed    renames CuBit.UI.Editor;
   package SL    renames CuBit.UI.Status_Lines;
   package M     renames CuBit.UI_Metrics;
   package I     renames CuBit.UI.Icons;
   package Stock renames CuBit.UI.Stock_Icons;
   package TT    renames CuBit.UI.Tooltips;
   package MD    renames CuBit.UI.Message_Dialogs;
   package Codec renames CuBit.CVIF.Codec;
   package K     renames CuBit.Keys;
   use type CuBit.Devices.Device_Kind, CuBit.Devices.Driver_State,
            CuBit.Devices.USB_Role, Codec.Decode_Status, K.Key;

   Slot_Toolbar_Base : constant Natural := 1;
   Slot_Detail_Base  : constant Natural := 10;

   function Toolbar_Slot (Kind : Toolbar_Icon_Kind) return Natural is
     (Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Kind));

   function Detail_Slot (Kind : Detail_Icon_Kind) return Natural is
     (Slot_Detail_Base + Detail_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Toolbar_Base
        and then Slot < Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Toolbar_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Toolbar_Icon_Kind := Toolbar_Icon_Kind'Val (Slot - Slot_Toolbar_Base);
         begin
            return Current_View.Toolbar_Icons (K_Idx)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Detail_Base
        and then Slot < Slot_Detail_Base + Detail_Icon_Kind'Pos (Detail_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Detail_Icon_Kind := Detail_Icon_Kind'Val (Slot - Slot_Detail_Base);
         begin
            return Current_View.Detail_Icons (K_Idx)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   function Lookup_Text_Input (ID : CuBit.UI.Controls.Control_ID) return BR.Text_Input_Access is
   begin
      if Current_View /= null and then ID = CONTROL_FILTER_FIELD then
         return Current_View.Filter_Edit'Unchecked_Access;
      end if;
      return null;
   end Lookup_Text_Input;

   procedure Sync_Model_From_Edit (V : in out View_State) is
      S : constant String := Ed.Content (V.Filter_Edit);
      N : constant Natural := Natural'Min (S'Length, DM.MAX_FILTER_LEN);
   begin
      V.Model.Filter := [others => ' '];
      V.Model.Filter_Len := N;
      if N > 0 then
         V.Model.Filter (1 .. N) := S (S'First .. S'First + N - 1);
      end if;
   end Sync_Model_From_Edit;

   procedure Sync_Edit_From_Model (V : in out View_State) is
      S : constant String := DM.Filter_Text (V.Model);
      OK : Boolean;
   begin
      if Ed.Content (V.Filter_Edit) /= S then
         Ed.Initialize (V.Filter_Edit, S, OK);
      end if;
   end Sync_Edit_From_Model;

   procedure Initialize (V : in out View_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_TB (Slot : Toolbar_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Toolbar_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Toolbar_Icons (Slot));
            end if;
         end if;
      end Load_TB;

      procedure Load_Det (Slot : Detail_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Detail_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Detail_Icons (Slot));
            end if;
         end if;
      end Load_Det;
   begin
      if V.Initialized then
         return;
      end if;
      V.Initialized := True;
      TT.Clear (V.Tips);
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_TB  (Icon_Refresh,     "sync");
      Load_TB  (Icon_Copy,        "clipboard");
      Load_Det (Icon_System,      "system");
      Load_Det (Icon_Motherboard, "motherboard");
      Load_Det (Icon_Cpu,         "cpu");
      Load_Det (Icon_Memory,      "memory-dimm");
      Load_Det (Icon_Devices,     "devices");
      Load_Det (Icon_Nvme,        "nvme");
      Load_Det (Icon_Ssd,         "ssd");
      Load_Det (Icon_Network,     "ethernet");
      Load_Det (Icon_Gpu_Card,    "gpu-card");
      Load_Det (Icon_Audio,       "volume-high");
      Load_Det (Icon_Usb_Port,    "usb-port");
      Load_Det (Icon_Usb_Plug,    "usb-plug");
      Load_Det (Icon_Mouse,       "mouse");
      Load_Det (Icon_Security,    "key");
      Load_Det (Icon_Power,       "power");
   end Initialize;

   procedure Set_Notice (V : in out View_State; Text : String) is
      N : constant Natural := Natural'Min (Text'Length, V.Notice'Length);
   begin
      V.Notice_Len := N;
      if N > 0 then
         V.Notice (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
   end Set_Notice;

   procedure Clear_Notice (V : in out View_State) is
   begin
      V.Notice_Len := 0;
   end Clear_Notice;

   function Details_Clipboard_Text (V : View_State) return String is
     (Clipboard_Text.Image (V.Details_Text));

   function Tree_Icon_For (Kind : CuBit.Devices.Device_Kind) return CuBit.UI.Icon_Catalogs.Icon_Ref is
   begin
      case Kind is
         when CuBit.Devices.Storage_Controller => return Stock.Nvme;
         when CuBit.Devices.Network_Controller => return Stock.Ethernet;
         when CuBit.Devices.Display_Controller => return Stock.Gpu_Card;
         when CuBit.Devices.Audio_Controller   => return Stock.Volume_High;
         when CuBit.Devices.USB_Controller     => return Stock.Usb_Port;
         when CuBit.Devices.Other_Device       => return Stock.Devices;
      end case;
   end Tree_Icon_For;

   function USB_Tree_Icon_For (U : DM.USB_Device_Record) return CuBit.UI.Icon_Catalogs.Icon_Ref is
   begin
      if (U.Iface_Mask and (CuBit.Devices.USB_IF_FIDO or CuBit.Devices.USB_IF_CCID)) /= 0
        or else U.Role = CuBit.Devices.USB_Role_CCID
      then
         return Stock.Key;
      elsif (U.Iface_Mask and CuBit.Devices.USB_IF_STORAGE) /= 0
        or else U.Role = CuBit.Devices.USB_Role_Storage
      then
         return Stock.Ssd;
      elsif (U.Iface_Mask and (CuBit.Devices.USB_IF_AUDIO or CuBit.Devices.USB_IF_MIDI)) /= 0
        or else U.Role = CuBit.Devices.USB_Role_Audio_MIDI
      then
         return Stock.Volume_High;
      elsif (U.Iface_Mask and CuBit.Devices.USB_IF_HID_POWER) /= 0
        or else U.Role = CuBit.Devices.USB_Role_HID_Power
      then
         return Stock.Battery;
      elsif (U.Iface_Mask and CuBit.Devices.USB_IF_HUB) /= 0
        or else U.Role = CuBit.Devices.USB_Role_Hub
      then
         return Stock.Usb_Port;
      elsif (U.Iface_Mask and (CuBit.Devices.USB_IF_MOUSE or CuBit.Devices.USB_IF_KEYBOARD)) /= 0
        or else U.Role = CuBit.Devices.USB_Role_HID
      then
         return Stock.Mouse;
      else
         return Stock.Usb_Plug;
      end if;
   end USB_Tree_Icon_For;

   function Detail_Icon_For (V : View_State) return Detail_Icon_Kind is
      P_Idx : constant Natural := DM.Selected_PCI_Index (V.Model);
      U_Idx : constant Natural := DM.Selected_USB_Index (V.Model);
      A_Idx : constant Natural := DM.Selected_ACPI_Index (V.Model);
   begin
      if P_Idx > 0 then
         case V.Model.Devices (P_Idx).Kind is
            when CuBit.Devices.Storage_Controller => return Icon_Nvme;
            when CuBit.Devices.Network_Controller => return Icon_Network;
            when CuBit.Devices.Display_Controller => return Icon_Gpu_Card;
            when CuBit.Devices.Audio_Controller   => return Icon_Audio;
            when CuBit.Devices.USB_Controller     => return Icon_Usb_Port;
            when CuBit.Devices.Other_Device       => return Icon_Devices;
         end case;
      elsif U_Idx > 0 then
         declare
            U : DM.USB_Device_Record renames V.Model.USB_Devices (U_Idx);
         begin
            if (U.Iface_Mask and (CuBit.Devices.USB_IF_FIDO or CuBit.Devices.USB_IF_CCID)) /= 0
              or else U.Role = CuBit.Devices.USB_Role_CCID
            then
               return Icon_Security;
            elsif (U.Iface_Mask and CuBit.Devices.USB_IF_STORAGE) /= 0
              or else U.Role = CuBit.Devices.USB_Role_Storage
            then
               return Icon_Ssd;
            elsif (U.Iface_Mask and (CuBit.Devices.USB_IF_AUDIO or CuBit.Devices.USB_IF_MIDI)) /= 0
              or else U.Role = CuBit.Devices.USB_Role_Audio_MIDI
            then
               return Icon_Audio;
            elsif (U.Iface_Mask and CuBit.Devices.USB_IF_HID_POWER) /= 0
              or else U.Role = CuBit.Devices.USB_Role_HID_Power
            then
               return Icon_Power;
            elsif (U.Iface_Mask and CuBit.Devices.USB_IF_HUB) /= 0
              or else U.Role = CuBit.Devices.USB_Role_Hub
            then
               return Icon_Usb_Port;
            elsif (U.Iface_Mask and (CuBit.Devices.USB_IF_MOUSE or CuBit.Devices.USB_IF_KEYBOARD)) /= 0
              or else U.Role = CuBit.Devices.USB_Role_HID
            then
               return Icon_Mouse;
            else
               return Icon_Usb_Plug;
            end if;
         end;
      elsif A_Idx > 0 then
         declare
            H : constant String := DM.Name_Text (V.Model.ACPI_Devices (A_Idx).HID);
         begin
            if H = "MSFT0101" then
               return Icon_Security;
            elsif H = "PNP0C0A" or else H = "ACPI0003" then
               return Icon_Power;
            else
               return Icon_Motherboard;
            end if;
         end;
      elsif V.Model.Selected_Node = DM.NODE_COMPUTER then
         return Icon_System;
      elsif V.Model.Selected_Node = DM.NODE_CPU then
         return Icon_Cpu;
      elsif V.Model.Selected_Node = DM.NODE_MEMORY then
         return Icon_Memory;
      elsif V.Model.Selected_Node in DM.NODE_PLATFORM | DM.NODE_PCI | DM.NODE_ACPI_ROOT then
         return Icon_Motherboard;
      elsif V.Model.Selected_Node = DM.NODE_USB_ROOT then
         return Icon_Usb_Port;
      elsif V.Model.Selected_Node in DM.NODE_INPUT | DM.NODE_PS2 | DM.NODE_USB_MOUSE then
         return Icon_Mouse;
      else
         return Icon_Devices;
      end if;
   end Detail_Icon_For;

   procedure Build_Details (V : in out View_State) is
      T     : B.Tree renames V.Layout;
      P_Idx : constant Natural := DM.Selected_PCI_Index (V.Model);
      U_Idx : constant Natural := DM.Selected_USB_Index (V.Model);
      A_Idx : constant Natural := DM.Selected_ACPI_Index (V.Model);

      procedure Append_Clip (Key, Value : String) is
      begin
         if V.Details_Text.Length > 0 then
            Clipboard_Text.Append (V.Details_Text, [1 => ASCII.LF]);
         end if;
         Clipboard_Text.Append (V.Details_Text, Key & ": " & Value);
      end Append_Clip;

      procedure Form_Pair (Key, Value : String) is
      begin
         Append_Clip (Key, Value);
         B.Begin_Form_Row (T, Key, Label_Style => B.Muted_Text);
            B.Add_Wrapping_Label (T, Value);
         B.End_Box (T);
      end Form_Pair;

      procedure Header_Row
        (Title      : String;
         Alert_Only : Boolean := False;
         Status_Txt : String := "")
      is
      begin
         B.Begin_Row (T, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
            B.Add_Icon (T, Detail_Slot (Detail_Icon_For (V)), Edge => 32);
            B.Begin_Column (T, Spacing => M.Space_XS, Width_Growth => B.Fill);
               B.Add_Wrapping_Label (T, Title, B.Heading_Text);
               B.Begin_Flow_Row (T, Spacing => M.Space_S);
                  if Alert_Only and then Status_Txt'Length > 0 then
                     B.Add_Badge (T, Status_Txt, B.Badge_Danger);
                  elsif Status_Txt'Length > 0 then
                     B.Add_Label (T, Status_Txt, B.Muted_Text);
                  end if;
                  BR.Add_Icon_Button
                    (T, "Copy", CONTROL_COPY_DETAILS,
                     Icon_Slot => Toolbar_Slot (Icon_Copy),
                     Icon_Size => 16,
                     Shortcut  => K."+" (K.Ctrl, K.C));
               B.End_Box (T);
            B.End_Box (T);
         B.End_Box (T);
      end Header_Row;
   begin
      Clipboard_Text.Clear (V.Details_Text);

      B.Begin_Section (T, "Details", Padding => M.Space_M, Height_Growth => B.Fill);
         if P_Idx > 0 then
            declare
               D : DM.Device_Record renames V.Model.Devices (P_Idx);
            begin
               Header_Row
                 (DM.Device_Heading (D),
                  Alert_Only => D.State = CuBit.Devices.Driver_Failed,
                  Status_Txt => DM.State_Name (D.State));
            end;
         elsif U_Idx > 0 then
            Header_Row (DM.USB_Heading (V.Model.USB_Devices (U_Idx)));
         elsif A_Idx > 0 then
            declare
               A : DM.ACPI_Device_Record renames V.Model.ACPI_Devices (A_Idx);
            begin
               Header_Row
                 (DM.ACPI_Heading (A),
                  Alert_Only => False,
                  Status_Txt => DM.ACPI_State_Text (A.State));
            end;
         elsif V.Model.Selected_Node = DM.NODE_USB_MOUSE then
            Header_Row
              ("USB boot mouse",
               Alert_Only => False,
               Status_Txt => (if V.Model.Diagnostic.Valid then "Active" else "Waiting"));
         elsif V.Model.Selected_Node = DM.NODE_CPU then
            Header_Row ("Processors");
         elsif V.Model.Selected_Node = DM.NODE_MEMORY then
            Header_Row ("Physical memory");
         elsif V.Model.Selected_Node = DM.NODE_PS2 then
            Header_Row ("PS/2 controller");
         elsif V.Model.Selected_Node = DM.NODE_PCI then
            Header_Row ("PCI Bus");
         elsif V.Model.Selected_Node = DM.NODE_USB_ROOT then
            Header_Row ("USB Bus");
         elsif V.Model.Selected_Node = DM.NODE_ACPI_ROOT then
            Header_Row ("ACPI Devices");
         elsif V.Model.Selected_Node = DM.NODE_PLATFORM then
            Header_Row ("Platform");
         elsif V.Model.Selected_Node = DM.NODE_INPUT then
            Header_Row ("Legacy Input");
         else
            Header_Row ("This computer");
         end if;

         B.Add_Separator (T);

         B.Begin_Scroll
           (T, CONTROL_DETAIL_SCROLL,
            Scroll_Y => V.Model.Detail_Scroll,
            Padding  => M.Space_XS,
            Spacing  => M.Space_M);

            if P_Idx > 0 then
               declare
                  D      : DM.Device_Record renames V.Model.Devices (P_Idx);
                  Vendor : constant String := DM.PCI_Vendor_Name (D.Vendor_ID);
                  Drv_N  : constant String := DM.Name_Text (D.Driver_Name);
                  Mode_S : constant String := DM.Interrupt_Name (D.Interrupts);
               begin
                  B.Begin_Section (T, "PCI Device");
                     B.Begin_Form (T);
                        Form_Pair
                          ("Class",
                           DM.PCI_Class_Name (D.Class_Code, D.Prog_IF) & " [" &
                           DM.Hex (Unsigned_64 (D.Class_Code), 4) & "/" &
                           DM.Hex (Unsigned_64 (D.Prog_IF), 2) & "]");
                        Form_Pair
                          ("Vendor",
                           (if Vendor'Length > 0
                            then Vendor & " [" & DM.Hex (Unsigned_64 (D.Vendor_ID), 4) & "]"
                            else "0x" & DM.Hex (Unsigned_64 (D.Vendor_ID), 4)));
                        Form_Pair
                          ("Device ID",
                           DM.Hex (Unsigned_64 (D.Device_ID), 4) &
                           (if D.Revision_ID /= 0
                            then " (rev " & DM.Hex (Unsigned_64 (D.Revision_ID), 2) & ")"
                            else ""));
                        if D.Sub_Vendor_ID /= 0 or else D.Sub_Device_ID /= 0 then
                           Form_Pair
                             ("Subsystem",
                              DM.Hex (Unsigned_64 (D.Sub_Vendor_ID), 4) & ":" &
                              DM.Hex (Unsigned_64 (D.Sub_Device_ID), 4));
                        end if;
                        Form_Pair
                          ("PCI address",
                           (if D.Is_Platform_MMIO then "ACPI Platform MMIO"
                            else DM.Hex (Unsigned_64 (D.Bus), 2) & ":" &
                                 DM.Hex (Unsigned_64 (D.Slot), 2) & "." &
                                 DM.Hex (Unsigned_64 (D.Function_Num), 1)));
                        Form_Pair
                          ("Driver",
                           (if Drv_N'Length > 0 and then D.Driver_PID > 0
                            then Drv_N & " (PID " & DM.Decimal (D.Driver_PID) & ")"
                            elsif Drv_N'Length > 0 then Drv_N
                            elsif D.Driver_PID > 0 then "PID " & DM.Decimal (D.Driver_PID)
                            else "None"));
                        if not D.Is_Platform_MMIO then
                           Form_Pair ("Command", DM.PCI_Command_Text (D.Command_Reg));
                        elsif D.DMA_Non_Coherent then
                           Form_Pair ("DMA", "Non-coherent (cache maintenance required)");
                        end if;
                     B.End_Box (T);
                  B.End_Box (T);

                  if DM.Has_Any_BAR (D) then
                     B.Begin_Section (T, "Memory & I/O Regions (BARs)");
                        B.Begin_Form (T);
                           for B_Ix in D.BARs'Range loop
                              if D.BARs (B_Ix).Present then
                                 Form_Pair ("BAR " & DM.Decimal (Unsigned_64 (B_Ix)),
                                            DM.Format_BAR (D.BARs (B_Ix)));
                              end if;
                           end loop;
                        B.End_Box (T);
                     B.End_Box (T);
                  end if;

                  B.Begin_Section (T, "Interrupts");
                     B.Begin_Form (T);
                        Append_Clip ("Delivery mode", Mode_S);
                        B.Begin_Form_Row (T, "Delivery mode", Label_Style => B.Muted_Text);
                           B.Add_Label (T, Mode_S);
                           B.Add_Context_Help
                             (T, CONTROL_HELP_IRQ,
                              Title => "Interrupt delivery",
                              Text  => "How this device notifies its driver." & ASCII.LF
                                       & "MSI-X and MSI deliver dedicated message interrupts "
                                       & "without sharing IRQ lines; Polling checks device "
                                       & "status on a timer.");
                        B.End_Box (T);
                        if D.Has_MSI_Cap or else D.Has_MSIX_Cap then
                           declare
                              Cap_Str : constant String :=
                                (if D.Has_MSI_Cap and then D.Has_MSIX_Cap then
                                    "MSI (" & DM.Decimal (Unsigned_64 (D.MSI_Cap_Vectors)) &
                                    "), MSI-X (" & DM.Decimal (Unsigned_64 (D.MSIX_Cap_Vectors)) & ")"
                                 elsif D.Has_MSIX_Cap then
                                    "MSI-X (" & DM.Decimal (Unsigned_64 (D.MSIX_Cap_Vectors)) & " vectors)"
                                 else
                                    "MSI (" & DM.Decimal (Unsigned_64 (D.MSI_Cap_Vectors)) & " vectors)");
                           begin
                              Form_Pair ("Capabilities", Cap_Str);
                           end;
                        end if;
                        if D.Vector_Count > 0 then
                           Form_Pair
                             ("Active vectors",
                              DM.Decimal (D.First_Vector) &
                              (if D.Vector_Count > 1 then
                                 " (+" & DM.Decimal (D.Vector_Count - 1) & " more)"
                               else ""));
                           Form_Pair ("Delivered", DM.Decimal (D.Delivered));
                        end if;
                        if D.IRQ_Pin in 1 .. 4 then
                           Form_Pair
                             ("Legacy IRQ",
                              DM.PCI_IRQ_Pin_Text (D.IRQ_Pin) &
                              (if D.IRQ_Line /= 16#FF# and then D.IRQ_Line /= 0
                               then ", line " & DM.Decimal (Unsigned_64 (D.IRQ_Line))
                               else ""));
                        end if;
                        if D.Kind = CuBit.Devices.USB_Controller and then V.Model.Diagnostic.Valid then
                           Form_Pair ("HID delivery", DM.Interrupt_Name (V.Model.Diagnostic.Interrupt_Mode));
                           Form_Pair ("HID reports", DM.Decimal (V.Model.Diagnostic.Decoded_Reports));
                           Form_Pair ("Completion errors",
                                      DM.Decimal (Unsigned_64 (V.Model.Diagnostic.Completion_Errors)));
                        end if;
                     B.End_Box (T);
                  B.End_Box (T);
               end;

            elsif U_Idx > 0 then
               declare
                  U      : DM.USB_Device_Record renames V.Model.USB_Devices (U_Idx);
                  Vendor : constant String := DM.USB_Vendor_Name (U.Vendor_ID);
               begin
                  B.Begin_Section (T, "USB Device");
                     B.Begin_Form (T);
                        Form_Pair ("Role", DM.USB_Role_Text (U));
                        Form_Pair
                          ("Vendor",
                           (if Vendor'Length > 0
                            then Vendor & " [" & DM.Hex (Unsigned_64 (U.Vendor_ID), 4) & "]"
                            else "0x" & DM.Hex (Unsigned_64 (U.Vendor_ID), 4)));
                        Form_Pair
                          ("Product ID",
                           DM.Hex (Unsigned_64 (U.Product_ID), 4) &
                           " (rev " & DM.Format_BCD (U.BCD_Device) & ")");
                        Form_Pair ("USB version", "USB " & DM.Format_BCD (U.BCD_USB));
                        Form_Pair ("Speed", DM.USB_Speed_Text (U.Speed));
                        Form_Pair
                          ("Topology",
                           "Port " & DM.Decimal (Unsigned_64 (U.Port)) &
                           ", Slot " & DM.Decimal (Unsigned_64 (U.Slot)) &
                           (if U.Parent_Slot > 0
                            then " (via Hub Slot " & DM.Decimal (Unsigned_64 (U.Parent_Slot)) & ")"
                            else " (Root Hub)"));
                        Form_Pair ("Device class",
                                   DM.USB_Class_Text (U.Dev_Class, U.Dev_Sub_Class, U.Dev_Protocol));
                        Form_Pair ("Interfaces", DM.USB_Interfaces_Text (U.Iface_Mask));
                        Form_Pair ("EP0 max packet",
                                   DM.Decimal (Unsigned_64 (U.Max_Packet)) & " bytes");
                     B.End_Box (T);
                  B.End_Box (T);

                  if (U.Iface_Mask and CuBit.Devices.USB_IF_MOUSE) /= 0
                    and then V.Model.Diagnostic.Valid
                  then
                     B.Begin_Section (T, "HID Pointer Activity");
                        B.Begin_Form (T);
                           Form_Pair ("Decoded reports", DM.Decimal (V.Model.Diagnostic.Decoded_Reports));
                           Form_Pair ("Motion reports", DM.Decimal (V.Model.Diagnostic.Motion_Reports));
                           Form_Pair ("Button events",
                                      DM.Decimal (Unsigned_64 (V.Model.Diagnostic.Button_Transitions)));
                           Form_Pair ("Completion errors",
                                      DM.Decimal (Unsigned_64 (V.Model.Diagnostic.Completion_Errors)));
                        B.End_Box (T);
                     B.End_Box (T);
                  end if;
               end;

            elsif A_Idx > 0 then
               declare
                  A   : DM.ACPI_Device_Record renames V.Model.ACPI_Devices (A_Idx);
                  H   : constant String := DM.Name_Text (A.HID);
                  Pth : constant String := DM.Name_Text (A.Path_Tail);
               begin
                  B.Begin_Section (T, "ACPI Device");
                     B.Begin_Form (T);
                        Form_Pair ("Hardware ID (_HID)", H);
                        if Pth'Length > 0 then
                           Form_Pair ("Namespace path", Pth);
                        end if;
                        Form_Pair ("Driver",
                                   (if A.Driver_PID > 0
                                    then "PID " & DM.Decimal (A.Driver_PID)
                                    else "None"));
                        Form_Pair ("Verification",
                                   (if A.P2SB_Verified then "P2SB community windows"
                                    else "Admitted MMIO spans"));
                        if A.Span_Count > 0 then
                           Form_Pair
                             ("MMIO region 0",
                              "0x" & DM.Hex (A.Span0_Base, 8) &
                              " (" & DM.Format_Size_Bytes (A.Span0_Size) & ")");
                           if A.Span_Count > 1 then
                              Form_Pair ("Total spans", DM.Decimal (Unsigned_64 (A.Span_Count)));
                           end if;
                        else
                           Form_Pair ("MMIO regions", "None");
                        end if;
                     B.End_Box (T);
                  B.End_Box (T);
               end;

            elsif V.Model.Selected_Node = DM.NODE_USB_MOUSE then
               B.Begin_Section (T, "HID Activity");
                  B.Begin_Form (T);
                     Form_Pair ("Decoded reports", DM.Decimal (V.Model.Diagnostic.Decoded_Reports));
                     Form_Pair ("Motion reports", DM.Decimal (V.Model.Diagnostic.Motion_Reports));
                     Form_Pair ("Button events",
                                DM.Decimal (Unsigned_64 (V.Model.Diagnostic.Button_Transitions)));
                     Form_Pair ("Completion errors",
                                DM.Decimal (Unsigned_64 (V.Model.Diagnostic.Completion_Errors)));
                     Form_Pair ("Delivery mode", DM.Interrupt_Name (V.Model.Diagnostic.Interrupt_Mode));
                  B.End_Box (T);
               B.End_Box (T);

            elsif V.Model.Selected_Node = DM.NODE_CPU then
               B.Begin_Section (T, "Processor Summary");
                  B.Begin_Form (T);
                     Form_Pair ("Logical CPUs", DM.Decimal (V.Model.System.Processor_Count));
                     Form_Pair ("Architecture", DM.Arch_Name (V.Model.System.Arch));
                  B.End_Box (T);
               B.End_Box (T);

            elsif V.Model.Selected_Node = DM.NODE_MEMORY then
               B.Begin_Section (T, "Memory Summary");
                  B.Begin_Form (T);
                     Form_Pair ("Total memory", DM.Format_Memory_MiB (V.Model.System.Total_Memory_Bytes));
                     Form_Pair
                       ("Available",
                        (if V.Model.System.Free_Memory_Bytes > 0
                         then DM.Format_Memory_MiB (V.Model.System.Free_Memory_Bytes)
                         else "Unknown"));
                  B.End_Box (T);
               B.End_Box (T);

            elsif V.Model.Selected_Node = DM.NODE_PS2 then
               B.Begin_Section (T, "Legacy Input");
                  B.Begin_Form (T);
                     Form_Pair ("Driver", "ps2.drv");
                     Form_Pair ("Keyboard route", "Desktop session");
                     Form_Pair ("Pointer route", "Desktop session");
                  B.End_Box (T);
               B.End_Box (T);

            elsif V.Model.Selected_Node = DM.NODE_PCI then
               B.Begin_Section (T, "PCI Bus Summary");
                  B.Begin_Form (T);
                     Form_Pair ("PCI functions", DM.Decimal (Unsigned_64 (V.Model.Device_Count)));
                     Form_Pair ("Driver health", DM.Driver_Health_Text (V.Model));
                  B.End_Box (T);
               B.End_Box (T);

            elsif V.Model.Selected_Node = DM.NODE_USB_ROOT then
               B.Begin_Section (T, "USB Bus Summary");
                  B.Begin_Form (T);
                     Form_Pair
                       ("Attached devices",
                        DM.Decimal (Unsigned_64
                          (if V.Model.USB_Count > 0 then V.Model.USB_Count
                           elsif V.Model.Diagnostic.Valid then 1
                           else 0)));
                     Form_Pair ("xHCI controllers",
                                (if DM.XHCI_Index (V.Model) > 0 then "Active" else "None detected"));
                  B.End_Box (T);
               B.End_Box (T);

            elsif V.Model.Selected_Node = DM.NODE_ACPI_ROOT then
               B.Begin_Section (T, "ACPI Namespace Summary");
                  B.Begin_Form (T);
                     Form_Pair ("Admitted devices", DM.Decimal (Unsigned_64 (V.Model.ACPI_Count)));
                  B.End_Box (T);
               B.End_Box (T);

            else
               B.Begin_Section (T, "System Overview");
                  B.Begin_Form (T);
                     Form_Pair ("Architecture", DM.Arch_Name (V.Model.System.Arch));
                     Form_Pair ("Processors", DM.Decimal (V.Model.System.Processor_Count) & " logical CPUs");
                     Form_Pair ("Memory", DM.Format_Memory_MiB (V.Model.System.Total_Memory_Bytes));
                     Form_Pair ("Hardware buses", DM.Bus_Summary_Text (V.Model));
                     Form_Pair ("Driver health", DM.Driver_Health_Text (V.Model));
                  B.End_Box (T);
               B.End_Box (T);
            end if;
         B.End_Box (T);
      B.End_Box (T);
   end Build_Details;

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      pragma Unreferenced (Damage);
      Tree_Content : CuBit.UI.Rect;
      Row_Ordinal  : Natural := 0;
      Ignored_Sync : Boolean;
      Filtering    : constant Boolean := V.Model.Filter_Len > 0;

      procedure Item
        (Key : Natural; Label : String; Depth : Natural;
         Has_Children, Expanded : Boolean;
         Icon : CuBit.UI.Icon_Catalogs.Icon_Ref;
         Last_Sibling : Boolean := False;
         Ancestors : Unsigned_64 := 0)
      is
      begin
         Row_Ordinal := Row_Ordinal + 1;
         CuBit.UI.Trees.Draw_Row
           (T            => V.Tree,
            C            => C,
            St           => UI_St,
            Controls     => Map,
            Row_ID_Base  => CONTROL_TREE_FIRST,
            Row_Ordinal  => Row_Ordinal,
            Item_Key     => Key,
            Label        => Label,
            Selected_Key => V.Model.Selected_Node,
            Depth        => Depth,
            Expanded     => Expanded,
            Has_Children => Has_Children,
            Icon         => Icon,
            Last_Sibling => Last_Sibling,
            Ancestors    => Ancestors,
            Colors       => Colors,
            Tips         => V.Tips'Unchecked_Access,
            Art          => V.Tree_Art'Unchecked_Access);
      end Item;
   begin
      if not V.Initialized then
         Initialize (V);
      end if;
      Ignored_Sync := BR.Pull_Value (Map, CONTROL_SPLITTER, V.Split_Position);
      Ignored_Sync := BR.Pull_Value (Map, CONTROL_DETAIL_SCROLL, V.Model.Detail_Scroll);
      CuBit.UI.Controls.Clear (Map);
      TT.Clear (V.Tips);
      CuBit.UI.Fill_Rect (C, Full, Colors.face);

      if Full.w < 540 or else Full.h < 280 then
         CuBit.UI.Labels.Label
           (C, (16, 16, (if Full.w > 32 then Full.w - 32 else Full.w), M.Default_Label_Height),
            Colors, "Enlarge this window to inspect hardware.");
         return;
      end if;

      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => M.Space_M, Spacing => M.Space_S);
         B.Begin_Toolbar (V.Layout);
            BR.Add_Icon_Button
              (V.Layout, "Refresh", CONTROL_REFRESH,
               Icon_Slot => Toolbar_Slot (Icon_Refresh),
               Icon_Size => 16,
               Shortcut  => K."+" (K.F5));
            B.Add_Text_Input
              (V.Layout,
               Placeholder     => "Filter PCI / USB / ACPI...",
               Id              => CONTROL_FILTER_FIELD,
               Min_Width       => 140,
               Pref_Width      => 220,
               Fill            => True,
               Accessible_Name => "Filter hardware");
            if V.Model.Filter_Len > 0 then
               B.Add_Button (V.Layout, "Clear", CONTROL_FILTER_CLEAR);
            end if;
            B.Add_Label (V.Layout, DM.Summary_Text (V.Model), B.Muted_Text);
            B.Add_Context_Help
              (V.Layout, CONTROL_HELP_INSPECT,
               Title => "Read-Only Hardware Inspection",
               Text  => "Live PCI, USB, and ACPI inventory from devmgr.svc." & ASCII.LF
                        & "Devices holds inspection-only authority and cannot alter "
                        & "device registers, interrupts, or driver bindings.");
         B.End_Box (V.Layout);

         B.Begin_Split
           (V.Layout, CONTROL_SPLITTER,
            Position     => Natural'Min (V.Split_Position, Natural'Max (210, Full.w * 36 / 100)),
            Min_First    => 200,
            Min_Second   => 260,
            Divider_Size => 7);
            B.Begin_Section (V.Layout, "Hardware", Padding => M.Space_S, Height_Growth => B.Fill);
               if V.Model.Inventory_Available then
                  B.Add_Block
                    (V.Layout, LAYOUT_TREE_AREA,
                     B.Expand_Hint (Minimum => 150, Preferred => 260),
                     B.Expand_Hint (Minimum => 120, Preferred => 360),
                     Scrolls => True);
               else
                  B.Begin_Column (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                     B.Add_Icon (V.Layout, Detail_Slot (Icon_Devices), Edge => 32);
                     B.Add_Wrapping_Label
                       (V.Layout,
                        "Hardware inventory unavailable. Press F5 or click Refresh once devmgr.svc is ready.",
                        B.Muted_Text);
                  B.End_Box (V.Layout);
               end if;
            B.End_Box (V.Layout);

            Build_Details (V);
         B.End_Box (V.Layout);

         B.Add_Status_Bar (V.Layout, LAYOUT_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Full);
      BR.Clamp_Scroll (V.Layout, CONTROL_DETAIL_SCROLL, V.Model.Detail_Scroll);

      Sync_Edit_From_Model (V);
      if V.Filter_Focused then
         CuBit.UI.Focus.Set (V.Focus, CONTROL_FILTER_FIELD);
      elsif CuBit.UI.Focus.Is_Focused (V.Focus, CONTROL_FILTER_FIELD) then
         CuBit.UI.Focus.Clear (V.Focus);
      end if;

      declare
         Extras : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tips'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Focus            => V.Focus'Unchecked_Access,
            Text_Inputs      => Lookup_Text_Input'Access,
            Full_Bounds      => Full,
            Activate_Help_ID => V.Activate_Help_ID,
            others => <>);
         Idle_St : CuBit.UI.State.UI_State;
      begin
         Current_View := V'Unchecked_Access;
         if MD.Is_Open (V.Help_Dialog) then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Full, Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Full, Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := CuBit.UI.Controls.NO_CONTROL;
      end;

      if V.Model.Inventory_Available then
         Tree_Content := B.Bounds (V.Layout, LAYOUT_TREE_AREA);
         V.Last_Tree_Bounds := Tree_Content;
         DM.Rebuild_Visible_Keys (V.Model);
         V.Tree.Focused := V.Tree_Focused;
         V.Tree.Scroll := V.Model.Tree_Scroll;
         CuBit.UI.Trees.Begin_Tree
           (T             => V.Tree,
            C             => C,
            St            => UI_St,
            Controls      => Map,
            Bounds        => Tree_Content,
            Colors        => Colors,
            Total_Rows    => V.Model.Visible_Key_Count,
            Scroll_ID     => CONTROL_SCROLLBAR,
            Wheel_Enabled => False);
         V.Model.Tree_Scroll := V.Tree.Scroll;

         Item (DM.NODE_COMPUTER, "This computer", 0, True,
               V.Model.Computer_Expanded or else Filtering,
               Stock.System);
         if V.Model.Computer_Expanded or else Filtering then
            if not Filtering then
               Item (DM.NODE_PLATFORM, "Platform", 1, True, V.Model.Platform_Expanded,
                     Stock.Motherboard, Ancestors => 1);
               if V.Model.Platform_Expanded then
                  Item (DM.NODE_CPU, "Processors", 2, False, False,
                        Stock.Cpu, Ancestors => 3);
                  Item (DM.NODE_MEMORY, "Physical memory", 2, False, False,
                        Stock.Memory_Dimm, True, Ancestors => 1);
               end if;
            end if;

            declare
               PCI_Hits : Natural := 0;
               PCI_Seen : Natural := 0;
            begin
               for Index in 1 .. V.Model.Device_Count loop
                  if DM.Matches_PCI (V.Model, Index) then
                     PCI_Hits := PCI_Hits + 1;
                  end if;
               end loop;
               if not Filtering or else PCI_Hits > 0 then
                  Item (DM.NODE_PCI,
                        "PCI Bus (" & DM.Decimal (Unsigned_64 (PCI_Hits)) & ")",
                        1, PCI_Hits > 0, V.Model.PCI_Expanded or else Filtering,
                        Stock.Motherboard, Ancestors => 1);
                  if V.Model.PCI_Expanded or else Filtering then
                     for Index in 1 .. V.Model.Device_Count loop
                        if DM.Matches_PCI (V.Model, Index) then
                           PCI_Seen := PCI_Seen + 1;
                           Item (DM.NODE_PCI_FIRST + Index - 1,
                                 DM.Device_Tree_Label (V.Model.Devices (Index)),
                                 2, False, False,
                                 Tree_Icon_For (V.Model.Devices (Index).Kind),
                                 Last_Sibling => PCI_Seen = PCI_Hits,
                                 Ancestors => 1);
                        end if;
                     end loop;
                  end if;
               end if;
            end;

            declare
               USB_Hits : Natural := 0;
               USB_Seen : Natural := 0;
               Has_FB   : constant Boolean :=
                 V.Model.USB_Count = 0 and then V.Model.Diagnostic.Valid;
            begin
               for Index in 1 .. V.Model.USB_Count loop
                  if DM.Matches_USB (V.Model, Index) then
                     USB_Hits := USB_Hits + 1;
                  end if;
               end loop;
               if (not Filtering and then (V.Model.USB_Count > 0 or else Has_FB))
                 or else USB_Hits > 0
               then
                  declare
                     Disp_Cnt : constant Natural :=
                       (if V.Model.USB_Count > 0 then USB_Hits else 1);
                  begin
                     Item (DM.NODE_USB_ROOT,
                           "USB Bus (" & DM.Decimal (Unsigned_64 (Disp_Cnt)) & ")",
                           1, True, V.Model.USB_Expanded or else Filtering,
                           Stock.Usb_Port, Ancestors => 1);
                     if V.Model.USB_Expanded or else Filtering then
                        if V.Model.USB_Count > 0 then
                           for Index in 1 .. V.Model.USB_Count loop
                              if DM.Matches_USB (V.Model, Index) then
                                 USB_Seen := USB_Seen + 1;
                                 Item (DM.NODE_USB_FIRST + Index - 1,
                                       DM.USB_Tree_Label (V.Model.USB_Devices (Index)),
                                       2, False, False,
                                       USB_Tree_Icon_For (V.Model.USB_Devices (Index)),
                                       Last_Sibling => USB_Seen = USB_Hits,
                                       Ancestors => 1);
                              end if;
                           end loop;
                        elsif Has_FB then
                           Item (DM.NODE_USB_MOUSE, "USB boot mouse", 2, False, False,
                                 Stock.Mouse, True, Ancestors => 1);
                        end if;
                     end if;
                  end;
               end if;
            end;

            declare
               ACPI_Hits : Natural := 0;
               ACPI_Seen : Natural := 0;
            begin
               for Index in 1 .. V.Model.ACPI_Count loop
                  if DM.Matches_ACPI (V.Model, Index) then
                     ACPI_Hits := ACPI_Hits + 1;
                  end if;
               end loop;
               if (not Filtering and then V.Model.ACPI_Count > 0) or else ACPI_Hits > 0 then
                  Item (DM.NODE_ACPI_ROOT,
                        "ACPI Devices (" & DM.Decimal (Unsigned_64 (ACPI_Hits)) & ")",
                        1, True, V.Model.ACPI_Expanded or else Filtering,
                        Stock.Motherboard, Ancestors => 1);
                  if V.Model.ACPI_Expanded or else Filtering then
                     for Index in 1 .. V.Model.ACPI_Count loop
                        if DM.Matches_ACPI (V.Model, Index) then
                           ACPI_Seen := ACPI_Seen + 1;
                           Item (DM.NODE_ACPI_FIRST + Index - 1,
                                 DM.ACPI_Tree_Label (V.Model.ACPI_Devices (Index)),
                                 2, False, False,
                                 Stock.Devices,
                                 Last_Sibling => ACPI_Seen = ACPI_Hits,
                                 Ancestors => 1);
                        end if;
                     end loop;
                  end if;
               end if;
            end;

            if not Filtering then
               Item (DM.NODE_INPUT, "Legacy Input", 1, True, V.Model.Input_Expanded,
                     Stock.Mouse, True);
               if V.Model.Input_Expanded then
                  Item (DM.NODE_PS2, "PS/2 controller", 2, False, False,
                        Stock.Mouse, True);
               end if;
            end if;
         end if;
      else
         V.Last_Tree_Bounds := (others => 0);
      end if;

      declare
         Hints : SL.Line;
         Lead  : constant String :=
           (if V.Notice_Len > 0 then V.Notice (1 .. V.Notice_Len) else "");
         Trail : constant String :=
           (if V.Model.Inventory_Overflow then "Inventory truncated" else "devices.app");
      begin
         SL.Clear (Hints);
         SL.Add_Hint (Hints, K."+" (K.Ctrl, K.C), "Copy details");
         SL.Add_Hint (Hints, K."+" (K.F5), "Refresh");
         SL.Add_Hint (Hints, K."+" (K.Ctrl, K.Q), "Close");
         SL.Draw (C, B.Bounds (V.Layout, LAYOUT_STATUS_BAR), Colors, Lead, Hints, Trail);
      end;

      if MD.Is_Open (V.Help_Dialog) then
         MD.Draw (C, V.Help_Dialog, Full, Colors, UI_St.pointer.x, UI_St.pointer.y);
      else
         TT.Draw (C, V.Tip, V.Tips, Full, Colors);
      end if;
   end Render;

   procedure Handle_Text
     (V       : in out View_State;
      Ch      : Character;
      Handled : out Boolean)
   is
   begin
      Handled := False;
      if not V.Filter_Focused or else MD.Is_Open (V.Help_Dialog) then
         return;
      end if;
      if Character'Pos (Ch) in 32 .. 126 then
         Sync_Edit_From_Model (V);
         if Ed.Length (V.Filter_Edit) < DM.MAX_FILTER_LEN
           or else Ed.Selection_Last (V.Filter_Edit) > Ed.Selection_First (V.Filter_Edit)
         then
            declare
               Changed : Boolean;
            begin
               Ed.Insert (V.Filter_Edit, [1 => Ch], Changed);
               if Changed then
                  Sync_Model_From_Edit (V);
                  V.Model.Tree_Scroll := 0;
                  DM.Rebuild_Visible_Keys (V.Model);
                  Handled := True;
               end if;
            end;
         end if;
      end if;
   end Handle_Text;

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Moved    : Boolean := False;
      Vis_Rows : Natural := 1;
   begin
      Handled := False;
      Action  := Action_None;

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Key (V.Help_Dialog, (Pressed => Key, Modifiers => Mods), Ans);
            pragma Unreferenced (Ans);
            Handled := True;
            return;
         end;
      end if;

      if Mods (K.Ctrl) and then Key = K.Q then
         Handled := True;
         Action  := Action_Close;
         return;
      end if;

      if V.Filter_Focused then
         Sync_Edit_From_Model (V);
         if Mods (K.Ctrl) and then Key = K.A then
            Ed.Select_All (V.Filter_Edit);
            Handled := True;
            return;
         elsif Key = K.Backspace then
            declare
               Changed : Boolean;
            begin
               Ed.Backspace (V.Filter_Edit, Changed);
               if Changed then
                  Sync_Model_From_Edit (V);
                  V.Model.Tree_Scroll := 0;
                  DM.Rebuild_Visible_Keys (V.Model);
               end if;
            end;
            Handled := True;
            return;
         elsif Key = K.Delete then
            declare
               Changed : Boolean;
            begin
               Ed.Delete_Forward (V.Filter_Edit, Changed);
               if Changed then
                  Sync_Model_From_Edit (V);
                  V.Model.Tree_Scroll := 0;
                  DM.Rebuild_Visible_Keys (V.Model);
               end if;
            end;
            Handled := True;
            return;
         elsif Key = K.Left then
            Ed.Move (V.Filter_Edit, Ed.Move_Left, Extend_Selection => Mods (K.Shift));
            Handled := True;
            return;
         elsif Key = K.Right then
            Ed.Move (V.Filter_Edit, Ed.Move_Right, Extend_Selection => Mods (K.Shift));
            Handled := True;
            return;
         elsif Key = K.Home then
            Ed.Move (V.Filter_Edit, Ed.Move_Start, Extend_Selection => Mods (K.Shift));
            Handled := True;
            return;
         elsif Key = K.End_Key then
            Ed.Move (V.Filter_Edit, Ed.Move_End, Extend_Selection => Mods (K.Shift));
            Handled := True;
            return;
         elsif Key = K.Escape then
            if V.Model.Filter_Len > 0 then
               Ed.Wipe (V.Filter_Edit);
               V.Model.Filter_Len := 0;
               V.Model.Tree_Scroll := 0;
               DM.Rebuild_Visible_Keys (V.Model);
            end if;
            V.Filter_Focused := False;
            V.Tree_Focused := True;
            Handled := True;
            return;
         elsif Key = K.Enter or else Key = K.Tab then
            V.Filter_Focused := False;
            V.Tree_Focused := True;
            Handled := True;
            return;
         end if;
      end if;

      case Key is
         when K.Escape =>
            Handled := True;
            Action  := Action_Close;
         when K.F5 =>
            Handled := True;
            Clear_Notice (V);
            Action  := Action_Refresh;
         when K.Up =>
            if V.Tree_Focused then
               DM.Move_Selection (V.Model, Downward => False);
               Moved := True;
               Handled := True;
            end if;
         when K.Down =>
            if V.Tree_Focused then
               DM.Move_Selection (V.Model, Downward => True);
               Moved := True;
               Handled := True;
            end if;
         when K.Right =>
            if V.Tree_Focused then
               DM.Expand_Selected (V.Model);
               Moved := True;
               Handled := True;
            end if;
         when K.Left =>
            if V.Tree_Focused then
               DM.Collapse_Or_Select_Parent (V.Model);
               Moved := True;
               Handled := True;
            end if;
         when K.Home =>
            if V.Tree_Focused then
               DM.Rebuild_Visible_Keys (V.Model);
               if V.Model.Visible_Key_Count > 0 then
                  V.Model.Selected_Node := V.Model.Visible_Keys (1);
               end if;
               Moved := True;
               Handled := True;
            end if;
         when K.End_Key =>
            if V.Tree_Focused then
               DM.Rebuild_Visible_Keys (V.Model);
               if V.Model.Visible_Key_Count > 0 then
                  V.Model.Selected_Node := V.Model.Visible_Keys (V.Model.Visible_Key_Count);
               end if;
               Moved := True;
               Handled := True;
            end if;
         when others =>
            null;
      end case;

      if Moved then
         Clear_Notice (V);
         V.Model.Detail_Scroll := 0;
         DM.Rebuild_Visible_Keys (V.Model);
         if V.Last_Tree_Bounds.h > 8 then
            Vis_Rows := Natural'Max
              (1, (V.Last_Tree_Bounds.h - 8) / CuBit.UI.Trees.TREE_ROW_HEIGHT);
         end if;
         DM.Ensure_Selected_Visible (V.Model, Vis_Rows);
      end if;
   end Handle_Key;

   procedure Handle_Pointer_Down
     (V       : in out View_State;
      X, Y    : Natural;
      Changed : out Boolean)
   is
      In_Tree   : constant Boolean := CuBit.UI.Point_In_Rect (X, Y, V.Last_Tree_Bounds);
      Filt_R    : constant CuBit.UI.Rect := B.Bounds (V.Layout, CONTROL_FILTER_FIELD);
      In_Filter : constant Boolean := CuBit.UI.Point_In_Rect (X, Y, Filt_R);
   begin
      Changed := False;
      if MD.Is_Open (V.Help_Dialog) then
         return;
      end if;
      if In_Filter then
         Sync_Edit_From_Model (V);
         declare
            Txt : constant String := Ed.Content (V.Filter_Edit);
            Rel : constant Natural := CuBit.UI.Saturating_Sub (X, Filt_R.x + 8);
            Off : constant Natural := CuBit.UI.UI_Text_Position_At (Txt, Rel);
            Pos : constant Ed.Text_Position :=
              Ed.Text_Position (Natural'Min (Txt'Length + 1, Off + 1));
         begin
            Ed.Place_Cursor (V.Filter_Edit, Pos, Extend_Selection => False);
         end;
         Changed := True;
      end if;
      if V.Filter_Focused /= In_Filter then
         V.Filter_Focused := In_Filter;
         Changed := True;
      end if;
      if V.Tree_Focused /= In_Tree then
         V.Tree_Focused := In_Tree;
         Changed := True;
      end if;
   end Handle_Pointer_Down;

   procedure Handle_Pointer_Up
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      X, Y    : Natural;
      Changed : out Boolean;
      Action  : out Host_Action;
      Now_Ms  : Unsigned_64 := 0)
   is
      Hit : constant CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.Hit (Map, X, Y);

      function Node_Depth (Node : Natural) return Natural is
        (if Node = DM.NODE_COMPUTER then 0
         elsif Node in DM.NODE_PLATFORM | DM.NODE_PCI | DM.NODE_USB_ROOT
                       | DM.NODE_ACPI_ROOT | DM.NODE_INPUT
         then 1
         else 2);

      function Node_Has_Children (Node : Natural) return Boolean is
        (Node in DM.NODE_COMPUTER | DM.NODE_PLATFORM | DM.NODE_PCI
                 | DM.NODE_USB_ROOT | DM.NODE_ACPI_ROOT | DM.NODE_INPUT);
   begin
      Changed := False;
      Action  := Action_None;

      if MD.Is_Open (V.Help_Dialog) then
         Changed := True;
         return;
      end if;

      if Hit = CONTROL_REFRESH and then CuBit.UI.Controls.Take_Activated (Map, Hit) then
         Clear_Notice (V);
         Action  := Action_Refresh;
         Changed := True;
      elsif Hit = CONTROL_COPY_DETAILS and then CuBit.UI.Controls.Take_Activated (Map, Hit) then
         Action  := Action_Copy_Details;
         Changed := True;
      elsif Hit = CONTROL_FILTER_CLEAR and then CuBit.UI.Controls.Take_Activated (Map, Hit) then
         Ed.Wipe (V.Filter_Edit);
         V.Model.Filter_Len := 0;
         V.Model.Tree_Scroll := 0;
         V.Tree.Scroll := 0;
         DM.Rebuild_Visible_Keys (V.Model);
         Changed := True;
      elsif (Hit = CONTROL_HELP_INSPECT or else Hit = CONTROL_HELP_IRQ)
        and then CuBit.UI.Controls.Take_Activated (Map, Hit)
      then
         V.Activate_Help_ID := Hit;
         Changed := True;
      else
         declare
            Found   : Boolean := False;
            Ordinal : Natural := 0;
            Click   : CuBit.UI.Trees.Click_Action := CuBit.UI.Trees.Click_None;
            use type CuBit.UI.Trees.Click_Action;
         begin
            CuBit.UI.Trees.Hit_Ordinal (V.Tree, Map, CONTROL_TREE_FIRST, X, Y, Found, Ordinal);
            if Found then
               DM.Rebuild_Visible_Keys (V.Model);
               if Ordinal <= V.Model.Visible_Key_Count then
                  declare
                     Node : constant Natural := V.Model.Visible_Keys (Ordinal);
                  begin
                     if V.Model.Selected_Node /= Node then
                        V.Model.Detail_Scroll := 0;
                        Clear_Notice (V);
                     end if;
                     V.Model.Selected_Node := Node;
                     CuBit.UI.Trees.Classify_Click
                       (V.Tree, Node, Node_Depth (Node), Node_Has_Children (Node), X, Now_Ms, Click);
                     if Click = CuBit.UI.Trees.Click_Toggled then
                        DM.Toggle_Selected (V.Model);
                        DM.Rebuild_Visible_Keys (V.Model);
                     end if;
                     Changed := True;
                  end;
               end if;
            end if;
         end;
      end if;
   end Handle_Pointer_Up;

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Changed : out Boolean)
   is
   begin
      Changed := False;
      if MD.Is_Open (V.Help_Dialog) then
         return;
      end if;
      V.Tree.Scroll := V.Model.Tree_Scroll;
      CuBit.UI.Trees.Handle_Wheel (V.Tree, X, Y, Delta_Y, Changed);
      V.Model.Tree_Scroll := V.Tree.Scroll;
   end Handle_Wheel;

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
     (TT.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect)
   is
   begin
      TT.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Pointer_Moved
     (V      : in out View_State;
      Map    : CuBit.UI.Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect)
   is
   begin
      TT.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Damage);
   end Pointer_Moved;

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect) is
   begin
      TT.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;
end Devices_View;
