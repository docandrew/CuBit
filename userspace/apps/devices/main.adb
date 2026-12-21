------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Unified, authority-scoped hardware inventory and diagnostics
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Console_Route;
with CuBit.Desktop_Protocol;
with CuBit.Keys;
with CuBit.Logging;
with Interfaces; use Interfaces;
with CuBit.Handles;
with Startup;

with CuBit.Devices;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Process_Calls;
with CuBit.System_Facts;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Boxes;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Input;
with CuBit.UI.Clipboard;
with Clipboard_Chords;
with Clipboard_Text;
with CuBit.UI.Controls;
with CuBit.UI.Labels;
with CuBit.UI.State;
with CuBit.UI.Status_Lines;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Stock_Icons;
with CuBit.UI.Trees;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

procedure main is
   package Stock renames CuBit.UI.Stock_Icons;
   Tree_Art : aliased CuBit.UI.Icon_Catalogs.Context (12);
   use ASCII;
   use type CuBit.Devices.Device_Kind;
   use type CuBit.Devices.Driver_State;

   INITIAL_WIDTH  : constant Positive := 900;
   INITIAL_HEIGHT : constant Positive := 580;
   --  devmgr's read-only inspection endpoint (manifest "device-manager").
   Device_Inspection : constant CuBit.Handles.Endpoint := Startup.Device_Manager;

   package M renames CuBit.UI_Metrics;
   package B renames CuBit.UI.Boxes;
   package BR renames CuBit.UI.Boxes.Render;
   package SL renames CuBit.UI.Status_Lines;

   CONTROL_REFRESH       : constant CuBit.UI.Controls.Control_ID := 1;
   CONTROL_SPLITTER      : constant CuBit.UI.Controls.Control_ID := 2;
   CONTROL_SCROLLBAR     : constant CuBit.UI.Controls.Control_ID := 3;
   CONTROL_COPY_DETAILS  : constant CuBit.UI.Controls.Control_ID := 4;
   CONTROL_DETAIL_SCROLL : constant CuBit.UI.Controls.Control_ID := 5;
   LAYOUT_TREE_AREA      : constant CuBit.UI.Boxes.Widget_Id := 6;
   LAYOUT_STATUS_BAR     : constant CuBit.UI.Boxes.Widget_Id := 7;
   CONTROL_TREE_FIRST    : constant CuBit.UI.Controls.Control_ID := 10;

   Layout : B.Tree (Capacity => 96, Text_Capacity => 2_048);

   NODE_COMPUTER : constant Natural := 1;
   NODE_PLATFORM : constant Natural := 2;
   NODE_CPU      : constant Natural := 3;
   NODE_MEMORY   : constant Natural := 4;
   NODE_PCI      : constant Natural := 5;
   NODE_INPUT    : constant Natural := 6;
   NODE_PS2      : constant Natural := 7;
   NODE_PCI_FIRST : constant Natural := 100;
   NODE_USB_MOUSE : constant Natural := 300;

   MAX_LOCAL_DEVICES : constant Positive := CuBit.Devices.MAX_PCI_DEVICES;
   type Device_Record is record
      valid     : Boolean := False;
      bus       : Unsigned_8 := 0;
      slot      : Unsigned_8 := 0;
      functionN : Unsigned_8 := 0;
      kind      : CuBit.Devices.Device_Kind := CuBit.Devices.Other_Device;
      state     : CuBit.Devices.Driver_State := CuBit.Devices.Unclaimed;
      vendorID  : Unsigned_16 := 0;
      deviceID  : Unsigned_16 := 0;
      classCode : Unsigned_16 := 0;
      progIf    : Unsigned_8 := 0;
      driverPID : Unsigned_64 := 0;
      --  Message interrupts (CuBit.Devices.OP_INTERRUPT_VECTORS).
      interrupts : CuBit.Devices.Interrupt_Mode := CuBit.Devices.Interrupt_Polling;
      firstVector : Unsigned_64 := 0;
      vectorCount : Unsigned_64 := 0;
      delivered   : Unsigned_64 := 0;
   end record;
   type Device_Array is array (Positive range 1 .. MAX_LOCAL_DEVICES) of
     Device_Record;

   type Diagnostic_Record is record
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

   type Key_Array is array (Positive range 1 .. MAX_LOCAL_DEVICES + 8) of
     Natural;

   win : CuBit.UI.App.Window;
   ui : CuBit.UI.State.UI_State;
   controls : CuBit.UI.Controls.Control_Map;
   devices : Device_Array;
   deviceCount : Natural range 0 .. MAX_LOCAL_DEVICES := 0;
   inventoryOverflow : Boolean := False;
   inventoryAvailable : Boolean := False;
   diagnostic : Diagnostic_Record;
   selectedNode : Natural := NODE_COMPUTER;
   treeFocused : Boolean := True;
   --  The details pane as text ("key: value" lines), kept as it is drawn,
   --  for Ctrl+C (docs/clipboard.md).
   DETAILS_TEXT_CAPACITY : constant := 2_048;
   detailsText : Clipboard_Text.Builder (DETAILS_TEXT_CAPACITY);
   treeScroll : Natural := 0;
   detailScroll : Natural := 0;
   copyNoticeLen : Natural range 0 .. 40 := 0;
   copyNotice : String (1 .. 40) := [others => ' '];
   splitPosition : Natural := 340;
   computerExpanded : Boolean := True;
   platformExpanded : Boolean := True;
   pciExpanded : Boolean := True;
   inputExpanded : Boolean := True;
   xhciExpanded : Boolean := True;
   visibleKeys : Key_Array := [others => 0];
   visibleKeyCount : Natural range 0 .. Key_Array'Length := 0;
   lastTreeBounds : CuBit.UI.Rect := (others => 0);

   function Hex_Digit (value : Unsigned_64) return Character is
      symbols : constant String := "0123456789ABCDEF";
   begin
      return symbols (Natural (value and 16#F#) + 1);
   end Hex_Digit;

   function Hex (value : Unsigned_64; width : Positive) return String is
      result : String (1 .. width);
   begin
      for i in result'Range loop
         result (i) := Hex_Digit
           (Shift_Right (value, (result'Last - i) * 4));
      end loop;
      return result;
   end Hex;

   function Decimal (value : Unsigned_64) return String is
      raw : constant String := Unsigned_64'Image (value);
   begin
      return raw (raw'First + 1 .. raw'Last);
   end Decimal;

   function Kind_Name (kind : CuBit.Devices.Device_Kind) return String is
   begin
      case kind is
         when CuBit.Devices.Storage_Controller => return "Storage controller";
         when CuBit.Devices.Network_Controller => return "Network controller";
         when CuBit.Devices.Display_Controller => return "Display controller";
         when CuBit.Devices.Audio_Controller   => return "Audio controller";
         when CuBit.Devices.USB_Controller     => return "USB controller";
         when CuBit.Devices.Other_Device       => return "PCI device";
      end case;
   end Kind_Name;

   function Kind_Icon
      (kind : CuBit.Devices.Device_Kind)
       return CuBit.UI.Icon_Catalogs.Icon_Ref
   is
   begin
      case kind is
         when CuBit.Devices.Storage_Controller =>
            return Stock.Ssd;
         when CuBit.Devices.Network_Controller =>
            return Stock.Ethernet;
         when CuBit.Devices.Display_Controller =>
            return Stock.Gpu_Card;
         when CuBit.Devices.Audio_Controller =>
            return Stock.Volume_High;
         when CuBit.Devices.USB_Controller =>
            return Stock.Usb_Port;
         when CuBit.Devices.Other_Device =>
            return Stock.Devices;
      end case;
   end Kind_Icon;

   function State_Name (state : CuBit.Devices.Driver_State) return String is
   begin
      case state is
         when CuBit.Devices.Unclaimed       => return "Unclaimed";
         when CuBit.Devices.Driver_Starting => return "Starting";
         when CuBit.Devices.Driver_Active   => return "Active";
         when CuBit.Devices.Driver_Failed   => return "Failed";
      end case;
   end State_Name;

   function Interrupt_Name
      (mode : CuBit.Devices.Interrupt_Mode) return String
   is
   begin
      case mode is
         when CuBit.Devices.Interrupt_Polling => return "Polling";
         when CuBit.Devices.Interrupt_MSI     => return "MSI";
         when CuBit.Devices.Interrupt_MSIX    => return "MSI-X";
      end case;
   end Interrupt_Name;

   function Device_Label (item : Device_Record) return String is
   begin
      return Kind_Name (item.kind) & "  " &
        Hex (Unsigned_64 (item.vendorID), 4) & ":" &
        Hex (Unsigned_64 (item.deviceID), 4);
   end Device_Label;

   procedure Load_Inventory is
      msg : Message;
      tag : MessageTag;
      count : Natural;
      locationWord : Unsigned_64;
      identityWord : Unsigned_64;
      kindRep : Unsigned_64;
      stateRep : Unsigned_64;
      modeRep : Unsigned_64;
   begin
      deviceCount := 0;
      inventoryAvailable := False;
      devices := [others => (others => <>)];

      msg := NULL_MESSAGE;
      msg.tag := (label => CuBit.Devices.OP_INVENTORY_COUNT,
                  length => 0, protocol => 0, ipc => <>, reserved => 0);
      tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
      if tag.label /= CuBit.Devices.REPLY_OK then
         return;
      end if;
      inventoryAvailable := True;
      debugPrint ("devices: inventory snapshot ready" & LF);
      inventoryOverflow := msg.words (1) /= 0;
      if msg.words (0) > Unsigned_64 (MAX_LOCAL_DEVICES) then
         count := MAX_LOCAL_DEVICES;
      else
         count := Natural (msg.words (0));
      end if;

      for index in 1 .. count loop
         msg := NULL_MESSAGE;
         msg.tag := (label => CuBit.Devices.OP_INVENTORY_ITEM,
                     length => 1, protocol => 0, ipc => <>, reserved => 0);
         msg.words (0) := Unsigned_64 (index);
         tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
         if tag.label = CuBit.Devices.REPLY_OK then
            locationWord := msg.words (0);
            identityWord := msg.words (1);
            kindRep := Shift_Right (locationWord, 24) and 16#FF#;
            stateRep := Shift_Right (locationWord, 32) and 16#FF#;
            if kindRep <= Unsigned_64
                 (CuBit.Devices.Device_Kind'Enum_Rep
                    (CuBit.Devices.Device_Kind'Last)) and then
               stateRep <= Unsigned_64
                 (CuBit.Devices.Driver_State'Enum_Rep
                    (CuBit.Devices.Driver_State'Last))
            then
               deviceCount := deviceCount + 1;
               devices (deviceCount) :=
                 (valid => True,
                  bus => Unsigned_8 (locationWord and 16#FF#),
                  slot => Unsigned_8 (Shift_Right (locationWord, 8) and 16#FF#),
                  functionN => Unsigned_8
                    (Shift_Right (locationWord, 16) and 16#FF#),
                  kind => CuBit.Devices.Device_Kind'Enum_Val
                    (Natural (kindRep)),
                  state => CuBit.Devices.Driver_State'Enum_Val
                    (Natural (stateRep)),
                  vendorID => Unsigned_16 (identityWord and 16#FFFF#),
                  deviceID => Unsigned_16
                    (Shift_Right (identityWord, 16) and 16#FFFF#),
                  classCode => Unsigned_16
                    (Shift_Right (identityWord, 32) and 16#FFFF#),
                  progIf => Unsigned_8
                    (Shift_Right (identityWord, 48) and 16#FF#),
                  driverPID => msg.words (2),
                  others => <>);
               --  Its vectors and how many interrupts they delivered.
               msg := NULL_MESSAGE;
               msg.tag := (label => CuBit.Devices.OP_INTERRUPT_VECTORS,
                           length => 1, protocol => 0, ipc => <>, reserved => 0);
               msg.words (0) := Unsigned_64 (index);
               tag := capCall (Device_Inspection, msg,
                               CuBit.Messages.Wait_Forever);
               if tag.label = CuBit.Devices.REPLY_OK and then
                 msg.words (0) <= Unsigned_64
                   (CuBit.Devices.Interrupt_Mode'Enum_Rep
                      (CuBit.Devices.Interrupt_Mode'Last))
               then
                  devices (deviceCount).interrupts :=
                    CuBit.Devices.Interrupt_Mode'Enum_Val (Natural (msg.words (0)));
                  devices (deviceCount).firstVector := msg.words (1);
                  devices (deviceCount).vectorCount := msg.words (2);
                  devices (deviceCount).delivered := msg.words (3);
                  if devices (deviceCount).vectorCount > 0 then
                     debugPrint ("devices: irq " & Device_Label (devices (deviceCount)) &
                       " " & Interrupt_Name (devices (deviceCount).interrupts) &
                       " vector=" & Decimal (msg.words (1)) &
                       " count=" & Decimal (msg.words (2)) &
                       " interrupts=" & Decimal (msg.words (3)) & LF);
                  end if;
               end if;
            end if;
         end if;
      end loop;

      msg := NULL_MESSAGE;
      msg.tag := (label => CuBit.Devices.OP_XHCI_DIAGNOSTICS,
                  length => 0, protocol => 0, ipc => <>, reserved => 0);
      tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
      if tag.label = CuBit.Devices.REPLY_OK then
         modeRep := Shift_Right (msg.words (3), 48) and 16#FF#;
         diagnostic :=
           (valid => (Shift_Right (msg.words (3), 56) and 1) /= 0,
            decodedReports => msg.words (0),
            motionReports => msg.words (1),
            buttonTransitions => Unsigned_32
              (msg.words (2) and 16#FFFF_FFFF#),
            completionErrors => Unsigned_32
              (Shift_Right (msg.words (2), 32)),
            lastReport => Unsigned_32 (msg.words (3) and 16#FFFF_FFFF#),
            lastLength => Unsigned_8
              (Shift_Right (msg.words (3), 32) and 16#FF#),
            lastCompletion => Unsigned_8
              (Shift_Right (msg.words (3), 40) and 16#FF#),
            interruptMode =>
              (if modeRep = 1 then CuBit.Devices.Interrupt_MSI
               elsif modeRep = 2 then CuBit.Devices.Interrupt_MSIX
               else CuBit.Devices.Interrupt_Polling));
      else
         diagnostic := (others => <>);
      end if;
   end Load_Inventory;

   function XHCI_Index return Natural is
   begin
      for index in 1 .. deviceCount loop
         if devices (index).kind = CuBit.Devices.USB_Controller then
            return index;
         end if;
      end loop;
      return 0;
   end XHCI_Index;

   procedure Rebuild_Visible_Keys is
      procedure Add (key : Natural) is
      begin
         visibleKeyCount := visibleKeyCount + 1;
         visibleKeys (visibleKeyCount) := key;
      end Add;
      usbIndex : Natural;
   begin
      visibleKeyCount := 0;
      visibleKeys := [others => 0];
      Add (NODE_COMPUTER);
      if computerExpanded then
         Add (NODE_PLATFORM);
         if platformExpanded then
            Add (NODE_CPU);
            Add (NODE_MEMORY);
         end if;
         Add (NODE_PCI);
         if pciExpanded then
            for index in 1 .. deviceCount loop
               Add (NODE_PCI_FIRST + index - 1);
               if devices (index).kind = CuBit.Devices.USB_Controller and then
                  xhciExpanded and then diagnostic.valid
               then
                  Add (NODE_USB_MOUSE);
               end if;
            end loop;
         end if;
         Add (NODE_INPUT);
         if inputExpanded then
            Add (NODE_PS2);
         end if;
      end if;
      usbIndex := XHCI_Index;
      if usbIndex = 0 and then selectedNode = NODE_USB_MOUSE then
         selectedNode := NODE_COMPUTER;
      end if;
   end Rebuild_Visible_Keys;

   procedure Toggle_Selected is
      index : Natural;
   begin
      case selectedNode is
         when NODE_COMPUTER => computerExpanded := not computerExpanded;
         when NODE_PLATFORM => platformExpanded := not platformExpanded;
         when NODE_PCI      => pciExpanded := not pciExpanded;
         when NODE_INPUT    => inputExpanded := not inputExpanded;
         when others =>
            if selectedNode >= NODE_PCI_FIRST and then
               selectedNode < NODE_PCI_FIRST + deviceCount
            then
               index := selectedNode - NODE_PCI_FIRST + 1;
               if devices (index).kind = CuBit.Devices.USB_Controller and then
                  diagnostic.valid
               then
                  xhciExpanded := not xhciExpanded;
               end if;
            end if;
      end case;
      Rebuild_Visible_Keys;
   end Toggle_Selected;

   procedure Expand_Selected is
      index : Natural;
   begin
      case selectedNode is
         when NODE_COMPUTER => computerExpanded := True;
         when NODE_PLATFORM => platformExpanded := True;
         when NODE_PCI      => pciExpanded := True;
         when NODE_INPUT    => inputExpanded := True;
         when others =>
            if selectedNode >= NODE_PCI_FIRST and then
               selectedNode < NODE_PCI_FIRST + deviceCount
            then
               index := selectedNode - NODE_PCI_FIRST + 1;
               if devices (index).kind = CuBit.Devices.USB_Controller and then
                  diagnostic.valid
               then
                  xhciExpanded := True;
               end if;
            end if;
      end case;
      Rebuild_Visible_Keys;
   end Expand_Selected;

   procedure Collapse_Or_Select_Parent is
      index : Natural;
   begin
      case selectedNode is
         when NODE_COMPUTER => computerExpanded := False;
         when NODE_PLATFORM =>
            if platformExpanded then
               platformExpanded := False;
            else
               selectedNode := NODE_COMPUTER;
            end if;
         when NODE_PCI =>
            if pciExpanded then
               pciExpanded := False;
            else
               selectedNode := NODE_COMPUTER;
            end if;
         when NODE_INPUT =>
            if inputExpanded then
               inputExpanded := False;
            else
               selectedNode := NODE_COMPUTER;
            end if;
         when NODE_CPU | NODE_MEMORY => selectedNode := NODE_PLATFORM;
         when NODE_PS2 => selectedNode := NODE_INPUT;
         when NODE_USB_MOUSE =>
            index := XHCI_Index;
            if index > 0 then selectedNode := NODE_PCI_FIRST + index - 1; end if;
         when others =>
            if selectedNode >= NODE_PCI_FIRST and then
               selectedNode < NODE_PCI_FIRST + deviceCount
            then
               index := selectedNode - NODE_PCI_FIRST + 1;
               if devices (index).kind = CuBit.Devices.USB_Controller and then
                  diagnostic.valid and then xhciExpanded
               then
                  xhciExpanded := False;
               else
                  selectedNode := NODE_PCI;
               end if;
            end if;
      end case;
      Rebuild_Visible_Keys;
   end Collapse_Or_Select_Parent;

   procedure Move_Selection (downward : Boolean) is
      position : Natural := 0;
   begin
      Rebuild_Visible_Keys;
      for index in 1 .. visibleKeyCount loop
         if visibleKeys (index) = selectedNode then
            position := index;
            exit;
         end if;
      end loop;
      if position = 0 and then visibleKeyCount > 0 then
         selectedNode := visibleKeys (1);
      elsif downward and then position < visibleKeyCount then
         selectedNode := visibleKeys (position + 1);
      elsif not downward and then position > 1 then
         selectedNode := visibleKeys (position - 1);
      end if;
   end Move_Selection;

   procedure Ensure_Selected_Visible (visibleRows : Natural) is
      position : Natural := 0;
   begin
      for index in 1 .. visibleKeyCount loop
         if visibleKeys (index) = selectedNode then
            position := index;
            exit;
         end if;
      end loop;
      if position > 0 then
         if position <= treeScroll then
            treeScroll := position - 1;
         elsif position > treeScroll + visibleRows then
            treeScroll := position - visibleRows;
         end if;
      end if;
   end Ensure_Selected_Visible;

   procedure Build_Details is
      index : Natural := 0;

      procedure Heading (title : String) is
      begin
         B.Begin_Row (Layout, Spacing => M.Space_M, Width_Growth => B.Fill);
            B.Add_Label (Layout, title, B.Heading_Text, Fill => True);
            BR.Add_Button (Layout, "Copy", CONTROL_COPY_DETAILS,
                           Shortcut => CuBit.Keys."+" (CuBit.Keys.Ctrl, CuBit.Keys.C));
         B.End_Box (Layout);
      end Heading;

      procedure Pair (key, value : String) is
      begin
         if detailsText.Length > 0 then
            Clipboard_Text.Append (detailsText, [1 => ASCII.LF]);
         end if;
         Clipboard_Text.Append (detailsText, key & ": " & value);
         B.Add_Key_Value (Layout, key, value);
      end Pair;
   begin
      Clipboard_Text.Clear (detailsText);
      if selectedNode >= NODE_PCI_FIRST and then
         selectedNode < NODE_PCI_FIRST + deviceCount
      then
         index := selectedNode - NODE_PCI_FIRST + 1;
      end if;

      B.Begin_Section (Layout, "Details", Padding => M.Space_L, Height_Growth => B.Fill);
         if index > 0 then
            Heading (Kind_Name (devices (index).kind));
            B.Add_Badge
              (Layout, State_Name (devices (index).state),
               (if devices (index).state = CuBit.Devices.Driver_Active
                then B.Badge_Good
                elsif devices (index).state = CuBit.Devices.Driver_Failed
                then B.Badge_Danger
                else B.Badge_Neutral));
         elsif selectedNode = NODE_USB_MOUSE then
            Heading ("USB boot mouse");
            B.Add_Badge
              (Layout, (if diagnostic.valid then "Active" else "Waiting"),
               (if diagnostic.valid then B.Badge_Good else B.Badge_Neutral));
         elsif selectedNode = NODE_CPU then
            Heading ("Processors");
         elsif selectedNode = NODE_MEMORY then
            Heading ("Physical memory");
         elsif selectedNode = NODE_PS2 then
            Heading ("Legacy input controller");
         else
            Heading
              ((if selectedNode = NODE_PCI then "PCI bus"
                elsif selectedNode = NODE_PLATFORM then "Platform"
                elsif selectedNode = NODE_INPUT then "Input devices"
                else "This computer"));
         end if;

         B.Begin_Scroll (Layout, CONTROL_DETAIL_SCROLL, Scroll_Y => detailScroll,
                         Padding => 0, Spacing => M.Space_XS);
            if index > 0 then
               Pair ("Location", "PCI " &
                     Hex (Unsigned_64 (devices (index).bus), 2) & ":" &
                     Hex (Unsigned_64 (devices (index).slot), 2) & "." &
                     Hex (Unsigned_64 (devices (index).functionN), 1));
               Pair ("Vendor / device",
                     Hex (Unsigned_64 (devices (index).vendorID), 4) & ":" &
                     Hex (Unsigned_64 (devices (index).deviceID), 4));
               Pair ("Class / interface",
                     Hex (Unsigned_64 (devices (index).classCode), 4) & " / " &
                     Hex (Unsigned_64 (devices (index).progIf), 2));
               Pair ("Driver process", (if devices (index).driverPID = 0 then
                     "None" else "PID " & Decimal (devices (index).driverPID)));
               Pair ("Authority", "Inspection only");
               B.Add_Separator (Layout);
               Pair ("Interrupts",
                     (if devices (index).vectorCount = 0 then
                        Interrupt_Name (devices (index).interrupts)
                      else
                        Interrupt_Name (devices (index).interrupts) & " vector " &
                        Decimal (devices (index).firstVector) &
                        (if devices (index).vectorCount > 1 then
                           " +" & Decimal (devices (index).vectorCount - 1) else "") &
                        ", " & Decimal (devices (index).delivered) & " delivered"));
               if devices (index).kind = CuBit.Devices.USB_Controller then
                  Pair ("Interrupt delivery", Interrupt_Name (diagnostic.interruptMode));
                  Pair ("HID reports", Decimal (diagnostic.decodedReports));
                  Pair ("Completion errors", Decimal
                        (Unsigned_64 (diagnostic.completionErrors)));
               end if;
            elsif selectedNode = NODE_USB_MOUSE then
               Pair ("Decoded reports", Decimal (diagnostic.decodedReports));
               Pair ("Motion reports", Decimal (diagnostic.motionReports));
               Pair ("Button transitions", Decimal
                     (Unsigned_64 (diagnostic.buttonTransitions)));
               Pair ("Completion errors", Decimal
                     (Unsigned_64 (diagnostic.completionErrors)));
               B.Add_Separator (Layout);
               Pair ("Last report", "0x" &
                     Hex (Unsigned_64 (diagnostic.lastReport), 8));
               Pair ("Report length", Decimal (Unsigned_64 (diagnostic.lastLength)));
               Pair ("Completion code", Decimal
                     (Unsigned_64 (diagnostic.lastCompletion)));
               Pair ("Interrupt delivery", Interrupt_Name (diagnostic.interruptMode));
            elsif selectedNode = NODE_CPU then
               Pair ("Logical processors", Decimal (CuBit.System_Facts.Processor_Count));
               Pair ("Architecture",
                     (case CuBit.System_Facts.Architecture is
                        when CuBit.System_Facts.SP.X86_64  => "x86-64",
                        when CuBit.System_Facts.SP.AArch64 => "AArch64",
                        when CuBit.System_Facts.SP.Unknown => "Unknown"));
               Pair ("Authority", "Inspection only");
            elsif selectedNode = NODE_MEMORY then
               declare
                  Free : constant Unsigned_64 := CuBit.System_Facts.Free_Memory_Bytes;
               begin
                  Pair ("Total", Decimal (CuBit.System_Facts.Memory_Bytes / (1024 * 1024)) & " MiB");
                  Pair ("Available",
                        (if Free /= 0 then Decimal (Free / (1024 * 1024)) & " MiB"
                         else "unknown"));
               end;
               Pair ("Authority", "Inspection only");
            elsif selectedNode = NODE_PS2 then
               Pair ("Driver", "ps2.drv");
               Pair ("Keyboard route", "desktop session");
               Pair ("Pointer route", "desktop session");
               Pair ("Authority", "Inspection only");
            else
               Pair ("Inventory source", "devmgr.svc");
               Pair ("PCI functions", Decimal (Unsigned_64 (deviceCount)));
               Pair ("Access", "Read-only snapshot");
               Pair ("Policy", "No ambient hardware authority");
            end if;
         B.End_Box (Layout);
      B.End_Box (Layout);
   end Build_Details;

   procedure Render
      (win : in out CuBit.UI.App.Window; damage : CuBit.UI.Rect)
   is
      colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      c : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (win, damage);
      full : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (win);
      treeContent, frameContent : CuBit.UI.Rect;
      treeViewport, scrollBounds : CuBit.UI.Rect;
      scrollResult, itemResult : CuBit.UI.Widget_Result;
      visibleRows, maxScroll : Natural := 0;
      rowOrdinal : Natural := 0;
      drawnRows : Natural := 0;
      Ignored_Sync : Boolean;

      procedure Item
         (key : Natural; label : String; depth : Natural;
          hasChildren, expanded : Boolean;
          icon : CuBit.UI.Icon_Catalogs.Icon_Ref;
          lastSibling : Boolean := False;
          ancestors : Unsigned_64 := 0)
      is
         row : CuBit.UI.Rect;
      begin
         rowOrdinal := rowOrdinal + 1;
         if rowOrdinal > treeScroll and then drawnRows < visibleRows then
            row := (x => treeViewport.x,
                    y => treeViewport.y + drawnRows * CuBit.UI.Trees.TREE_ROW_HEIGHT,
                    w => treeViewport.w,
                    h => CuBit.UI.Trees.TREE_ROW_HEIGHT);
            CuBit.UI.Trees.Tree_Item
              (c, ui, controls, CONTROL_TREE_FIRST + drawnRows,
               row, row, colors, label, key, selectedNode,
               depth, expanded, hasChildren, icon, treeFocused,
               lastSibling, ancestors, itemResult, retainedInput => True, Art => Tree_Art'Access);
            drawnRows := drawnRows + 1;
         end if;
      end Item;
   begin
      CuBit.UI.State.Begin_Frame (ui);
      Ignored_Sync := BR.Pull_Value (controls, CONTROL_SPLITTER, splitPosition);
      Ignored_Sync := BR.Pull_Value (controls, CONTROL_DETAIL_SCROLL, detailScroll);
      CuBit.UI.Controls.Clear (controls);
      CuBit.UI.Fill_Rect (c, full, colors.face);
      if full.w < 580 or else full.h < 280 then
         CuBit.UI.Labels.Label
           (c, (16, 16, (if full.w > 32 then full.w - 32 else full.w), M.Default_Label_Height),
            colors, "Enlarge this window to inspect hardware.");
         CuBit.UI.State.Finish_Frame (ui);
         return;
      end if;

      B.Clear (Layout);
      B.Begin_App_Shell (Layout, Margin => M.Space_M, Spacing => M.Space_S + 2);
         B.Begin_Toolbar (Layout);
            BR.Add_Button (Layout, "Refresh", CONTROL_REFRESH,
                           Shortcut => CuBit.Keys."+" (CuBit.Keys.F5));
            B.Add_Label (Layout, "Hardware inventory", B.Muted_Text, Fill => True);
            B.Add_Label (Layout, "Inspect only", B.Muted_Text);
         B.End_Box (Layout);

         B.Begin_Split (Layout, CONTROL_SPLITTER, Position => splitPosition,
                        Min_First => 245, Min_Second => 320, Divider_Size => 7);
            B.Begin_Section (Layout, "Hardware", Padding => M.Space_M, Height_Growth => B.Fill);
               B.Add_Block (Layout, LAYOUT_TREE_AREA, B.Expand_Hint, B.Expand_Hint, Scrolls => True);
            B.End_Box (Layout);
            Build_Details;
         B.End_Box (Layout);

         B.Add_Status_Bar (Layout, LAYOUT_STATUS_BAR);
      B.End_Box (Layout);

      B.Arrange (Layout, full);
      BR.Clamp_Scroll (Layout, CONTROL_DETAIL_SCROLL, detailScroll);
      BR.Draw (c, ui, controls, Layout, colors, full, Retained_Input => True);

      treeContent := B.Bounds (Layout, LAYOUT_TREE_AREA);
      CuBit.UI.Trees.View_Frame
        (c, treeContent, colors, treeFocused, frameContent);
      lastTreeBounds := treeContent;

      if frameContent.w > 17 then
         treeViewport :=
           (x => frameContent.x, y => frameContent.y,
            w => frameContent.w - 16, h => frameContent.h);
         scrollBounds :=
           (x => frameContent.x + frameContent.w - 14,
            y => frameContent.y, w => 14, h => frameContent.h);
      else
         treeViewport := frameContent;
         scrollBounds := (others => 0);
      end if;
      visibleRows := treeViewport.h / CuBit.UI.Trees.TREE_ROW_HEIGHT;
      Rebuild_Visible_Keys;
      if visibleKeyCount > visibleRows then
         maxScroll := visibleKeyCount - visibleRows;
      end if;
      treeScroll := Natural'Min (treeScroll, maxScroll);
      if maxScroll > 0 then
         CuBit.UI.Widgets.Vertical_Scrollbar
           (c, ui, controls, CONTROL_SCROLLBAR, scrollBounds, treeContent,
            colors, 0, visibleKeyCount - 1, treeScroll, scrollResult,
            pageSize => Positive'Max (1, visibleRows), retainedInput => True,
            wheelArea => treeContent);
      end if;
      Item (NODE_COMPUTER, "This computer", 0, True, computerExpanded,
            Stock.System);
      if computerExpanded then
         Item (NODE_PLATFORM, "Platform", 1, True, platformExpanded,
               Stock.Motherboard, ancestors => 1);
         if platformExpanded then
            Item (NODE_CPU, "Processors", 2, False, False,
                  Stock.Cpu, ancestors => 3);
            Item (NODE_MEMORY, "Physical memory", 2, False, False,
                  Stock.Memory_Dimm, True, ancestors => 1);
         end if;
         Item (NODE_PCI,
               "PCI bus (" & Decimal (Unsigned_64 (deviceCount)) & ")",
               1, True, pciExpanded, Stock.Motherboard,
               ancestors => 1);
         if pciExpanded then
            for index in 1 .. deviceCount loop
               Item
                 (NODE_PCI_FIRST + index - 1, Device_Label (devices (index)),
                  2,
                  devices (index).kind = CuBit.Devices.USB_Controller and then
                    diagnostic.valid,
                  xhciExpanded, Kind_Icon (devices (index).kind),
                  lastSibling => index = deviceCount,
                  ancestors => 1);
               if devices (index).kind = CuBit.Devices.USB_Controller and then
                  diagnostic.valid and then xhciExpanded
               then
                  Item (NODE_USB_MOUSE, "USB boot mouse", 3, False, False,
                        Stock.Mouse, True,
                        ancestors => (if index = deviceCount then 1 else 3));
               end if;
            end loop;
         end if;
         Item (NODE_INPUT, "Legacy input", 1, True, inputExpanded,
               Stock.Mouse, True);
         if inputExpanded then
            Item (NODE_PS2, "PS/2 controller", 2, False, False,
                  Stock.Mouse, True);
         end if;
      end if;

      declare
         Hints : SL.Line;
         Lead : constant String :=
           (if copyNoticeLen > 0 then copyNotice (1 .. copyNoticeLen)
            elsif inventoryAvailable then "Ready"
            else "Hardware inventory unavailable");
      begin
         SL.Clear (Hints);
         SL.Add_Hint (Hints, CuBit.Keys."+" (CuBit.Keys.Ctrl, CuBit.Keys.C), "Copy details");
         SL.Add_Hint (Hints, CuBit.Keys."+" (CuBit.Keys.F5), "Refresh");
         SL.Draw (c, B.Bounds (Layout, LAYOUT_STATUS_BAR), colors, Lead, Hints,
                  (if inventoryOverflow then "Truncated" else ""));
      end;
      CuBit.UI.State.Finish_Frame (ui);
   end Render;

   procedure Handle_Event
      (win : in out CuBit.UI.App.Window;
       event : CuBit.UI.App.Input_Event;
       dirty : in out CuBit.UI.Rect;
       running : in out Boolean)
   is
      x, y : Natural;
      visibleRows : Natural := 1;
      hit : CuBit.UI.Controls.Control_ID;
      selectionMoved : Boolean := False;
      use type Clipboard_Chords.Command;
   begin
      if event.kind = CuBit.UI.App.INPUT_KEY_DOWN and then
        CuBit.UI.Clipboard.Command_Of (event.payload0, event.payload1) = Clipboard_Chords.Copy_Command
      then
         --  Copy the selected device's details as text.
         declare
            result : CuBit.UI.Clipboard.Outcome;
            Msg : constant String := "Copied details to clipboard";
         begin
            if detailsText.Length > 0 then
               CuBit.UI.Clipboard.Copy_Text
                 (CuBit.UI.App.Surface_ID (win), Clipboard_Text.Image (detailsText),
                  CuBit.UI.Clipboard.Ordinary, result);
               copyNoticeLen := Msg'Length;
               copyNotice (1 .. copyNoticeLen) := Msg;
               dirty := CuBit.UI.App.Full_Rect (win);
               debugPrint ("devices: copy details " & CuBit.UI.Clipboard.Image (result) & ASCII.LF);
            end if;
         end;
      elsif event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            package Keys renames CuBit.Keys;
            pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (event);
         begin
            case pressed is
               when Keys.Escape =>
                  running := False;
               when Keys.F5 =>
                  Load_Inventory;
                  dirty := CuBit.UI.App.Full_Rect (win);
               when Keys.Up =>
                  if treeFocused then
                     Move_Selection (False);
                     selectionMoved := True;
                  end if;
               when Keys.Down =>
                  if treeFocused then
                     Move_Selection (True);
                     selectionMoved := True;
                  end if;
               when Keys.Right =>
                  if treeFocused then
                     Expand_Selected;
                     selectionMoved := True;
                  end if;
               when Keys.Left =>
                  if treeFocused then
                     Collapse_Or_Select_Parent;
                     selectionMoved := True;
                  end if;
               when Keys.Home =>
                  if treeFocused then
                     Rebuild_Visible_Keys;
                     if visibleKeyCount > 0 then selectedNode := visibleKeys (1); end if;
                     selectionMoved := True;
                  end if;
               when Keys.End_Key =>
                  if treeFocused then
                     Rebuild_Visible_Keys;
                     if visibleKeyCount > 0 then
                        selectedNode := visibleKeys (visibleKeyCount);
                     end if;
                     selectionMoved := True;
                  end if;
               when others =>
                  null;
            end case;
         end;
         if selectionMoved then
            Rebuild_Visible_Keys;
            if lastTreeBounds.h > 8 then
               visibleRows := Natural'Max
                 (1, (lastTreeBounds.h - 8) /
                    CuBit.UI.Trees.TREE_ROW_HEIGHT);
            end if;
            Ensure_Selected_Visible (visibleRows);
            dirty := CuBit.UI.App.Full_Rect (win);
         end if;
      elsif event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         running := False;
         return;
      elsif event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         dirty := CuBit.UI.App.Full_Rect (win);
      elsif event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         x := Natural (event.payload0 and 16#FFFF_FFFF#);
         y := Natural (Shift_Right (event.payload0, 32));
         if treeFocused /= CuBit.UI.Point_In_Rect (x, y, lastTreeBounds) then
            treeFocused := CuBit.UI.Point_In_Rect (x, y, lastTreeBounds);
            dirty := CuBit.UI.Union_Rect (dirty, lastTreeBounds);
         end if;
      elsif event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         x := Natural (event.payload0 and 16#FFFF_FFFF#);
         y := Natural (Shift_Right (event.payload0, 32));
         hit := CuBit.UI.Controls.Hit (controls, x, y);
         if hit = CONTROL_REFRESH and then
           CuBit.UI.Controls.Take_Activated (controls, hit)
         then
            copyNoticeLen := 0;
            Load_Inventory;
            dirty := CuBit.UI.App.Full_Rect (win);
         elsif hit = CONTROL_COPY_DETAILS and then
           CuBit.UI.Controls.Take_Activated (controls, hit)
         then
            declare
               Outcome : CuBit.UI.Clipboard.Outcome;
               Msg : constant String := "Copied details to clipboard";
            begin
               if detailsText.Length > 0 then
                  CuBit.UI.Clipboard.Copy_Text
                    (CuBit.UI.App.Surface_ID (win),
                     Clipboard_Text.Image (detailsText),
                     CuBit.UI.Clipboard.Ordinary, Outcome);
                  copyNoticeLen := Msg'Length;
                  copyNotice (1 .. copyNoticeLen) := Msg;
                  dirty := CuBit.UI.App.Full_Rect (win);
               end if;
            end;
         elsif hit >= CONTROL_TREE_FIRST and then
           CuBit.UI.Controls.Take_Activated (controls, hit)
         then
            declare
               ordinal : constant Natural :=
                 treeScroll + (hit - CONTROL_TREE_FIRST) + 1;
            begin
               Rebuild_Visible_Keys;
               if ordinal <= visibleKeyCount then
                  if selectedNode /= visibleKeys (ordinal) then
                     detailScroll := 0;
                     copyNoticeLen := 0;
                  end if;
                  selectedNode := visibleKeys (ordinal);
                  --  Leaf nodes make this a no-op; expandable nodes retain
                  --  the existing one-click selection/disclosure behavior.
                  Toggle_Selected;
                  dirty := CuBit.UI.App.Full_Rect (win);
               end if;
            end;
         end if;
      end if;
   end Handle_Event;

   --  Run never blocks in a call to Desktop (Activity_Wait): its input
   --  wait is submitted, and completes when input arrives.
   procedure Run_UI is new CuBit.UI.App.Run
     (ui => ui, controls => controls,
      Render => Render, Handle_Event => Handle_Event, Activity_Wait => True);

   Announced : Boolean;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("devices: starting read-only hardware inspector" & LF);
   CuBit.Logging.Announce ("devices: started (read-only inspector)", Announced, Startup.Logstore);
   Load_Inventory;
   declare
      ok : Boolean;
      flags : constant Unsigned_64 :=
        CuBit.UI.App.WINDOW_FLAG_DECORATED or
        CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
        CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
        CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
        CuBit.UI.App.WINDOW_FLAG_CLOSEABLE or
        CuBit.Desktop_Protocol.Window_Feature'Enum_Rep (CuBit.Desktop_Protocol.Graceful_Close);
   begin
      declare
         Open_Outcome : CuBit.UI.App.Open_Result;
      begin
         CuBit.UI.App.Open
           (win, INITIAL_WIDTH, INITIAL_HEIGHT, flags, Open_Outcome, title => "Devices",
            protected_frames => True);
         ok := Open_Outcome in CuBit.UI.App.Opened;
      end;
      if not ok then
         CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
      end if;
      debugPrint ("devices: native window ready" & LF);
   end;
   Run_UI (win);
   CuBit.UI.App.Close (win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end main;
