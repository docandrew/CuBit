pragma Ada_2022;
with Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Devices;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Devices_Model;
with Devices_View;

procedure Devices_App_Tests is
   package DM renames Devices_Model;
   package DV renames Devices_View;
   package K  renames CuBit.Keys;
   use type DV.Host_Action;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Name : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   View : aliased DV.View_State;

   procedure Populate_Sample (V : in out DV.View_State) is
   begin
      V.Model.Inventory_Available := True;
      V.Model.System :=
        (Processor_Count    => 12,
         Arch               => DM.Arch_X86_64,
         Total_Memory_Bytes => 16 * 1024 * 1024 * 1024,
         Free_Memory_Bytes  => 12 * 1024 * 1024 * 1024);

      V.Model.Device_Count := 6;
      V.Model.Devices (1) :=
        (Valid => True, Bus => 0, Slot => 2, Function_Num => 0,
         Kind => CuBit.Devices.Display_Controller,
         State => CuBit.Devices.Driver_Active,
         Vendor_ID => 16#1002#, Device_ID => 16#15E7#,
         Class_Code => 16#0300#, Prog_IF => 0, Revision_ID => 16#C2#,
         Sub_Vendor_ID => 16#17AA#, Sub_Device_ID => 16#380B#,
         Command_Reg => 16#0007#, IRQ_Line => 11, IRQ_Pin => 1,
         Has_MSI_Cap => True, Has_MSIX_Cap => True,
         MSI_Cap_Vectors => 1, MSIX_Cap_Vectors => 4,
         Driver_Name => DM.Make_Name ("radeon"), Driver_PID => 14,
         BARs =>
           [0 => (Present => True, Is_64Bit => True, Prefetchable => True,
                  Base => 16#0000_00FC_0000_0000#, Size => 256 * 1024 * 1024, others => <>),
            2 => (Present => True, Is_64Bit => True,
                  Base => 16#0000_00FD_0000_0000#, Size => 2 * 1024 * 1024, others => <>),
            5 => (Present => True,
                  Base => 16#FCA0_0000#, Size => 512 * 1024, others => <>),
            others => (others => <>)],
         Interrupts => CuBit.Devices.Interrupt_MSIX,
         First_Vector => 64, Vector_Count => 4, Delivered => 18_422,
         others => <>);

      V.Model.Devices (2) :=
        (Valid => True, Bus => 1, Slot => 0, Function_Num => 0,
         Kind => CuBit.Devices.Network_Controller,
         State => CuBit.Devices.Driver_Active,
         Vendor_ID => 16#10EC#, Device_ID => 16#8852#,
         Class_Code => 16#0280#, Prog_IF => 0, Revision_ID => 1,
         Command_Reg => 16#0006#, Driver_Name => DM.Make_Name ("rtw89"), Driver_PID => 21,
         BARs =>
           [0 => (Present => True, Is_IO => True, Base => 16#3000#, Size => 0, others => <>),
            2 => (Present => True, Is_64Bit => True, Base => 16#FCA0_0000#, Size => 1024 * 1024, others => <>),
            others => (others => <>)],
         Interrupts => CuBit.Devices.Interrupt_MSI,
         First_Vector => 68, Vector_Count => 1, Delivered => 5_102,
         others => <>);

      V.Model.Devices (3) :=
        (Valid => True, Bus => 2, Slot => 0, Function_Num => 0,
         Kind => CuBit.Devices.Storage_Controller,
         State => CuBit.Devices.Driver_Active,
         Vendor_ID => 16#144D#, Device_ID => 16#A808#,
         Class_Code => 16#0108#, Prog_IF => 2, Revision_ID => 0,
         Command_Reg => 16#0006#, Driver_Name => DM.Make_Name ("nvme.drv"), Driver_PID => 9,
         BARs =>
           [0 => (Present => True, Is_64Bit => True, Base => 16#FCB0_0000#, Size => 16 * 1024, others => <>),
            others => (others => <>)],
         Interrupts => CuBit.Devices.Interrupt_MSIX,
         First_Vector => 70, Vector_Count => 2, Delivered => 42_119,
         others => <>);

      V.Model.Devices (4) :=
        (Valid => True, Bus => 3, Slot => 0, Function_Num => 6,
         Kind => CuBit.Devices.Audio_Controller,
         State => CuBit.Devices.Driver_Active,
         Vendor_ID => 16#1022#, Device_ID => 16#15E3#,
         Class_Code => 16#0403#, Prog_IF => 0,
         Command_Reg => 16#0006#, Driver_Name => DM.Make_Name ("hda.drv"), Driver_PID => 18,
         Interrupts => CuBit.Devices.Interrupt_MSI,
         First_Vector => 72, Vector_Count => 1, Delivered => 312,
         others => <>);

      V.Model.Devices (5) :=
        (Valid => True, Bus => 3, Slot => 0, Function_Num => 3,
         Kind => CuBit.Devices.USB_Controller,
         State => CuBit.Devices.Driver_Active,
         Vendor_ID => 16#1022#, Device_ID => 16#1639#,
         Class_Code => 16#0C03#, Prog_IF => 16#30#,
         Command_Reg => 16#0006#, Driver_Name => DM.Make_Name ("xhci.drv"), Driver_PID => 12,
         Interrupts => CuBit.Devices.Interrupt_MSIX,
         First_Vector => 74, Vector_Count => 1, Delivered => 9_441,
         others => <>);

      V.Model.Devices (6) :=
        (Valid => True, Bus => 0, Slot => 20, Function_Num => 0,
         Kind => CuBit.Devices.Other_Device,
         State => CuBit.Devices.Unclaimed,
         Vendor_ID => 16#1022#, Device_ID => 16#790B#,
         Class_Code => 16#0C05#, Prog_IF => 0,
         others => <>);

      V.Model.USB_Count := 3;
      V.Model.USB_Devices (1) :=
        (Valid => True, Controller_Idx => 5, Slot => 2, Port => 1, Parent_Slot => 0,
         Speed => CuBit.Devices.USB_Full_Speed, Role => CuBit.Devices.USB_Role_CCID,
         Vendor_ID => 16#1050#, Product_ID => 16#0407#, BCD_USB => 16#0200#, BCD_Device => 16#0543#,
         Dev_Class => 0, Dev_Sub_Class => 0, Dev_Protocol => 0, Max_Packet => 64,
         Iface_Mask => CuBit.Devices.USB_IF_FIDO or CuBit.Devices.USB_IF_CCID);

      V.Model.USB_Devices (2) :=
        (Valid => True, Controller_Idx => 5, Slot => 3, Port => 2, Parent_Slot => 0,
         Speed => CuBit.Devices.USB_Full_Speed, Role => CuBit.Devices.USB_Role_HID,
         Vendor_ID => 16#046D#, Product_ID => 16#C52B#, BCD_USB => 16#0200#, BCD_Device => 16#2411#,
         Dev_Class => 0, Dev_Sub_Class => 0, Dev_Protocol => 0, Max_Packet => 32,
         Iface_Mask => CuBit.Devices.USB_IF_MOUSE);

      V.Model.USB_Devices (3) :=
        (Valid => True, Controller_Idx => 5, Slot => 4, Port => 3, Parent_Slot => 0,
         Speed => CuBit.Devices.USB_Super_Speed, Role => CuBit.Devices.USB_Role_Storage,
         Vendor_ID => 16#0781#, Product_ID => 16#5581#, BCD_USB => 16#0320#, BCD_Device => 16#0100#,
         Dev_Class => 0, Dev_Sub_Class => 0, Dev_Protocol => 0, Max_Packet => 512,
         Iface_Mask => CuBit.Devices.USB_IF_STORAGE);

      V.Model.ACPI_Count := 2;
      V.Model.ACPI_Devices (1) :=
        (Valid => True, HID => DM.Make_Name ("AMDI0030"), Path_Tail => DM.Make_Name ("_SB.GPI0"),
         Span0_Base => 16#FED8_1500#, Span0_Size => 4096, Span_Count => 1,
         State => CuBit.Devices.ACPI_Driver_Active, P2SB_Verified => False, Driver_PID => 19);

      V.Model.ACPI_Devices (2) :=
        (Valid => True, HID => DM.Make_Name ("MSFT0101"), Path_Tail => DM.Make_Name ("_SB.TPM0"),
         Span0_Base => 16#FED4_0000#, Span0_Size => 20480, Span_Count => 1,
         State => CuBit.Devices.ACPI_Driver_Active, P2SB_Verified => False, Driver_PID => 24);

      V.Model.Diagnostic :=
        (Valid => True, Decoded_Reports => 842, Motion_Reports => 790,
         Button_Transitions => 52, Completion_Errors => 0,
         Last_Report => 16#0001_FF02#, Last_Length => 4, Last_Completion => 1,
         Interrupt_Mode => CuBit.Devices.Interrupt_MSIX);

      DM.Rebuild_Visible_Keys (V.Model);
   end Populate_Sample;

   procedure Audit_Node
     (Node     : Natural;
      W, H     : Positive;
      Theme    : CuBit.UI.Theme;
      Label    : String;
      PPM_Path : String := "")
   is
      use type Ada.Streams.Stream_Element_Offset;
      FB    : array (0 .. W * H - 1) of Unsigned_32 := [others => 16#FF000000#];
      C     : constant CuBit.UI.Canvas :=
        (addr => FB'Address, width => W, height => H, pitch => W * 4,
         clip => (0, 0, W, H), others => <>);
      UI_St : CuBit.UI.State.UI_State;
      Map   : CuBit.UI.Controls.Control_Map;
      Tree  : aliased CuBit.UI.Accessibility.Snapshot;
      Aud   : CuBit.UI.Test_Audit.Layout_Audit_Result;
   begin
      View.Model.Selected_Node := Node;
      View.Model.Detail_Scroll := 0;
      CuBit.UI.Accessibility.Reset (Tree);
      CuBit.UI.Controls.Attach_Accessibility (Map, Tree'Unchecked_Access);
      CuBit.UI.Reset_Truncation_Audit (Enable => True);
      CuBit.UI.State.Begin_Frame (UI_St);
      DV.Render (View, C, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Theme);
      CuBit.UI.State.Finish_Frame (UI_St);
      Aud := CuBit.UI.Test_Audit.Audit_Layout (View.Layout, Map, Tree);
      Check
        (CuBit.UI.Test_Audit.Healthy (Aud),
         Label & " (" & CuBit.UI.Test_Audit.Layout_Audit_Summary (Aud) & ")");
      if PPM_Path'Length > 0 then
         declare
            package SIO renames Ada.Streams.Stream_IO;
            File   : SIO.File_Type;
            W_Img  : constant String := Positive'Image (W);
            H_Img  : constant String := Positive'Image (H);
            Header : constant String :=
              "P6" & ASCII.LF & W_Img (W_Img'First + 1 .. W_Img'Last) & " "
              & H_Img (H_Img'First + 1 .. H_Img'Last) & ASCII.LF & "255" & ASCII.LF;
            Row    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (W * 3));
         begin
            SIO.Create (File, SIO.Out_File, PPM_Path);
            for Ch of Header loop
               Ada.Streams.Stream_Element_Array'Write
                 (SIO.Stream (File), [1 => Ada.Streams.Stream_Element (Character'Pos (Ch))]);
            end loop;
            for Y in 0 .. H - 1 loop
               for X in 0 .. W - 1 loop
                  declare
                     P    : constant Unsigned_32 := FB (Y * W + X);
                     Base : constant Ada.Streams.Stream_Element_Offset :=
                       Ada.Streams.Stream_Element_Offset (X * 3);
                  begin
                     Row (Base + 1) := Ada.Streams.Stream_Element (Shift_Right (P, 16) and 16#FF#);
                     Row (Base + 2) := Ada.Streams.Stream_Element (Shift_Right (P, 8) and 16#FF#);
                     Row (Base + 3) := Ada.Streams.Stream_Element (P and 16#FF#);
                  end;
               end loop;
               Ada.Streams.Stream_Element_Array'Write (SIO.Stream (File), Row);
            end loop;
            SIO.Close (File);
         end;
      end if;
   end Audit_Node;
begin
   DV.Initialize (View);
   Populate_Sample (View);

   --  1. PCI / USB / ACPI decoders
   Check (DM.PCI_Vendor_Name (16#1002#) = "AMD", "AMD PCI vendor decoded");
   Check (DM.PCI_Class_Name (16#0108#, 2) = "NVMe storage controller", "NVMe class decoded");
   Check (DM.PCI_Class_Name (16#0C03#, 16#30#) = "xHCI USB 3.x controller", "xHCI class decoded");
   Check (DM.PCI_Command_Text (16#0007#) = "I/O, Memory, BusMaster", "PCI command flags decoded");
   Check (DM.Format_BAR (View.Model.Devices (1).BARs (0)) =
            "0x000000FC00000000 (256 MiB, 64-bit, prefetchable)",
          "64-bit prefetchable BAR formatted cleanly");
   Check (DM.USB_Tree_Label (View.Model.USB_Devices (1)) = "Yubico Security Key",
          "YubiKey USB tree label concise");
   Check (DM.USB_Heading (View.Model.USB_Devices (1)) = "Yubico Security Key (FIDO2 + CCID)",
          "YubiKey composite USB heading decoded");
   Check (DM.Format_BCD (16#0320#) = "3.2", "USB 3.2 BCD formatted");
   Check (DM.ACPI_Tree_Label (View.Model.ACPI_Devices (1)) = "AMD GPIO (AMDI0030)",
          "ACPI HID tree label concise");
   Check (DM.ACPI_Heading (View.Model.ACPI_Devices (1)) = "AMD GPIO Controller",
          "ACPI HID heading decoded");
   Check (DM.Bus_Summary_Text (View.Model) = "6 PCI, 3 USB, 2 ACPI", "bus summary text");

   --  2. Live filtering across PCI, USB, and ACPI
   View.Model.Filter (1 .. 6) := "yubico";
   View.Model.Filter_Len := 6;
   DM.Rebuild_Visible_Keys (View.Model);
   Check (not DM.Matches_PCI (View.Model, 1) and then DM.Matches_USB (View.Model, 1),
          "filter 'yubico' matches USB YubiKey only");
   View.Model.Filter (1 .. 4) := "nvme";
   View.Model.Filter_Len := 4;
   DM.Rebuild_Visible_Keys (View.Model);
   Check (DM.Matches_PCI (View.Model, 3) and then not DM.Matches_PCI (View.Model, 1),
          "filter 'nvme' matches Samsung NVMe PCI controller");
   View.Model.Filter (1 .. 8) := "AMDI0030";
   View.Model.Filter_Len := 8;
   DM.Rebuild_Visible_Keys (View.Model);
   Check (DM.Matches_ACPI (View.Model, 1) and then not DM.Matches_ACPI (View.Model, 2),
          "filter 'AMDI0030' matches AMD GPIO ACPI device");
   View.Model.Filter_Len := 0;
   DM.Rebuild_Visible_Keys (View.Model);

   --  3. Keyboard navigation & filter typing
   declare
      Handled : Boolean;
      Act     : DV.Host_Action;
      None    : constant K.Modifier_Set := [others => False];
      Ctrl    : constant K.Modifier_Set := [K.Ctrl => True, others => False];
   begin
      DV.Handle_Key (View, K.Down, None, Handled, Act);
      Check (Handled and then View.Model.Selected_Node = DM.NODE_PLATFORM, "Down moves to Platform");
      DV.Handle_Key (View, K.F5, None, Handled, Act);
      Check (Handled and then Act = DV.Action_Refresh, "F5 triggers Refresh");
      DV.Handle_Key (View, K.Q, Ctrl, Handled, Act);
      Check (Handled and then Act = DV.Action_Close, "Ctrl+Q triggers Close");

      View.Filter_Focused := True;
      Check (DM.Filter_Text (View.Model) = "", "focusing filter injects no leading underscore");
      DV.Handle_Text (View, 'a', Handled);
      DV.Handle_Text (View, 'd', Handled);
      DV.Handle_Key (View, K.Left, None, Handled, Act);
      Check (Handled, "Left moves filter caret");
      DV.Handle_Text (View, 'm', Handled);
      Check (Handled and then DM.Filter_Text (View.Model) = "amd",
             "mid-string insertion produces exact 'amd' with no underscore");
      DV.Handle_Key (View, K.Escape, None, Handled, Act);
      Check (Handled and then View.Model.Filter_Len = 0 and then not View.Filter_Focused,
             "Escape clears filter and returns focus to tree");
   end;

   --  4. HIG Layout_Healthy audit across nodes, sizes, and Light & Dark themes
   declare
      Nodes : constant array (Positive range <>) of Natural :=
        [DM.NODE_COMPUTER, DM.NODE_PCI_FIRST, DM.NODE_PCI_FIRST + 4,
         DM.NODE_USB_FIRST, DM.NODE_USB_FIRST + 1, DM.NODE_ACPI_FIRST];
   begin
      for N of Nodes loop
         Audit_Node
           (N, 920, 600, CuBit.UI.CuBit_Alloy, "Light 920x600 node" & N'Image,
            PPM_Path => (if N = DM.NODE_PCI_FIRST then "build/devices-light.ppm" else ""));
         Audit_Node
           (N, 920, 600, CuBit.UI.CuBit_Alloy_Dark, "Dark 920x600 node" & N'Image,
            PPM_Path => (if N = DM.NODE_PCI_FIRST then "build/devices-dark.ppm" else ""));
         Audit_Node (N, 640, 420, CuBit.UI.CuBit_Alloy, "Light 640x420 node" & N'Image);
      end loop;
   end;

   --  Clipboard text populated for PCI device
   View.Model.Selected_Node := DM.NODE_PCI_FIRST;
   Audit_Node (DM.NODE_PCI_FIRST, 920, 600, CuBit.UI.CuBit_Alloy, "Clipboard PCI audit");
   Check (DV.Details_Clipboard_Text (View)'Length > 80, "clipboard details text populated");

   --  5. Empty / Unavailable state audit
   View.Model.Inventory_Available := False;
   Audit_Node (DM.NODE_COMPUTER, 920, 600, CuBit.UI.CuBit_Alloy,      "Empty Light 920x600");
   Audit_Node (DM.NODE_COMPUTER, 640, 420, CuBit.UI.CuBit_Alloy_Dark, "Empty Dark 640x420");

   Put_Line ("devices-app tests:" & Passed'Image & " passed," & Failed'Image & " failed");
   if Failed > 0 then
      raise Program_Error;
   end if;
end Devices_App_Tests;
