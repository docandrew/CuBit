------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Unified, authority-scoped PCI / USB / ACPI hardware inspector (devices.app)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Clipboard_Chords;
with CuBit.Console_Route;
with CuBit.Desktop_Protocol;
with CuBit.Devices;
with CuBit.Handles;
with CuBit.Logging;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.System_Facts;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Clipboard;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Devices_Model;
with Devices_View;
with Startup;

procedure main is
   use ASCII;
   package DM renames Devices_Model;
   package DV renames Devices_View;
   use type DV.Host_Action;

   INITIAL_WIDTH  : constant Positive := 920;
   INITIAL_HEIGHT : constant Positive := 600;

   --  devmgr's read-only inspection endpoint (manifest "device-manager").
   Device_Inspection : constant CuBit.Handles.Endpoint := Startup.Device_Manager;

   win      : CuBit.UI.App.Window;
   ui       : CuBit.UI.State.UI_State;
   controls : CuBit.UI.Controls.Control_Map;
   view     : aliased DV.View_State;

   procedure Load_Inventory is
      msg          : Message;
      tag          : MessageTag;
      count        : Natural;
      locationWord : Unsigned_64;
      identityWord : Unsigned_64;
      kindRep      : Unsigned_64;
      stateRep     : Unsigned_64;
      modeRep      : Unsigned_64;
   begin
      view.Model.System :=
        (Processor_Count    => CuBit.System_Facts.Processor_Count,
         Arch               =>
           (case CuBit.System_Facts.Architecture is
              when CuBit.System_Facts.SP.X86_64  => DM.Arch_X86_64,
              when CuBit.System_Facts.SP.AArch64 => DM.Arch_AArch64,
              when CuBit.System_Facts.SP.Unknown => DM.Arch_Unknown),
         Total_Memory_Bytes => CuBit.System_Facts.Memory_Bytes,
         Free_Memory_Bytes  => CuBit.System_Facts.Free_Memory_Bytes);

      view.Model.Device_Count := 0;
      view.Model.USB_Count := 0;
      view.Model.ACPI_Count := 0;
      view.Model.Inventory_Available := False;
      view.Model.Devices := [others => (others => <>)];
      view.Model.USB_Devices := [others => (others => <>)];
      view.Model.ACPI_Devices := [others => (others => <>)];

      msg := NULL_MESSAGE;
      msg.tag := (label => CuBit.Devices.OP_INVENTORY_COUNT,
                  length => 0, protocol => 0, ipc => <>, reserved => 0);
      tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
      if tag.label /= CuBit.Devices.REPLY_OK then
         return;
      end if;
      view.Model.Inventory_Available := True;
      debugPrint ("devices: inventory snapshot ready" & LF);
      view.Model.Inventory_Overflow := msg.words (1) /= 0;
      if msg.words (0) > Unsigned_64 (DM.MAX_LOCAL_DEVICES) then
         count := DM.MAX_LOCAL_DEVICES;
      else
         count := Natural (msg.words (0));
      end if;

      --  1. PCI inventory + extended lspci metadata + sized BARs + interrupts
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
                 (CuBit.Devices.Device_Kind'Enum_Rep (CuBit.Devices.Device_Kind'Last))
              and then stateRep <= Unsigned_64
                 (CuBit.Devices.Driver_State'Enum_Rep (CuBit.Devices.Driver_State'Last))
            then
               view.Model.Device_Count := view.Model.Device_Count + 1;
               declare
                  D : DM.Device_Record renames view.Model.Devices (view.Model.Device_Count);
                  Bar_Mask : Unsigned_64 := 0;
               begin
                  D :=
                    (Valid        => True,
                     Bus          => Unsigned_8 (locationWord and 16#FF#),
                     Slot         => Unsigned_8 (Shift_Right (locationWord, 8) and 16#FF#),
                     Function_Num => Unsigned_8 (Shift_Right (locationWord, 16) and 16#FF#),
                     Kind         => CuBit.Devices.Device_Kind'Enum_Val (Natural (kindRep)),
                     State        => CuBit.Devices.Driver_State'Enum_Val (Natural (stateRep)),
                     Vendor_ID    => Unsigned_16 (identityWord and 16#FFFF#),
                     Device_ID    => Unsigned_16 (Shift_Right (identityWord, 16) and 16#FFFF#),
                     Class_Code   => Unsigned_16 (Shift_Right (identityWord, 32) and 16#FFFF#),
                     Prog_IF      => Unsigned_8 (Shift_Right (identityWord, 48) and 16#FF#),
                     Driver_PID   => msg.words (2),
                     others       => <>);

                  --  Extended lspci fields (revision, subsystem, command, caps, driver, BAR mask)
                  msg := NULL_MESSAGE;
                  msg.tag := (label => CuBit.Devices.OP_PCI_EXTENDED,
                              length => 1, protocol => 0, ipc => <>, reserved => 0);
                  msg.words (0) := Unsigned_64 (index);
                  tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
                  if tag.label = CuBit.Devices.REPLY_OK then
                     declare
                        Cap : constant Unsigned_64 := Shift_Right (msg.words (1), 32) and 16#FFFF#;
                        MSIX_Lo : constant Unsigned_64 := Shift_Right (msg.words (1), 56) and 16#FF#;
                        MSIX_Hi : constant Unsigned_64 := Shift_Right (msg.words (3), 8) and 16#FF#;
                     begin
                        D.Revision_ID      := Unsigned_8 (msg.words (0) and 16#FF#);
                        D.Header_Type      := Unsigned_8 (Shift_Right (msg.words (0), 8) and 16#FF#);
                        D.IRQ_Line         := Unsigned_8 (Shift_Right (msg.words (0), 16) and 16#FF#);
                        D.IRQ_Pin          := Unsigned_8 (Shift_Right (msg.words (0), 24) and 16#FF#);
                        D.Sub_Vendor_ID    := Unsigned_16 (Shift_Right (msg.words (0), 32) and 16#FFFF#);
                        D.Sub_Device_ID    := Unsigned_16 (Shift_Right (msg.words (0), 48) and 16#FFFF#);
                        D.Command_Reg      := Unsigned_16 (msg.words (1) and 16#FFFF#);
                        D.Status_Reg       := Unsigned_16 (Shift_Right (msg.words (1), 16) and 16#FFFF#);
                        D.Has_MSI_Cap      := (Cap and CuBit.Devices.PCI_CAP_MSI) /= 0;
                        D.Has_MSIX_Cap     := (Cap and CuBit.Devices.PCI_CAP_MSIX) /= 0;
                        D.Is_Platform_MMIO := (Cap and CuBit.Devices.PCI_CAP_PLATFORM_MMIO) /= 0;
                        D.DMA_Non_Coherent := (Cap and CuBit.Devices.PCI_CAP_DMA_NONCOHERENT) /= 0;
                        D.MSI_Cap_Vectors  := Natural (Shift_Right (msg.words (1), 48) and 16#FF#);
                        D.MSIX_Cap_Vectors := Natural (MSIX_Lo or Shift_Left (MSIX_Hi, 8));
                        D.Driver_Name      := DM.Unpack_Name8 (msg.words (2));
                        Bar_Mask           := msg.words (3) and 16#3F#;
                     end;
                  end if;

                  for B_Ix in D.BARs'Range loop
                     if (Bar_Mask and Shift_Left (Unsigned_64 (1), B_Ix)) /= 0 then
                        msg := NULL_MESSAGE;
                        msg.tag := (label => CuBit.Devices.OP_PCI_BAR,
                                    length => 2, protocol => 0, ipc => <>, reserved => 0);
                        msg.words (0) := Unsigned_64 (index);
                        msg.words (1) := Unsigned_64 (B_Ix);
                        tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
                        if tag.label = CuBit.Devices.REPLY_OK
                          and then (msg.words (2) and CuBit.Devices.BAR_FLAG_PRESENT) /= 0
                        then
                           D.BARs (B_Ix) :=
                             (Present      => True,
                              Is_IO        => (msg.words (2) and CuBit.Devices.BAR_FLAG_IO_SPACE) /= 0,
                              Is_64Bit     => (msg.words (2) and CuBit.Devices.BAR_FLAG_64BIT) /= 0,
                              Prefetchable => (msg.words (2) and CuBit.Devices.BAR_FLAG_PREFETCHABLE) /= 0,
                              Base         => msg.words (0),
                              Size         => msg.words (1));
                        end if;
                     end if;
                  end loop;

                  msg := NULL_MESSAGE;
                  msg.tag := (label => CuBit.Devices.OP_INTERRUPT_VECTORS,
                              length => 1, protocol => 0, ipc => <>, reserved => 0);
                  msg.words (0) := Unsigned_64 (index);
                  tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
                  if tag.label = CuBit.Devices.REPLY_OK
                    and then msg.words (0) <= Unsigned_64
                      (CuBit.Devices.Interrupt_Mode'Enum_Rep (CuBit.Devices.Interrupt_Mode'Last))
                  then
                     D.Interrupts   := CuBit.Devices.Interrupt_Mode'Enum_Val (Natural (msg.words (0)));
                     D.First_Vector := msg.words (1);
                     D.Vector_Count := msg.words (2);
                     D.Delivered    := msg.words (3);
                     if D.Vector_Count > 0 then
                        debugPrint ("devices: irq " & DM.Device_Tree_Label (D) &
                          " " & DM.Interrupt_Name (D.Interrupts) &
                          " vector=" & DM.Decimal (msg.words (1)) &
                          " count=" & DM.Decimal (msg.words (2)) &
                          " interrupts=" & DM.Decimal (msg.words (3)) & LF);
                     end if;
                  end if;
               end;
            end if;
         end if;
      end loop;

      --  2. Live USB device inventory (lsusb)
      msg := NULL_MESSAGE;
      msg.tag := (label => CuBit.Devices.OP_USB_COUNT,
                  length => 0, protocol => 0, ipc => <>, reserved => 0);
      tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
      if tag.label = CuBit.Devices.REPLY_OK then
         declare
            USB_Total : constant Natural :=
              Natural (Unsigned_64'Min (Unsigned_64 (DM.MAX_USB_DEVICES), msg.words (0)));
         begin
            for U_Ix in 1 .. USB_Total loop
               msg := NULL_MESSAGE;
               msg.tag := (label => CuBit.Devices.OP_USB_ITEM,
                           length => 1, protocol => 0, ipc => <>, reserved => 0);
               msg.words (0) := Unsigned_64 (U_Ix);
               tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
               if tag.label = CuBit.Devices.REPLY_OK then
                  declare
                     Spd_Rep  : constant Unsigned_64 := Shift_Right (msg.words (0), 16) and 16#FF#;
                     Role_Rep : constant Unsigned_64 := Shift_Right (msg.words (0), 24) and 16#FF#;
                  begin
                     view.Model.USB_Count := view.Model.USB_Count + 1;
                     view.Model.USB_Devices (view.Model.USB_Count) :=
                       (Valid          => True,
                        Controller_Idx => Natural (msg.words (3) and 16#FFFF#),
                        Slot           => Unsigned_8 (msg.words (0) and 16#FF#),
                        Port           => Unsigned_8 (Shift_Right (msg.words (0), 8) and 16#FF#),
                        Parent_Slot    => Unsigned_8 (Shift_Right (msg.words (0), 40) and 16#FF#),
                        Speed          =>
                          (if Spd_Rep <= Unsigned_64 (CuBit.Devices.USB_Speed'Enum_Rep (CuBit.Devices.USB_Speed'Last))
                           then CuBit.Devices.USB_Speed'Enum_Val (Natural (Spd_Rep))
                           else CuBit.Devices.USB_Speed_Unknown),
                        Role           =>
                          (if Role_Rep <= Unsigned_64 (CuBit.Devices.USB_Role'Enum_Rep (CuBit.Devices.USB_Role'Last))
                           then CuBit.Devices.USB_Role'Enum_Val (Natural (Role_Rep))
                           else CuBit.Devices.USB_Role_Unknown),
                        Max_Packet     => Unsigned_16 (Shift_Right (msg.words (0), 48) and 16#FFFF#),
                        Vendor_ID      => Unsigned_16 (msg.words (1) and 16#FFFF#),
                        Product_ID     => Unsigned_16 (Shift_Right (msg.words (1), 16) and 16#FFFF#),
                        BCD_USB        => Unsigned_16 (Shift_Right (msg.words (1), 32) and 16#FFFF#),
                        BCD_Device     => Unsigned_16 (Shift_Right (msg.words (1), 48) and 16#FFFF#),
                        Dev_Class      => Unsigned_8 (msg.words (2) and 16#FF#),
                        Dev_Sub_Class  => Unsigned_8 (Shift_Right (msg.words (2), 8) and 16#FF#),
                        Dev_Protocol   => Unsigned_8 (Shift_Right (msg.words (2), 16) and 16#FF#),
                        Iface_Mask     => Shift_Right (msg.words (2), 24) and 16#FFFF#);
                  end;
               end if;
            end loop;
         end;
      end if;

      --  3. Live ACPI admitted device inventory
      msg := NULL_MESSAGE;
      msg.tag := (label => CuBit.Devices.OP_ACPI_COUNT,
                  length => 0, protocol => 0, ipc => <>, reserved => 0);
      tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
      if tag.label = CuBit.Devices.REPLY_OK then
         declare
            ACPI_Total : constant Natural :=
              Natural (Unsigned_64'Min (Unsigned_64 (DM.MAX_ACPI_DEVICES), msg.words (0)));
         begin
            for A_Ix in 1 .. ACPI_Total loop
               msg := NULL_MESSAGE;
               msg.tag := (label => CuBit.Devices.OP_ACPI_ITEM,
                           length => 1, protocol => 0, ipc => <>, reserved => 0);
               msg.words (0) := Unsigned_64 (A_Ix);
               tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
               if tag.label = CuBit.Devices.REPLY_OK then
                  declare
                     St_Rep : constant Unsigned_64 := Shift_Right (msg.words (3), 40) and 16#F#;
                  begin
                     view.Model.ACPI_Count := view.Model.ACPI_Count + 1;
                     view.Model.ACPI_Devices (view.Model.ACPI_Count) :=
                       (Valid         => True,
                        HID           => DM.Unpack_Name8 (msg.words (0)),
                        Path_Tail     => DM.Unpack_Name8 (msg.words (1)),
                        Span0_Base    => msg.words (2),
                        Span0_Size    => msg.words (3) and 16#FFFF_FFFF#,
                        Span_Count    => Natural (Shift_Right (msg.words (3), 32) and 16#FF#),
                        State         =>
                          (if St_Rep <= Unsigned_64 (CuBit.Devices.ACPI_State'Enum_Rep (CuBit.Devices.ACPI_State'Last))
                           then CuBit.Devices.ACPI_State'Enum_Val (Natural (St_Rep))
                           else CuBit.Devices.ACPI_Awaiting_Init),
                        P2SB_Verified => (Shift_Right (msg.words (3), 44) and 16#F#) = 1,
                        Driver_PID    => Shift_Right (msg.words (3), 48) and 16#FFFF#);
                  end;
               end if;
            end loop;
         end;
      end if;

      --  4. xHCI boot-mouse diagnostics
      msg := NULL_MESSAGE;
      msg.tag := (label => CuBit.Devices.OP_XHCI_DIAGNOSTICS,
                  length => 0, protocol => 0, ipc => <>, reserved => 0);
      tag := capCall (Device_Inspection, msg, CuBit.Messages.Wait_Forever);
      if tag.label = CuBit.Devices.REPLY_OK then
         modeRep := Shift_Right (msg.words (3), 48) and 16#FF#;
         view.Model.Diagnostic :=
           (Valid              => (Shift_Right (msg.words (3), 56) and 1) /= 0,
            Decoded_Reports    => msg.words (0),
            Motion_Reports     => msg.words (1),
            Button_Transitions => Unsigned_32 (msg.words (2) and 16#FFFF_FFFF#),
            Completion_Errors  => Unsigned_32 (Shift_Right (msg.words (2), 32)),
            Last_Report        => Unsigned_32 (msg.words (3) and 16#FFFF_FFFF#),
            Last_Length        => Unsigned_8 (Shift_Right (msg.words (3), 32) and 16#FF#),
            Last_Completion    => Unsigned_8 (Shift_Right (msg.words (3), 40) and 16#FF#),
            Interrupt_Mode     =>
              (if modeRep = 1 then CuBit.Devices.Interrupt_MSI
               elsif modeRep = 2 then CuBit.Devices.Interrupt_MSIX
               else CuBit.Devices.Interrupt_Polling));
      else
         view.Model.Diagnostic := (others => <>);
      end if;
      DM.Rebuild_Visible_Keys (view.Model);
   end Load_Inventory;

   procedure Copy_Current_Details (w : in out CuBit.UI.App.Window; dirty : in out CuBit.UI.Rect) is
      Text   : constant String := DV.Details_Clipboard_Text (view);
      Result : CuBit.UI.Clipboard.Outcome;
   begin
      if Text'Length > 0 then
         CuBit.UI.Clipboard.Copy_Text
           (CuBit.UI.App.Surface_ID (w), Text, CuBit.UI.Clipboard.Ordinary, Result);
         DV.Set_Notice (view, "Copied details to clipboard");
         dirty := CuBit.UI.App.Full_Rect (w);
         debugPrint ("devices: copy details " & CuBit.UI.Clipboard.Image (Result) & LF);
      end if;
   end Copy_Current_Details;

   procedure Render (w : in out CuBit.UI.App.Window; damage : CuBit.UI.Rect) is
      colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      c      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (w, damage);
      full   : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (w);
   begin
      CuBit.UI.State.Begin_Frame (ui);
      DV.Render (view, c, ui, controls, full, damage, colors);
      CuBit.UI.State.Finish_Frame (ui);
   end Render;

   procedure Handle_Event
     (w       : in out CuBit.UI.App.Window;
      event   : CuBit.UI.App.Input_Event;
      dirty   : in out CuBit.UI.Rect;
      running : in out Boolean)
   is
      use type Clipboard_Chords.Command;
      x, y       : Natural;
      Tip_Damage : CuBit.UI.Rect := (others => 0);
      Handled    : Boolean := False;
      Changed    : Boolean := False;
      Act        : DV.Host_Action := DV.Action_None;
   begin
      if event.kind = CuBit.UI.App.INPUT_KEY_DOWN
        and then not view.Filter_Focused
        and then CuBit.UI.Clipboard.Command_Of (event.payload0, event.payload1)
                 = Clipboard_Chords.Copy_Command
      then
         DV.Dismiss_Tooltip (view, Tip_Damage);
         Copy_Current_Details (w, dirty);
      elsif event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         DV.Dismiss_Tooltip (view, Tip_Damage);
         DV.Handle_Key
           (view,
            CuBit.UI.Input.Key_Of (event),
            CuBit.UI.Input.Modifiers_Of (event),
            Handled, Act);
         if Act = DV.Action_Close then
            running := False;
            return;
         elsif Act = DV.Action_Refresh then
            Load_Inventory;
            dirty := CuBit.UI.App.Full_Rect (w);
         elsif Handled then
            dirty := CuBit.UI.App.Full_Rect (w);
         end if;
      elsif event.kind = CuBit.UI.App.INPUT_TEXT then
         if event.payload0 in 32 .. 126 then
            DV.Handle_Text (view, Character'Val (Natural (event.payload0)), Handled);
            if Handled then
               dirty := CuBit.UI.App.Full_Rect (w);
            end if;
         end if;
      elsif event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         running := False;
         return;
      elsif event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         DV.Dismiss_Tooltip (view, Tip_Damage);
         dirty := CuBit.UI.App.Full_Rect (w);
      elsif event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         x := Natural (event.payload0 and 16#FFFF_FFFF#);
         y := Natural (Shift_Right (event.payload0, 32));
         DV.Pointer_Moved (view, controls, x, y, CuBit.Monotonic.Milliseconds, Tip_Damage);
         if not CuBit.UI.Is_Empty (Tip_Damage) then
            dirty := CuBit.UI.Union_Rect (dirty, Tip_Damage);
         end if;
      elsif event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         DV.Dismiss_Tooltip (view, Tip_Damage);
         x := Natural (event.payload0 and 16#FFFF_FFFF#);
         y := Natural (Shift_Right (event.payload0, 32));
         DV.Handle_Pointer_Down (view, x, y, Changed);
         if Changed then
            dirty := CuBit.UI.App.Full_Rect (w);
         end if;
      elsif event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         x := Natural (event.payload0 and 16#FFFF_FFFF#);
         y := Natural (Shift_Right (event.payload0, 32));
         DV.Handle_Pointer_Up (view, controls, x, y, Changed, Act, Now_Ms => CuBit.Monotonic.Milliseconds);
         if Act = DV.Action_Refresh then
            Load_Inventory;
            dirty := CuBit.UI.App.Full_Rect (w);
         elsif Act = DV.Action_Copy_Details then
            Copy_Current_Details (w, dirty);
         elsif Changed then
            dirty := CuBit.UI.App.Full_Rect (w);
         end if;
      elsif event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         x := Natural (event.payload0 and 16#FFFF_FFFF#);
         y := Natural (Shift_Right (event.payload0, 32));
         DV.Handle_Wheel (view, x, y, CuBit.UI.Input.Pointer_Wheel_Delta (event), Changed);
         if Changed then
            dirty := CuBit.UI.App.Full_Rect (w);
         end if;
      end if;

      if not CuBit.UI.Is_Empty (Tip_Damage) then
         dirty := CuBit.UI.Union_Rect (dirty, Tip_Damage);
      end if;
   end Handle_Event;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui => ui, controls => controls,
      Render => Render, Handle_Event => Handle_Event, Activity_Wait => True);

   Announced : Boolean;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("devices: starting read-only hardware inspector" & LF);
   CuBit.Logging.Announce ("devices: started (read-only inspector)", Announced, Startup.Logstore);
   DV.Initialize (view);
   Load_Inventory;
   declare
      ok    : Boolean;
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
