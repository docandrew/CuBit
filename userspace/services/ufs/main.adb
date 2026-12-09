------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  UFS host controller driver (UFSHCI over PCI; HW-001 step 3).
--
--  devmgr launches it for a matched controller (manifest `drives`, the
--  generic PCI launch of docs/device-matching.md). Bring-up logs one line
--  per stage: controller version, link up, device descriptor, units,
--  INQUIRY, capacity, partition table. Then it serves the first enabled
--  logical unit as a Block.Device.V1 device, read only except through the
--  block write grant (UFS_Service).
------------------------------------------------------------------------------
with CuBit.Console_Route;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Process_Calls;
with CuBit.Process_Events;
with CuBit.Busy_Poll;
with CuBit.Device_Interrupts;
with CuBit.Driver_Readiness;
with CuBit.Handles.Devices;
with CuBit.Handles.IPC;
with CuBit.Launch_Configurations;
with Launch_Configuration;
with Startup;
with UFSHCI; use UFSHCI;
with UFS_Controller; use UFS_Controller;
with UFS_Identify;
with UFS_Layout;
with UFS_Quirks;
with UFS_Log;
with UFS_Service;
with UFS_Text; use UFS_Text;

procedure Main is
   package LC renames Launch_Configuration;
   use type LC.Interrupt_Delivery;

   --  Where this driver maps the controller's register window.
   Register_Virtual : constant := 16#6000_0000_0000#;
   Page_Bytes       : constant := 4096;
   Four_GiB : constant := 2 ** 32;
   Link_Startup_Attempts : constant := 3;
   --  How long to sleep between polls while a polled request is in flight.
   Poll_Interval_Milliseconds : constant := 1;
   --  Safety wakeup ceiling when MSI completion interrupts are active (only
   --  needed to notice the 30 s SCSI command expiry if an interrupt is lost).
   Interrupt_Safety_Milliseconds : constant := 100;

   procedure Report (Label : Unsigned_32) is
      Ignored : MessageTag;
   begin
      Ignored := capSend
        (Startup.Ready,
         (tag => (label => Label, length => 0, protocol => 0, ipc => <>,
                  reserved => 0),
          authorityTag => 0, words => [others => 0], senderDomain => <>),
         Wait_Forever);
   end Report;

   --  Declines the controller after a failed stage was logged.
   procedure Decline is
      Ignored : Unsigned_64;
   begin
      UFS_Log.Summary (", controller declined");
      Report (CuBit.Driver_Readiness.Not_Present_Label);
      CuBit.Process_Calls.Exit_Process;
   end Decline;

   --  The registers that explain a failed enable, UIC command or list start.
   function Controller_State return String is
     (UFS_Log.Hex_Field ("hce", Unsigned_64 (Read (Controller_Enable)), 8) &
      UFS_Log.Hex_Field ("hcs", Unsigned_64 (Read (Controller_Status)), 8) &
      UFS_Log.Hex_Field ("is", Unsigned_64 (Read (Interrupt_Status)), 8));

   function UIC_Errors return String is
     (UFS_Log.Hex_Field ("uic", Unsigned_64 (Last_UIC_Result), 2) &
      UFS_Log.Hex_Field ("pa", Unsigned_64 (Read (UIC_Error_PHY_Adapter)), 8) &
      UFS_Log.Hex_Field ("dl", Unsigned_64 (Read (UIC_Error_Data_Link)), 8) &
      UFS_Log.Hex_Field ("nl", Unsigned_64 (Read (UIC_Error_Network)), 8) &
      UFS_Log.Hex_Field ("tl", Unsigned_64 (Read (UIC_Error_Transport)), 8) &
      UFS_Log.Hex_Field ("dme", Unsigned_64 (Read (UIC_Error_DME)), 8));

   function Step_Text (Result : Step_Result) return String is
     (case Result is
        when Step_Done      => "done",
        when Step_Timed_Out => "timeout",
        when Step_Failed    => "uic-error");

   --  DME_GET of a local attribute (zero if it fails).
   function Attribute (Item : UIC_Attribute) return Register_Value is
      Value : Register_Value;
      Result : Step_Result;
   begin
      UIC (DME_Get, Attribute_Argument (Item), 0, Value, Result);
      return (if Result = Step_Done then Value else 0);
   end Attribute;

   --  DME_PEER_GET of a peer attribute (zero if it fails).
   function Peer_Attribute (Item : UIC_Attribute) return Register_Value is
      Value : Register_Value;
      Result : Step_Result;
   begin
      UIC (DME_Peer_Get, Attribute_Argument (Item), 0, Value, Result);
      return (if Result = Step_Done then Value else 0);
   end Peer_Attribute;

   function Set_Attribute (Item : UIC_Attribute; Value : Register_Value) return Boolean is
      Ignored : Register_Value;
      Result  : Step_Result;
   begin
      UIC (DME_Set, Attribute_Argument (Item), Value, Ignored, Result);
      return Result = Step_Done;
   end Set_Attribute;

   --  Negotiate UniPro High-Speed Gear (up to HS-G3, Series B then Series A)
   --  over the connected lanes. Safe fallback: leaves the link in PWM-G1 if
   --  either endpoint reports maxhs=0 (e.g., QEMU) or refuses the shift.
   procedure Shift_High_Speed_Gear is
      Local_Max : constant Register_Value := Attribute (PA_Max_RX_HS_Gear);
      Peer_Max  : constant Register_Value := Peer_Attribute (PA_Max_RX_HS_Gear);
      TX_Lanes  : Register_Value := Attribute (PA_Connected_TX_Data_Lanes);
      RX_Lanes  : Register_Value := Attribute (PA_Connected_RX_Data_Lanes);
      TX_Gear   : Register_Value;
      RX_Gear   : Register_Value;
      Changed   : Boolean := False;
      UPMCRS    : Register_Value := 0;
      OK        : Boolean;

      function Try_Series (Series : Register_Value) return Boolean is
         Step_OK : Boolean;
      begin
         Step_OK := Set_Attribute (DME_FC0_Protection_Timeout, DL_FC0_Protection_Default);
         Step_OK := Step_OK and then Set_Attribute (DME_TC0_Replay_Timeout, DL_TC0_Replay_Default);
         Step_OK := Step_OK and then Set_Attribute (DME_AFC0_Req_Timeout, DL_AFC0_Req_Default);
         Step_OK := Step_OK and then Set_Attribute (PA_PWR_Mode_User_Data_0, DL_FC0_Protection_Default);
         Step_OK := Step_OK and then Set_Attribute (PA_PWR_Mode_User_Data_1, DL_TC0_Replay_Default);
         Step_OK := Step_OK and then Set_Attribute (PA_PWR_Mode_User_Data_2, DL_AFC0_Req_Default);
         Step_OK := Step_OK and then Set_Attribute (PA_TX_Termination, 1);
         Step_OK := Step_OK and then Set_Attribute (PA_RX_Termination, 1);
         Step_OK := Step_OK and then Set_Attribute (PA_Active_TX_Data_Lanes, TX_Lanes);
         Step_OK := Step_OK and then Set_Attribute (PA_Active_RX_Data_Lanes, RX_Lanes);
         Step_OK := Step_OK and then Set_Attribute (PA_TX_Gear, TX_Gear);
         Step_OK := Step_OK and then Set_Attribute (PA_RX_Gear, RX_Gear);
         Step_OK := Step_OK and then Set_Attribute (PA_HS_Series, Series);
         if not Step_OK then
            return False;
         end if;
         Acknowledge (UIC_Power_Mode_Status);
         if not Set_Attribute (PA_PWR_Mode, Fast_Mode_Both) then
            return False;
         end if;
         Wait_Power_Mode_Change (Changed, UPMCRS);
         return Changed;
      end Try_Series;
   begin
      if Local_Max = 0 or else Peer_Max = 0 or else TX_Lanes = 0 or else RX_Lanes = 0 then
         UFS_Log.Note ("power-mode stay=PWM" &
                       UFS_Log.Field ("host_hs", Unsigned_64 (Local_Max)) &
                       UFS_Log.Field ("peer_hs", Unsigned_64 (Peer_Max)));
         return;
      end if;
      if TX_Lanes > 2 then
         TX_Lanes := 2;
      end if;
      if RX_Lanes > 2 then
         RX_Lanes := 2;
      end if;
      RX_Gear := Register_Value'Min (Local_Max, Max_Safe_HS_Gear);
      TX_Gear := Register_Value'Min (Peer_Max, Max_Safe_HS_Gear);

      OK := Try_Series (HS_Series_B);
      if OK then
         UFS_Log.Note ("power-mode ok gear=HS-G" &
                       Decimal (Unsigned_64 (Attribute (PA_TX_Gear))) & "/G" &
                       Decimal (Unsigned_64 (Attribute (PA_RX_Gear))) &
                       " series=B lanes=" &
                       Decimal (Unsigned_64 (Attribute (PA_Active_TX_Data_Lanes))) & "/" &
                       Decimal (Unsigned_64 (Attribute (PA_Active_RX_Data_Lanes))));
         return;
      end if;

      OK := Try_Series (HS_Series_A);
      if OK then
         UFS_Log.Note ("power-mode ok gear=HS-G" &
                       Decimal (Unsigned_64 (Attribute (PA_TX_Gear))) & "/G" &
                       Decimal (Unsigned_64 (Attribute (PA_RX_Gear))) &
                       " series=A lanes=" &
                       Decimal (Unsigned_64 (Attribute (PA_Active_TX_Data_Lanes))) & "/" &
                       Decimal (Unsigned_64 (Attribute (PA_Active_RX_Data_Lanes))));
         return;
      end if;

      UFS_Log.Note ("power-mode fallback=PWM" &
                    UFS_Log.Hex_Field ("upmcrs", Unsigned_64 (UPMCRS), 2) &
                    UIC_Errors);
   end Shift_High_Speed_Gear;

   procedure Start_Link (Config : LC.Generic_PCI_Configuration; Up : out Boolean)
   is
      Value : Register_Value;
      Result : Step_Result := Step_Failed;
      LCC_Cleared : Boolean := False;
      Attempts : Natural := 0;
   begin
      Up := False;
      if UFS_Quirks.Disables_TX_LCC (Config.Vendor, Config.Device)
        and then Attribute (PA_Local_TX_LCC_Enable) /= 0
      then
         UIC (DME_Set, Attribute_Argument (PA_Local_TX_LCC_Enable), 0, Value,
              Result);
         LCC_Cleared := Result = Step_Done;
      end if;
      for Attempt in 1 .. Link_Startup_Attempts loop
         Attempts := Attempt;
         UIC (DME_Link_Startup, 0, 0, Value, Result);
         Up := Result = Step_Done
           and then (Read (Controller_Status) and Device_Present) /= 0;
         exit when Up;
      end loop;
      if not Up then
         UFS_Log.Failed
           (UFS_Log.Link_Up,
            (if Result = Step_Done then "no-device" else Step_Text (Result)),
            UFS_Log.Field ("tries", Unsigned_64 (Attempts)) & UIC_Errors &
            Controller_State);
         return;
      end if;
      --  Reading the UIC error registers clears what startup left there.
      Value := Read (UIC_Error_PHY_Adapter) or Read (UIC_Error_Data_Link);
      UFS_Log.Passed
        (UFS_Log.Link_Up,
         " lanes=" & Decimal (Unsigned_64 (Attribute (PA_Connected_TX_Data_Lanes))) &
         "/" & Decimal (Unsigned_64 (Attribute (PA_Connected_RX_Data_Lanes))) &
         " gear=PWM maxhs=" &
         Decimal (Unsigned_64 (Attribute (PA_Max_RX_HS_Gear))) &
         UFS_Log.Field ("tries", Unsigned_64 (Attempts)) &
         (if LCC_Cleared then " lcc=off" else ""));
   end Start_Link;

   function Delivery_Text (Item : LC.Interrupt_Delivery) return String is
     (case Item is
        when LC.Polled => "polled",
        when LC.Line   => "intx",
        when LC.MSI    => "msi",
        when LC.MSI_X  => "msix");

   --  bus:device.function from the routing ID.
   function Location_Text (Location : Unsigned_64) return String is
     (Hex (Location / 2 ** 8, 2) & ":" & Hex ((Location / 2 ** 3) mod 2 ** 5, 2)
      & "." & Hex (Location mod 2 ** 3, 1));

   Config : LC.Generic_PCI_Configuration;
   Configured, Mapped, Up, Ready : Boolean := False;
   Result : Step_Result;
   Caps : Controller_Capabilities;
   Raw_Capabilities, Raw_Version : Register_Value;
   Version_Info : Interface_Version;
   Device : UFS_Identify.Identity;
   Progressed : Boolean;
   IRQ : CuBit.Device_Interrupts.Receiver := CuBit.Device_Interrupts.No_Receiver;
   IRQ_Enabled : Boolean := False;
   Ignored_IRQ : Unsigned_64;
   pragma Unreferenced (Ignored_IRQ);
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   --  Stop (devmgr's, at shutdown): nothing to finish; the runtime ends
   --  the process when a receive returns it (CuBit.Messages).
   CuBit.Messages.Exit_On_Stop;
   CuBit.Busy_Poll.Calibrate;
   CuBit.Launch_Configurations.Get (Config, Configured);
   if not Configured or else Config.Window_Total < 1
     or else Config.Windows (1).Bytes < Register_Block_Bytes
     or else Config.DMA.Bytes < UFS_Layout.Region_Bytes
     or else Config.DMA_Virtual = 0
   then
      UFS_Log.Failed
        (UFS_Log.Identify, "launch-config",
         UFS_Log.Field ("valid", Boolean'Pos (Configured)) &
         UFS_Log.Field ("windows", Unsigned_64 (Config.Window_Total)) &
         UFS_Log.Hex_Field ("dma", Config.DMA.Bytes, 8));
      Decline;
      return;
   end if;

   Mapped := CuBit.Handles.Devices.Map_Device
     (Startup.Registers, Config.Windows (1).First, Register_Virtual,
      (Config.Windows (1).Bytes + Page_Bytes - 1) / Page_Bytes,
      Read_Only => False);
   if not Mapped then
      UFS_Log.Failed (UFS_Log.Identify, "map-refused",
                      UFS_Log.Hex_Field ("bar0", Config.Windows (1).First, 12));
      Decline;
      return;
   end if;
   Attach (To_Address (Register_Virtual),
           To_Address (Integer_Address (Config.DMA_Virtual)), Config.DMA.First);

   Raw_Capabilities := Read (Capabilities);
   Raw_Version := Read (Version);
   Caps := Decode_Capabilities (Raw_Capabilities);
   Version_Info := Decode_Version (Raw_Version);
   declare
      Identity : constant String :=
        " pci=" & Hex (Config.Vendor, 4) & ":" & Hex (Config.Device, 4) &
        UFS_Log.Hex_Field ("rev", Config.Revision, 2) &
        " at=" & Location_Text (Config.Location) &
        " bar0=" & Size (Config.Windows (1).Bytes) &
        " irq=" & Delivery_Text (Config.Delivery) &
        " ufshci=" & Decimal (Unsigned_64 (Version_Info.Major)) & "." &
        Decimal (Unsigned_64 (Version_Info.Minor)) &
        " slots=" & Decimal (Unsigned_64 (Caps.Transfer_Slots)) & "/" &
        Decimal (Unsigned_64 (Caps.Task_Slots)) &
        UFS_Log.Field ("dma64", Boolean'Pos (Caps.Addressing_64)) &
        UFS_Log.Hex_Field ("cap", Unsigned_64 (Raw_Capabilities), 8) &
        UFS_Log.Hex_Field ("ver", Unsigned_64 (Raw_Version), 8);
   begin
      if not Supported (Version_Info) then
         UFS_Log.Failed (UFS_Log.Identify, "ufshci-too-old", Identity);
         Decline;
         return;
      elsif Caps.Transfer_Slots < UFS_Layout.Driver_Slots then
         UFS_Log.Failed (UFS_Log.Identify, "too-few-slots", Identity);
         Decline;
         return;
      elsif not Caps.Addressing_64
        and then Config.DMA.First + Config.DMA.Bytes > Four_GiB
      then
         UFS_Log.Failed (UFS_Log.Identify, "dma-above-4g",
                         Identity & UFS_Log.Hex_Field ("dma", Config.DMA.First, 12));
         Decline;
         return;
      end if;
      UFS_Log.Passed (UFS_Log.Identify, Identity);
   end;

   Enable (Result);
   if Result /= Step_Done then
      UFS_Log.Failed (UFS_Log.Enable, Step_Text (Result), Controller_State);
      Decline;
      return;
   end if;
   UFS_Log.Passed (UFS_Log.Enable);
   Start_Link (Config, Up);
   if not Up then
      Decline;
      return;
   end if;
   Start_Lists (Result);
   if Result /= Step_Done then
      UFS_Log.Failed (UFS_Log.Lists, Step_Text (Result), Controller_State);
      Decline;
      return;
   end if;
   UFS_Log.Passed (UFS_Log.Lists);

   --  Keep IE masked during bring-up (all bring-up commands spin directly on
   --  UTRLDBR / IS); enable MSI completion interrupts once serving begins.
   Enable_Interrupts (0);
   Acknowledge (Pending_Interrupts);
   Report (CuBit.Driver_Readiness.Ready_Label);

   UFS_Identify.Identify (Device, Ready);
   if Ready then
      Shift_High_Speed_Gear;
      UFS_Identify.Report_Partitions (Device);
      UFS_Service.Start (Device);
      if Startup.Completion.Present
        and then Config.Delivery in LC.MSI | LC.MSI_X
      then
         IRQ := CuBit.Device_Interrupts.Open
           (Startup.Completion.Value, Bind_To_Thread => True);
         if CuBit.Device_Interrupts.Is_Open (IRQ) then
            Acknowledge (Pending_Interrupts);
            Enable_Interrupts (Handled_Interrupts (Version_Info));
            IRQ_Enabled := True;
         end if;
      end if;
      UFS_Log.Summary (", serving lun " & Decimal (Unsigned_64 (Device.Unit)) &
                       ", writes by grant, " &
                       (if IRQ_Enabled then "irq=" & Delivery_Text (Config.Delivery)
                        else "polled"));
   else
      UFS_Log.Summary (", nothing served");
   end if;

   CuBit.Handles.IPC.Accept_Handles (4);
   loop
      --  Drain the thread-bound IRQ notification and acknowledge pending IS
      --  bits BEFORE polling UTRLDBR, so any completion after Poll cannot lose
      --  its MSI wakeup edge before Wait_For_Work sleeps.
      if IRQ_Enabled then
         Ignored_IRQ := CuBit.Device_Interrupts.Poll (IRQ);
      end if;
      declare
         Sources : constant Register_Value :=
           Pending_Interrupts and Handled_Interrupts (Version_Info);
      begin
         if Sources /= 0 then
            Acknowledge (Sources);
            if (Sources and Fatal_Errors (Version_Info)) /= 0 then
               UFS_Log.Note ("fatal error" &
                             UFS_Log.Hex_Field ("is", Unsigned_64 (Sources), 8));
            end if;
         end if;
      end;
      UFS_Service.Poll (Progressed);
      if not Progressed then
         UFS_Service.Wait_For_Work
           (if not UFS_Service.Outstanding then Wait_Forever
            elsif IRQ_Enabled then Deadline_After (Interrupt_Safety_Milliseconds)
            else Deadline_After (Poll_Interval_Milliseconds));
         --  Kernel notices (a Stop among them) are read, not left to wake
         --  the wait again at once.
         CuBit.Process_Events.Serve_Defaults;
      end if;
   end loop;
end Main;
