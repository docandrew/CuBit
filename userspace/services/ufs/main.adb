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
--  block write grant (UFS_Service) on CuBit.Foundation.Block_Driver.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Block_Requests;
with CuBit.Block_Work;
with CuBit.Device_Identities;
with CuBit.Device_Interrupts;
with CuBit.Foundation;
with CuBit.Foundation.Block_Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.Handles;
with CuBit.Handles.Devices;
with CuBit.Launch_Configurations;
with Launch_Configuration;
with Startup;
with UFSHCI; use UFSHCI;
with UFS_Controller; use UFS_Controller;
with UFS_Identify;
with UFS_Layout;
with UFS_Log;
with UFS_Quirks;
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
   Poll_Interval_Milliseconds : constant CuBit.Foundation.Milliseconds := 1;
   --  Safety wakeup ceiling when MSI completion interrupts are active (only
   --  needed to notice the 30 s SCSI command expiry if an interrupt is lost).
   Interrupt_Safety_Milliseconds : constant CuBit.Foundation.Milliseconds := 100;

   Version_Info      : Interface_Version;
   Hardware_Attached : Boolean := False;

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
      Value  : Register_Value;
      Result : Step_Result;
   begin
      UIC (DME_Get, Attribute_Argument (Item), 0, Value, Result);
      return (if Result = Step_Done then Value else 0);
   end Attribute;

   --  DME_PEER_GET of a peer attribute (zero if it fails).
   function Peer_Attribute (Item : UIC_Attribute) return Register_Value is
      Value  : Register_Value;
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
      Value       : Register_Value;
      Result      : Step_Result := Step_Failed;
      LCC_Cleared : Boolean := False;
      Attempts    : Natural := 0;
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

   procedure Probe_And_Init
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive;
      State     : out CuBit.Block_Requests.Device_State;
      Identity  : out CuBit.Device_Identities.Identity)
   is
      Config           : LC.Generic_PCI_Configuration;
      Configured       : Boolean := False;
      Mapped           : Boolean := False;
      Up               : Boolean := False;
      Ready            : Boolean := False;
      Result           : Step_Result;
      Caps             : Controller_Capabilities;
      Raw_Capabilities : Register_Value;
      Raw_Version      : Register_Value;
      Device           : UFS_Identify.Identity;
      IRQ_Enabled      : Boolean := False;

      procedure Log_Decline is
      begin
         UFS_Log.Summary (", controller declined");
      end Log_Decline;
   begin
      Present   := False;
      IRQ       := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;
      State     := (Presence => CuBit.Block_Requests.Faulted);
      Identity  := CuBit.Device_Identities.No_Identity;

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
         Log_Decline;
         return;
      end if;

      Mapped := CuBit.Handles.Devices.Map_Device
        (Startup.Registers, Config.Windows (1).First, Register_Virtual,
         (Config.Windows (1).Bytes + Page_Bytes - 1) / Page_Bytes,
         Read_Only => False);
      if not Mapped then
         UFS_Log.Failed (UFS_Log.Identify, "map-refused",
                         UFS_Log.Hex_Field ("bar0", Config.Windows (1).First, 12));
         Log_Decline;
         return;
      end if;

      Attach (To_Address (Register_Virtual),
              To_Address (Integer_Address (Config.DMA_Virtual)), Config.DMA.First);
      Hardware_Attached := True;

      Raw_Capabilities := Read (Capabilities);
      Raw_Version      := Read (Version);
      Caps             := Decode_Capabilities (Raw_Capabilities);
      Version_Info     := Decode_Version (Raw_Version);
      declare
         Identity_Text : constant String :=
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
            UFS_Log.Failed (UFS_Log.Identify, "ufshci-too-old", Identity_Text);
            Log_Decline;
            return;
         elsif Caps.Transfer_Slots < UFS_Layout.Driver_Slots then
            UFS_Log.Failed (UFS_Log.Identify, "too-few-slots", Identity_Text);
            Log_Decline;
            return;
         elsif not Caps.Addressing_64
           and then Config.DMA.First + Config.DMA.Bytes > Four_GiB
         then
            UFS_Log.Failed (UFS_Log.Identify, "dma-above-4g",
                            Identity_Text & UFS_Log.Hex_Field ("dma", Config.DMA.First, 12));
            Log_Decline;
            return;
         end if;
         UFS_Log.Passed (UFS_Log.Identify, Identity_Text);
      end;

      Enable (Result);
      if Result /= Step_Done then
         UFS_Log.Failed (UFS_Log.Enable, Step_Text (Result), Controller_State);
         Log_Decline;
         return;
      end if;
      UFS_Log.Passed (UFS_Log.Enable);

      Start_Link (Config, Up);
      if not Up then
         Log_Decline;
         return;
      end if;

      Start_Lists (Result);
      if Result /= Step_Done then
         UFS_Log.Failed (UFS_Log.Lists, Step_Text (Result), Controller_State);
         Log_Decline;
         return;
      end if;
      UFS_Log.Passed (UFS_Log.Lists);

      --  Keep IE masked during bring-up (all bring-up commands spin directly on
      --  UTRLDBR / IS); enable MSI completion interrupts once serving begins.
      Enable_Interrupts (0);
      Acknowledge (Pending_Interrupts);

      UFS_Identify.Identify (Device, Ready);
      if Ready then
         Shift_High_Speed_Gear;
         UFS_Identify.Report_Partitions (Device);
         UFS_Service.Configure (Device, State, Identity);
         if Startup.Completion.Present
           and then Config.Delivery in LC.MSI | LC.MSI_X
           and then CuBit.Device_Interrupts.Block_Of (Startup.Completion.Value).Valid
         then
            IRQ := Startup.Completion.Value;
            IRQ_Count := 1;
            Acknowledge (Pending_Interrupts);
            Enable_Interrupts (Handled_Interrupts (Version_Info));
            IRQ_Enabled := True;
         end if;
         UFS_Log.Summary (", serving lun " & Decimal (Unsigned_64 (Device.Unit)) &
                          ", writes by grant, " &
                          (if IRQ_Enabled then "irq=" & Delivery_Text (Config.Delivery)
                           else "polled"));
      else
         UFS_Log.Summary (", nothing served");
      end if;

      Present := True;
   end Probe_And_Init;

   procedure On_IRQ
     (Bits : Unsigned_64;
      Done : in out Boolean)
   is
      pragma Unreferenced (Bits, Done);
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
   end On_IRQ;

   procedure Quiesce is
   begin
      if Hardware_Attached then
         Enable_Interrupts (0);
         Acknowledge (Pending_Interrupts);
      end if;
   end Quiesce;

   package Driver is new CuBit.Foundation.Block_Driver
     (Slot                      => UFS_Layout.Slot,
      Writes                    => CuBit.Block_Work.Write_Grant_Required,
      Deadline_Microseconds     => UFS_Service.Command_Microseconds,
      Service_Role              => CuBit.Foundation.No_Role,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Deliver_Control_Events    => False,
      Readiness                 => CuBit.Foundation.Lifecycle.Immediate_Zero_Word,
      Missing_Policy            => CuBit.Foundation.Lifecycle.Exit_On_Missing,
      Configure_Mode            => CuBit.Foundation.Lifecycle.No_Configure_Handshake,
      Poll_Interval_Ms          => Poll_Interval_Milliseconds,
      IRQ_Safety_Ms             => Interrupt_Safety_Milliseconds,
      Probe_And_Init            => Probe_And_Init,
      On_IRQ                    => On_IRQ,
      Post                      => UFS_Service.Post,
      Finished                  => UFS_Service.Finished,
      Collect                   => UFS_Service.Collect,
      Cancel                    => UFS_Service.Cancel,
      Note                      => UFS_Service.Note,
      Quiesce                   => Quiesce);
begin
   Driver.Run (Devmgr => Startup.Ready);
end Main;
