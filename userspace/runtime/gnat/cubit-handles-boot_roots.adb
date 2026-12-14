------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Handles.Boot_Roots - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Bootstrap_Client;
with CuBit.Handles.Kernel;
with CuBit.Launch_Configurations;

package body CuBit.Handles.Boot_Roots is

   package K renames CuBit.Handles.Kernel;

   function Get return Roots is
      Configuration : Launch_Configuration.Device_Manager_Configuration;
      Valid : Boolean;
      Result : Roots;
   begin
      CuBit.Launch_Configurations.Get (Configuration, Valid);
      if not Valid then
         return Result;
      end if;
      declare
         H : Launch_Configuration.Device_Manager_Handles renames Configuration.Handles;
      begin
         Result :=
           (Valid             => True,
            Self              => K.To_Endpoint (H.Self),
            Self_Process      => K.To_Process (H.Self_Process),
            Self_Recv         => H.Self_Recv,
            Self_Grantable    => K.To_Endpoint (H.Self_Grantable),
            Process_Root      => K.To_Process (H.Process_Root),
            PCI_Ports         => K.To_IO_Ports (H.PCI_Ports),
            Registration      => K.To_Notification (H.Registration),
            Vector_Authority  => K.To_Interrupt (H.Vector_Authority),
            IO_Ports_Root     => K.To_IO_Ports (H.IO_Ports),
            Legacy_Interrupts => K.To_Interrupt (H.Legacy_Interrupts),
            Notifications     => K.To_Notification (H.Notifications),
            Scheduling_Root   => K.To_Scheduling (H.Scheduling),
            Firmware_Snapshot_Root => K.To_Firmware_Snapshot (H.Firmware_Snapshot),
            Platform_Power_Root    => K.To_Platform_Power (H.Platform_Power),
            Trace_Root             => K.To_Trace (H.Trace),
            Process_List_Root      => K.To_Process_Listing (H.Process_List),
            Test_Console_Root      => K.To_Test_Console (H.Test_Console),
            VM_Create_Root         => K.To_VM_Create (H.VM_Create),
            Domain_Root            => K.To_Domain (H.Domain_Root),
            Kernel_Upgrade_Root    => K.To_Kernel_Upgrade (H.Kernel_Upgrade),
            Count             => Root_Count (Configuration.Device_Roots),
            Firmware_Count    => Root_Count (Configuration.Firmware_Roots));
      end;
      return Result;
   end Get;

   function Device_Root (R : Roots; I : Root_Index) return Device_Memory is
     (K.To_Device_Memory
        (CuBit.Launch_Configurations.Root_Word (Launch_Configuration.Device_Root_Word (I))));

   function Firmware_Root (R : Roots; I : Root_Index) return Device_Memory is
     (K.To_Device_Memory
        (CuBit.Launch_Configurations.Root_Word
           (Launch_Configuration.Firmware_Root_Word
              (Launch_Configuration.Root_Count (R.Count), I))));

   function Process_Manager return Launcher_Handles is
      Configuration : Launch_Configuration.Process_Manager_Configuration;
      Valid : Boolean;
   begin
      CuBit.Launch_Configurations.Get (Configuration, Valid);
      if not Valid then
         return (others => <>);
      end if;
      declare
         H : Launch_Configuration.Process_Manager_Handles renames Configuration.Handles;
         Words : CuBit.Bootstrap_Client.Word_Array (1 .. 22) :=
           [1  => H.Self_Grantable,
            2  => H.Process_Root,
            3  => H.Registration,
            4  => H.Notifications,
            5  => H.Filesystem,
            6  => H.Config,
            7  => H.Netstack,
            8  => H.Network_Policy,
            9  => H.Mixer,
            10 => H.Device_Manager,
            11 => H.Ready,
            12 => H.Framebuffer,
            13 => H.Device_Inspection,
            14 => H.Firmware_Snapshot,
            15 => H.Platform_Power,
            16 => H.Trace,
            17 => H.Process_List,
            18 => H.Test_Console,
            19 => H.VM_Create,
            20 => H.Scheduling,
            21 => H.Domain_Root,
            22 => H.Kernel_Upgrade];
         OK : Boolean;
      begin
         CuBit.Bootstrap_Client.Receive_Words (H.Self_Recv, Words, OK);
         if not OK then
            return (others => <>);
         end if;
         return
           (Valid          => True,
            Self           => K.To_Endpoint (H.Self),
            Self_Process   => K.To_Process (H.Self_Process),
            Self_Recv      => H.Self_Recv,
            Self_Grantable => K.To_Endpoint (Words (1)),
            Process_Root   => K.To_Process (Words (2)),
            Registration   => K.To_Notification (Words (3)),
            Notifications  => K.To_Notification (Words (4)),
            Filesystem     => K.To_Endpoint (Words (5)),
            Config         => K.To_Endpoint (Words (6)),
            Netstack       => K.To_Endpoint (Words (7)),
            Network_Policy => K.To_Endpoint (Words (8)),
            Mixer          => K.To_Endpoint (Words (9)),
            Device_Manager => K.To_Endpoint (Words (10)),
            Ready          => K.To_Endpoint (Words (11)),
            Framebuffer    => K.To_Device_Memory (Words (12)),
            Device_Inspection => K.To_Endpoint (Words (13)),
            Firmware_Snapshot_Reader => K.To_Firmware_Snapshot (Words (14)),
            Platform_Power_Object    => K.To_Platform_Power (Words (15)),
            Trace_Object             => K.To_Trace (Words (16)),
            Process_List_Object      => K.To_Process_Listing (Words (17)),
            Test_Console_Object      => K.To_Test_Console (Words (18)),
            VM_Create_Authority      => K.To_VM_Create (Words (19)),
            Program_Scheduling       => K.To_Scheduling (Words (20)),
            Domain_Authority         => K.To_Domain (Words (21)),
            Kernel_Upgrade_Authority => K.To_Kernel_Upgrade (Words (22)));
      end;
   end Process_Manager;

end CuBit.Handles.Boot_Roots;
