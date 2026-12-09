------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Device and service authority by handle (CAP-002): mapping device
--  memory, port I/O, registering a service role, publishing events,
--  real-time reservations and boot-timeline milestones.
------------------------------------------------------------------------------
pragma Ada_2022;
with System_Publications;

package CuBit.Handles.Devices is

   --  Map Pages device pages at Physical to Virtual in this process; Region
   --  must cover them (read-write unless Read_Only; uncached unless
   --  Write_Combining; 4 KiB pages unless Large_Pages, which requires 2 MiB
   --  alignment and a multiple of 512 pages). True on success.
   function Map_Device
     (Region : Device_Memory; Physical, Virtual, Pages : Unsigned_64;
      Read_Only       : Boolean;
      Write_Combining : Boolean := False;
      Large_Pages     : Boolean := False) return Boolean;

   --  Map the boot framebuffer, which Region must cover: the address it
   --  is mapped at, or Unsigned_64'Last when refused.
   function Map_Framebuffer (Region : Device_Memory) return Unsigned_64;

   --  Port I/O through Ports (which must cover the access). Reads return the
   --  value, or Unsigned_64'Last when refused; writes return True on success.
   function In_8 (Ports : IO_Ports; Port : Unsigned_16) return Unsigned_64;
   function In_16 (Ports : IO_Ports; Port : Unsigned_16) return Unsigned_64;
   function In_32 (Ports : IO_Ports; Port : Unsigned_16) return Unsigned_64;
   function Out_8 (Ports : IO_Ports; Port : Unsigned_16; Value : Unsigned_8) return Boolean;
   function Out_16 (Ports : IO_Ports; Port : Unsigned_16; Value : Unsigned_16) return Boolean;
   function Out_32 (Ports : IO_Ports; Port : Unsigned_16; Value : Unsigned_32) return Boolean;

   --  Publish this process's identity for a service role; Authority (Write)
   --  covers it. This process's identity word, or Unsigned_64'Last.
   function Register (Role : Unsigned_64; Authority : Notification) return Unsigned_64;

   --  Map the kernel log ring and device-memory diagnostics page into the
   --  logstore process; Authority (Write) must cover Role_Logstore.
   function Map_Logstore (Authority : Notification) return Boolean;

   --  Publish Word as Value through the kernel; Authority (Write) must cover
   --  the value's publisher role (Role_Clock or Role_Devmgr).
   function Publish
     (Authority : Notification;
      Value     : System_Publications.Published_Value;
      Word      : Unsigned_64) return Boolean;

   --  SET_LATENCY_CONTRACT for the real-time class: the reservation Authority
   --  covers. 0, or Unsigned_64'Last.
   function Reserve_Realtime
     (Period_Us, Budget_Us, Flags : Unsigned_64; Authority : Scheduling) return Unsigned_64;

   --  SET_LATENCY_CONTRACT for the interactive class (docs/scheduler.md
   --  §4): Budget_Us every Period_Us, as Authority covers, pays for the
   --  urgent turns this thread lends the threads its IPC wakes (the input
   --  path: input source, Desktop, the focused app). The thread itself runs
   --  by ordinary deadline. 0, or Unsigned_64'Last.
   --  Flags: Latency_Contract_ABI's (Input_Wakes_Only for a driver that
   --  serves more than input: only its input wakes lend).
   function Reserve_Interactive
     (Period_Us, Budget_Us : Unsigned_64; Authority : Scheduling;
      Flags : Unsigned_64 := 0) return Unsigned_64;

   --  Mark a boot milestone (docs/boot-timeline.md, Boot_Timeline_Layout):
   --  a Call on the owner role's notification handle. True when the kernel
   --  answered Marked. (The timeline itself is a granted publication.)
   function Mark_Milestone (Milestone : Unsigned_64; Authority : Notification)
     return Boolean;

end CuBit.Handles.Devices;
