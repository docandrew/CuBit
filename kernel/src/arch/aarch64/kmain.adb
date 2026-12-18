-------------------------------------------------------------------------------
-- CuBitOS — AArch64 Kernel Entry Point, SMP PSCI Bring-up, & Milestone 2 Test
--
-- Copyright (C) 2019-2026 Jon Andrew
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma Warnings (Off);
with System.Secondary_Stack;
pragma Warnings (On);

with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;

with AArch64_Exceptions;
pragma Unreferenced (AArch64_Exceptions);
with acpi;
with Boot_Diagnostics;
with Boot_Info;
with Boot_Reclaim;
with Boot_Timeline;
with Boot_Timeline_Layout;
with Boot_Timer_Setup;
with BootAllocator;
with BuddyAllocator;
with Build;
with Capability_ABI;
with Config;
with CPU_Power;
with CPU_Topology;
with CPU_Topology.Boot;
with CuBit_Boot_Info;
with GICv3;
with Interrupt_Lines;
with Interrupts;
with IPC_Labels;
with IPI;
with Kernel_Crypto;
with Kernel_Log_Mapping;
with Kernel_Note;
pragma Unreferenced (Kernel_Note);
with Kernel_Upgrade;
with Kernel_Window;
with Lapic;
with Last_Chance_Handler;
pragma Unreferenced (Last_Chance_Handler);
with Mem_mgr;
with MemoryAreas;
with Firmware_Frames;
with Firmware_Tables;
with Modules;
with PerCPUData;
with PL011;
with Process;
with Process.Domains;
with Process.Reports;
with Process_Capabilities;
with Process_Event_ABI;
with Process_Frames;
with Process_Identities;
with Process_Launch;
with Process_Pool;
with PSCI;
with Scheduler;
with Scheduler_Alarm;
with Serial;
with Services.Idle;
with Spinlocks;
with StoragePools;
with Syscall;
pragma Unreferenced (Syscall);
with TextIO; use TextIO;
with Time;
with Timer;
with TLB_Context;
with TLB_Shootdown;
with User_Wait;
with Util;
with Virtmem;
with VM_Objects;
with x86;

package body kmain is
   use type System.Address;

   NoACPIException : exception;

   bootMemoryAreas   : Boot_Info.Boot_Memory_Map;
   bootAllocationMap : Firmware_Frames.Region_Array (bootMemoryAreas'Range);

   --  AP startup shared symbols in boot.S
   AP_Entry_Sym : Util.Symbol
     with Import, Convention => C, External_Name => "ap_entry";

   AP_TTBR0_Phys : Unsigned_64
     with Import, Volatile, Convention => C, External_Name => "aarch64_ap_ttbr0_phys";
   AP_TTBR1_Phys : Unsigned_64
     with Import, Volatile, Convention => C, External_Name => "aarch64_ap_ttbr1_phys";
   AP_MAIR_Val : Unsigned_64
     with Import, Volatile, Convention => C, External_Name => "aarch64_ap_mair";
   AP_TCR_Val : Unsigned_64
     with Import, Volatile, Convention => C, External_Name => "aarch64_ap_tcr";

   procedure Clean_DCache_PoC (Addr : System.Address; Len : Unsigned_64)
     with Import, Convention => C, External_Name => "aarch64_clean_dcache_poc";

   procedure Flush_ICache_All
     with Import, Convention => C, External_Name => "aarch64_flush_icache_all";

   procedure Enable_EL0_Timer_Access is
   begin
      --  Permit EL0 reads of CNTPCT_EL0 / CNTVCT_EL0 / CNTFRQ_EL0 on this PE.
      Asm ("mrs x9, cntkctl_el1" & ASCII.LF &
           "orr x9, x9, #3"      & ASCII.LF &
           "msr cntkctl_el1, x9" & ASCII.LF &
           "isb",
           Clobber  => "x9",
           Volatile => True);
   end Enable_EL0_Timer_Access;

   function Read_MAIR_EL1 return Unsigned_64 is
      V : Unsigned_64;
   begin
      Asm ("mrs %0, mair_el1", Outputs => Unsigned_64'Asm_Output ("=r", V), Volatile => True);
      return V;
   end Read_MAIR_EL1;

   function Read_TCR_EL1 return Unsigned_64 is
      V : Unsigned_64;
   begin
      Asm ("mrs %0, tcr_el1", Outputs => Unsigned_64'Asm_Output ("=r", V), Volatile => True);
      return V;
   end Read_TCR_EL1;

   function Read_TTBR1_EL1 return Unsigned_64 is
      V : Unsigned_64;
   begin
      Asm ("mrs %0, ttbr1_el1", Outputs => Unsigned_64'Asm_Output ("=r", V), Volatile => True);
      return V;
   end Read_TTBR1_EL1;

   ---------------------------------------------------------------------------
   --  Milestone 2 Built-In Self-Test (runs when no init.img is loaded)
   ---------------------------------------------------------------------------
   Expected_SMP_CPUs : Natural := 1;

   Worker_Run_Counts : array (1 .. 2) of Unsigned_64 := [others => 0]
     with Atomic_Components;
   Worker_Stop : Boolean := False with Atomic;

   AP_Checkin_Count : array (1 .. Config.MAX_SMP_CPUS - 1) of Unsigned_64 := [others => 0]
     with Atomic_Components;

   procedure Sched_Worker_1 is
   begin
      while not Worker_Stop loop
         Worker_Run_Counts (1) := Worker_Run_Counts (1) + 1;
         Process.yield;
      end loop;
      loop
         Process.sleep (1_000 * Time.Milliseconds);
      end loop;
   end Sched_Worker_1;

   procedure Sched_Worker_2 is
   begin
      while not Worker_Stop loop
         Worker_Run_Counts (2) := Worker_Run_Counts (2) + 1;
         Process.yield;
      end loop;
      loop
         Process.sleep (1_000 * Time.Milliseconds);
      end loop;
   end Sched_Worker_2;

   procedure AP_SGI_Worker is
      My_CPU : constant Natural := PerCPUData.getCPUNumber;
   begin
      if My_CPU in AP_Checkin_Count'Range then
         AP_Checkin_Count (My_CPU) := AP_Checkin_Count (My_CPU) + 1;
      end if;
      loop
         Process.sleep (1_000 * Time.Milliseconds);
      end loop;
   end AP_SGI_Worker;

   --  Embedded EL0 Server Stub (x0 = selfRecvHandle):
   --    1) SYSCALL_REPLY_RECV (No_Reply_In_Registers=4, recv=x0)
   --    2) Verify received word0 (x3) == 16#CAFE# (else brk #0)
   --    3) SYSCALL_REPLY_RECV (Reply_Current_In_Registers=3, reply w0=16#5AFE#)
   --    4) SYSCALL_EXIT (0)
   type Server_Stub_Code is array (1 .. 26) of Unsigned_32;
   Server_Stub : aliased constant Server_Stub_Code :=
     [16#AA00_03E1#, 16#D280_0080#, 16#D280_0002#, 16#D280_0003#,
      16#D280_0004#, 16#D280_0005#, 16#D280_0006#, 16#D280_0068#,
      16#D400_0001#, 16#D299_5FC9#, 16#EB09_007F#, 16#5400_0040#,
      16#D420_0000#, 16#D280_0060#, 16#D280_0001#, 16#D280_0022#,
      16#D28B_5FC3#, 16#D280_0004#, 16#D280_0005#, 16#D280_0006#,
      16#D280_0068#, 16#D400_0001#, 16#D280_0000#, 16#D280_00E8#,
      16#D400_0001#, 16#1400_0000#];

   --  Embedded EL0 Client Stub (x0 = sendHandle):
   --    1) SYSCALL_CALL (Call_In_Registers=1, w0=16#CAFE#)
   --    2) Verify reply word0 (x2) == 16#5AFE# (else brk #0)
   --    3) SYSCALL_YIELD
   --    4) SYSCALL_EXIT (0)
   type Client_Stub_Code is array (1 .. 18) of Unsigned_32;
   Client_Stub : aliased constant Client_Stub_Code :=
     [16#D280_0021#, 16#D280_0022#, 16#D299_5FC3#, 16#D280_0004#,
      16#D280_0005#, 16#D280_0006#, 16#D280_0028#, 16#D400_0001#,
      16#D28B_5FC9#, 16#EB09_005F#, 16#5400_0040#, 16#D420_0000#,
      16#D280_0108#, 16#D400_0001#, 16#D280_0000#, 16#D280_00E8#,
      16#D400_0001#, 16#1400_0000#];

   procedure Fail_M2 (Reason : String) with No_Return is
   begin
      TextIO.stopAsynchronous;
      println ("AARCH64-MILESTONE-2: FAIL (" & Reason & ")");
      Boot_Diagnostics.Emergency (System.Null_Address, "M2 FAIL: " & Reason);
      if Build.Verbose_Boot_Screen and then Boot_Info.Has_Graphics then
         loop
            x86.cli;
            x86.halt;
         end loop;
      end if;
      PSCI.System_Off;
   end Fail_M2;

   procedure Milestone2_Self_Test is
      use type Process.Page_Allocation_Result;
      use type Process_Launch.Termination_Kind;
   begin
      println ("M2 Self-Test: starting...");

      --  1. BuddyAllocator alloc/free (order 0 and order 2)
      declare
         A0, A2 : System.Address := System.Null_Address;
      begin
         BuddyAllocator.alloc (0, A0);
         BuddyAllocator.alloc (2, A2);
         if A0 = BuddyAllocator.NO_BLOCK_AVAILABLE or else
            A2 = BuddyAllocator.NO_BLOCK_AVAILABLE
         then
            Fail_M2 ("BuddyAllocator.alloc");
         end if;
         declare
            W0 : Unsigned_64 with Import, Volatile, Address => A0;
            W2 : Unsigned_64 with Import, Volatile, Address => A2;
         begin
            W0 := 16#1122_3344_5566_7788#;
            W2 := 16#AABB_CCDD_EEFF_0011#;
            if W0 /= 16#1122_3344_5566_7788# or else
               W2 /= 16#AABB_CCDD_EEFF_0011#
            then
               Fail_M2 ("BuddyAllocator RW check");
            end if;
         end;
         BuddyAllocator.free (0, A0);
         BuddyAllocator.free (2, A2);
         println ("M2 Self-Test [1/5]: BuddyAllocator alloc/free OK");
      end;

      --  2. Virtmem 4-level map/unmap + Kernel_Window
      declare
         P4_Phys   : Virtmem.PhysAddress := 0;
         Data_Phys : Virtmem.PhysAddress := 0;
         Test_VA   : constant Virtmem.VirtAddress := 16#0000_0000_2000_0000#;
         Magic_In  : aliased constant Unsigned_64 := 16#CAFE_BABE_A640_0002#;
         OK        : Boolean := False;
         Walked    : Virtmem.PhysAddress;
         Win_Addr  : System.Address;
         procedure mapPage is new Virtmem.mapPage (BuddyAllocator.allocFrame);
         procedure freeP4  is new Virtmem.deleteP4 (BuddyAllocator.freeFrame);
      begin
         BuddyAllocator.allocFrame (P4_Phys);
         BuddyAllocator.allocFrame (Data_Phys);
         if P4_Phys = 0 or else Data_Phys = 0 then
            Fail_M2 ("Virtmem frame alloc");
         end if;
         declare
            Ignore : System.Address;
            pragma Unreferenced (Ignore);
            P4_Tbl : Virtmem.P4 with Import, Address => Virtmem.P2Va (P4_Phys);
         begin
            Ignore := Util.memset (Virtmem.P2Va (P4_Phys), 0, Virtmem.PAGE_SIZE);
            Kernel_Window.Write
              (Process_Frames.Make (Unsigned_64 (Data_Phys)), 0,
               Magic_In'Address, 8);
            mapPage (Data_Phys, Test_VA, Virtmem.PG_USERDATA, P4_Tbl, OK);
            if not OK then
               Fail_M2 ("Virtmem.mapPage");
            end if;
            Walked := Virtmem.tableWalk (Test_VA, P4_Tbl);
            if Walked /= Data_Phys then
               Fail_M2 ("Virtmem.tableWalk mismatch");
            end if;
            Kernel_Window.Open (Process_Frames.Make (Unsigned_64 (Data_Phys)), Win_Addr);
            declare
               Read_Back : Unsigned_64 with Import, Volatile, Address => Win_Addr;
            begin
               if Read_Back /= Magic_In then
                  Kernel_Window.Close;
                  Fail_M2 ("Kernel_Window readback");
               end if;
            end;
            Kernel_Window.Close;
            Virtmem.unmapPage (Test_VA, P4_Tbl, OK);
            if not OK or else Virtmem.tableWalk (Test_VA, P4_Tbl) /= 0 then
               Fail_M2 ("Virtmem.unmapPage");
            end if;
            freeP4 (P4_Tbl);
         end;
         BuddyAllocator.freeFrame (Data_Phys);
         BuddyAllocator.freeFrame (P4_Phys);
         println ("M2 Self-Test [2/5]: Virtmem 4-level + Kernel_Window OK");
      end;

      --  3. 4 CPUs online + SGI IPI
      declare
         All_Online : Boolean := False;
      begin
         for Attempt in 1 .. 200 loop
            All_Online := True;
            for C in 0 .. Expected_SMP_CPUs - 1 loop
               if not Process.cpuOnline (C) then
                  All_Online := False;
                  exit;
               end if;
            end loop;
            exit when All_Online;
            Process.sleep (10 * Time.Milliseconds);
         end loop;
         if not All_Online then
            Fail_M2 ("Not all CPUs online in scheduler");
         end if;

         for C in 1 .. Expected_SMP_CPUs - 1 loop
            Process.startKernelThread
              (procStart => AP_SGI_Worker'Address,
               name      => "ap-sgi-test     ",
               pid       => Process.NO_PROCESS,
               idle      => False,
               homeCPU   => C);
            IPI.sendReschedule (C);
         end loop;

         for Attempt in 1 .. 200 loop
            declare
               Done : Boolean := True;
            begin
               for C in 1 .. Expected_SMP_CPUs - 1 loop
                  if AP_Checkin_Count (C) = 0 then
                     Done := False;
                     exit;
                  end if;
               end loop;
               exit when Done;
            end;
            Process.sleep (10 * Time.Milliseconds);
         end loop;

         for C in 1 .. Expected_SMP_CPUs - 1 loop
            if AP_Checkin_Count (C) = 0 then
               Fail_M2 ("AP SGI/worker check-in timeout");
            end if;
         end loop;
         println ("M2 Self-Test [3/5]: 4 CPUs online + SGI IPI OK");
      end;

      --  4. Multi-thread Scheduler asm_switch_to
      declare
         Switched_OK : Boolean := False;
      begin
         Worker_Stop := False;
         Worker_Run_Counts := [others => 0];
         Process.startKernelThread
           (procStart => Sched_Worker_1'Address,
            name      => "m2-worker-1     ",
            pid       => Process.NO_PROCESS,
            idle      => False,
            homeCPU   => 0);
         Process.startKernelThread
           (procStart => Sched_Worker_2'Address,
            name      => "m2-worker-2     ",
            pid       => Process.NO_PROCESS,
            idle      => False,
            homeCPU   => 0);
         for Attempt in 1 .. 100 loop
            Process.yield;
            if Worker_Run_Counts (1) >= 3 and then Worker_Run_Counts (2) >= 3 then
               Switched_OK := True;
               exit;
            end if;
            Process.sleep (5 * Time.Milliseconds);
         end loop;
         Worker_Stop := True;
         Process.sleep (20 * Time.Milliseconds);
         if not Switched_OK then
            Fail_M2 ("Scheduler asm_switch_to workers");
         end if;
         println ("M2 Self-Test [4/5]: Multi-thread Scheduler asm_switch_to OK");
      end;

      --  5. Capability/Endpoint IPC + Embedded EL0 svc #0 (SYSCALL_CALL/REPLY_RECV/YIELD/EXIT)
      declare
         Code_VA          : constant System.Address := To_Address (16#0040_0000#);
         Parent_PID       : Process.ProcessID;
         Server_PID       : Process.ProcessID;
         Client_PID       : Process.ProcessID;
         Srv_Frame        : Process_Frames.Process_Frame;
         Cli_Frame        : Process_Frames.Process_Frame;
         Win_Addr         : System.Address;
         Alloc_Res        : Process.Page_Allocation_Result;
         Found_Parent     : Process_Capabilities.Found;
         Found_EP         : Process_Capabilities.Found;
         Client_Send_Cap  : Unsigned_64 := 0;
         Srv_Gen          : Unsigned_32 := 0;
         Cli_Gen          : Unsigned_32 := 0;
         Done             : Boolean := False;
         Reports_Read     : Natural := 0;
         Srv_Exited_OK    : Boolean := False;
         Cli_Exited_OK    : Boolean := False;
      begin
         Parent_PID := Process.create
           (procStart   => Code_VA,
            ppid        => 1,
            name        => "m2-el0-parent   ",
            procStack   => Process.PROCESS_STACK_TOP_VIRT,
            stackSize   => Process.INIT_PROCESS_STACK_SIZE,
            imageFrames => 1,
            handleLimit => Process_Capabilities.Tables.Default_Limit);
         if Parent_PID = Process.NO_PROCESS then
            Fail_M2 ("Process.create parent for EL0 IPC test");
         end if;
         Process.publish (Parent_PID);

         Server_PID := Process.create
           (procStart   => Code_VA,
            ppid        => Parent_PID,
            name        => "m2-el0-srv      ",
            procStack   => Process.PROCESS_STACK_TOP_VIRT,
            stackSize   => Process.INIT_PROCESS_STACK_SIZE,
            imageFrames => 1,
            handleLimit => Process_Capabilities.Tables.Default_Limit);
         Client_PID := Process.create
           (procStart   => Code_VA,
            ppid        => Parent_PID,
            name        => "m2-el0-cli      ",
            procStack   => Process.PROCESS_STACK_TOP_VIRT,
            stackSize   => Process.INIT_PROCESS_STACK_SIZE,
            imageFrames => 1,
            handleLimit => Process_Capabilities.Tables.Default_Limit);
         if Server_PID = Process.NO_PROCESS or else Client_PID = Process.NO_PROCESS then
            Fail_M2 ("Process.create for EL0 IPC test");
         end if;

         Process.tryAddPage
           (proc   => Process.proctab (Server_PID),
            mapTo  => Code_VA,
            frame  => Srv_Frame,
            result => Alloc_Res,
            flags  => Virtmem.PG_USERCODE);
         if Alloc_Res /= Process.Page_Added then
            Fail_M2 ("tryAddPage server EL0 code");
         end if;

         Process.tryAddPage
           (proc   => Process.proctab (Client_PID),
            mapTo  => Code_VA,
            frame  => Cli_Frame,
            result => Alloc_Res,
            flags  => Virtmem.PG_USERCODE);
         if Alloc_Res /= Process.Page_Added then
            Fail_M2 ("tryAddPage client EL0 code");
         end if;

         Kernel_Window.Write
           (Srv_Frame, 0, Server_Stub'Address, Storage_Count (Server_Stub'Size / 8));
         Kernel_Window.Open (Srv_Frame, Win_Addr);
         Clean_DCache_PoC (Win_Addr, 256);
         Kernel_Window.Close;

         Kernel_Window.Write
           (Cli_Frame, 0, Client_Stub'Address, Storage_Count (Client_Stub'Size / 8));
         Kernel_Window.Open (Cli_Frame, Win_Addr);
         Clean_DCache_PoC (Win_Addr, 256);
         Kernel_Window.Close;
         Flush_ICache_All;

         --  Copy Server_PID's CAP_ENDPOINT handle into Client_PID's cap table
         Spinlocks.enterCriticalSection (Process.tableLock (Server_PID));
         Found_EP := Process_Capabilities.Find_Any
           (Process.proctab (Server_PID).caps, Process.proctab (Server_PID).selfHandle);
         Spinlocks.exitCriticalSection (Process.tableLock (Server_PID));
         if not Found_EP.OK then
            Fail_M2 ("Lookup Server selfHandle");
         end if;

         Spinlocks.enterCriticalSection (Process.tableLock (Client_PID));
         Process_Capabilities.Insert
           (Process.proctab (Client_PID).caps, Found_EP.Cap, Client_Send_Cap);
         Spinlocks.exitCriticalSection (Process.tableLock (Client_PID));
         if not Capability_ABI.Is_Handle_Word (Client_Send_Cap) then
            Fail_M2 ("Insert Client send handle");
         end if;

         --  Pass selfRecvHandle in x0 to Server, Client_Send_Cap in x0 to Client
         Process.threadOf (Server_PID).kernelStack.interruptFrame.rdi :=
           Process.proctab (Server_PID).selfRecvHandle;
         Process.threadOf (Client_PID).kernelStack.interruptFrame.rdi :=
           Client_Send_Cap;

         Process.publish (Server_PID);
         Process.publish (Client_PID);
         Srv_Gen := Process.generationOf (Server_PID);
         Cli_Gen := Process.generationOf (Client_PID);
         Process.resume (Server_PID);
         Process.resume (Client_PID);

         for Attempt in 1 .. 300 loop
            if not Process.isLive (Server_PID, Srv_Gen) and then
               not Process.isLive (Client_PID, Cli_Gen)
            then
               Done := True;
               exit;
            end if;
            Process.sleep (10 * Time.Milliseconds);
         end loop;

         if not Done then
            Fail_M2 ("EL0 IPC/svc #0 timeout");
         end if;

         Spinlocks.enterCriticalSection (Process.tableLock (Parent_PID));
         Found_Parent := Process_Capabilities.Find_Any
           (Process.proctab (Parent_PID).caps, Process.proctab (Parent_PID).selfProcessHandle);
         Spinlocks.exitCriticalSection (Process.tableLock (Parent_PID));
         if not Found_Parent.OK then
            Fail_M2 ("Lookup Parent selfProcessHandle");
         end if;

         declare
            Srv_ID : constant Unsigned_64 :=
              Process_Identities.To_Word
                (Process_Identities.Encode
                   (Process_Identities.Slot (Server_PID),
                    Process_Identities.Generation (Srv_Gen)));
            Cli_ID : constant Unsigned_64 :=
              Process_Identities.To_Word
                (Process_Identities.Encode
                   (Process_Identities.Slot (Client_PID),
                    Process_Identities.Generation (Cli_Gen)));
            Req     : Process.Message := Process.NULL_MESSAGE;
            Reply   : Process.Message := Process.NULL_MESSAGE;
            Handled : Boolean := False;
         begin
            Req.tag.label := Process_Event_ABI.Take_Next_Report_Label;
            for Poll in 1 .. 100 loop
               for I in 1 .. 4 loop
                  Process.Reports.Call (Parent_PID, Found_Parent.Cap, Req, Reply, Handled);
                  exit when not Handled or else Reply.tag.label = 0;
                  if Reply.tag.label = IPC_Labels.EVENT_CHILD_EXIT then
                     Reports_Read := Reports_Read + 1;
                     if Reply.words (0) = Srv_ID and then
                        Reply.words (1) = Process_Launch.Termination_Kind'Enum_Rep (Process_Launch.Exited) and then
                        Reply.words (2) = 0
                     then
                        Srv_Exited_OK := True;
                     elsif Reply.words (0) = Cli_ID and then
                           Reply.words (1) = Process_Launch.Termination_Kind'Enum_Rep (Process_Launch.Exited) and then
                           Reply.words (2) = 0
                     then
                        Cli_Exited_OK := True;
                     end if;
                  end if;
               end loop;
               exit when Reports_Read >= 2 and then Srv_Exited_OK and then Cli_Exited_OK;
               Process.sleep (10 * Time.Milliseconds);
            end loop;
         end;

         if Reports_Read < 2 or else not Srv_Exited_OK or else not Cli_Exited_OK then
            Fail_M2 ("EL0 stub exit status nonzero");
         end if;

         TextIO.stopAsynchronous;
         println ("M2 Self-Test [5/5]: Capability IPC + EL0 svc #0 (CALL/REPLY_RECV/YIELD/EXIT) OK");
      end;

      println ("AARCH64-MILESTONE-2: PASS");
      Boot_Diagnostics.Complete_Step ("AARCH64-MILESTONE-2: PASS (all 5 checks OK)");
      if Build.Verbose_Boot_Screen and then Boot_Info.Has_Graphics then
         Boot_Diagnostics.Begin_Step ("PASS - holding display (green heartbeat = IRQs live)");
         loop
            Process.sleep (1_000 * Time.Milliseconds);
         end loop;
      end if;
      PSCI.System_Off;
   end Milestone2_Self_Test;

   ---------------------------------------------------------------------------
   --  Early ACPI SPCR PL011 discovery (safe before Mem_mgr.setup / acpi.setup;
   --  avoids ever touching 0x0900_0000 on platforms where low 1 GiB is DRAM).
   ---------------------------------------------------------------------------
   procedure Configure_Early_Serial is
      use type Firmware_Tables.Admission;
      use type Firmware_Tables.Root_Kind;

      function Read_U8 (Addr : Integer_Address) return Unsigned_8 is
         V : Unsigned_8 with Import, Address => To_Address (Addr);
      begin
         return V;
      end Read_U8;

      function Read_U32 (Addr : Integer_Address) return Unsigned_32 is
      begin
         return Unsigned_32 (Read_U8 (Addr))
           or Shift_Left (Unsigned_32 (Read_U8 (Addr + 1)), 8)
           or Shift_Left (Unsigned_32 (Read_U8 (Addr + 2)), 16)
           or Shift_Left (Unsigned_32 (Read_U8 (Addr + 3)), 24);
      end Read_U32;

      function Read_U64 (Addr : Integer_Address) return Unsigned_64 is
      begin
         return Unsigned_64 (Read_U32 (Addr))
           or Shift_Left (Unsigned_64 (Read_U32 (Addr + 4)), 32);
      end Read_U64;

      function In_Firmware_Region
        (Raw  : CuBit_Boot_Info.Raw_Block;
         Phys : Unsigned_64;
         Len  : Unsigned_64) return Boolean
      is
         Count : constant Natural :=
           Natural'Min (Natural (Raw.Head.Region_Count), CuBit_Boot_Info.Max_Regions);
      begin
         if Phys = 0 or else Len = 0
           or else Phys >= Unsigned_64 (Virtmem.LINEAR_PHYSICAL_LIMIT)
           or else Len > Unsigned_64 (Virtmem.LINEAR_PHYSICAL_LIMIT) - Phys
         then
            return False;
         end if;
         for I in 1 .. Count loop
            declare
               Reg : CuBit_Boot_Info.Region_Record renames Raw.Regions (I);
            begin
               if Reg.Length > 0
                 and then Reg.Kind in CuBit_Boot_Info.Wire_Kind_Reserved
                                    | CuBit_Boot_Info.Wire_Kind_ACPI_Reclaim
                                    | CuBit_Boot_Info.Wire_Kind_ACPI_NVS
                 and then Phys >= Reg.Base
                 and then Phys - Reg.Base <= Reg.Length
                 and then Len <= Reg.Length - (Phys - Reg.Base)
               then
                  return True;
               end if;
            end;
         end loop;
         return False;
      end In_Firmware_Region;

      Root      : Firmware_Tables.Root_Result := (Status => Firmware_Tables.Truncated);
      Raw_Copy  : CuBit_Boot_Info.Raw_Block;
      Raw_Ready : Boolean := False;
      Low_RAM   : Boolean := False;
   begin
      Boot_Info.Copy_Raw_Block (Raw_Copy, Raw_Ready);
      if Raw_Ready
        and then (Raw_Copy.Head.Flags and CuBit_Boot_Info.Flag_Has_ACPI_RSDP) /= 0
        and then Raw_Copy.Head.RSDP_Length >= 20
        and then Raw_Copy.Head.RSDP_Length <= Unsigned_32 (CuBit_Boot_Info.Max_RSDP_Bytes)
      then
         declare
            Len      : constant Natural := Natural (Raw_Copy.Head.RSDP_Length);
            RSDP_Buf : Firmware_Tables.Bytes (0 .. Len - 1);
         begin
            for I in 0 .. Len - 1 loop
               RSDP_Buf (I) := Raw_Copy.RSDP (I);
            end loop;
            Root := Firmware_Tables.Read_Root (RSDP_Buf);
         end;
      end if;

      if Raw_Ready and then Root.Status = Firmware_Tables.Accepted
        and then In_Firmware_Region (Raw_Copy, Root.Address, 36)
      then
         declare
            Ptr_Size : constant Unsigned_32 :=
              (if Root.Kind = Firmware_Tables.XSDT then 8 else 4);
            SDT_Int  : constant Integer_Address :=
              Virtmem.P2V (Integer_Address (Root.Address));
            SDT_Len  : constant Unsigned_32 := Read_U32 (SDT_Int + 4);
            Count    : Unsigned_32;
         begin
            if SDT_Len >= 36 and then SDT_Len <= 65536
              and then (SDT_Len - 36) mod Ptr_Size = 0
              and then In_Firmware_Region (Raw_Copy, Root.Address, Unsigned_64 (SDT_Len))
            then
               Count := (SDT_Len - 36) / Ptr_Size;
               for I in 0 .. Count - 1 loop
                  declare
                     Slot : constant Integer_Address :=
                       SDT_Int + 36 + Integer_Address (I * Ptr_Size);
                     Phys : constant Unsigned_64 :=
                       (if Ptr_Size = 8 then Read_U64 (Slot)
                        else Unsigned_64 (Read_U32 (Slot)));
                  begin
                     if Phys /= 0 and then In_Firmware_Region (Raw_Copy, Phys, 52) then
                        declare
                           TInt : constant Integer_Address :=
                             Virtmem.P2V (Integer_Address (Phys));
                           Sig  : constant Unsigned_32 := Read_U32 (TInt);
                           TLen : constant Unsigned_32 := Read_U32 (TInt + 4);
                        begin
                           --  "SPCR" little-endian = 0x5243_5053
                           if Sig = 16#5243_5053# and then TLen >= 52 then
                              declare
                                 If_Type  : constant Unsigned_8  := Read_U8 (TInt + 36);
                                 Space_ID : constant Unsigned_8  := Read_U8 (TInt + 40);
                                 Addr     : constant Unsigned_64 := Read_U64 (TInt + 44);
                              begin
                                 if Space_ID = 0 and then Addr /= 0
                                   and then If_Type in 16#03# | 16#0D# | 16#0E#
                                 then
                                    PL011.Configure (Addr);
                                    return;
                                 end if;
                              end;
                           end if;
                        end;
                     end if;
                  end;
               end loop;
            end if;
         end;
      end if;

      if Raw_Ready then
         for I in 1 .. Natural'Min (Natural (Raw_Copy.Head.Region_Count),
                                    CuBit_Boot_Info.Max_Regions)
         loop
            declare
               Reg : CuBit_Boot_Info.Region_Record renames Raw_Copy.Regions (I);
            begin
               if Reg.Length > 0
                 and then Reg.Kind in CuBit_Boot_Info.Wire_Kind_Usable
                                    | CuBit_Boot_Info.Wire_Kind_ACPI_Reclaim
                                    | CuBit_Boot_Info.Wire_Kind_ACPI_NVS
                 and then Reg.Base < Unsigned_64 (Virtmem.RAM_BASE)
               then
                  Low_RAM := True;
                  exit;
               end if;
            end;
         end loop;
      end if;

      if not Low_RAM then
         PL011.Configure (PL011.QEMU_Virt_UART_Phys);
      else
         PL011.Disable;
      end if;
   end Configure_Early_Serial;

   ---------------------------------------------------------------------------
   --  Build temporary 2-page 4 KiB-granule identity table in TTBR0_EL1 for
   --  PSCI secondary CPU startup (covers 0..5 GiB before AP switches to kernel).
   ---------------------------------------------------------------------------
   procedure Build_AP_Identity_TTBR0
     (L0_Phys, L1_Phys : out Virtmem.PhysAddress;
      Has_Low_RAM      : Boolean)
   is
      Block_Device : constant Unsigned_64 := 16#0060_0000_0000_0401#;
      Block_Normal : constant Unsigned_64 := 16#0040_0000_0000_0705#;
      GiB          : constant Unsigned_64 := 16#4000_0000#;
      Ignore       : System.Address;
      pragma Unreferenced (Ignore);
   begin
      BuddyAllocator.allocFrame (L0_Phys);
      BuddyAllocator.allocFrame (L1_Phys);
      if L0_Phys = 0 or else L1_Phys = 0 then
         raise Program_Error with "Unable to allocate AP bootstrap TTBR0 tables";
      end if;
      Ignore := Util.memset (Virtmem.P2Va (L0_Phys), 0, Virtmem.PAGE_SIZE);
      Ignore := Util.memset (Virtmem.P2Va (L1_Phys), 0, Virtmem.PAGE_SIZE);

      declare
         type Raw_Table is array (0 .. 511) of Unsigned_64;
         L0 : Raw_Table with Import, Address => Virtmem.P2Va (L0_Phys);
         L1 : Raw_Table with Import, Address => Virtmem.P2Va (L1_Phys);
      begin
         L0 (0) := Unsigned_64 (L1_Phys) or 16#3#;
         L1 (0) := (if Has_Low_RAM then Block_Normal else Block_Device);
         for G in 1 .. 4 loop
            L1 (G) := (Unsigned_64 (G) * GiB) or Block_Normal;
         end loop;
      end;

      Clean_DCache_PoC (Virtmem.P2Va (L0_Phys), Unsigned_64 (Virtmem.PAGE_SIZE));
      Clean_DCache_PoC (Virtmem.P2Va (L1_Phys), Unsigned_64 (Virtmem.PAGE_SIZE));
   end Build_AP_Identity_TTBR0;

   ---------------------------------------------------------------------------
   --  kmain: BSP entry point from boot.S
   ---------------------------------------------------------------------------
   procedure kmain (magic            : Unsigned_64;
                    bootInfoPhysical : Unsigned_64)
   is
      ssPtr            : System.Secondary_Stack.SS_Stack_Ptr;
      memAreaCount     : Natural := 0;
      Has_Init_Process : Boolean := False;
      Has_Low_RAM      : Boolean := False;
      resumeMode       : Kernel_Upgrade.Resume_Mode := Kernel_Upgrade.Resume_None;
      use type Kernel_Upgrade.Resume_Mode;
      package BT renames Boot_Timeline_Layout;
   begin
      Boot_Timeline.Initialize (x86.rdtsc);

      if magic = CuBit_Boot_Info.Hot_Swap_Magic then
         Kernel_Upgrade.Resume_From_Capsule
           (Capsule_Phys => Virtmem.PhysAddress (bootInfoPhysical),
            Mode         => resumeMode);
         if resumeMode = Kernel_Upgrade.Resume_None then
            loop
               x86.cli;
               x86.halt;
            end loop;
         end if;
      else
         Boot_Info.Read_Information (magic, bootInfoPhysical);
      end if;

      Configure_Early_Serial;
      if Config.serialMirror then
         Serial.init (Config.serialMirrorPort);
         TextIO.enableSerial;
         print ("CuBit AArch64 ");
         print (Build.PACKAGE_ID);
         print (" ");
         println (Build.VERSION);
      end if;

      Kernel_Crypto.Enroll_From_Boot_Info
        (Secure_Boot_On   => Boot_Info.Secure_Boot_Enabled,
         Has_Anchor       => Boot_Info.Has_Trust_Anchor,
         Embedded         => Boot_Info.Trust_Anchor_Embedded,
         Manifest_Signed  => Boot_Info.Boot_Manifest_Signed,
         Anchor           => Boot_Info.Boot_Trust_Anchor,
         Min_SVN          => Boot_Info.Min_Security_Version,
         PreBoot_DMA_Prot => Boot_Info.PreBoot_DMA_Protected,
         Has_Next_Anchor  => Boot_Info.Has_Next_Trust_Anchor,
         Next_Anchor_Rec  => Boot_Info.Next_Trust_Anchor);
      if Kernel_Crypto.Signing_Required then
         Kernel_Crypto.Advance_Min_SVN (Build.SECURITY_VERSION);
      end if;
      if Kernel_Crypto.Has_Trust_Anchor then
         print ("Boot trust anchor enrolled: Ed25519 key_id=");
         print (Kernel_Crypto.Current_Anchor.Key_ID);
         print (if Boot_Info.Trust_Anchor_Embedded then " embedded=true" else " embedded=false");
         print (if Boot_Info.Secure_Boot_Enabled then " SecureBoot=on" else " SecureBoot=off");
         if Kernel_Crypto.Min_Security_Version > 0 then
            print (" min_svn=");
            printd (Kernel_Crypto.Min_Security_Version);
         end if;
         println (if Kernel_Crypto.Is_Boot_Locked then " (LOCKED)" else "");
      end if;

      CPU_Topology.Initialize (CPU_Topology.Boot.CPUs, 0);

      PerCPUData.setup (0,
                        PerCPUData.allCPUData (0),
                        PerCPUData.allCPUData (0)'Address,
                        PerCPUData.allCPUData (0).gdt'Address,
                        PerCPUData.allCPUData (0).gdtPointer'Address,
                        PerCPUData.allCPUData (0).tss'Address);

      ssPtr := PerCPUData.getSecondaryStack;
      System.Secondary_Stack.SS_Init (ssPtr);

      Interrupts.setup;
      User_Wait.Setup_This_CPU (Boot_CPU => True);

      if resumeMode = Kernel_Upgrade.Resume_Live_System then
         Boot_Info.getMemoryAreas
           (bootMemoryAreas, memAreaCount, Preserve_Live_Memory => True);
         TextIO.disableVideo;
         Kernel_Upgrade.Complete_Live_Takeover
           (Areas      => bootMemoryAreas (1 .. memAreaCount),
            Idle_Entry => Services.Idle.start'Address);
         CPU_Power.Init_BSP (Interfaces.Unsigned_64 (Time.tscFrequencyHz));
         VM_Objects.Setup_This_CPU;
         TLB_Shootdown.Register_CPU (0);
         if Build.OneShot_Scheduling then
            Scheduler_Alarm.Request_Earlier (1_000);
         end if;
         Kernel_Upgrade.Release_AP_Schedulers;
         println ("HOT-SWAP: entering Scheduler on CPU 0 -> resuming live userspace!");
         Scheduler.schedule (PerCPUData.allCPUData (0));
      end if;

      Boot_Info.getMemoryAreas (bootMemoryAreas, memAreaCount);
      for I in 1 .. memAreaCount loop
         if bootMemoryAreas (I).kind in MemoryAreas.USABLE
                                      | MemoryAreas.ACPI
                                      | MemoryAreas.HIBERNATE
           and then bootMemoryAreas (I).startAddr < Virtmem.RAM_BASE
         then
            Has_Low_RAM := True;
            exit;
         end if;
      end loop;
      MemoryAreas.Allocation_Map (bootMemoryAreas (1 .. memAreaCount),
                                  bootAllocationMap (1 .. memAreaCount));

      BootAllocator.setup (bootMemoryAreas (1 .. memAreaCount),
                           bootAllocationMap (1 .. memAreaCount));

      Mem_mgr.setup (bootMemoryAreas (1 .. memAreaCount));
      TLB_Context.Setup_This_CPU (Boot_CPU => True);

      BuddyAllocator.setup (bootAllocationMap (1 .. memAreaCount));
      if resumeMode = Kernel_Upgrade.Resume_Early_Boot
        and then Kernel_Upgrade.Has_Adopted_Log
      then
         Kernel_Upgrade.Adopt_Kernel_Log;
      else
         Kernel_Log_Mapping.Setup;
      end if;
      Boot_Timeline.Setup_Publication;
      Boot_Reclaim.Retire_Boot_Allocator;
      Boot_Reclaim.Release_Loader_Metadata;
      StoragePools.setup;
      Kernel_Window.Setup;
      Process_Pool.Setup;
      Process.setup;
      Kernel_Upgrade.Run_Boot_Probe_If_Present;
      Boot_Timeline.Mark_Stage (BT.Memory_Ready);

      if Boot_Info.Has_Graphics then
         Boot_Diagnostics.Setup (Boot_Info.Framebuffer);
      end if;
      Boot_Timeline.Mark_Stage (BT.Framebuffer_Ready);
      TextIO.disableVideo;

      Boot_Diagnostics.Begin_Step ("ACPI / GIC / PSCI discovery");
      if not acpi.setup then
         raise NoACPIException with "ACPI/GIC platform discovery failed";
      end if;
      Boot_Diagnostics.Complete_Step ("ACPI / GIC / PSCI discovery");
      Boot_Timeline.Mark_Stage (BT.Firmware_Tables_Ready);
      Boot_Diagnostics.Begin_Step ("Interrupt controller & timer");
      Boot_Timer_Setup.Take_Over;
      Enable_EL0_Timer_Access;
      Boot_Timeline.Mark_Stage (BT.Firmware_Timers_Owned);

      if not Time.Try_CPU_TSC then
         raise Program_Error with "ARM CNTFRQ_EL0 unavailable";
      end if;
      Boot_Timeline.Mark_Stage (BT.Clock_Calibrated);

      CPU_Power.Init_BSP (Unsigned_64 (Time.tscFrequencyHz));
      VM_Objects.Setup_This_CPU;

      declare
         package bspLapic is new Lapic (To_Address (Virtmem.P2V (acpi.lapicAddr)));
      begin
         bspLapic.setupLAPIC_BSP;
         Interrupts.setLAPICTimerInterval (bspLapic.getTimerInterval);
      end;

      Interrupts.setInterruptController (Interrupts.APIC);
      Interrupts.setLAPICBaseAddress (acpi.lapicAddr);
      IPI.init (To_Address (Virtmem.P2V (acpi.lapicAddr)));
      Interrupt_Lines.Set_IO_APIC (To_Address (Virtmem.P2V (acpi.lapicAddr)), 0);
      Time.enableSchedulingClock;
      Boot_Timeline.Set_Frequency (Unsigned_64 (Time.tscFrequencyHz));
      Boot_Timeline.Mark_Stage (BT.Scheduling_Clock_Started);
      Boot_Timeline.Mark_Stage (BT.Interrupt_Routing_Ready);
      Boot_Diagnostics.Complete_Step ("Interrupt controller & timer");

      Boot_Diagnostics.Begin_Step ("Boot modules & initrd");
      Modules.setup;
      Boot_Diagnostics.Complete_Step ("Boot modules & initrd");
      Has_Init_Process := (for some P in Process.ProcessID => Process.proctab (P).admitted);
      TLB_Shootdown.Register_CPU (0);
      Process.Domains.Refresh_SMT_Topology;

      Expected_SMP_CPUs := Natural'Min (acpi.numCPUs, Config.MAX_SMP_CPUS);
      if Expected_SMP_CPUs > 1 then
         Boot_Diagnostics.Begin_Step ("SMP secondary CPUs (PSCI)");
         declare
            L0_Phys    : Virtmem.PhysAddress := 0;
            L1_Phys    : Virtmem.PhysAddress := 0;
            Entry_Phys : constant Unsigned_64 :=
              Unsigned_64 (Virtmem.K2P (To_Integer (AP_Entry_Sym'Address)));
            MPIDR      : Unsigned_64;
            PSCI_Ret   : Integer_64;
            Freq       : constant Unsigned_64 := Timer.Get_Frequency;
            Deadline   : Unsigned_64;
         begin
            Build_AP_Identity_TTBR0 (L0_Phys, L1_Phys, Has_Low_RAM);
            AP_TTBR0_Phys := Unsigned_64 (L0_Phys);
            AP_TTBR1_Phys := Read_TTBR1_EL1;
            AP_MAIR_Val   := Read_MAIR_EL1;
            AP_TCR_Val    := Read_TCR_EL1;
            Clean_DCache_PoC (AP_TTBR0_Phys'Address, 8);
            Clean_DCache_PoC (AP_TTBR1_Phys'Address, 8);
            Clean_DCache_PoC (AP_MAIR_Val'Address, 8);
            Clean_DCache_PoC (AP_TCR_Val'Address, 8);

            println ("Starting AArch64 SMP CPUs via PSCI CPU_ON...");
            for cpu in 1 .. Expected_SMP_CPUs - 1 loop
               MPIDR := GICv3.Get_CPU_MPIDR (cpu);
               AP_Startup_Stage := 0;
               startingCPU := Unsigned_32 (cpu);
               Clean_DCache_PoC (startingCPU'Address, 4);
               Clean_DCache_PoC (AP_Startup_Stage'Address, 4);

               PSCI_Ret := PSCI.CPU_On
                 (Target_MPIDR => MPIDR,
                  Entry_Phys   => Entry_Phys,
                  Context_ID   => Unsigned_64 (cpu));
               if PSCI_Ret /= PSCI.PSCI_Success then
                  raise Program_Error with "PSCI CPU_On failed";
               end if;

               Deadline := Timer.Read_Counter + Freq * 2;
               while startingCPU /= 0 loop
                  exit when Timer.Read_Counter >= Deadline;
                  Asm ("yield", Volatile => True);
               end loop;

               if startingCPU /= 0 then
                  raise Program_Error with "AArch64 secondary CPU startup timed out";
               end if;
               print ("SMP ready CPU ");
               println (cpu);
            end loop;

            BuddyAllocator.freeFrame (L1_Phys);
            BuddyAllocator.freeFrame (L0_Phys);
         end;
         Boot_Diagnostics.Complete_Step ("SMP secondary CPUs (PSCI)");
      end if;
      Boot_Timeline.Mark_Stage (BT.Secondary_CPUs_Ready);
      Boot_Diagnostics.Begin_Step ("Entering scheduler");

      Process.startKernelThread
        (procStart => Services.Idle.start'Address,
         name      => "Idle            ",
         pid       => Config.SERVICE_IDLE_PID,
         idle      => True,
         homeCPU   => 0);

      Process.startReaper;

      if not Has_Init_Process then
         Process.startKernelThread
           (procStart => Milestone2_Self_Test'Address,
            name      => "m2-selftest     ",
            pid       => Process.NO_PROCESS,
            idle      => False,
            homeCPU   => 0);
      else
         println ("AArch64: initrd/devmgr admitted; entering userspace scheduler");
         Kernel_Upgrade.Start_Live_Swap_Probe_If_Present;
      end if;

      Boot_Timeline.Mark_Stage (BT.Scheduler_Started);
      x86.sti;
      Scheduler.schedule (PerCPUData.allCPUData (0));
   end kmain;

   ---------------------------------------------------------------------------
   --  apEnter: Secondary CPU entry from boot.S (ap_entry_virt)
   ---------------------------------------------------------------------------
   procedure apEnter (cpuNum : in Unsigned_32) is
      cpuIdx  : constant Natural := Natural (cpuNum);
      ssPtr   : System.Secondary_Stack.SS_Stack_Ptr;
      idlePID : constant Process.ProcessID :=
        Process.ProcessID (Config.IDLE_PID_BASE + cpuIdx);
   begin
      PerCPUData.setup (cpuIdx,
                        PerCPUData.allCPUData (cpuIdx),
                        PerCPUData.allCPUData (cpuIdx)'Address,
                        PerCPUData.allCPUData (cpuIdx).gdt'Address,
                        PerCPUData.allCPUData (cpuIdx).gdtPointer'Address,
                        PerCPUData.allCPUData (cpuIdx).tss'Address);
      AP_Startup_Stage := 2;

      ssPtr := PerCPUData.getSecondaryStack;
      System.Secondary_Stack.SS_Init (ssPtr);

      Interrupts.loadIDT;
      User_Wait.Setup_This_CPU (Boot_CPU => False);

      Mem_mgr.switchAddressSpace;
      TLB_Context.Setup_This_CPU (Boot_CPU => False);
      AP_Startup_Stage := 3;

      print ("CPU started: ", GREEN, BLACK);
      printdln (cpuNum);

      VM_Objects.Setup_This_CPU;
      CPU_Power.Init_AP (cpuIdx);

      declare
         package apLapic is new Lapic (Interrupts.lapicAddr);
      begin
         apLapic.setTimerInterval (Interrupts.getLAPICTimerInterval);
         apLapic.setupLAPIC_AP;
      end;
      Enable_EL0_Timer_Access;

      AP_Startup_Stage := 4;
      Process.startKernelThread
        (procStart => Services.Idle.start'Address,
         name      => "Idle            ",
         pid       => idlePID,
         idle      => True,
         homeCPU   => cpuIdx);

      TLB_Shootdown.Register_CPU (cpuIdx);

      AP_Startup_Stage := 5;
      startingCPU := 0;

      x86.sti;
      Scheduler.schedule (PerCPUData.allCPUData (cpuIdx));
   end apEnter;

   procedure Mark_AP_Resumed
     (Tramp_Data_Linear : System.Address;
      CPU_Num           : Unsigned_64)
     with Import, Convention => C, External_Name => "hotswap_mark_ap_resumed";

   procedure apHotSwapResume
     (cpuNum        : in Unsigned_32;
      trampDataVirt : in System.Address)
   is
      cpuIdx : constant Natural := Natural (cpuNum);
      ssPtr  : System.Secondary_Stack.SS_Stack_Ptr;
   begin
      PerCPUData.setup (cpuIdx,
                        PerCPUData.allCPUData (cpuIdx),
                        PerCPUData.allCPUData (cpuIdx)'Address,
                        PerCPUData.allCPUData (cpuIdx).gdt'Address,
                        PerCPUData.allCPUData (cpuIdx).gdtPointer'Address,
                        PerCPUData.allCPUData (cpuIdx).tss'Address);

      ssPtr := PerCPUData.getSecondaryStack;
      System.Secondary_Stack.SS_Init (ssPtr);

      Interrupts.loadIDT;
      User_Wait.Setup_This_CPU (Boot_CPU => False);

      Mem_mgr.switchAddressSpace;
      TLB_Context.Setup_This_CPU (Boot_CPU => False);

      VM_Objects.Setup_This_CPU;
      CPU_Power.Init_AP (cpuIdx);

      declare
         package apLapic is new Lapic (Interrupts.lapicAddr);
      begin
         apLapic.setTimerInterval (Interrupts.getLAPICTimerInterval);
         apLapic.setupLAPIC_AP;
      end;
      Enable_EL0_Timer_Access;

      TLB_Shootdown.Register_CPU (cpuIdx);

      if Build.OneShot_Scheduling then
         Scheduler_Alarm.Request_Earlier (1_000);
      end if;

      Mark_AP_Resumed
        (Virtmem.P2Va (Virtmem.PhysAddress (To_Integer (trampDataVirt))),
         Unsigned_64 (cpuIdx));

      Kernel_Upgrade.Wait_For_AP_Scheduler_Gate;

      x86.sti;
      Scheduler.schedule (PerCPUData.allCPUData (cpuIdx));
   end apHotSwapResume;

end kmain;
