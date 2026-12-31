------------------------------------------------------------------------------
--  CuBitOS — AArch64 Interrupts Dispatch and VBAR_EL1 Management
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;

with Boot_Diagnostics;
with Build;
with Clock_Stall_Probe;
with Config;
with CPU_Parking;
with CPU_Power;
with Device_Interrupts;
with Device_Vector_ABI;
with Device_Memory_Diagnostics;
with Device_Memory_Publication;
with GICv3;
with GICv3_ITS;
with Interrupt_Lines;
with InterruptNumbers; use InterruptNumbers;
with IPC_Labels;
with PerCPUData;
with Process.Reports;
with Process_Stops;
with Scheduler_Alarm;
with Serial;
with SMMUv3;
with TextIO; use TextIO;
with Time;
with Timer;
with Timer_Expiry_Probe;
with TLB_Shootdown;

package body Interrupts with
   SPARK_Mode => On
is

   vector_table : Util.Symbol
     with Import, Convention => C, External_Name => "vector_table";

   lapicTimerInterval : Unsigned_32 := 0;

   procedure printRegs
     (frame : not null access constant Stackframe.InterruptStackFrame)
   with SPARK_Mode => Off
   is
   begin
      println;
      print ("int/vec: "); println (frame.interruptNumber);
      print ("err/esr: "); println (frame.errorCode);
      print ("elr_el1: "); println (frame.rip);
      print ("spsr:    "); println (frame.rflags);
      print ("sp_el0:  "); println (frame.rsp);
      print ("el/cs:   "); println (frame.cs);
   end printRegs;

   procedure eoi (num : x86Interrupt) with
      SPARK_Mode => Off
   is
   begin
      GICv3.End_Of_Interrupt (Unsigned_32 (num));
   end eoi;

   procedure lineInterrupt (vector : Interrupt_Lines.Line_Vector) with
      SPARK_Mode => On
   is
      targets : Interrupt_Lines.Target_List;
   begin
      Interrupt_Lines.Deliver (vector, targets);
      eoi (vector);
      Interrupt_Lines.Signal (targets);
   end lineInterrupt;

   Hex_Digits : constant String := "0123456789ABCDEF";

   function hex64 (Value : Unsigned_64) return String is
      Result : String (1 .. 18) := "0x0000000000000000";
      V      : Unsigned_64 := Value;
   begin
      for I in reverse 3 .. Result'Last loop
         Result (I) := Hex_Digits (Natural (V and 16#F#) + 1);
         V := Shift_Right (V, 4);
      end loop;
      return Result;
   end hex64;

   function decimal (Value : Natural) return String is
      Result : String (1 .. 10) := (others => '0');
      V      : Natural := Value;
      First  : Positive := Result'Last;
   begin
      for I in reverse Result'Range loop
         Result (I) := Character'Val (Character'Pos ('0') + V mod 10);
         V := V / 10;
         First := I;
         exit when V = 0;
      end loop;
      return Result (First .. Result'Last);
   end decimal;

   procedure haltCPU with SPARK_Mode => Off, No_Return is
   begin
      loop
         Asm ("msr daifset, #15" & ASCII.LF & ASCII.HT & "wfi",
              Volatile => True);
      end loop;
   end haltCPU;

   procedure interruptHandler
     (frame : not null access constant Stackframe.InterruptStackFrame)
   with SPARK_Mode => Off
   is
      Is_Sync   : constant Boolean :=
        (frame.interruptNumber and 16#8000_0000#) /= 0;
      IntID     : constant Unsigned_32 :=
        Unsigned_32 (frame.interruptNumber and 16#00FF_FFFF#);
      User_Mode : constant Boolean := (frame.cs and 3) /= 0;
   begin
      if Is_Sync then
         if IntID = Unsigned_32 (InterruptNumbers.PAGE_FAULT) then
            Process.lastFaultRIP := frame.rip;
            Process.lastFaultRSP := frame.rsp;
            handlePageFault (frame.errorCode);
         else
            if User_Mode then
               TextIO.beginPrivate;
            end if;
            print ("EXCEPTION "); print (Integer (IntID));
            print (" at PC "); print (frame.rip);
            print (" PID "); println (PerCPUData.getCurrentPID);
            if User_Mode then
               print ("  Killing user process "); println (PerCPUData.getCurrentPID);
               printRegs (frame);
               TextIO.endPrivate;
               Process.Reports.notifySupervisor
                 (pid        => PerCPUData.getCurrentPID,
                  faultLabel => IPC_Labels.EVENT_PROCESS_FAULT,
                  detail0    => Interfaces.Unsigned_64 (IntID),
                  detail1    => Util.addrToNum (frame.rip),
                  detail2    => frame.errorCode);
               Device_Memory_Diagnostics.Record_Kill
                 (PerCPUData.getCurrentPID, Device_Memory_Publication.CPU_Exception,
                  Interfaces.Unsigned_64 (IntID), 0,
                  Util.addrToNum (frame.rip));
               Process_Stops.Report_Exception
                 (Victim     => PerCPUData.getCurrentPID,
                  Vector     => Interfaces.Unsigned_64 (IntID),
                  Error_Code => frame.errorCode,
                  Address    => 0,
                  RIP        => Util.addrToNum (frame.rip),
                  RSP        => Util.addrToNum (frame.rsp));
               Process.kill (PerCPUData.getCurrentPID);
            else
               TextIO.stopAsynchronous;
               Boot_Diagnostics.Emergency
                 (System.Null_Address,
                  "kernel exception " & decimal (Natural (IntID)) &
                  " PC " & hex64 (Util.addrToNum (frame.rip)) &
                  " ESR " & hex64 (frame.errorCode));
               printRegs (frame);
               haltCPU;
            end if;
         end if;

      elsif IntID = GICv3.SGI_Reschedule then
         GICv3.End_Of_Interrupt (IntID);
         declare
            perCPUAddr2 : constant System.Address :=
              PerCPUData.getPerCPUDataAddr;
            cpuData2 : PerCPUData.PerCPUData with
              Import, Volatile, Address => perCPUAddr2;
            myCPU : constant Natural := cpuData2.cpuNum;
         begin
            cpuData2.needReschedule := True;
            TLB_Shootdown.Service (myCPU);
            CPU_Power.Sync_Local (myCPU);
            if CPU_Parking.Requested and then myCPU <= CPU_Parking.CPU_Index'Last then
               declare
                  use type Process.ThreadID;
                  use type Process.ProcessMode;
                  use type Process.ProcessState;
                  curTID : constant Process.ThreadID := cpuData2.currentThread;
               begin
                  if CPU_Parking.Is_Hotswap_Rendezvous
                    and then curTID /= Process.NO_THREAD
                    and then Process.threadtab (curTID).state /= Process.INVALID
                    and then Process.threadtab (curTID).mode = Process.USER
                  then
                     Process.saveUserCPUState (curTID);
                  end if;
                  CPU_Parking.Hold (myCPU, Unsigned_64 (curTID));
               end;
            end if;
         end;

      elsif IntID = Timer.Virtual_Timer_IRQ then
         Timer.Handle_IRQ;
         GICv3.End_Of_Interrupt (IntID);

         if User_Mode then
            declare
               tid : constant Process.ThreadID := PerCPUData.getCurrentThread;
            begin
               if Process."/=" (tid, Process.NO_THREAD) then
                  Process.threadtab (tid).sampledRIP :=
                    Unsigned_64 (Util.addrToNum (frame.rip));
               end if;
            end;
         end if;

         if PerCPUData.getCPUNumber = 0 then
            Time.Boot_CPU_Timer_Interrupts := Time.Boot_CPU_Timer_Interrupts + 1;
            Boot_Diagnostics.Heartbeat;
            TextIO.drainStalledConsole;
         end if;

         if not Build.Test_Deadline_Timer or else
            not Timer_Expiry_Probe.Handle_Interrupt
         then
            if not Build.OneShot_Scheduling then
               if not (Build.Clock_Stall_Probe and then Clock_Stall_Probe.Skips_Clock_Work) then
                  Time.clockTick;
               end if;
            elsif Scheduler_Alarm.Interrupt_Due then
               Scheduler_Alarm.Request_Earlier (1_000);
               if not (Build.Clock_Stall_Probe and then Clock_Stall_Probe.Skips_Clock_Work) then
                  Time.clockTick;
               end if;
            end if;
         end if;

      elsif SMMUv3.Is_Fault_IRQ (IntID) then
         SMMUv3.Service_Faults;
         GICv3.End_Of_Interrupt (IntID);

      elsif GICv3_ITS.Is_LPI (IntID) then
         GICv3.End_Of_Interrupt (IntID);
         declare
            Vec   : Device_Vector_ABI.Device_Vector;
            Valid : Boolean;
         begin
            GICv3_ITS.LPI_To_Device_Vector (IntID, Vec, Valid);
            if Valid then
               Device_Interrupts.deliver (Vec);
            end if;
         end;

      elsif not GICv3_ITS.Is_Enabled and then GICv3.Is_MSI_SPI (IntID) then
         GICv3.End_Of_Interrupt (IntID);
         Device_Interrupts.deliver (GICv3.SPI_To_Device_Vector (IntID));

      elsif IntID = Unsigned_32 (InterruptNumbers.NMI) then
         declare
            perCPUAddr : constant System.Address := PerCPUData.getPerCPUDataAddr;
            cpuData    : PerCPUData.PerCPUData with
              Import, Volatile, Address => perCPUAddr;
            nmiMsg     : constant String := "NMI on CPU " & ASCII.LF;
         begin
            cpuData.nmiCount := cpuData.nmiCount + 1;
            if not cpuData.nmiInProgress then
               cpuData.nmiInProgress := True;
               for C of nmiMsg loop
                  Serial.send (Config.serialMirrorPort, C);
               end loop;
               cpuData.nmiInProgress := False;
            end if;
         end;
         return;

      elsif IntID = Unsigned_32 (InterruptNumbers.KERNEL_PANIC) then
         TextIO.stopAsynchronous;
         println ("KERNEL PANIC!");
         Boot_Diagnostics.Emergency
           (System.Null_Address,
            "panic interrupt PC " & hex64 (Unsigned_64 (Util.addrToNum (frame.rip))));
         printRegs (frame);
         haltCPU;

      elsif IntID in Unsigned_32 (Interrupt_Lines.Line_Vector'First) ..
                     Unsigned_32 (Interrupt_Lines.Line_Vector'Last)
      then
         lineInterrupt (Interrupt_Lines.Line_Vector (IntID));

      elsif IntID in Unsigned_32 (InterruptNumbers.Device_Vector'First) ..
                     Unsigned_32 (InterruptNumbers.Device_Vector'Last)
      then
         GICv3.End_Of_Interrupt (IntID);
         Device_Interrupts.deliver (InterruptNumbers.Device_Vector (IntID));

      elsif IntID < 1020 then
         GICv3.End_Of_Interrupt (IntID);
      end if;

      Process.serviceReschedule;
      if User_Mode then
         Process.checkTermination;
      end if;
   end interruptHandler;

   procedure handlePageFault (err : in Unsigned_64) with
      SPARK_Mode => Off
   is
      Raw_FAR  : Unsigned_64;
      Raw_ESR  : Unsigned_64;
      Raw_SPSR : Unsigned_64;
      Use_ESR  : Unsigned_64;
      EC       : Unsigned_64;
      FSC      : Unsigned_64;
      faultAddr : System.Address;
      pid       : constant Process.ProcessID := PerCPUData.getCurrentPID;

      PageFaultException : exception;
      NXEException       : exception;

      present       : Boolean := False;
      write         : Boolean := False;
      isExec        : Boolean := False;
      userMode      : Boolean := False;
      reservedWrite : Boolean := False;
      nxeViolation  : Boolean := False;

      procedure Record_Fault (Kind : Device_Memory_Publication.Kill_Kind) is
         RIP : constant System.Address := Process.lastFaultRIP;
      begin
         Device_Memory_Diagnostics.Record_Kill
           (pid, Kind, Unsigned_64 (InterruptNumbers.PAGE_FAULT),
            Util.addrToNum (faultAddr), Util.addrToNum (RIP));
         Process_Stops.Report_Exception
           (Victim     => pid,
            Vector     => Unsigned_64 (InterruptNumbers.PAGE_FAULT),
            Error_Code => err,
            Address    => Util.addrToNum (faultAddr),
            RIP        => Util.addrToNum (RIP),
            RSP        => Util.addrToNum (Process.lastFaultRSP));
      end Record_Fault;
   begin
      Asm ("mrs %0, far_el1", Outputs => Unsigned_64'Asm_Output ("=r", Raw_FAR), Volatile => True);
      Asm ("mrs %0, esr_el1", Outputs => Unsigned_64'Asm_Output ("=r", Raw_ESR), Volatile => True);
      Asm ("mrs %0, spsr_el1", Outputs => Unsigned_64'Asm_Output ("=r", Raw_SPSR), Volatile => True);

      faultAddr := Util.numToAddr (Raw_FAR);

      EC := Shift_Right (err, 26) and 16#3F#;
      if EC in 16#20# | 16#21# | 16#24# | 16#25# then
         Use_ESR := err;
      else
         Use_ESR := Raw_ESR;
         EC := Shift_Right (Use_ESR, 26) and 16#3F#;
      end if;

      if EC in 16#20# | 16#21# | 16#24# | 16#25# then
         FSC := Use_ESR and 16#3F#;
         userMode := (EC = 16#20# or else EC = 16#24# or else (Raw_SPSR and 16#F#) = 0);
         write := (EC in 16#24# | 16#25#) and then ((Use_ESR and 16#40#) /= 0);
         isExec := EC in 16#20# | 16#21#;
         --  DFSC/IFSC 0x04..0x07 = Translation fault (non-present); 0x0C..0x0F = Permission fault
         present := not (FSC in 16#04# .. 16#07#);
         if isExec and then FSC in 16#0C# .. 16#0F# then
            nxeViolation := True;
         end if;
      else
         present       := Util.isBitSet (err, 0);
         write         := Util.isBitSet (err, 1);
         userMode      := Util.isBitSet (err, 2);
         reservedWrite := Util.isBitSet (err, 3);
         isExec        := Util.isBitSet (err, 4);
         nxeViolation  := present and then isExec;
      end if;

      if reservedWrite then
         raise PageFaultException with "Reserved bit in paging structure";
      end if;

      if nxeViolation then
         if userMode then
            TextIO.beginPrivate;
            println ("NXE violation in user process!");
            TextIO.endPrivate;
            Record_Fault (Device_Memory_Publication.Execute_Protection);
            Process.kill (pid);
            return;
         else
            println ("NXE violation in kernel!");
            raise NXEException with "NXE violated in the kernel.";
         end if;
      end if;

      case present is
         when True =>
            if write then
               if userMode then
                  TextIO.beginPrivate;
                  println ("USER-MEMORY-FAULT: pid" &
                    Integer'Image (Integer (pid)) & " address" &
                    Unsigned_64'Image (Unsigned_64 (To_Integer (faultAddr))) &
                    " kind=write-protection");
                  TextIO.endPrivate;
                  Record_Fault (Device_Memory_Publication.Write_Protection);
                  Process.kill (pid);
               else
                  print ("Kernel page-protection write violation: ");
                  println (faultAddr);
                  raise PageFaultException with "Kernel tried to write non-writable page";
               end if;
            else
               if userMode then
                  TextIO.beginPrivate;
                  println ("USER-MEMORY-FAULT: pid" &
                    Integer'Image (Integer (pid)) & " address" &
                    Unsigned_64'Image (Unsigned_64 (To_Integer (faultAddr))) &
                    " kind=read-protection");
                  TextIO.endPrivate;
                  Record_Fault (Device_Memory_Publication.Read_Protection);
                  Process.kill (pid);
               else
                  print ("Kernel page-protection read violation: ");
                  println (faultAddr);
                  raise PageFaultException with "Kernel tried to read non-readable page";
               end if;
            end if;
         when False =>
            if userMode then
               Process.pageFault
                 (pid, faultAddr, Write => write, Error_Code => err, Execute => isExec);
            else
               declare
                  handled : Boolean;
               begin
                  Process.kernelUserFault (pid, faultAddr, write, handled);
                  if handled then
                     return;
                  end if;
               end;
               print ("Kernel non-present page fault: ");
               println (faultAddr);
               raise PageFaultException with "Kernel non-present page fault.";
            end if;
      end case;
   end handlePageFault;

   procedure setup is
   begin
      setupIDT;
      loadIDT;
   end setup;

   procedure setupIDT with
      SPARK_Mode => Off
   is
   begin
      validIDT := True;
   end setupIDT;

   procedure loadIDT with
      SPARK_Mode => Off
   is
      VBAR : constant Unsigned_64 := Unsigned_64 (Util.addrToNum (vector_table'Address));
   begin
      Asm ("msr vbar_el1, %0" & ASCII.LF & ASCII.HT & "isb",
           Inputs   => Unsigned_64'Asm_Input ("r", VBAR),
           Clobber  => "memory",
           Volatile => True);
   end loadIDT;

   procedure setInterruptController (cont : in InterruptController) with
      SPARK_Mode => On
   is
   begin
      intController := cont;
      initialized := True;
   end setInterruptController;

   procedure setLAPICBaseAddress (lapicBase : in virtmem.PhysAddress) with
      SPARK_Mode => On
   is
   begin
      lapicAddr := To_Address (virtmem.P2V (lapicBase));
   end setLAPICBaseAddress;

   function calculateIDTP (idtPtr : in System.Address) return IDTPointer
      with SPARK_Mode => On
   is
      myidtp : IDTPointer;
   begin
      myidtp.size := 0;
      myidtp.base := Util.addrToNum (idtPtr);
      return myidtp;
   end calculateIDTP;

   function createIDTEntry
     (handler     : in Unsigned_64;
      isTrap      : in Boolean;
      gdtSelector : in segment.GDTOffset;
      dpl         : in x86.PrivilegeLevel;
      ist         : in IST_Slot := 0) return IDTEntry
   with SPARK_Mode => On
   is
      pragma Unreferenced (handler, isTrap, gdtSelector, dpl, ist);
      newidt : IDTEntry;
   begin
      return newidt;
   end createIDTEntry;

   procedure createIDT with SPARK_Mode => Off is
   begin
      null;
   end createIDT;

   function getLAPICTimerInterval return Unsigned_32 is
   begin
      return lapicTimerInterval;
   end getLAPICTimerInterval;

   procedure setLAPICTimerInterval (interval : in Unsigned_32) is
   begin
      lapicTimerInterval := interval;
   end setLAPICTimerInterval;

   procedure Export_APIC_State (Snap : out APIC_Hot_Swap_State)
     with SPARK_Mode => Off
   is
      use type System.Address;
   begin
      Snap.Controller := intController;
      if lapicAddr /= System.Null_Address then
         Snap.LAPIC_Phys := Virtmem.V2P (lapicAddr);
      else
         Snap.LAPIC_Phys := 0;
      end if;
      Snap.Timer_Interval := lapicTimerInterval;
   end Export_APIC_State;

   procedure Adopt_APIC_State (Snap : in APIC_Hot_Swap_State)
     with SPARK_Mode => Off
   is
   begin
      intController := Snap.Controller;
      if Snap.LAPIC_Phys /= 0 then
         lapicAddr := Virtmem.P2Va (Snap.LAPIC_Phys);
      else
         lapicAddr := System.Null_Address;
      end if;
      lapicTimerInterval := Snap.Timer_Interval;
   end Adopt_APIC_State;

end Interrupts;
