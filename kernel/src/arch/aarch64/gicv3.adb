------------------------------------------------------------------------------
--  CuBitOS — ARM GICv3 Interrupt Controller Driver
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Machine_Code; use System.Machine_Code;
with GICv2;
with GICv3_ITS;

package body GICv3 with SPARK_Mode => Off is

   Linear_Base : constant Unsigned_64 := 16#FFFF_8000_0000_0000#;

   --  GICD register offsets
   GICD_CTLR_Off        : constant Unsigned_64 := 16#0000#;
   GICD_TYPER_Off       : constant Unsigned_64 := 16#0004#;
   GICD_IGROUPR_Off     : constant Unsigned_64 := 16#0080#;
   GICD_ISENABLER_Off   : constant Unsigned_64 := 16#0100#;
   GICD_ICENABLER_Off   : constant Unsigned_64 := 16#0180#;
   GICD_IPRIORITYR_Off  : constant Unsigned_64 := 16#0400#;
   GICD_ICFGR_Off       : constant Unsigned_64 := 16#0C00#;
   GICD_IGRPMODR_Off    : constant Unsigned_64 := 16#0D00#;
   GICD_IROUTER_Off     : constant Unsigned_64 := 16#6000#;

   GICD_CTLR_EnableGrp1 : constant Unsigned_32 := 16#0000_0002#;
   GICD_CTLR_ARE_NS     : constant Unsigned_32 := 16#0000_0010#;
   GICD_CTLR_RWP        : constant Unsigned_32 := 16#8000_0000#;

   --  GICR RD_base register offsets
   GICR_CTLR_Off        : constant Unsigned_64 := 16#0000#;
   GICR_CTLR_RWP        : constant Unsigned_32 := 16#0000_0008#;
   GICR_TYPER_Off       : constant Unsigned_64 := 16#0008#;
   GICR_TYPER_VLPIS     : constant Unsigned_32 := 16#0000_0002#;
   GICR_TYPER_Last      : constant Unsigned_32 := 16#0000_0010#;
   GICR_WAKER_Off       : constant Unsigned_64 := 16#0014#;
   GICR_WAKER_ProcSleep : constant Unsigned_32 := 16#0000_0002#;
   GICR_WAKER_ChildAslp : constant Unsigned_32 := 16#0000_0004#;

   --  GICR SGI_base register offsets
   GICR_SGI_Offset      : constant Unsigned_64 := 16#0001_0000#;
   GICR_Stride_GICv3    : constant Unsigned_64 := 16#0002_0000#;
   GICR_Stride_GICv4    : constant Unsigned_64 := 16#0004_0000#;
   GICR_IGROUPR0_Off    : constant Unsigned_64 := 16#0080#;
   GICR_ISENABLER0_Off  : constant Unsigned_64 := 16#0100#;
   GICR_ICENABLER0_Off  : constant Unsigned_64 := 16#0180#;
   GICR_IPRIORITYR0_Off : constant Unsigned_64 := 16#0400#;
   GICR_IPRIORITYR6_Off : constant Unsigned_64 := 16#0418#; -- PPIs 24..27
   GICR_IGRPMODR0_Off   : constant Unsigned_64 := 16#0D00#;

   --  ARM Generic Virtual Timer PPI 27 + SGIs 0..15
   PPI_Virtual_Timer_Bit : constant Unsigned_32 := Shift_Left (1, 27);
   SGI_All_Mask          : constant Unsigned_32 := 16#0000_FFFF#;

   Current_Mode      : GIC_Mode    := Mode_GICv3 with Atomic;
   GICD_Virt         : Unsigned_64 := GICD_Base with Atomic;
   GICR_Virt         : Unsigned_64 := GICR_Base with Atomic;
   GICD_Phys_Val     : Unsigned_64 := 16#0800_0000# with Atomic;
   GICR_Phys_Val     : Unsigned_64 := 16#080A_0000# with Atomic;
   GICC_Phys_Val     : Unsigned_64 := 0 with Atomic;
   MSI_Phys_Val      : Unsigned_64 := 0 with Atomic;
   MSI_SPI_Base_Val  : Unsigned_32 := 0 with Atomic;
   MSI_SPI_Count_Val : Unsigned_32 := 0 with Atomic;
   MSI_TYPER_Off     : constant Unsigned_64 := 16#0008#;

   type U64_Atomic_Array is array (0 .. Max_CPUs - 1) of Unsigned_64 with Atomic_Components;
   CPU_MPIDRs : U64_Atomic_Array := [others => 0];
   CPU_GICRs  : U64_Atomic_Array := [others => 0];

   GICD_Spinlock : aliased Unsigned_32 := 0 with Atomic;

   --  HVF-safe single-register MMIO accessors (never post-indexed or paired)
   function Read32 (Addr : Unsigned_64) return Unsigned_32 with Inline is
      Val : Unsigned_32;
   begin
      Asm ("ldr %w0, [%1]",
           Outputs  => Unsigned_32'Asm_Output ("=r", Val),
           Inputs   => Unsigned_64'Asm_Input ("r", Addr),
           Clobber  => "memory",
           Volatile => True);
      return Val;
   end Read32;

   procedure Write32 (Addr : Unsigned_64; Value : Unsigned_32) with Inline is
   begin
      Asm ("str %w0, [%1]",
           Inputs   => [Unsigned_32'Asm_Input ("r", Value),
                        Unsigned_64'Asm_Input ("r", Addr)],
           Clobber  => "memory",
           Volatile => True);
   end Write32;

   function Read64 (Addr : Unsigned_64) return Unsigned_64 with Inline is
      Val : Unsigned_64;
   begin
      Asm ("ldr %0, [%1]",
           Outputs  => Unsigned_64'Asm_Output ("=r", Val),
           Inputs   => Unsigned_64'Asm_Input ("r", Addr),
           Clobber  => "memory",
           Volatile => True);
      return Val;
   end Read64;

   procedure Write64 (Addr : Unsigned_64; Value : Unsigned_64) with Inline is
   begin
      Asm ("str %0, [%1]",
           Inputs   => [Unsigned_64'Asm_Input ("r", Value),
                        Unsigned_64'Asm_Input ("r", Addr)],
           Clobber  => "memory",
           Volatile => True);
   end Write64;

   function Read_MPIDR_EL1 return Unsigned_64 with Inline is
      Val : Unsigned_64;
   begin
      Asm ("mrs %0, mpidr_el1",
           Outputs  => Unsigned_64'Asm_Output ("=r", Val),
           Volatile => True);
      return Val;
   end Read_MPIDR_EL1;

   function MPIDR_To_Aff32 (MPIDR : Unsigned_64) return Unsigned_32 with Inline is
      Aff_Low : constant Unsigned_64 := MPIDR and 16#00FF_FFFF#;
      Aff3    : constant Unsigned_64 := Shift_Right (MPIDR and 16#FF_0000_0000#, 8);
   begin
      return Unsigned_32 (Aff_Low or Aff3);
   end MPIDR_To_Aff32;

   function MPIDR_To_Router (MPIDR : Unsigned_64) return Unsigned_64 with Inline is
   begin
      return MPIDR and 16#FF_00FF_FFFF#;
   end MPIDR_To_Router;

   procedure Acquire_GICD_Lock (Saved_DAIF : out Unsigned_64) is
      Lock_Addr : constant System.Address := GICD_Spinlock'Address;
   begin
      Asm ("mrs %0, daif"          & ASCII.LF & ASCII.HT &
           "msr daifset, #2"       & ASCII.LF & ASCII.HT &
           "1: ldaxr w9, [%1]"     & ASCII.LF & ASCII.HT &
           "cbnz w9, 2f"           & ASCII.LF & ASCII.HT &
           "mov w10, #1"           & ASCII.LF & ASCII.HT &
           "stlxr w11, w10, [%1]"  & ASCII.LF & ASCII.HT &
           "cbnz w11, 2f"          & ASCII.LF & ASCII.HT &
           "b 3f"                  & ASCII.LF & ASCII.HT &
           "2: yield"              & ASCII.LF & ASCII.HT &
           "b 1b"                  & ASCII.LF & ASCII.HT &
           "3:",
           Outputs  => Unsigned_64'Asm_Output ("=&r", Saved_DAIF),
           Inputs   => System.Address'Asm_Input ("r", Lock_Addr),
           Clobber  => "x9, x10, x11, cc, memory",
           Volatile => True);
   end Acquire_GICD_Lock;

   procedure Release_GICD_Lock (Saved_DAIF : Unsigned_64) is
      Lock_Addr : constant System.Address := GICD_Spinlock'Address;
   begin
      Asm ("stlr wzr, [%0]" & ASCII.LF & ASCII.HT &
           "msr daif, %1",
           Inputs   => [System.Address'Asm_Input ("r", Lock_Addr),
                        Unsigned_64'Asm_Input ("r", Saved_DAIF)],
           Clobber  => "memory",
           Volatile => True);
   end Release_GICD_Lock;

   procedure Wait_GICD_RWP is
      Base  : constant Unsigned_64 := GICD_Virt;
      Spins : Natural := 0;
   begin
      while (Read32 (Base + GICD_CTLR_Off) and GICD_CTLR_RWP) /= 0 loop
         Spins := Spins + 1;
         exit when Spins >= 1_000_000;
      end loop;
   end Wait_GICD_RWP;

   procedure Wait_GICR_RWP (RD_Base : Unsigned_64) is
      Spins : Natural := 0;
   begin
      while (Read32 (RD_Base + GICR_CTLR_Off) and GICR_CTLR_RWP) /= 0 loop
         Spins := Spins + 1;
         exit when Spins >= 1_000_000;
      end loop;
   end Wait_GICR_RWP;

   procedure Configure (GICD_Phys, GICR_Phys : Unsigned_64) is
   begin
      Current_Mode  := Mode_GICv3;
      GICC_Phys_Val := 0;
      if GICD_Phys /= 0 then
         GICD_Phys_Val := GICD_Phys;
         GICD_Virt := Linear_Base + GICD_Phys;
      end if;
      if GICR_Phys /= 0 then
         GICR_Phys_Val := GICR_Phys;
         GICR_Virt := Linear_Base + GICR_Phys;
      end if;
   end Configure;

   procedure Configure_GICv2 (GICD_Phys, GICC_Phys : Unsigned_64) is
   begin
      Current_Mode  := Mode_GICv2;
      GICD_Phys_Val := GICD_Phys;
      GICR_Phys_Val := 0;
      GICC_Phys_Val := GICC_Phys;
      GICD_Virt     := (if GICD_Phys /= 0 then Linear_Base + GICD_Phys else 0);
      GICR_Virt     := 0;
      GICv2.Configure (GICD_Phys, GICC_Phys);
   end Configure_GICv2;

   function Active_Mode return GIC_Mode is (Current_Mode);
   function GICD_Phys_Base return Unsigned_64 is (GICD_Phys_Val);
   function GICR_Phys_Base return Unsigned_64 is (GICR_Phys_Val);
   function GICC_Phys_Base return Unsigned_64 is (GICC_Phys_Val);

   procedure Configure_MSI_Frame
     (Phys_Base  : Unsigned_64;
      SPI_Base   : Unsigned_32;
      SPI_Count  : Unsigned_32;
      Read_TYPER : Boolean := False)
   is
      Base_SPI : Unsigned_32 := SPI_Base;
      Num_SPI  : Unsigned_32 := SPI_Count;
      Typer    : Unsigned_32;
   begin
      if Phys_Base = 0 then
         return;
      end if;
      if Read_TYPER then
         Typer := Read32 (Linear_Base + Phys_Base + MSI_TYPER_Off);
         Base_SPI := Shift_Right (Typer, 16) and 16#03FF#;
         Num_SPI := Typer and 16#03FF#;
      end if;
      if Base_SPI >= 32 and then Num_SPI > 0 and then Base_SPI + Num_SPI <= 1020 then
         MSI_Phys_Val := Phys_Base;
         MSI_SPI_Base_Val := Base_SPI;
         MSI_SPI_Count_Val := Num_SPI;
      end if;
   end Configure_MSI_Frame;

   function MSI_Frame_Base return Unsigned_64 is (MSI_Phys_Val);
   function MSI_SPI_Base return Unsigned_32 is (MSI_SPI_Base_Val);
   function MSI_SPI_Count return Unsigned_32 is (MSI_SPI_Count_Val);

   function Is_MSI_SPI (IntID : Unsigned_32) return Boolean is
      Base_SPI  : constant Unsigned_32 := MSI_SPI_Base_Val;
      Count_SPI : constant Unsigned_32 := MSI_SPI_Count_Val;
   begin
      return MSI_Phys_Val /= 0
        and then IntID >= Base_SPI
        and then IntID - Base_SPI < Count_SPI
        and then IntID - Base_SPI < Unsigned_32 (Device_Vector_ABI.Vector_Count);
   end Is_MSI_SPI;

   function SPI_To_Device_Vector
     (IntID : Unsigned_32) return Device_Vector_ABI.Device_Vector
   is
   begin
      if Is_MSI_SPI (IntID) then
         return Device_Vector_ABI.Device_Vector
           (Device_Vector_ABI.First_Vector + Natural (IntID - MSI_SPI_Base_Val));
      end if;
      return Device_Vector_ABI.First_Vector;
   end SPI_To_Device_Vector;

   procedure Device_Vector_To_SPI
     (Vec   : Device_Vector_ABI.Device_Vector;
      SPI   : out Unsigned_32;
      Valid : out Boolean)
   is
      Idx : constant Unsigned_32 := Unsigned_32 (Vec - Device_Vector_ABI.First_Vector);
   begin
      if MSI_Phys_Val /= 0 and then Idx < MSI_SPI_Count_Val
        and then MSI_SPI_Base_Val + Idx < 1020
      then
         SPI := MSI_SPI_Base_Val + Idx;
         Valid := True;
      else
         SPI := 0;
         Valid := False;
      end if;
   end Device_Vector_To_SPI;

   procedure Register_CPU_MPIDR (CPU : Natural; MPIDR : Unsigned_64) is
   begin
      if CPU < Max_CPUs then
         CPU_MPIDRs (CPU) := MPIDR and 16#FF_00FF_FFFF#;
      end if;
   end Register_CPU_MPIDR;

   function Get_CPU_MPIDR (CPU : Natural) return Unsigned_64 is
   begin
      if CPU < Max_CPUs then
         return CPU_MPIDRs (CPU);
      end if;
      return Unsigned_64 (CPU);
   end Get_CPU_MPIDR;

   procedure Discover_Redistributors (MPIDRs : out MPIDR_Array; Count : out Natural) is
      Addr     : Unsigned_64 := GICR_Virt;
      Typer    : Unsigned_64;
      Typer_Lo : Unsigned_32;
      Typer_Hi : Unsigned_32;
      MPIDR    : Unsigned_64;
   begin
      MPIDRs := [others => 0];
      Count := 0;

      for I in 0 .. Max_CPUs - 1 loop
         Typer    := Read64 (Addr + GICR_TYPER_Off);
         Typer_Lo := Unsigned_32 (Typer and 16#FFFF_FFFF#);
         Typer_Hi := Unsigned_32 (Shift_Right (Typer, 32) and 16#FFFF_FFFF#);
         exit when Typer = 16#FFFF_FFFF_FFFF_FFFF#;

         MPIDR := Unsigned_64 (Typer_Hi and 16#00FF_FFFF#)
           or Shift_Left (Unsigned_64 (Typer_Hi and 16#FF00_0000#), 8);
         MPIDRs (Count) := MPIDR;
         Count := Count + 1;

         exit when (Typer_Lo and GICR_TYPER_Last) /= 0;
         if (Typer_Lo and GICR_TYPER_VLPIS) /= 0 then
            Addr := Addr + GICR_Stride_GICv4;
         else
            Addr := Addr + GICR_Stride_GICv3;
         end if;
      end loop;
   end Discover_Redistributors;

   function Find_Current_Redistributor return Unsigned_64 is
      Target_Aff : constant Unsigned_32 := MPIDR_To_Aff32 (Read_MPIDR_EL1);
      Addr       : Unsigned_64 := GICR_Virt;
      Typer      : Unsigned_64;
      Typer_Lo   : Unsigned_32;
      Typer_Hi   : Unsigned_32;
   begin
      for I in 0 .. Max_CPUs - 1 loop
         Typer    := Read64 (Addr + GICR_TYPER_Off);
         Typer_Lo := Unsigned_32 (Typer and 16#FFFF_FFFF#);
         Typer_Hi := Unsigned_32 (Shift_Right (Typer, 32) and 16#FFFF_FFFF#);
         exit when Typer = 16#FFFF_FFFF_FFFF_FFFF#;

         if Typer_Hi = Target_Aff then
            return Addr;
         end if;

         exit when (Typer_Lo and GICR_TYPER_Last) /= 0;
         if (Typer_Lo and GICR_TYPER_VLPIS) /= 0 then
            Addr := Addr + GICR_Stride_GICv4;
         else
            Addr := Addr + GICR_Stride_GICv3;
         end if;
      end loop;
      return GICR_Virt;
   end Find_Current_Redistributor;

   function Current_Redistributor return Unsigned_64 is
      Self_Aff : constant Unsigned_32 := MPIDR_To_Aff32 (Read_MPIDR_EL1);
   begin
      for I in 0 .. Max_CPUs - 1 loop
         if CPU_GICRs (I) /= 0 and then MPIDR_To_Aff32 (CPU_MPIDRs (I)) = Self_Aff then
            return CPU_GICRs (I);
         end if;
      end loop;
      return Find_Current_Redistributor;
   end Current_Redistributor;

   function Max_IRQ_Lines return Natural is
      Typer : constant Unsigned_32 := Read32 (GICD_Virt + GICD_TYPER_Off);
      Lines : constant Natural := Natural (Typer and 16#1F#);
      Total : constant Natural := 32 * (Lines + 1);
   begin
      return Natural'Min (Total, 1020);
   end Max_IRQ_Lines;

   function Max_SPIs return Natural is
   begin
      if Current_Mode = Mode_GICv2 then
         return GICv2.Max_SPIs;
      end if;
      declare
         Total : constant Natural := Max_IRQ_Lines;
      begin
         if Total > 32 then
            return Total - 32;
         end if;
         return 0;
      end;
   end Max_SPIs;

   procedure Init_CPU (CPU : Natural := 0) is
   begin
      if Current_Mode = Mode_GICv2 then
         declare
            MPIDR : constant Unsigned_64 := Read_MPIDR_EL1 and 16#FF_00FF_FFFF#;
         begin
            if CPU < Max_CPUs then
               CPU_MPIDRs (CPU) := MPIDR;
            end if;
         end;
         GICv2.Init_CPU (CPU);
         return;
      end if;
      declare
         RD_Base  : constant Unsigned_64 := Find_Current_Redistributor;
         SGI_Base : constant Unsigned_64 := RD_Base + GICR_SGI_Offset;
         Waker    : Unsigned_32;
         Prio     : Unsigned_32;
         Val      : Unsigned_64;
         Spins    : Natural := 0;
         MPIDR    : constant Unsigned_64 := Read_MPIDR_EL1 and 16#FF_00FF_FFFF#;
      begin
         if CPU < Max_CPUs then
            CPU_MPIDRs (CPU) := MPIDR;
            CPU_GICRs (CPU)  := RD_Base;
         end if;

         --  1. Wake this CPU's Redistributor (clear ProcessorSleep, wait ChildrenAsleep = 0)
         Waker := Read32 (RD_Base + GICR_WAKER_Off);
         Waker := Waker and (not GICR_WAKER_ProcSleep);
         Write32 (RD_Base + GICR_WAKER_Off, Waker);
         while (Read32 (RD_Base + GICR_WAKER_Off) and GICR_WAKER_ChildAslp) /= 0 loop
            Spins := Spins + 1;
            exit when Spins >= 1_000_000;
         end loop;

         --  2. Configure SGIs 0..15 and PPI 27 (Virtual Timer) in Group 1 NS
         Write32
           (SGI_Base + GICR_IGROUPR0_Off,
            Read32 (SGI_Base + GICR_IGROUPR0_Off) or SGI_All_Mask or PPI_Virtual_Timer_Bit);
         Write32
           (SGI_Base + GICR_IGRPMODR0_Off,
            Read32 (SGI_Base + GICR_IGRPMODR0_Off) and (not (SGI_All_Mask or PPI_Virtual_Timer_Bit)));

         --  Set priority 0x80 for SGIs 0..15
         for Reg_Idx in Unsigned_64 range 0 .. 3 loop
            Write32 (SGI_Base + GICR_IPRIORITYR0_Off + Reg_Idx * 4, 16#8080_8080#);
         end loop;

         --  Set priority 0x80 for PPI 27 (byte 3 of IPRIORITYR6)
         Prio := Read32 (SGI_Base + GICR_IPRIORITYR6_Off);
         Prio := (Prio and 16#00FF_FFFF#) or 16#8000_0000#;
         Write32 (SGI_Base + GICR_IPRIORITYR6_Off, Prio);

         --  Enable SGIs 0..15 and PPI 27
         Write32 (SGI_Base + GICR_ISENABLER0_Off, SGI_All_Mask or PPI_Virtual_Timer_Bit);
         Wait_GICR_RWP (RD_Base);

         --  3. Enable CPU System Register Interface (ICC_*_EL1)
         Asm ("mrs %0, icc_sre_el1",
              Outputs  => Unsigned_64'Asm_Output ("=r", Val),
              Volatile => True);
         Val := Val or 16#1#;
         Asm ("msr icc_sre_el1, %0" & ASCII.LF & ASCII.HT & "isb",
              Inputs   => Unsigned_64'Asm_Input ("r", Val),
              Volatile => True);

         --  EOImode = 0 so writing ICC_EOIR1_EL1 drops priority and deactivates
         Val := 0;
         Asm ("msr icc_ctlr_el1, %0" & ASCII.LF & ASCII.HT & "isb",
              Inputs   => Unsigned_64'Asm_Input ("r", Val),
              Volatile => True);

         --  Unmask all interrupt priorities (PMR = 0xFF) and reset binary point
         Val := 16#FF#;
         Asm ("msr icc_pmr_el1, %0",
              Inputs   => Unsigned_64'Asm_Input ("r", Val),
              Volatile => True);

         Val := 0;
         Asm ("msr icc_bpr1_el1, %0",
              Inputs   => Unsigned_64'Asm_Input ("r", Val),
              Volatile => True);

         --  Enable Group 1 interrupts at the CPU interface
         Val := 1;
         Asm ("msr icc_igrpen1_el1, %0" & ASCII.LF & ASCII.HT & "isb",
              Inputs   => Unsigned_64'Asm_Input ("r", Val),
              Volatile => True);

         --  4. Enable GICR LPIs and register this CPU's ITS collection (MAPC)
         GICv3_ITS.Init_CPU (CPU, RD_Base);
      end;
   end Init_CPU;

   procedure Initialize is
   begin
      if Current_Mode = Mode_GICv2 then
         CPU_MPIDRs (0) := Read_MPIDR_EL1 and 16#FF_00FF_FFFF#;
         GICv2.Initialize;
         return;
      end if;
      declare
         Base    : constant Unsigned_64 := GICD_Virt;
         Ctlr    : Unsigned_32;
         Max_IRQ : constant Natural := Max_IRQ_Lines;
         Banks   : constant Natural := (Max_IRQ + 31) / 32;
      begin
         --  1. Configure GICD: set ARE_NS first, wait RWP, then EnableGrp1NS + ARE_NS
         Wait_GICD_RWP;
         Ctlr := Read32 (Base + GICD_CTLR_Off);
         Write32 (Base + GICD_CTLR_Off, (Ctlr and 16#0000_0040#) or GICD_CTLR_ARE_NS);
         Wait_GICD_RWP;

         --  Put all SPIs (bank >= 1, IntID >= 32) in Group 1 NS and disable initially
         for Bank in 1 .. Banks - 1 loop
            declare
               Off : constant Unsigned_64 := Unsigned_64 (Bank) * 4;
            begin
               Write32 (Base + GICD_ICENABLER_Off + Off, 16#FFFF_FFFF#);
               Write32 (Base + GICD_IGROUPR_Off + Off, 16#FFFF_FFFF#);
               Write32 (Base + GICD_IGRPMODR_Off + Off, 0);
            end;
         end loop;

         for Prio_Idx in 8 .. (Max_IRQ / 4) - 1 loop
            Write32 (Base + GICD_IPRIORITYR_Off + Unsigned_64 (Prio_Idx) * 4, 16#A0A0_A0A0#);
         end loop;

         Ctlr := Read32 (Base + GICD_CTLR_Off);
         Write32
           (Base + GICD_CTLR_Off,
            Ctlr or GICD_CTLR_EnableGrp1 or GICD_CTLR_ARE_NS);
         Wait_GICD_RWP;

         --  2. Initialize GICv3 ITS (if MADT Type 15 is present) before CPU 0
         GICv3_ITS.Initialize (Base);

         --  3. Initialize BSP (CPU 0) Redistributor and CPU Interface
         Init_CPU (CPU => 0);
      end;
   end Initialize;

   procedure Send_SGI (Target_CPU : Natural; SGI_ID : Unsigned_32) is
      MPIDR      : Unsigned_64;
      Aff0       : Unsigned_64;
      Aff1       : Unsigned_64;
      Aff2       : Unsigned_64;
      Aff3       : Unsigned_64;
      RS         : Unsigned_64;
      Target_Bit : Unsigned_64;
      Val        : Unsigned_64;
   begin
      if Current_Mode = Mode_GICv2 then
         GICv2.Send_SGI (Target_CPU, SGI_ID);
         return;
      end if;
      if Target_CPU < Max_CPUs then
         MPIDR := CPU_MPIDRs (Target_CPU);
         if MPIDR = 0 and then Target_CPU /= 0 then
            MPIDR := Unsigned_64 (Target_CPU);
         end if;
      else
         MPIDR := Unsigned_64 (Target_CPU);
      end if;

      Aff0 := MPIDR and 16#FF#;
      Aff1 := Shift_Right (MPIDR, 8) and 16#FF#;
      Aff2 := Shift_Right (MPIDR, 16) and 16#FF#;
      Aff3 := Shift_Right (MPIDR, 32) and 16#FF#;
      RS   := Shift_Right (Aff0, 4) and 16#0F#;
      Target_Bit := Shift_Left (Unsigned_64'(1), Natural (Aff0 and 16#0F#));

      Val := Target_Bit
        or Shift_Left (Aff1, 16)
        or Shift_Left (Unsigned_64 (SGI_ID and 16#0F#), 24)
        or Shift_Left (Aff2, 32)
        or Shift_Left (RS, 44)
        or Shift_Left (Aff3, 48);

      Asm ("dsb ishst" & ASCII.LF & ASCII.HT &
           "msr icc_sgi1r_el1, %0" & ASCII.LF & ASCII.HT &
           "isb",
           Inputs   => Unsigned_64'Asm_Input ("r", Val),
           Clobber  => "memory",
           Volatile => True);
   end Send_SGI;

   procedure Broadcast_SGI (SGI_ID : Unsigned_32) is
   begin
      if Current_Mode = Mode_GICv2 then
         GICv2.Broadcast_SGI (SGI_ID);
         return;
      end if;
      --  IRM = 1 (bit 40): route to all PEs except self
      declare
         Val : constant Unsigned_64 :=
           Shift_Left (Unsigned_64 (SGI_ID and 16#0F#), 24)
           or Shift_Left (Unsigned_64'(1), 40);
      begin
         Asm ("dsb ishst" & ASCII.LF & ASCII.HT &
              "msr icc_sgi1r_el1, %0" & ASCII.LF & ASCII.HT &
              "isb",
              Inputs   => Unsigned_64'Asm_Input ("r", Val),
              Clobber  => "memory",
              Volatile => True);
      end;
   end Broadcast_SGI;

   procedure Set_IRQ_Affinity (IntID : Unsigned_32; Target_CPU : Natural) is
      Router_Val : Unsigned_64;
      MPIDR      : Unsigned_64;
   begin
      if Current_Mode = Mode_GICv2 then
         GICv2.Set_IRQ_Affinity (IntID, Target_CPU);
         return;
      end if;
      if IntID < 32 or else IntID >= 1020 then
         return;
      end if;
      MPIDR := Get_CPU_MPIDR (Target_CPU);
      if MPIDR = 0 and then Target_CPU /= 0 then
         MPIDR := Unsigned_64 (Target_CPU);
      end if;
      Router_Val := MPIDR_To_Router (MPIDR);
      Write64 (GICD_Virt + GICD_IROUTER_Off + Unsigned_64 (IntID) * 8, Router_Val);
   end Set_IRQ_Affinity;

   procedure Enable_IRQ
     (IntID           : Unsigned_32;
      Target_CPU      : Natural := 0;
      Level_Triggered : Boolean := False)
   is
      Saved_DAIF : Unsigned_64;
      Bank       : constant Unsigned_64 := Unsigned_64 (IntID / 32);
      Bit        : constant Unsigned_32 := Shift_Left (1, Natural (IntID mod 32));
   begin
      if Current_Mode = Mode_GICv2 then
         GICv2.Enable_IRQ (IntID, Target_CPU, Level_Triggered);
         return;
      end if;
      if IntID >= 1020 then
         return;
      end if;

      if IntID < 32 then
         declare
            RD_Base  : constant Unsigned_64 := Current_Redistributor;
            SGI_Base : constant Unsigned_64 := RD_Base + GICR_SGI_Offset;
         begin
            Write32 (SGI_Base + GICR_IGROUPR0_Off, Read32 (SGI_Base + GICR_IGROUPR0_Off) or Bit);
            Write32 (SGI_Base + GICR_IGRPMODR0_Off, Read32 (SGI_Base + GICR_IGRPMODR0_Off) and (not Bit));
            Write32 (SGI_Base + GICR_ISENABLER0_Off, Bit);
            Wait_GICR_RWP (RD_Base);
         end;
         return;
      end if;

      Acquire_GICD_Lock (Saved_DAIF);
      declare
         Base     : constant Unsigned_64 := GICD_Virt;
         Reg_Off  : constant Unsigned_64 := Bank * 4;
         Cfg_Off  : constant Unsigned_64 := Unsigned_64 (IntID / 16) * 4;
         Cfg_Bit  : constant Unsigned_32 := Shift_Left (2, Natural ((IntID mod 16) * 2));
         Cfg_Val  : Unsigned_32;
         Prio_Off : constant Unsigned_64 := Unsigned_64 (IntID / 4) * 4;
         Prio_Sh  : constant Natural := Natural ((IntID mod 4) * 8);
         Prio_Val : Unsigned_32;
      begin
         Write32 (Base + GICD_IGROUPR_Off + Reg_Off,
                  Read32 (Base + GICD_IGROUPR_Off + Reg_Off) or Bit);
         Write32 (Base + GICD_IGRPMODR_Off + Reg_Off,
                  Read32 (Base + GICD_IGRPMODR_Off + Reg_Off) and (not Bit));

         Cfg_Val := Read32 (Base + GICD_ICFGR_Off + Cfg_Off);
         if Level_Triggered then
            Cfg_Val := Cfg_Val and (not Cfg_Bit);
         else
            Cfg_Val := Cfg_Val or Cfg_Bit;
         end if;
         Write32 (Base + GICD_ICFGR_Off + Cfg_Off, Cfg_Val);

         Prio_Val := Read32 (Base + GICD_IPRIORITYR_Off + Prio_Off);
         Prio_Val := (Prio_Val and (not Shift_Left (Unsigned_32'(16#FF#), Prio_Sh)))
                     or Shift_Left (Unsigned_32'(16#80#), Prio_Sh);
         Write32 (Base + GICD_IPRIORITYR_Off + Prio_Off, Prio_Val);

         Set_IRQ_Affinity (IntID, Target_CPU);
         Write32 (Base + GICD_ISENABLER_Off + Reg_Off, Bit);
         Wait_GICD_RWP;
      end;
      Release_GICD_Lock (Saved_DAIF);
   end Enable_IRQ;

   procedure Disable_IRQ (IntID : Unsigned_32) is
      Bank : constant Unsigned_64 := Unsigned_64 (IntID / 32);
      Bit  : constant Unsigned_32 := Shift_Left (1, Natural (IntID mod 32));
   begin
      if Current_Mode = Mode_GICv2 then
         GICv2.Disable_IRQ (IntID);
         return;
      end if;
      if IntID >= 1020 then
         return;
      end if;

      if IntID < 32 then
         declare
            RD_Base  : constant Unsigned_64 := Current_Redistributor;
            SGI_Base : constant Unsigned_64 := RD_Base + GICR_SGI_Offset;
         begin
            Write32 (SGI_Base + GICR_ICENABLER0_Off, Bit);
            Wait_GICR_RWP (RD_Base);
         end;
         return;
      end if;

      Write32 (GICD_Virt + GICD_ICENABLER_Off + Bank * 4, Bit);
      Wait_GICD_RWP;
   end Disable_IRQ;

   function Acknowledge return Unsigned_32 is
      Raw : Unsigned_64;
   begin
      if Current_Mode = Mode_GICv2 then
         return GICv2.Acknowledge;
      end if;
      Asm ("mrs %0, icc_iar1_el1",
           Outputs  => Unsigned_64'Asm_Output ("=r", Raw),
           Volatile => True);
      return Unsigned_32 (Raw and 16#00FF_FFFF#);
   end Acknowledge;

   procedure End_Of_Interrupt (IntID : Unsigned_32) is
      Val : constant Unsigned_64 := Unsigned_64 (IntID);
   begin
      if Current_Mode = Mode_GICv2 then
         GICv2.End_Of_Interrupt (IntID);
         return;
      end if;
      Asm ("msr icc_eoir1_el1, %0" & ASCII.LF & ASCII.HT & "isb",
           Inputs   => Unsigned_64'Asm_Input ("r", Val),
           Clobber  => "memory",
           Volatile => True);
   end End_Of_Interrupt;

end GICv3;
