------------------------------------------------------------------------------
--  CuBitOS — ARM GICv2 (GIC-400) Interrupt Controller Driver
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Machine_Code; use System.Machine_Code;

package body GICv2 with SPARK_Mode => Off is

   Linear_Base : constant Unsigned_64 := 16#FFFF_8000_0000_0000#;
   Max_CPUs    : constant := 8;
   Max_Slots   : constant := 128;

   --  GICD register offsets (ARM IHI 0048B)
   GICD_CTLR_Off       : constant Unsigned_64 := 16#0000#;
   GICD_TYPER_Off      : constant Unsigned_64 := 16#0004#;
   GICD_ISENABLER_Off  : constant Unsigned_64 := 16#0100#;
   GICD_ICENABLER_Off  : constant Unsigned_64 := 16#0180#;
   GICD_ICPENDR_Off    : constant Unsigned_64 := 16#0280#;
   GICD_ICACTIVER_Off  : constant Unsigned_64 := 16#0380#;
   GICD_IPRIORITYR_Off : constant Unsigned_64 := 16#0400#;
   GICD_IPRIORITYR6_Off : constant Unsigned_64 := 16#0418#; -- PPIs 24..27
   GICD_ITARGETSR_Off  : constant Unsigned_64 := 16#0800#;
   GICD_ICFGR_Off      : constant Unsigned_64 := 16#0C00#;
   GICD_SGIR_Off       : constant Unsigned_64 := 16#0F00#;

   --  GICC register offsets (ARM IHI 0048B)
   GICC_CTLR_Off       : constant Unsigned_64 := 16#0000#;
   GICC_PMR_Off        : constant Unsigned_64 := 16#0004#;
   GICC_BPR_Off        : constant Unsigned_64 := 16#0008#;
   GICC_IAR_Off        : constant Unsigned_64 := 16#000C#;
   GICC_EOIR_Off       : constant Unsigned_64 := 16#0010#;

   --  ARM Generic Virtual Timer PPI 27 + SGIs 0..15
   PPI_Virtual_Timer_Bit : constant Unsigned_32 := Shift_Left (1, 27);
   SGI_All_Mask          : constant Unsigned_32 := 16#0000_FFFF#;

   GICD_Phys_Val : Unsigned_64 := 0 with Atomic;
   GICC_Phys_Val : Unsigned_64 := 0 with Atomic;
   GICD_Virt     : Unsigned_64 := 0 with Atomic;
   GICC_Virt     : Unsigned_64 := 0 with Atomic;

   type U8_Atomic_Array is array (0 .. Max_CPUs - 1) of Unsigned_8 with Atomic_Components;
   type U32_Atomic_Array is array (0 .. Max_Slots - 1) of Unsigned_32 with Atomic_Components;

   CPU_Target_Masks : U8_Atomic_Array  := [others => 0];
   Last_IAR         : U32_Atomic_Array := [others => 1023];

   GICD_Spinlock : aliased Unsigned_32 := 0 with Atomic;

   --  HVF/MMIO-safe single-register 32-bit accessors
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

   function Read_MPIDR_Aff return Unsigned_64 with Inline is
      Raw : Unsigned_64;
   begin
      Asm ("mrs %0, mpidr_el1",
           Outputs  => Unsigned_64'Asm_Output ("=r", Raw),
           Volatile => True);
      return Raw and 16#FF_00FF_FFFF#;
   end Read_MPIDR_Aff;

   function CPU_Slot return Natural with Inline is
      Aff : constant Unsigned_64 := Read_MPIDR_Aff;
   begin
      return Natural (((Aff and 16#FF#) xor Shift_Right (Aff and 16#FF00#, 5))
                      and Unsigned_64 (Max_Slots - 1));
   end CPU_Slot;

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

   procedure Configure (GICD_Phys, GICC_Phys : Unsigned_64) is
   begin
      if GICD_Phys /= 0 then
         GICD_Phys_Val := GICD_Phys;
         GICD_Virt     := Linear_Base + GICD_Phys;
      end if;
      if GICC_Phys /= 0 then
         GICC_Phys_Val := GICC_Phys;
         GICC_Virt     := Linear_Base + GICC_Phys;
      end if;
   end Configure;

   function GICD_Phys_Base return Unsigned_64 is (GICD_Phys_Val);
   function GICC_Phys_Base return Unsigned_64 is (GICC_Phys_Val);

   function Max_IRQ_Lines return Natural is
      Typer : constant Unsigned_32 := Read32 (GICD_Virt + GICD_TYPER_Off);
      Lines : constant Natural := Natural (Typer and 16#1F#);
      Total : constant Natural := 32 * (Lines + 1);
   begin
      return Natural'Min (Total, 1020);
   end Max_IRQ_Lines;

   function Max_SPIs return Natural is
      Total : constant Natural := Max_IRQ_Lines;
   begin
      if Total > 32 then
         return Total - 32;
      end if;
      return 0;
   end Max_SPIs;

   function Target_Mask_For (CPU : Natural) return Unsigned_8 is
      M : Unsigned_8 := 0;
   begin
      if CPU < Max_CPUs then
         M := CPU_Target_Masks (CPU);
         if M = 0 then
            M := Shift_Left (Unsigned_8'(1), CPU);
         end if;
      else
         M := 1;
      end if;
      return M;
   end Target_Mask_For;

   procedure Init_CPU (CPU : Natural := 0) is
      Base : constant Unsigned_64 := GICD_Virt;
      CBase : constant Unsigned_64 := GICC_Virt;
      Self_Mask : Unsigned_8;
      Prio      : Unsigned_32;
   begin
      --  Discover this CPU's GICv2 interface target bitmask from banked RO ITARGETSR0.
      Self_Mask := Unsigned_8 (Read32 (Base + GICD_ITARGETSR_Off) and 16#FF#);
      if Self_Mask = 0 and then CPU < Max_CPUs then
         Self_Mask := Shift_Left (Unsigned_8'(1), CPU);
      end if;
      if CPU < Max_CPUs then
         CPU_Target_Masks (CPU) := Self_Mask;
      end if;

      --  Disable PPIs initially, clear any stale pending/active banked IRQs.
      Write32 (Base + GICD_ICENABLER_Off, 16#FFFF_0000#);
      Write32 (Base + GICD_ICPENDR_Off, 16#FFFF_FFFF#);
      Write32 (Base + GICD_ICACTIVER_Off, 16#FFFF_FFFF#);

      --  Set priority 0x80 for SGIs 0..15 and PPI 27 (Virtual Timer).
      for Reg_Idx in Unsigned_64 range 0 .. 3 loop
         Write32 (Base + GICD_IPRIORITYR_Off + Reg_Idx * 4, 16#8080_8080#);
      end loop;
      Prio := Read32 (Base + GICD_IPRIORITYR6_Off);
      Prio := (Prio and 16#00FF_FFFF#) or 16#8000_0000#;
      Write32 (Base + GICD_IPRIORITYR6_Off, Prio);

      --  Enable SGIs 0..15 and PPI 27.
      Write32 (Base + GICD_ISENABLER_Off, SGI_All_Mask or PPI_Virtual_Timer_Bit);

      --  Configure GICC: unmask all priorities (PMR=0xFF), BPR=0, Enable=1 (EOImode=0).
      Write32 (CBase + GICC_PMR_Off, 16#0000_00FF#);
      Write32 (CBase + GICC_BPR_Off, 0);
      Write32 (CBase + GICC_CTLR_Off, 1);
      Asm ("dsb sy" & ASCII.LF & ASCII.HT & "isb", Clobber => "memory", Volatile => True);
   end Init_CPU;

   procedure Initialize is
      Base    : constant Unsigned_64 := GICD_Virt;
      Max_IRQ : constant Natural := Max_IRQ_Lines;
      Banks   : constant Natural := (Max_IRQ + 31) / 32;
      BSP_M   : Unsigned_32;
      Target4 : Unsigned_32;
   begin
      --  1. Disable Distributor while configuring SPIs.
      Write32 (Base + GICD_CTLR_Off, 0);
      Asm ("dsb sy", Clobber => "memory", Volatile => True);

      --  Read BSP target mask from GICD_ITARGETSR0 (RO banked on GICv2).
      BSP_M := Read32 (Base + GICD_ITARGETSR_Off) and 16#FF#;
      if BSP_M = 0 then
         BSP_M := 1;
      end if;
      Target4 := BSP_M
        or Shift_Left (BSP_M, 8)
        or Shift_Left (BSP_M, 16)
        or Shift_Left (BSP_M, 24);

      --  Disable, clear pending, and clear active state for all SPIs (IntID >= 32).
      for Bank in 1 .. Banks - 1 loop
         declare
            Off : constant Unsigned_64 := Unsigned_64 (Bank) * 4;
         begin
            Write32 (Base + GICD_ICENABLER_Off + Off, 16#FFFF_FFFF#);
            Write32 (Base + GICD_ICPENDR_Off + Off, 16#FFFF_FFFF#);
            Write32 (Base + GICD_ICACTIVER_Off + Off, 16#FFFF_FFFF#);
         end;
      end loop;

      --  Default SPI priority 0xA0 and route to BSP.
      for Idx in 8 .. (Max_IRQ / 4) - 1 loop
         declare
            Off : constant Unsigned_64 := Unsigned_64 (Idx) * 4;
         begin
            Write32 (Base + GICD_IPRIORITYR_Off + Off, 16#A0A0_A0A0#);
            Write32 (Base + GICD_ITARGETSR_Off + Off, Target4);
         end;
      end loop;

      --  Default SPIs to level-triggered (Enable_IRQ sets edge/level explicitly).
      for Cfg_Idx in 2 .. (Max_IRQ / 16) - 1 loop
         Write32 (Base + GICD_ICFGR_Off + Unsigned_64 (Cfg_Idx) * 4, 0);
      end loop;

      --  Enable Distributor (bit 0 = EnableGrp1 in NS EL1 / EnableGrp0 in single-state).
      Write32 (Base + GICD_CTLR_Off, 1);
      Asm ("dsb sy" & ASCII.LF & ASCII.HT & "isb", Clobber => "memory", Volatile => True);

      --  2. Initialize BSP (CPU 0) banked GICD + GICC CPU interface.
      Init_CPU (CPU => 0);
   end Initialize;

   procedure Send_SGI (Target_CPU : Natural; SGI_ID : Unsigned_32) is
      Mask : constant Unsigned_32 := Unsigned_32 (Target_Mask_For (Target_CPU));
      Val  : constant Unsigned_32 :=
        Shift_Left (Mask, 16) or (SGI_ID and 16#0F#);
   begin
      Asm ("dsb ishst", Clobber => "memory", Volatile => True);
      Write32 (GICD_Virt + GICD_SGIR_Off, Val);
      Asm ("isb", Clobber => "memory", Volatile => True);
   end Send_SGI;

   procedure Broadcast_SGI (SGI_ID : Unsigned_32) is
      --  TargetListFilter = 0b01 (bits [25:24]): all CPUs except self.
      Val : constant Unsigned_32 :=
        Shift_Left (Unsigned_32'(1), 24) or (SGI_ID and 16#0F#);
   begin
      Asm ("dsb ishst", Clobber => "memory", Volatile => True);
      Write32 (GICD_Virt + GICD_SGIR_Off, Val);
      Asm ("isb", Clobber => "memory", Volatile => True);
   end Broadcast_SGI;

   procedure Set_IRQ_Affinity_Locked (IntID : Unsigned_32; Target_CPU : Natural) is
      Off   : constant Unsigned_64 := Unsigned_64 (IntID / 4) * 4;
      Shift : constant Natural := Natural ((IntID mod 4) * 8);
      Mask  : constant Unsigned_32 := Unsigned_32 (Target_Mask_For (Target_CPU));
      Reg   : Unsigned_32;
   begin
      Reg := Read32 (GICD_Virt + GICD_ITARGETSR_Off + Off);
      Reg := (Reg and (not Shift_Left (Unsigned_32'(16#FF#), Shift)))
             or Shift_Left (Mask, Shift);
      Write32 (GICD_Virt + GICD_ITARGETSR_Off + Off, Reg);
   end Set_IRQ_Affinity_Locked;

   procedure Set_IRQ_Affinity (IntID : Unsigned_32; Target_CPU : Natural) is
      Saved_DAIF : Unsigned_64;
   begin
      if IntID < 32 or else IntID >= 1020 then
         return;
      end if;
      Acquire_GICD_Lock (Saved_DAIF);
      Set_IRQ_Affinity_Locked (IntID, Target_CPU);
      Release_GICD_Lock (Saved_DAIF);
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
      if IntID >= 1020 then
         return;
      end if;

      if IntID < 32 then
         Write32 (GICD_Virt + GICD_ISENABLER_Off, Bit);
         Asm ("dsb sy", Clobber => "memory", Volatile => True);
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

         Set_IRQ_Affinity_Locked (IntID, Target_CPU);
         Write32 (Base + GICD_ISENABLER_Off + Reg_Off, Bit);
         Asm ("dsb sy", Clobber => "memory", Volatile => True);
      end;
      Release_GICD_Lock (Saved_DAIF);
   end Enable_IRQ;

   procedure Disable_IRQ (IntID : Unsigned_32) is
      Bank : constant Unsigned_64 := Unsigned_64 (IntID / 32);
      Bit  : constant Unsigned_32 := Shift_Left (1, Natural (IntID mod 32));
   begin
      if IntID >= 1020 then
         return;
      end if;
      Write32 (GICD_Virt + GICD_ICENABLER_Off + Bank * 4, Bit);
      Asm ("dsb sy", Clobber => "memory", Volatile => True);
   end Disable_IRQ;

   function Acknowledge return Unsigned_32 is
      Raw : constant Unsigned_32 := Read32 (GICC_Virt + GICC_IAR_Off);
   begin
      --  Stash full GICC_IAR (including SGI CPUID bits [12:10]) for GICC_EOIR.
      Last_IAR (CPU_Slot) := Raw;
      return Raw and 16#03FF#;
   end Acknowledge;

   procedure End_Of_Interrupt (IntID : Unsigned_32) is
      Slot    : constant Natural := CPU_Slot;
      Stashed : constant Unsigned_32 := Last_IAR (Slot);
   begin
      if IntID < 16 and then (Stashed and 16#03FF#) = IntID then
         Write32 (GICC_Virt + GICC_EOIR_Off, Stashed);
      else
         Write32 (GICC_Virt + GICC_EOIR_Off, IntID and 16#03FF#);
      end if;
      Asm ("isb", Clobber => "memory", Volatile => True);
   end End_Of_Interrupt;

end GICv2;
