-------------------------------------------------------------------------------
-- CuBitOS — Layer-3 Hot-Swap Hardware Watchdog (ARM SBSA Generic Watchdog)
--
-- Drives the ACPI GTDT Type-1 SBSA Generic Watchdog (WCS/WOR/WRR) using
-- HVF-safe single-register MMIO loads/stores. Gracefully returns False when
-- firmware exposes no GTDT SBSA watchdog (e.g. QEMU virt without -device
-- sbsa-gwdt).
-------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with Acpi_Gtdt;
with BuddyAllocator;
with Mem_mgr;
with Timer;
with Virtmem;

package body Hotswap_Watchdog with SPARK_Mode => Off is

   --  SBSA Generic Watchdog Refresh Frame registers
   WRR_Off : constant Unsigned_64 := 16#000#;

   --  SBSA Generic Watchdog Control Frame registers
   WCS_Off    : constant Unsigned_64 := 16#000#;
   WOR_Off    : constant Unsigned_64 := 16#008#;
   WOR_Hi_Off : constant Unsigned_64 := 16#00C#;
   W_IIDR_Off : constant Unsigned_64 := 16#FCC#;

   WCS_EN     : constant Unsigned_32 := 16#0000_0001#;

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

   function Ensure_Mapped (Desc : Acpi_Gtdt.Watchdog_Descriptor) return Boolean is
      function Map_IO is new Mem_mgr.mapIOFrame (BuddyAllocator.allocFrame);
      Ref_Page : constant Virtmem.PhysAddress :=
        Virtmem.PhysAddress (Desc.Refresh_Base and not Unsigned_64'(16#FFF#));
      Ctl_Page : constant Virtmem.PhysAddress :=
        Virtmem.PhysAddress (Desc.Control_Base and not Unsigned_64'(16#FFF#));
   begin
      if not Map_IO (Ref_Page) then
         return False;
      end if;
      if Ctl_Page /= Ref_Page and then not Map_IO (Ctl_Page) then
         return False;
      end if;
      return True;
   end Ensure_Mapped;

   function Arm (Timeout_Ms : Unsigned_64 := 30_000) return Boolean is
      Desc        : constant Acpi_Gtdt.Watchdog_Descriptor := Acpi_Gtdt.Watchdog;
      Ref_Virt    : Unsigned_64;
      Ctl_Virt    : Unsigned_64;
      Clamped_Ms  : Unsigned_64;
      Freq        : Unsigned_64;
      Total_Ticks : Unsigned_64;
      Stage_Ticks : Unsigned_64;
      IIDR        : Unsigned_32;
      Arch_Ver    : Unsigned_32;
   begin
      if not Desc.Valid then
         return False;
      end if;
      if not Ensure_Mapped (Desc) then
         return False;
      end if;

      Ref_Virt := Unsigned_64 (Virtmem.P2V (Virtmem.PhysAddress (Desc.Refresh_Base)));
      Ctl_Virt := Unsigned_64 (Virtmem.P2V (Virtmem.PhysAddress (Desc.Control_Base)));

      Clamped_Ms := Timeout_Ms;
      if Clamped_Ms < 1_000 then
         Clamped_Ms := 1_000;
      elsif Clamped_Ms > 600_000 then
         Clamped_Ms := 600_000;
      end if;

      Freq := Timer.Get_Frequency;
      if Freq = 0 then
         Freq := 24_000_000;
      end if;

      Total_Ticks := (Clamped_Ms / 1_000) * Freq
        + ((Clamped_Ms mod 1_000) * Freq) / 1_000;
      --  SBSA is two-stage: WS0 fires after WOR, WS1 reset fires after another WOR.
      Stage_Ticks := Unsigned_64'Max (1, Total_Ticks / 2);

      --  Disable watchdog before updating WOR.
      Write32 (Ctl_Virt + WCS_Off, 0);

      IIDR     := Read32 (Ctl_Virt + W_IIDR_Off);
      Arch_Ver := Shift_Right (IIDR, 16) and 16#F#;

      if Arch_Ver >= 1 then
         Write32 (Ctl_Virt + WOR_Off,    Unsigned_32 (Stage_Ticks and 16#FFFF_FFFF#));
         Write32 (Ctl_Virt + WOR_Hi_Off, Unsigned_32 (Shift_Right (Stage_Ticks, 32) and 16#FFFF#));
      else
         Write32
           (Ctl_Virt + WOR_Off,
            Unsigned_32 (Unsigned_64'Min (Stage_Ticks, Unsigned_64 (Unsigned_32'Last))));
      end if;

      --  Explicit refresh reloads WCV = counter + WOR and clears WS0/WS1, then enable.
      Write32 (Ref_Virt + WRR_Off, 1);
      Write32 (Ctl_Virt + WCS_Off, WCS_EN);
      return True;
   end Arm;

   function Disarm return Boolean is
      Desc     : constant Acpi_Gtdt.Watchdog_Descriptor := Acpi_Gtdt.Watchdog;
      Ctl_Virt : Unsigned_64;
   begin
      if not Desc.Valid then
         return False;
      end if;
      if not Ensure_Mapped (Desc) then
         return False;
      end if;

      Ctl_Virt := Unsigned_64 (Virtmem.P2V (Virtmem.PhysAddress (Desc.Control_Base)));
      Write32 (Ctl_Virt + WCS_Off, 0);
      return True;
   end Disarm;

end Hotswap_Watchdog;
