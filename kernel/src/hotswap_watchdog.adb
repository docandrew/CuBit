-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- Layer-3 Intel 6300ESB PCI Hardware Watchdog (8086:25AB).
-------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with BuddyAllocator;
with Mem_mgr;
with Virtmem;
with x86;

package body Hotswap_Watchdog with SPARK_Mode => Off is

   PCI_CONFIG_ADDR : constant x86.IOPort := 16#0CF8#;
   PCI_CONFIG_DATA : constant x86.IOPort := 16#0CFC#;

   I6300ESB_VID_DID : constant Unsigned_32 := 16#25AB_8086#;

   ESB_CONFIG_REG : constant Unsigned_8 := 16#60#;
   ESB_LOCK_REG   : constant Unsigned_8 := 16#68#;

   --  No IRQ on Stage 1 (roll straight to Stage 2 hardware reset), ~1 kHz tick.
   ESB_CFG_NO_IRQ_RESET : constant Unsigned_16 := 16#0003#;
   ESB_WDT_ENABLE       : constant Unsigned_8  := 16#02#;
   ESB_WDT_UNLOCK1      : constant Unsigned_16 := 16#0080#;
   ESB_WDT_UNLOCK2      : constant Unsigned_16 := 16#0086#;
   ESB_WDT_RELOAD       : constant Unsigned_16 := 16#0100#;

   function PCI_Addr (Bus, Dev, Func, Off : Unsigned_8) return Unsigned_32 is
     (16#8000_0000#
      or Shift_Left (Unsigned_32 (Bus), 16)
      or Shift_Left (Unsigned_32 (Dev and 16#1F#), 11)
      or Shift_Left (Unsigned_32 (Func and 16#07#), 8)
      or Unsigned_32 (Off and 16#FC#));

   function PCI_Read32 (Bus, Dev, Func, Off : Unsigned_8) return Unsigned_32 is
      Val : Unsigned_32;
   begin
      x86.out32 (PCI_CONFIG_ADDR, PCI_Addr (Bus, Dev, Func, Off));
      x86.in32 (PCI_CONFIG_DATA, Val);
      return Val;
   end PCI_Read32;

   procedure PCI_Write32 (Bus, Dev, Func, Off : Unsigned_8; Val : Unsigned_32) is
   begin
      x86.out32 (PCI_CONFIG_ADDR, PCI_Addr (Bus, Dev, Func, Off));
      x86.out32 (PCI_CONFIG_DATA, Val);
   end PCI_Write32;

   procedure PCI_Write16 (Bus, Dev, Func, Off : Unsigned_8; Val : Unsigned_16) is
      Aligned : constant Unsigned_8 := Off and 16#FC#;
      Shift   : constant Natural := Natural (Off and 16#02#) * 8;
      Cur     : Unsigned_32 := PCI_Read32 (Bus, Dev, Func, Aligned);
      Mask    : constant Unsigned_32 := Shift_Left (16#0000_FFFF#, Shift);
   begin
      Cur := (Cur and not Mask) or Shift_Left (Unsigned_32 (Val), Shift);
      PCI_Write32 (Bus, Dev, Func, Aligned, Cur);
   end PCI_Write16;

   procedure PCI_Write8 (Bus, Dev, Func, Off : Unsigned_8; Val : Unsigned_8) is
      Aligned : constant Unsigned_8 := Off and 16#FC#;
      Shift   : constant Natural := Natural (Off and 16#03#) * 8;
      Cur     : Unsigned_32 := PCI_Read32 (Bus, Dev, Func, Aligned);
      Mask    : constant Unsigned_32 := Shift_Left (16#0000_00FF#, Shift);
   begin
      Cur := (Cur and not Mask) or Shift_Left (Unsigned_32 (Val), Shift);
      PCI_Write32 (Bus, Dev, Func, Aligned, Cur);
   end PCI_Write8;

   procedure Find_Device
     (Found : out Boolean;
      Bus   : out Unsigned_8;
      Dev   : out Unsigned_8;
      Func  : out Unsigned_8)
   is
   begin
      Found := False;
      Bus   := 0;
      Dev   := 0;
      Func  := 0;
      for D in Unsigned_8 range 0 .. 31 loop
         for F in Unsigned_8 range 0 .. 7 loop
            declare
               Id : constant Unsigned_32 := PCI_Read32 (0, D, F, 0);
            begin
               if Id = I6300ESB_VID_DID then
                  Found := True;
                  Bus   := 0;
                  Dev   := D;
                  Func  := F;
                  return;
               end if;
               exit when F = 0 and then Id = 16#FFFF_FFFF#;
            end;
         end loop;
      end loop;
   end Find_Device;

   function Arm (Timeout_Ms : Unsigned_64 := 30_000) return Boolean is
      Found : Boolean;
      Bus, Dev, Func : Unsigned_8;
      Bar0  : Unsigned_32;
      Phys  : Virtmem.PhysAddress;
      Clamped_Ms : Unsigned_64;
      Half_Ticks : Unsigned_32;
      function Map_IO is new Mem_mgr.mapIOFrame (BuddyAllocator.allocFrame);
   begin
      Find_Device (Found, Bus, Dev, Func);
      if not Found then
         return False;
      end if;

      Bar0 := PCI_Read32 (Bus, Dev, Func, 16#10#) and 16#FFFF_FFF0#;
      if Bar0 = 0 or else Bar0 = 16#FFFF_FFF0# then
         return False;
      end if;

      --  Enable PCI Memory Space access (Command bit 1).
      declare
         Cmd : constant Unsigned_32 := PCI_Read32 (Bus, Dev, Func, 16#04#);
      begin
         if (Cmd and 16#0002#) = 0 then
            PCI_Write16 (Bus, Dev, Func, 16#04#, Unsigned_16 ((Cmd and 16#FFFF#) or 16#0002#));
         end if;
      end;

      Phys := Virtmem.PhysAddress (Bar0);
      if not Map_IO ((Phys / Virtmem.PAGE_SIZE) * Virtmem.PAGE_SIZE) then
         return False;
      end if;

      Clamped_Ms := Timeout_Ms;
      if Clamped_Ms < 1_000 then
         Clamped_Ms := 1_000;
      elsif Clamped_Ms > 600_000 then
         Clamped_Ms := 600_000;
      end if;
      --  Two countdown stages (~1 ms per tick); cap at 20-bit preload maximum.
      Half_Ticks := Unsigned_32 (Unsigned_64'Min (Clamped_Ms / 2, 16#000F_FFFF#));
      if Half_Ticks = 0 then
         Half_Ticks := 500;
      end if;

      --  Disarm while reconfiguring, set reset-on-expire mode, program preloads.
      PCI_Write8  (Bus, Dev, Func, ESB_LOCK_REG, 0);
      PCI_Write16 (Bus, Dev, Func, ESB_CONFIG_REG, ESB_CFG_NO_IRQ_RESET);

      declare
         Base     : constant System.Address := Virtmem.P2Va (Phys);
         Preload1 : Unsigned_32 with Volatile, Import, Address => Base + Storage_Offset (16#00#);
         Preload2 : Unsigned_32 with Volatile, Import, Address => Base + Storage_Offset (16#04#);
         Reload   : Unsigned_16 with Volatile, Import, Address => Base + Storage_Offset (16#0C#);
      begin
         Reload   := ESB_WDT_UNLOCK1;
         Reload   := ESB_WDT_UNLOCK2;
         Preload1 := Half_Ticks;

         Reload   := ESB_WDT_UNLOCK1;
         Reload   := ESB_WDT_UNLOCK2;
         Preload2 := Half_Ticks;

         Reload   := ESB_WDT_UNLOCK1;
         Reload   := ESB_WDT_UNLOCK2;
         Reload   := ESB_WDT_RELOAD;
      end;

      --  Arm watchdog (leave lock bit clear so Kernel B can disarm on Confirm_Healthy).
      PCI_Write8 (Bus, Dev, Func, ESB_LOCK_REG, ESB_WDT_ENABLE);
      return True;
   end Arm;

   function Disarm return Boolean is
      Found : Boolean;
      Bus, Dev, Func : Unsigned_8;
   begin
      Find_Device (Found, Bus, Dev, Func);
      if not Found then
         return False;
      end if;
      PCI_Write8 (Bus, Dev, Func, ESB_LOCK_REG, 0);
      return True;
   end Disarm;

end Hotswap_Watchdog;
