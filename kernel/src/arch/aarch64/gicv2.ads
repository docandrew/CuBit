------------------------------------------------------------------------------
--  CuBitOS — ARM GICv2 (GIC-400) Interrupt Controller Driver
--
--  Supports Distributor (GICD) + MMIO CPU Interface (GICC) for GICv2 platforms
--  such as Raspberry Pi 5 (BCM2712 GIC-400) and QEMU virt,gic-version=2.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package GICv2 with SPARK_Mode => Off is

   procedure Configure (GICD_Phys, GICC_Phys : Unsigned_64);
   function GICD_Phys_Base return Unsigned_64;
   function GICC_Phys_Base return Unsigned_64;

   procedure Initialize;
   procedure Init_CPU (CPU : Natural := 0);

   procedure Send_SGI (Target_CPU : Natural; SGI_ID : Unsigned_32);
   procedure Broadcast_SGI (SGI_ID : Unsigned_32);

   procedure Enable_IRQ
     (IntID           : Unsigned_32;
      Target_CPU      : Natural := 0;
      Level_Triggered : Boolean := False);
   procedure Disable_IRQ (IntID : Unsigned_32);
   procedure Set_IRQ_Affinity (IntID : Unsigned_32; Target_CPU : Natural);
   function Max_SPIs return Natural;

   function Acknowledge return Unsigned_32;
   procedure End_Of_Interrupt (IntID : Unsigned_32);

end GICv2;
