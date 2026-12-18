------------------------------------------------------------------------------
--  CuBitOS — ARM GICv3 Interrupt Controller Driver (Distributor, Redistributor,
--  and CPU System Register Interface)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Device_Vector_ABI;

package GICv3 with SPARK_Mode => Off is

   GICD_Base     : constant Unsigned_64 := 16#FFFF_8000_0800_0000#;
   GICR_Base     : constant Unsigned_64 := 16#FFFF_8000_080A_0000#;
   GICR_SGI_Base : constant Unsigned_64 := GICR_Base + 16#0001_0000#;

   Spurious_IRQ   : constant Unsigned_32 := 1023;
   SGI_Reschedule : constant Unsigned_32 := 0;

   Max_CPUs : constant := 128;
   type MPIDR_Array is array (0 .. Max_CPUs - 1) of Unsigned_64;

   type GIC_Mode is (Mode_GICv3, Mode_GICv2);

   procedure Configure (GICD_Phys, GICR_Phys : Unsigned_64);
   procedure Configure_GICv2 (GICD_Phys, GICC_Phys : Unsigned_64);
   function Active_Mode return GIC_Mode;
   function GICD_Phys_Base return Unsigned_64;
   function GICR_Phys_Base return Unsigned_64;
   function GICC_Phys_Base return Unsigned_64;

   procedure Configure_MSI_Frame
     (Phys_Base : Unsigned_64;
      SPI_Base  : Unsigned_32;
      SPI_Count : Unsigned_32;
      Read_TYPER : Boolean := False);
   function MSI_Frame_Base return Unsigned_64;
   function MSI_SPI_Base return Unsigned_32;
   function MSI_SPI_Count return Unsigned_32;
   function Is_MSI_SPI (IntID : Unsigned_32) return Boolean;
   function SPI_To_Device_Vector
     (IntID : Unsigned_32) return Device_Vector_ABI.Device_Vector;
   procedure Device_Vector_To_SPI
     (Vec   : Device_Vector_ABI.Device_Vector;
      SPI   : out Unsigned_32;
      Valid : out Boolean);
   procedure Register_CPU_MPIDR (CPU : Natural; MPIDR : Unsigned_64);
   function Get_CPU_MPIDR (CPU : Natural) return Unsigned_64;
   procedure Discover_Redistributors (MPIDRs : out MPIDR_Array; Count : out Natural);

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

end GICv3;
