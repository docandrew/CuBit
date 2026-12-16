------------------------------------------------------------------------------
--  CuBitOS — ARM GICv3 Interrupt Translation Service (ITS) Driver
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Device_Vector_ABI;

package GICv3_ITS with SPARK_Mode => Off is

   First_LPI              : constant Unsigned_32 := 8192;
   GITS_TRANSLATER_Offset : constant Unsigned_64 := 16#10040#;

   --  Initialize shared LPI Property Table and all ACPI-discovered ITS units.
   --  Called once on BSP from GICv3.Initialize after GICD is configured.
   procedure Initialize (GICD_Virt : Unsigned_64);

   --  Enable LPIs on the calling CPU's Redistributor (GICR_PROPBASER,
   --  per-CPU GICR_PENDBASER, GICR_CTLR.EnableLPIs) and issue MAPC + INVALL
   --  + SYNC for this CPU's collection. Called on BSP and every AP.
   procedure Init_CPU (CPU : Natural; RD_Virt : Unsigned_64);

   function Is_Enabled return Boolean;

   function Is_LPI (IntID : Unsigned_32) return Boolean is
     (IntID >= First_LPI);

   procedure LPI_To_Device_Vector
     (IntID : Unsigned_32;
      Vec   : out Device_Vector_ABI.Device_Vector;
      Valid : out Boolean);

   --  Map PCIe (Segment 0, Requester_ID) -> IORT DeviceID -> ITS ITT (MAPD)
   --  and bind EventIDs 0 .. Count - 1 -> LPIs 8192 + (Head - First_Vector)
   --  + Offset (MAPTI + INV + SYNC), returning GITS_TRANSLATER & Event_Base.
   procedure Bind_Device_Vectors
     (Head          : Device_Vector_ABI.Device_Vector;
      Count         : Device_Vector_ABI.Block_Size;
      Requester_ID  : Unsigned_16;
      Target_CPU    : Natural;
      Doorbell_Phys : out Unsigned_64;
      Event_Base    : out Unsigned_32;
      Success       : out Boolean);

   procedure Disable_Vector (Vec : Device_Vector_ABI.Device_Vector);

end GICv3_ITS;
