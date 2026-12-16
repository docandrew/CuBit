------------------------------------------------------------------------------
--  CuBitOS — ARM GICv3 Interrupt Translation Service (ITS) Driver
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Acpi_Its;
with BuddyAllocator;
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

   --  Live kernel hot-swap state (pointer-free physical addresses).
   Max_CPUs_Wire      : constant := 128;
   Max_Mapped_Devs    : constant := 64;

   type ITS_Unit_Wire is record
      Active          : Boolean              := False;
      ITS_ID          : Unsigned_32          := 0;
      Phys_Base       : Unsigned_64          := 0;
      PTA             : Boolean              := True;
      ITT_Entry_Bytes : Natural              := 8;
      EventID_Bits    : Natural              := 16;
      DeviceID_Bits   : Natural              := 16;
      Cmd_Phys        : Unsigned_64          := 0;
      Cmd_Write_Off   : Unsigned_64          := 0;
      Dev_Indirect    : Boolean              := False;
      Dev_L1_Phys     : Unsigned_64          := 0;
      Dev_Page_Bytes  : Unsigned_64          := 4096;
      Dev_Page_Order  : BuddyAllocator.Order := 0;
      Dev_Entry_Bytes : Natural              := 8;
      Dev_L1_Entries  : Unsigned_64          := 0;
      Dev_L2_Entries  : Unsigned_64          := 0;
      Dev_Max_IDs     : Unsigned_64          := 0;
   end record;

   type Mapped_Device_Rec is record
      Valid      : Boolean     := False;
      ITS_Idx    : Natural     := 0;
      Device_ID  : Unsigned_32 := 0;
      ITT_Phys   : Unsigned_64 := 0;
      Event_Bits : Natural     := 6;
   end record;

   type Vector_Binding_Rec is record
      Active    : Boolean     := False;
      ITS_Idx   : Natural     := 0;
      Device_ID : Unsigned_32 := 0;
      Event_ID  : Unsigned_32 := 0;
      CPU       : Natural     := 0;
   end record;

   type Unit_Wire_Array is array (0 .. Acpi_Its.Max_ITS_Controllers - 1) of ITS_Unit_Wire;
   type CPU_Phys_Array  is array (0 .. Max_CPUs_Wire - 1) of Unsigned_64;
   type CPU_Proc_Array  is array (0 .. Max_CPUs_Wire - 1) of Unsigned_16;
   type Mapped_Dev_Array is array (1 .. Max_Mapped_Devs) of Mapped_Device_Rec;
   type Vector_Bind_Array is array (Device_Vector_ABI.Device_Vector) of Vector_Binding_Rec;

   type Hot_Swap_State is record
      Enabled         : Boolean           := False;
      LPI_ID_Bits     : Natural           := 13;
      Prop_Phys       : Unsigned_64       := 0;
      Unit_Count      : Natural           := 0;
      Units           : Unit_Wire_Array   := [others => <>];
      CPU_Pend_Phys   : CPU_Phys_Array    := [others => 0];
      CPU_RD_Phys     : CPU_Phys_Array    := [others => 0];
      CPU_Proc_Num    : CPU_Proc_Array    := [others => 0];
      Mapped_Devices  : Mapped_Dev_Array  := [others => <>];
      Vector_Bindings : Vector_Bind_Array := [others => <>];
   end record;

   procedure Export_Hot_Swap_State (Dest : out Hot_Swap_State);
   procedure Adopt_Hot_Swap_State (Saved : Hot_Swap_State);

end GICv3_ITS;
