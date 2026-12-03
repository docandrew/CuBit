-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- What acpi.svc's AML machine reaches the platform through: the clock, the
-- operation regions, the FACS Global Lock, and where AML's Debug and Fatal
-- go. One spec, a body per build: the native one drives the hardware the
-- service was granted; the hosted one (tests/acpi-server) simulates it.
--
-- @description
-- A region access the provider cannot make now answers Busy and does
-- nothing; the provider then says, through Ready, when that space can be
-- tried again (the EC finished its transaction, firmware released the
-- Global Lock on GBL_RLS, a PCI region's route is known). The machine never
-- waits itself; the service resumes what waited.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_FADT.Transactions;
with AML;
with ACPI_CMOS_Profiles;

package ACPI_Server_Platform
    with SPARK_Mode,
         Abstract_State => Hardware,   --  the clock, the regions, the FACS lock, the providers' readiness
         Initializes    => Hardware
is

    --  The platform's clock, in AML's 100 ns Timer units.
    function Read_Timer return AML.Word
        with Global => (Input => Hardware);

    --  One datum of an operation region, for the execution Who (an access
    --  answered Busy is retried by the same execution, and may meanwhile be
    --  under way). Region is the OperationRegion's node (0 for none), Space
    --  its address space ID, Address the datum's.
    procedure Read_Region
        (Who        : AML.Execution_Index;
         Region     : Natural;
         Generation : AML.Word;
         Space   : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Outcome : out AML.Region_Outcome)
        with Global => (In_Out => Hardware);

    procedure Write_Region
        (Who        : AML.Execution_Index;
         Region     : Natural;
         Generation : AML.Word;
         Space   : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : AML.Word;
         Outcome : out AML.Region_Outcome)
        with Global => (In_Out => Hardware);

    --  The FACS Global Lock (Take, or release): Busy while firmware holds it;
    --  Refused: there is no FACS lock (\_GL is then a plain Mutex: no
    --  Set_FACS).
    procedure Global_Lock (Take : Boolean; Outcome : out AML.Region_Outcome)
        with Global => (In_Out => Hardware);

    --  Whether a provider handles the space: SystemMemory, SystemIO,
    --  PCI_Config, the EC once it is set, the CMOS once it is (an
    --  OperationRegion a method creates in one has its _REG run).
    function Has_Handler (Space : AML.Byte) return Boolean
        with Global => (Input => Hardware);

    --  Whether a space a provider answered Busy for can be tried again.
    function Ready (Space : AML.Byte) return Boolean
        with Global => (Input => Hardware);

    --  Store (x, Debug) and Fatal (Type, Code, Arg): reported, never acted on.
    procedure Debug_Output (Text : String)
        with Global => (In_Out => Hardware);

    procedure Report_Fatal (Kind : AML.Byte; Code : AML.Word; Argument : AML.Word)
        with Global => (In_Out => Hardware);

    --  \_OSI (ACPI 6.5, 5.7.2): Known_Windows enables the standard Windows
    --  interface strings; Neutral answers False to every query.
    procedure Set_Known_Windows (Enabled : Boolean)
        with Global => (In_Out => Hardware);

    function Supports_Interface (Name : String) return Boolean
        with Global => (Input => Hardware);

    --  A line for the service's log (not AML's Debug).
    procedure Log (Text : String)
        with Global => (In_Out => Hardware);

    ---------------------------------------------------------------------------
    --  The service's side: what the providers need from AML, and what moves
    --  them on.
    ---------------------------------------------------------------------------

    --  A PCI_Config region's function (ACPI 6.5, 6.5.1/6.5.5): segment from
    --  the device's _SEG, bus from its host bridge's _BBN, device and
    --  function from its _ADR, all 0 when absent.
    Max_Bus      : constant := 255;
    Max_Device   : constant := 31;
    Max_Function : constant := 7;

    type PCI_Route is record
        Segment : AML.Word := 0;
        Bus     : Natural range 0 .. Max_Bus := 0;
        Device  : Natural range 0 .. Max_Device := 0;
        Func    : Natural range 0 .. Max_Function := 0;
    end record;

    --  A PCI_Config region (its node and the node's generation) whose
    --  route an access is waiting for (Found False: none). The service
    --  evaluates it, then Set_Route or Refuse_Route; until then accesses to
    --  it are Busy.
    procedure Wanted_Route (Region : out Natural; Generation : out AML.Word; Found : out Boolean)
        with Global => (Input => Hardware);

    procedure Set_Route (Region : Natural; Generation : AML.Word; Route : PCI_Route)
        with Global => (In_Out => Hardware);

    --  The route cannot be known: accesses to the region are Refused.
    procedure Refuse_Route (Region : Natural; Generation : AML.Word)
        with Global => (In_Out => Hardware);

    --  A byte of a function's configuration space, for the service's own
    --  reads (a bridge's header type and bus numbers): Done False if it
    --  cannot be read.
    procedure Read_Config_Byte
        (Route  : PCI_Route;
         Offset : Natural;
         Datum  : out AML.Byte;
         Done   : out Boolean)
        with Global => (In_Out => Hardware);

    --  The Embedded Controller's two ports (its _CRS, or the ECDT): EC
    --  regions are Refused until it is set, as ACPICA without a handler.
    procedure Set_EC (Data_Port : AML.Word; Command_Port : AML.Word)
        with Global => (In_Out => Hardware);

    --  The CMOS (SystemCMOS regions, ACPI 6.5, 9.15): its layout (the launch's
    --  declared firmware profile), the FADT's century cell, and whether the
    --  NMI mask state was handed over (and is set). With the launch's CMOS
    --  port grant (its standard pair, and its extended one when the layout
    --  has one: the launcher grants exactly those), Accepted: SystemCMOS
    --  regions are served from now on, a byte at a time; the RTC's time and
    --  control cells and the century cell are read only to AML
    --  (ACPI_CMOS_Transactions).
    procedure Set_CMOS
        (Profile      : ACPI_CMOS_Profiles.Profile;
         Century      : AML.Byte;
         Known        : Boolean;
         NMI_Disabled : Boolean;
         Accepted     : out Boolean)
        with Global => (In_Out => Hardware);

    --  The EC device's _GLK is nonzero: each EC transaction holds the
    --  Global Lock (ACPI 6.5, 6.5.9): AML's field accesses through the
    --  machine's locked space, the service's own queries (Query_EC) here.
    procedure Set_EC_Lock
        with Global => (In_Out => Hardware);

    --  Moves what is under way on as far as it can go now (an EC
    --  transaction, a step at a time); Next_Poll says when it next can (in
    --  Timer units; Word'Last: nothing under way).
    procedure Poll
        with Global => (In_Out => Hardware);

    function Next_Poll return AML.Word
        with Global => (Input => Hardware);

    --  Asks the EC which event it has (QR_EC, ACPI 6.5, 12.3.5): Done with
    --  Query (0: none); Busy while a transaction is under way (ask again
    --  after Poll), or, the EC needing the Global Lock (Set_EC_Lock), while
    --  AML or firmware holds it; Refused with no EC, or when it failed.
    procedure Query_EC (Query : out AML.Byte; Outcome : out AML.Region_Outcome)
        with Global => (In_Out => Hardware);

    --  GBL_STS seen on the SCI: firmware let the Global Lock go.
    procedure Firmware_Released
        with Global => (In_Out => Hardware);

    --  The execution Who ended or was abandoned: whatever it had under way
    --  is let go (its result never reaches anyone).
    procedure Forget (Who : AML.Execution_Index)
        with Global => (In_Out => Hardware);

    ---------------------------------------------------------------------------
    --  The fixed event hardware (ACPI 6.5, 4.8.1, 4.8.4.1): the PM1 event
    --  blocks and the GPE blocks, each a status half then an enable half,
    --  as the FADT describes them (ACPI_FADT.Registers). Status bits clear
    --  by writing 1.
    ---------------------------------------------------------------------------

    type Event_Block is (PM1A, PM1B, GPE0_Block, GPE1_Block, PM1A_Control, PM1B_Control);

    subtype Status_Block is Event_Block range PM1A .. GPE1_Block;   --  a status half, then an enable half

    Max_Block_Length : constant := 255;

    subtype Block_Length is Natural range 0 .. Max_Block_Length;

    --  Describes a block (Length 0: absent); In_IO: SystemIO, else
    --  SystemMemory. Only an even length of at least 2 is taken.
    procedure Set_Event_Block (Which : Event_Block; In_IO : Boolean; Base : AML.Word; Length : Block_Length)
        with Global => (In_Out => Hardware);

    function Length_Of (Which : Event_Block) return Block_Length
        with Global => (Input => Hardware);

    --  A byte of a block (Done False: absent, out of the block, or the
    --  access failed).
    procedure Read_Event_Byte (Which : Event_Block; Offset : Natural; Datum : out AML.Byte; Done : out Boolean)
        with Global => (In_Out => Hardware);

    procedure Write_Event_Byte (Which : Event_Block; Offset : Natural; Datum : AML.Byte; Done : out Boolean)
        with Global => (In_Out => Hardware);

    --  A 16-bit register of a block at Offset (PM1 control is written whole,
    --  as ACPI 6.5, 4.8.3.2.1 asks).
    procedure Read_Event_Word (Which : Event_Block; Offset : Natural; Datum : out AML.Word; Done : out Boolean)
        with Global => (In_Out => Hardware);

    procedure Write_Event_Word (Which : Event_Block; Offset : Natural; Datum : AML.Word; Done : out Boolean)
        with Global => (In_Out => Hardware);

    ---------------------------------------------------------------------------
    --  The FACS and fixed hardware setup (from the FADT).
    ---------------------------------------------------------------------------

    --  The FACS's physical address (its Global Lock is the word at offset
    --  16, ACPI 6.5, 5.2.10). 0: none.
    procedure Set_FACS (Address : AML.Word)
        with Global => (In_Out => Hardware);

    --  The FADT's SMI_CMD port and ACPI_ENABLE value (0 for either: the
    --  platform is always in ACPI mode).
    procedure Set_SMI (Command_Port : AML.Word; Enable_Value : AML.Byte)
        with Global => (In_Out => Hardware);

    --  Puts the platform in ACPI mode if it is not (ACPI 6.5, 4.8.2.5:
    --  ACPI_ENABLE written to SMI_CMD, then SCI_EN in PM1 control read
    --  until set, at most Tries times). Enabled: SCI_EN is set.
    procedure Enable_ACPI (Tries : Positive; Enabled : out Boolean)
        with Global => (In_Out => Hardware);

    --  Enters a sleep state with its sleep types (Done False: refused).
    procedure Enter_Sleep (State : Natural; Type_A : AML.Word; Type_B : AML.Word; Done : out Boolean)
        with Global => (In_Out => Hardware);

end ACPI_Server_Platform;
