-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's platform, for every build: which operation region accesses
-- are allowed and how each address space reaches the hardware, over the
-- raw accesses of ACPI_Server_Platform.Devices (a body per build).
--
-- @description
-- SystemMemory and SystemIO go where the launch grant reaches (the kernel
-- enforces each window; the policy is the grant). PCI_Config reads go to
-- the region's function through ECAM once the service has evaluated its
-- route; writes are refused (the grant's ECAM window is read only). The
-- Embedded Controller runs one transaction at a time, a register access a
-- step, never waiting: an access answers Busy until its transaction is
-- done, and only the execution that started it collects it. The FACS
-- Global Lock follows ACPI 6.5, 5.2.10.1: firmware holding it makes a take
-- Busy until GBL_STS says firmware let it go. Everything else is Refused.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;
with ACPI_EC_Types;
with ACPI_Global_Lock_Policy;
with ACPI_CMOS_Transactions;
with ACPI_Server_Platform.Devices;
with ACPI_Server_Platform.EC_Engine;
with ACPI_Server_Platform.EC_Ports;

package body ACPI_Server_Platform
    with SPARK_Mode,
         Refined_State =>
             (Hardware => (Routes, Next_Victim, EC_Request, Controller, Lock, Query_Holds, EC_Locked, Fixed,
                           Blocks, CMOS, Refusals, Devices.State, EC_Ports.Pair, Windows_OSI))
is

    use type AML.Word;
    use type AML.Byte;
    use type AML.Execution_Index;
    use type AML.Region_Outcome;
    use type Interfaces.Unsigned_32;
    use type ACPI_EC_Types.Outcome;
    use type ACPI_EC_Types.Microseconds;
    use type ACPI_FADT.Transactions.Access_Width;
    use type ACPI_CMOS_Transactions.Phase;

    package Widths renames ACPI_FADT.Transactions;

    ---------------------------------------------------------------------------
    --  Address spaces (ACPI 6.5, 19.6.100, OperationRegion's RegionSpace).
    ---------------------------------------------------------------------------

    System_Memory    : constant AML.Byte := 0;
    System_IO        : constant AML.Byte := 1;
    PCI_Config       : constant AML.Byte := 2;
    Embedded_Control : constant AML.Byte := 3;
    System_CMOS      : constant AML.Byte := 5;

    --  What the machine waits on for the FACS lock (AML.Core.Machine's
    --  Global_Lock_Space): no region space has this ID.
    Global_Lock_Space : constant AML.Byte := 16#FF#;

    Max_Port : constant := 16#FFFF#;

    ---------------------------------------------------------------------------
    --  The state (all of it here, before any body).
    ---------------------------------------------------------------------------

    --  PCI routes, by region (node and generation): a fixed table searched
    --  whole, its entries taken in turn when full (a route let go is asked
    --  for again; one asked for is never let go).
    Route_Slots : constant := 512;

    subtype Route_Slot is Natural range 0 .. Route_Slots - 1;

    type Route_State is (Empty, Wanted, Known, Unknowable);

    type Route_Entry is record
        Region     : Natural := 0;
        Generation : AML.Word := 0;
        State      : Route_State := Empty;
        Route      : PCI_Route;
    end record;

    type Route_Table is array (Route_Slot) of Route_Entry;

    Routes      : Route_Table;
    Next_Victim : Route_Slot := 0;

    Controller : EC_Engine.Engine;

    --  How long one byte's transaction may take, and how many register
    --  accesses (ACPICA allows 500 ms; Linux's ec_delay likewise).
    EC_Timeout : constant ACPI_EC_Types.Microseconds := 500_000;
    EC_Budget  : constant ACPI_EC_Types.Work_Budget := 100_000;

    --  Steps an access takes at once, while the EC keeps up, before Busy.
    Inline_Steps : constant := 16;

    Max_EC_Cell  : constant := 255;
    Max_EC_Bytes : constant := 8;

    subtype EC_Cell  is Natural range 0 .. Max_EC_Cell;
    subtype EC_Count is Natural range 1 .. Max_EC_Bytes;
    subtype EC_Done  is Natural range 0 .. Max_EC_Bytes;

    --  The access under way: whose, which bytes, and how far.
    type EC_Access is record
        Active  : Boolean := False;
        Who     : AML.Execution_Index := AML.No_Execution;
        Writing : Boolean := False;
        Query   : Boolean := False;   --  QR_EC: which event the EC has (the service's own)
        First   : EC_Cell := 0;
        Count   : EC_Count := 1;
        Datum   : AML.Word := 0;   --  a write's datum, or the bytes read so far
        Next    : EC_Done := 0;    --  bytes done
    end record
        with Predicate => (if Active then Next < Count) and then First + Count - 1 <= Max_EC_Cell;

    EC_Request : EC_Access;

    --  Holding: this service holds it; Waiting: firmware holds it and knows
    --  it is wanted (pending set); Uncertain: an exchange's outcome is not
    --  known, so neither is the lock's: every take waits from then on.
    type Lock_Stage is (Free, Holding, Waiting, Uncertain);

    Lock : Lock_Stage := Free;

    --  The CMOS's owner: its layout, the century, NMI's mask, and its one
    --  transfer at a time (an unknown outcome pins it).
    CMOS : ACPI_CMOS_Transactions.State;

    --  Region accesses refused here (a space with no provider, or one not
    --  ready to serve): the first are logged, so what AML wanted shows.
    --  SystemMemory and SystemIO refusals are the devices layer's to log.
    Logged_Refusals : constant := 16;
    Windows_OSI : Boolean := False;

    subtype Refusal_Count is Natural range 0 .. Logged_Refusals;

    Refusals : Refusal_Count := 0;

    --  The EC needs the Global Lock (its _GLK), and the service's own query
    --  transaction holds it now (else AML's \_GL holding is the one, if any).
    EC_Locked   : Boolean := False;
    Query_Holds : Boolean := False;

    --  The FACS's Global Lock word's address (0: no FACS), and the SMI
    --  command that enables ACPI mode.
    FACS_Lock_Offset : constant := 16;

    type Fixed_Setup is record
        Lock_Word    : AML.Word := 0;
        SMI_Port     : AML.Word := 0;
        SMI_Enable   : AML.Byte := 0;
    end record;

    Fixed : Fixed_Setup;

    --  The fixed event blocks, as the FADT gives them.
    type Block_Place is record
        In_IO  : Boolean := True;
        Base   : AML.Word := 0;
        Length : Block_Length := 0;
    end record;

    type Block_Places is array (Event_Block) of Block_Place;

    Blocks : Block_Places;

    ---------------------------------------------------------------------------
    --  PCI routes.
    ---------------------------------------------------------------------------

    --  The slot holding Region at Generation (Found), else one to take for
    --  it (Room: an empty one, an older generation of the node, or the next
    --  in turn that no access waits for).
    procedure Find_Route
        (Region     : Natural;
         Generation : AML.Word;
         Slot       : out Route_Slot;
         Found      : out Boolean;
         Room       : out Boolean)
        with Global => (Input => Routes, In_Out => Next_Victim)
    is
    begin
        Slot := Route_Slot'First;
        Found := False;
        Room := False;

        for S in Route_Slot loop
            if Routes (S).State /= Empty and then Routes (S).Region = Region then
                Slot := S;
                Found := Routes (S).Generation = Generation;
                Room := not Found;   --  an older region on this node: gone
                return;
            elsif Routes (S).State = Empty and then not Room then
                Slot := S;
                Room := True;
            end if;
        end loop;

        if Room then
            return;
        end if;

        for Turn in Route_Slot loop
            pragma Unreferenced (Turn);

            if Routes (Next_Victim).State /= Wanted then
                Slot := Next_Victim;
                Room := True;
            end if;

            Next_Victim := (if Next_Victim = Route_Slot'Last then Route_Slot'First else Next_Victim + 1);
            exit when Room;
        end loop;
    end Find_Route;

    ---------------------------------------------------------------------------
    --  The Embedded Controller.
    ---------------------------------------------------------------------------

    function Same_Access
        (Who     : AML.Execution_Index;
         Writing : Boolean;
         Query   : Boolean;
         First   : AML.Word;
         Count   : Positive;
         Datum   : AML.Word)
         return Boolean
    is
        (EC_Request.Who = Who and then EC_Request.Writing = Writing and then EC_Request.Query = Query
         and then AML.Word (EC_Request.First) = First
         and then EC_Request.Count = Count and then (if Writing then EC_Request.Datum = Datum))
        with Global => (Input => EC_Request);

    --  Starts the transaction for the access's next byte (Started False: the
    --  engine cannot take one).
    procedure Start_Byte (Started : out Boolean)
        with Global => (Input => (EC_Request, Devices.State), In_Out => Controller),
             Pre    => EC_Request.Active and then EC_Request.Next < EC_Request.Count
    is
        Cell : constant EC_Cell := EC_Request.First + EC_Request.Next;
        Now  : constant ACPI_EC_Types.Microseconds :=
            EC_Ports.Microseconds_Now;
    begin
        EC_Engine.Start
            (Controller,
             (if EC_Request.Query then ACPI_EC_Types.Query_Event
              elsif EC_Request.Writing then ACPI_EC_Types.Write_Cell
              else ACPI_EC_Types.Read_Cell),
             ACPI_EC_Types.Cell_Offset (Cell),
             (if EC_Request.Writing then ACPI_EC_Types.Byte ((EC_Request.Datum / 2 ** (8 * EC_Request.Next)) mod 2 ** 8)
              else 0),
             (if Now > ACPI_EC_Types.Microseconds'Last - EC_Timeout then ACPI_EC_Types.Microseconds'Last
              else Now + EC_Timeout),
             EC_Budget, Started);
    end Start_Byte;

    --  Steps the access's transactions as far as they go now: Outcome Done
    --  when its last byte is done (Datum: what was read), Refused when the
    --  EC failed, Busy otherwise.
    procedure Drive_EC (Outcome : out AML.Region_Outcome; Datum : out AML.Word)
        with Global => (In_Out => (EC_Request, Controller, Devices.State), Input => EC_Ports.Pair),
             Pre    => EC_Request.Active
    is
        Accepted : Boolean;
        Started  : Boolean;
    begin
        Outcome := AML.Busy;
        Datum := 0;

        for Turn in 1 .. Inline_Steps loop
            pragma Loop_Invariant (EC_Request.Active);
            pragma Unreferenced (Turn);

            case EC_Engine.Status (Controller) is
                when ACPI_EC_Types.Running =>
                    exit when EC_Engine.Wake_At (Controller)
                              > EC_Ports.Microseconds_Now;
                    EC_Engine.Step (Controller);

                when ACPI_EC_Types.Succeeded =>
                    if not EC_Request.Writing then
                        EC_Request.Datum := EC_Request.Datum
                            + AML.Word (EC_Engine.Result_Byte (Controller)) * 2 ** (8 * EC_Request.Next);
                    end if;

                    pragma Warnings
                        (GNATprove, Off, "* is set by * but not used after the call",
                         Reason => "a succeeded transaction is always accepted (not in recovery)");
                    EC_Engine.Acknowledge (Controller, Accepted);
                    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                    if EC_Request.Next + 1 = EC_Request.Count then
                        Datum := EC_Request.Datum;
                        EC_Request := (EC_Request with delta Active => False, Next => EC_Request.Count);
                        Outcome := AML.Done;
                        return;
                    end if;

                    EC_Request.Next := EC_Request.Next + 1;

                    Start_Byte (Started);

                    if not Started then
                        EC_Request.Active := False;
                        Outcome := AML.Refused;
                        return;
                    end if;

                when ACPI_EC_Types.No_Event =>
                    --  A query the EC had no event for: query 0, as QR_EC
                    --  answering 0 (ACPI 6.5, 12.3.5).
                    EC_Engine.Acknowledge (Controller, Accepted);
                    EC_Request.Active := False;
                    Outcome := (if EC_Request.Query and then Accepted then AML.Done else AML.Refused);
                    return;

                when ACPI_EC_Types.Idle =>
                    --  Not started (only after a refused start).
                    EC_Request.Active := False;
                    Outcome := AML.Refused;
                    return;

                when others =>
                    --  Failed: timed out, refused, or the EC misbehaved. A
                    --  failure that leaves the EC uncertain stops it for good.
                    EC_Engine.Acknowledge (Controller, Accepted);

                    if not Accepted then
                        Devices.Log ("ACPI: the EC's state is uncertain after a failed transaction; not used again");
                    end if;

                    EC_Request.Active := False;
                    Outcome := AML.Refused;
                    return;
            end case;
        end loop;
    end Drive_EC;

    --  One access to the EC address space: a byte per transaction, the
    --  access's bytes in order (ACPICA's AcpiEcSpaceHandler likewise).
    procedure Access_EC
        (Who     : AML.Execution_Index;
         Writing : Boolean;
         Query   : Boolean;
         Address : AML.Word;
         Width   : Widths.Access_Width;
         Datum   : in out AML.Word;
         Outcome : out AML.Region_Outcome)
        with Global => (In_Out => (EC_Request, Controller, Devices.State), Input => EC_Ports.Pair)
    is
        Count   : constant EC_Count := Widths.Octets (Width);
        Started : Boolean;
        Read    : AML.Word;
    begin
        if not EC_Ports.Known or else Address > Max_EC_Cell or else Address + AML.Word (Count) - 1 > Max_EC_Cell then
            Outcome := AML.Refused;
            return;
        end if;

        if EC_Request.Active then
            if not Same_Access (Who, Writing, Query, Address, Count, Datum) then
                Outcome := AML.Busy;   --  another access's transaction is under way
                return;
            end if;
        elsif EC_Engine.Status (Controller) = ACPI_EC_Types.Running then
            Outcome := AML.Busy;   --  a forgotten access's transaction drains first (Poll)
            return;
        else
            --  A forgotten access's result nobody collects.
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "a result nobody collects is let go either way");
            EC_Engine.Acknowledge (Controller, Started);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

            EC_Request :=
                (Active => True, Who => Who, Writing => Writing, Query => Query, First => EC_Cell (Address),
                 Count => Count, Datum => (if Writing then Datum else 0), Next => 0);
            Start_Byte (Started);

            if not Started then
                EC_Request.Active := False;
                Outcome := AML.Refused;
                return;
            end if;
        end if;

        Drive_EC (Outcome, Read);

        if Outcome = AML.Done and then not Writing then
            Datum := Read;
        end if;
    end Access_EC;

    ---------------------------------------------------------------------------
    --  The FACS Global Lock.
    ---------------------------------------------------------------------------

    --  Compare-and-exchange attempts before a take or a release gives up
    --  for this turn (firmware changing the word between a read and an
    --  exchange each time).
    Lock_Attempts : constant := 16;

    --  A PM1 control register (a or b), as a word: read, and written.
    procedure Read_Control (Which : Event_Block; Datum : out AML.Word; Done : out Boolean)
        with Global => (Input => Blocks, In_Out => Devices.State),
             Pre    => Which in PM1A_Control | PM1B_Control
    is
        Place : constant Block_Place := Blocks (Which);
    begin
        Datum := 0;
        Done := False;

        if Place.Length < 2 or else (Place.In_IO and then Place.Base > Max_Port - 1) then
            return;
        elsif Place.In_IO then
            Devices.Read_Port (Devices.Port_Number (Place.Base), Widths.Word_Access, Datum, Done);
        else
            Devices.Read_Memory (Place.Base, Widths.Word_Access, Datum, Done);
        end if;
    end Read_Control;

    procedure Write_Control (Which : Event_Block; Datum : AML.Word; Done : out Boolean)
        with Global => (Input => Blocks, In_Out => Devices.State),
             Pre    => Which in PM1A_Control | PM1B_Control
    is
        Place : constant Block_Place := Blocks (Which);
    begin
        Done := False;

        if Place.Length < 2 or else (Place.In_IO and then Place.Base > Max_Port - 1) then
            return;
        elsif Place.In_IO then
            Devices.Write_Port (Devices.Port_Number (Place.Base), Widths.Word_Access, Datum mod 2 ** 16, Done);
        else
            Devices.Write_Memory (Place.Base, Widths.Word_Access, Datum mod 2 ** 16, Done);
        end if;
    end Write_Control;

    --  GBL_RLS (PM1 control bit 2, ACPI 6.5, 4.8.3.2.1): firmware waiting
    --  for the Global Lock may take it. Done: PM1a was written.
    Release_Bit : constant AML.Word := 16#04#;

    procedure Signal_Lock_Release (Done : out Boolean)
        with Global => (Input => Blocks, In_Out => Devices.State)
    is
        Word   : AML.Word;
        B_Done : Boolean;
    begin
        Read_Control (PM1A_Control, Word, Done);

        if Done then
            Write_Control (PM1A_Control, Word or Release_Bit, Done);
        end if;

        Read_Control (PM1B_Control, Word, B_Done);

        if B_Done then
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "PM1b is often absent; PM1a's write is the one asked");
            Write_Control (PM1B_Control, Word or Release_Bit, B_Done);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;
    end Signal_Lock_Release;

    procedure Take_Lock (Outcome : out AML.Region_Outcome)
        with Global => (In_Out => (Lock, Devices.State), Input => Fixed)
    is
        Word     : Interfaces.Unsigned_32;
        Seen     : Interfaces.Unsigned_32;
        Swapped  : Boolean;
        Done     : Boolean;
        Proposal : ACPI_Global_Lock_Policy.Acquire_Proposal;
    begin
        Outcome := AML.Busy;

        if Lock = Holding then
            Outcome := AML.Done;
            return;
        elsif Lock = Uncertain then
            return;
        end if;

        Devices.Read_Lock_Word (Fixed.Lock_Word, Word, Done);

        if not Done then
            return;
        end if;

        for Attempt in 1 .. Lock_Attempts loop
            pragma Unreferenced (Attempt);
            Proposal := ACPI_Global_Lock_Policy.Propose_Acquire (Word);
            Devices.Exchange_Lock_Word (Fixed.Lock_Word, Word, Proposal.Replacement, Seen, Swapped, Done);

            if not Done then
                Lock := Uncertain;
                Devices.Log ("ACPI: Global Lock exchange outcome unknown; \_GL waits from now on");
                return;
            elsif Swapped then
                if Proposal.Would_Acquire then
                    Lock := Holding;
                    Outcome := AML.Done;
                else
                    Lock := Waiting;   --  firmware holds it; it signals GBL_STS when done
                end if;

                return;
            end if;

            Word := Seen;
        end loop;
    end Take_Lock;

    procedure Give_Lock
        with Global => (In_Out => (Lock, Devices.State), Input => (Fixed, Blocks))
    is
        Word     : Interfaces.Unsigned_32;
        Seen     : Interfaces.Unsigned_32;
        Swapped  : Boolean;
        Done     : Boolean;
        Proposal : ACPI_Global_Lock_Policy.Release_Proposal;
    begin
        if Lock /= Holding then
            return;
        end if;

        Devices.Read_Lock_Word (Fixed.Lock_Word, Word, Done);

        for Attempt in 1 .. Lock_Attempts loop
            pragma Unreferenced (Attempt);

            if not Done or else (Word and ACPI_Global_Lock_Policy.Owned_Bit) = 0 then
                Lock := Uncertain;
                Devices.Log ("ACPI: Global Lock word unreadable or not owned at release; \_GL waits from now on");
                return;
            end if;

            Proposal := ACPI_Global_Lock_Policy.Propose_Release (Word);
            Devices.Exchange_Lock_Word (Fixed.Lock_Word, Word, Proposal.Replacement, Seen, Swapped, Done);

            if Done and then Swapped then
                Lock := Free;

                if Proposal.Signal_Required then
                    Signal_Lock_Release (Done);

                    if not Done then
                        Devices.Log ("ACPI: GBL_RLS could not be set; firmware waits for the Global Lock");
                    end if;
                end if;

                return;
            end if;

            Word := Seen;
        end loop;

        Lock := Uncertain;
        Devices.Log ("ACPI: Global Lock release kept failing; \_GL waits from now on");
    end Give_Lock;

    ---------------------------------------------------------------------------
    --  The machine's side.
    ---------------------------------------------------------------------------

    function Read_Timer return AML.Word is
        (Devices.Clock)
        with Refined_Global => (Input => Devices.State);

    --  A function's configuration access: Address is the offset in its
    --  configuration space.
    procedure Read_PCI
        (Region     : Natural;
         Generation : AML.Word;
         Address    : AML.Word;
         Width      : Widths.Access_Width;
         Datum      : out AML.Word;
         Outcome    : out AML.Region_Outcome)
        with Global => (In_Out => (Routes, Next_Victim, Devices.State))
    is
        Slot  : Route_Slot;
        Found : Boolean;
        Room  : Boolean;
        Done  : Boolean;
    begin
        Datum := 0;
        Outcome := AML.Refused;

        if Region = 0 or else Address > Devices.Config_Bytes - AML.Word (Widths.Octets (Width)) then
            return;
        end if;

        Find_Route (Region, Generation, Slot, Found, Room);

        if not Found then
            if Room then
                Routes (Slot) := (Region => Region, Generation => Generation, State => Wanted, Route => <>);
                Outcome := AML.Busy;
            else
                Devices.Log ("ACPI: every PCI route is being asked for; a region is refused");
            end if;

            return;
        end if;

        case Routes (Slot).State is
            when Wanted =>
                Outcome := AML.Busy;

            when Known =>
                if Routes (Slot).Route.Segment <= AML.Word (Devices.Segment_Number'Last) then
                    Devices.Read_Config
                        (Devices.Segment_Number (Routes (Slot).Route.Segment), Routes (Slot).Route.Bus,
                         Routes (Slot).Route.Device, Routes (Slot).Route.Func, Devices.Config_Offset (Address), Width,
                         Datum, Done);
                    Outcome := (if Done then AML.Done else AML.Refused);
                end if;

            when Empty | Unknowable =>
                null;
        end case;
    end Read_PCI;

    --  Logs one of the first refused accesses (Refusals).
    procedure Note_Refusal (Space : AML.Byte; Address : AML.Word; Writing : Boolean)
        with Global => (In_Out => (Refusals, Devices.State))
    is
    begin
        if Refusals < Logged_Refusals and then Space not in System_Memory | System_IO then
            Refusals := Refusals + 1;
            Devices.Log
                ("ACPI: AML " & (if Writing then "write" else "read") & " refused: space" & Space'Image
                 & " address" & Address'Image);
        end if;
    end Note_Refusal;

    ---------------------------------------------------------------------------
    --  CMOS.
    ---------------------------------------------------------------------------

    --  One CMOS byte at Cell, through the owner's plan.
    procedure CMOS_Byte
        (Cell    : AML.Word;
         Writing : Boolean;
         Value   : Interfaces.Unsigned_8;
         Read    : out Interfaces.Unsigned_8;
         Done    : out Boolean)
        with Global => (In_Out => (CMOS, Devices.State))
    is
        use type ACPI_CMOS_Transactions.Start_Result;
        use type ACPI_CMOS_Transactions.Completion;
        Plan     : ACPI_CMOS_Transactions.Transfer;
        Started  : ACPI_CMOS_Transactions.Start_Result;
        Outcome  : ACPI_CMOS_Transactions.Completion;
        Finished : ACPI_CMOS_Transactions.Finish_Result;
    begin
        Read := 0;
        Done := False;

        if not ACPI_CMOS_Transactions.Valid (CMOS) then
            return;
        end if;

        ACPI_CMOS_Transactions.Begin_Access (CMOS, Cell, 1, 0, Writing, Value, Plan, Started);

        if Started /= ACPI_CMOS_Transactions.Started then
            return;
        end if;

        Devices.CMOS_Transfer (Plan.Pair, Plan.Selector, Writing, Value, Read, Outcome);
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "the ticket is the one Begin_Access gave");
        ACPI_CMOS_Transactions.Finish_Access (CMOS, Plan.Ticket, Outcome, Finished);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        Done := Outcome = ACPI_CMOS_Transactions.Completed;

        if Outcome = ACPI_CMOS_Transactions.Unknown then
            Devices.Log ("ACPI: a CMOS access's outcome is unknown; CMOS is not used from now on");
        end if;
    end CMOS_Byte;

    --  A SystemCMOS access, Width bytes from Address, a byte at a time, the
    --  lowest first (as a field datum is little-endian).
    procedure Access_CMOS
        (Writing : Boolean;
         Address : AML.Word;
         Width   : Widths.Access_Width;
         Datum   : in out AML.Word;
         Outcome : out AML.Region_Outcome)
        with Global => (In_Out => (CMOS, Devices.State))
    is
        Count : constant Positive := Widths.Octets (Width);
        Last_Cell : constant := 255;
        Read  : Interfaces.Unsigned_8;
        Done  : Boolean;
        Got   : AML.Word := 0;
    begin
        Outcome := AML.Refused;

        if Address > Last_Cell or else AML.Word (Count) > Last_Cell + 1 - Address then
            return;
        end if;

        for I in 0 .. Count - 1 loop
            CMOS_Byte
                (Address + AML.Word (I), Writing,
                 Interfaces.Unsigned_8 ((Datum / 2 ** (8 * I)) mod 2 ** 8), Read, Done);

            if not Done then
                return;
            end if;

            Got := Got + AML.Word (Read) * 2 ** (8 * I);
        end loop;

        if not Writing then
            Datum := Got;
        end if;

        Outcome := AML.Done;
    end Access_CMOS;

    procedure Set_CMOS
        (Profile      : ACPI_CMOS_Profiles.Profile;
         Century      : AML.Byte;
         Known        : Boolean;
         NMI_Disabled : Boolean;
         Accepted     : out Boolean)
        with Refined_Global => (In_Out => (CMOS, Devices.State))
    is
        use type ACPI_CMOS_Transactions.Initialization;
        Granted : constant Boolean := Devices.CMOS_Granted;
        Result  : ACPI_CMOS_Transactions.Initialization;
    begin
        Accepted := False;

        if not ACPI_CMOS_Transactions.Valid (CMOS) then
            return;
        end if;

        ACPI_CMOS_Transactions.Initialize
            (CMOS, Profile, Interfaces.Unsigned_8 (Century), Known, NMI_Disabled,
             Standard_Granted => Granted, Extended_Granted => Granted and then Profile.Extended_Enabled,
             Result => Result);
        Accepted := Result = ACPI_CMOS_Transactions.Initialized;

        if not Accepted then
            Devices.Log ("ACPI: CMOS not served: " & Result'Image);
        end if;
    end Set_CMOS;

    procedure Read_Region
        (Who        : AML.Execution_Index;
         Region     : Natural;
         Generation : AML.Word;
         Space      : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Outcome : out AML.Region_Outcome)
        with Refined_Global => (In_Out => (Routes, Next_Victim, EC_Request, Controller, CMOS, Refusals,
                                           Devices.State),
                                Input  => EC_Ports.Pair)
    is
        Done : Boolean;
    begin
        Datum := 0;
        Outcome := AML.Refused;

        if Space = System_Memory then
            Devices.Read_Memory (Address, Width, Datum, Done);
            Outcome := (if Done then AML.Done else AML.Refused);
        elsif Space = System_IO then
            if Address <= Max_Port and then Width /= Widths.Qword_Access then
                Devices.Read_Port (Devices.Port_Number (Address), Width, Datum, Done);
                Outcome := (if Done then AML.Done else AML.Refused);
            end if;
        elsif Space = PCI_Config then
            Read_PCI (Region, Generation, Address, Width, Datum, Outcome);
        elsif Space = Embedded_Control then
            Access_EC (Who, False, False, Address, Width, Datum, Outcome);
        elsif Space = System_CMOS then
            Access_CMOS (False, Address, Width, Datum, Outcome);
        end if;

        if Outcome = AML.Refused then
            Note_Refusal (Space, Address, Writing => False);
        end if;
    end Read_Region;

    procedure Write_Region
        (Who        : AML.Execution_Index;
         Region     : Natural;
         Generation : AML.Word;
         Space      : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : AML.Word;
         Outcome : out AML.Region_Outcome)
        with Refined_Global => (In_Out => (EC_Request, Controller, CMOS, Refusals, Devices.State),
                                Input  => EC_Ports.Pair)
    is
        pragma Unreferenced (Region, Generation);   --  PCI_Config writes are refused, whatever the route
        Done : Boolean;
        Kept : AML.Word := Datum;
    begin
        Outcome := AML.Refused;

        if Space = System_Memory then
            Devices.Write_Memory (Address, Width, Datum, Done);
            Outcome := (if Done then AML.Done else AML.Refused);
        elsif Space = System_IO then
            if Address <= Max_Port and then Width /= Widths.Qword_Access then
                Devices.Write_Port (Devices.Port_Number (Address), Width, Datum, Done);
                Outcome := (if Done then AML.Done else AML.Refused);
            end if;
        elsif Space = Embedded_Control then
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "a write's datum is its own");
            Access_EC (Who, True, False, Address, Width, Kept, Outcome);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        elsif Space = System_CMOS then
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "a write's datum is its own");
            Access_CMOS (True, Address, Width, Kept, Outcome);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;

        if Outcome = AML.Refused then
            Note_Refusal (Space, Address, Writing => True);
        end if;
    end Write_Region;

    procedure Global_Lock (Take : Boolean; Outcome : out AML.Region_Outcome)
        with Refined_Global => (In_Out => (Lock, Devices.State), Input => (Fixed, Blocks, Query_Holds))
    is
    begin
        if Fixed.Lock_Word = 0 then
            Outcome := AML.Refused;
        elsif Take and then Query_Holds then
            Outcome := AML.Busy;   --  the service's EC query holds it; free again when it ends
        elsif Take then
            Take_Lock (Outcome);
        else
            Give_Lock;
            Outcome := AML.Done;
        end if;
    end Global_Lock;

    function Ready (Space : AML.Byte) return Boolean is
        (if Space = Embedded_Control then EC_Engine.Status (Controller) /= ACPI_EC_Types.Running
         elsif Space = Global_Lock_Space then Lock = Free
         elsif Space = PCI_Config then (for all S of Routes => S.State /= Wanted)
         else True)
        with Refined_Global => (Input => (Controller, Lock, Routes));

    function Has_Handler (Space : AML.Byte) return Boolean is
        (Space in System_Memory | System_IO | PCI_Config
         or else (Space = Embedded_Control and then EC_Ports.Known)
         or else (Space = System_CMOS and then ACPI_CMOS_Transactions.Current (CMOS) = ACPI_CMOS_Transactions.Ready))
        with Refined_Global => (Input => (EC_Ports.Pair, CMOS));

    procedure Debug_Output (Text : String)
        with Refined_Global => (In_Out => Devices.State)
    is
    begin
        Devices.Log (Text);
    end Debug_Output;

    procedure Report_Fatal (Kind : AML.Byte; Code : AML.Word; Argument : AML.Word)
        with Refined_Global => (In_Out => Devices.State)
    is
        pragma Unreferenced (Kind, Code, Argument);
    begin
        Devices.Log ("ACPI: AML Fatal (reported, not acted on)");
    end Report_Fatal;

    procedure Set_Known_Windows (Enabled : Boolean)
        with Refined_Global => (Output => Windows_OSI)
    is
    begin
        Windows_OSI := Enabled;
    end Set_Known_Windows;

    function Supports_Interface (Name : String) return Boolean
        with Refined_Global => (Input => Windows_OSI)
    is
    begin
        if not Windows_OSI then
            return False;
        end if;

        return Name = "Windows 2000"
            or else Name = "Windows 2001"
            or else Name = "Windows 2001 SP1"
            or else Name = "Windows 2001.1"
            or else Name = "Windows 2001 SP2"
            or else Name = "Windows 2001.1 SP1"
            or else Name = "Windows 2006"
            or else Name = "Windows 2006 SP1"
            or else Name = "Windows 2006.1"
            or else Name = "Windows 2006 SP2"
            or else Name = "Windows 2009"
            or else Name = "Windows 2012"
            or else Name = "Windows 2013"
            or else Name = "Windows 2015"
            or else Name = "Windows 2016"
            or else Name = "Windows 2017"
            or else Name = "Windows 2017.2"
            or else Name = "Windows 2018"
            or else Name = "Windows 2018.2"
            or else Name = "Windows 2019"
            or else Name = "Windows 2020"
            or else Name = "Windows 2021"
            or else Name = "Windows 2022"
            or else Name = "Module Device"
            or else Name = "3.0 Thermal Model"
            or else Name = "3.0 _SCP Extensions"
            or else Name = "Processor Device"
            or else Name = "Processor Aggregator Device";
    end Supports_Interface;

    ---------------------------------------------------------------------------
    --  The service's side.
    ---------------------------------------------------------------------------

    procedure Log (Text : String)
        with Refined_Global => (In_Out => Devices.State)
    is
    begin
        Devices.Log (Text);
    end Log;

    procedure Wanted_Route (Region : out Natural; Generation : out AML.Word; Found : out Boolean)
        with Refined_Global => (Input => Routes)
    is
    begin
        Region := 0;
        Generation := 0;
        Found := False;

        for S of Routes loop
            if S.State = Wanted then
                Region := S.Region;
                Generation := S.Generation;
                Found := True;
                return;
            end if;
        end loop;
    end Wanted_Route;

    procedure Settle_Route (Region : Natural; Generation : AML.Word; State : Route_State; Route : PCI_Route)
        with Global => (In_Out => (Routes, Next_Victim))
    is
        Slot  : Route_Slot;
        Found : Boolean;
        Room  : Boolean;
    begin
        Find_Route (Region, Generation, Slot, Found, Room);

        if Region /= 0 and then (Found or else Room) then
            Routes (Slot) := (Region => Region, Generation => Generation, State => State, Route => Route);
        end if;
    end Settle_Route;

    procedure Set_Route (Region : Natural; Generation : AML.Word; Route : PCI_Route)
        with Refined_Global => (In_Out => (Routes, Next_Victim))
    is
    begin
        Settle_Route (Region, Generation, Known, Route);
    end Set_Route;

    procedure Refuse_Route (Region : Natural; Generation : AML.Word)
        with Refined_Global => (In_Out => (Routes, Next_Victim))
    is
    begin
        Settle_Route (Region, Generation, Unknowable, (others => <>));
    end Refuse_Route;

    procedure Read_Config_Byte
        (Route  : PCI_Route;
         Offset : Natural;
         Datum  : out AML.Byte;
         Done   : out Boolean)
        with Refined_Global => (In_Out => Devices.State)
    is
        Word : AML.Word := 0;
    begin
        Done := False;

        if Offset < Devices.Config_Bytes and then Route.Segment <= AML.Word (Devices.Segment_Number'Last) then
            Devices.Read_Config
                (Devices.Segment_Number (Route.Segment), Route.Bus, Route.Device, Route.Func, Offset,
                 Widths.Byte_Access, Word, Done);
        end if;

        Datum := AML.Byte (Word mod 2 ** 8);
    end Read_Config_Byte;

    procedure Set_EC (Data_Port : AML.Word; Command_Port : AML.Word)
        with Refined_Global => (In_Out => EC_Ports.Pair)
    is
    begin
        if Data_Port <= Max_Port and then Command_Port <= Max_Port then
            EC_Ports.Set (Devices.Port_Number (Data_Port), Devices.Port_Number (Command_Port));
        end if;
    end Set_EC;

    procedure Poll
        with Refined_Global => (In_Out => (Controller, Devices.State), Input => EC_Ports.Pair)
    is
    begin
        --  The EC transaction goes on to its end here (a forgotten one too);
        --  only its execution collects it (Access_EC).
        for Turn in 1 .. Inline_Steps loop
            pragma Unreferenced (Turn);
            exit when EC_Engine.Status (Controller) /= ACPI_EC_Types.Running
                      or else EC_Engine.Wake_At (Controller)
                              > EC_Ports.Microseconds_Now;
            EC_Engine.Step (Controller);
        end loop;
    end Poll;

    function Next_Poll return AML.Word is
        (if EC_Engine.Status (Controller) = ACPI_EC_Types.Running
         then AML.Word (EC_Engine.Wake_At (Controller)) * EC_Ports.Timer_Units_Per_Microsecond
         else AML.Word'Last)
        with Refined_Global => (Input => Controller);

    procedure Set_EC_Lock
        with Refined_Global => (Output => EC_Locked)
    is
    begin
        EC_Locked := True;
    end Set_EC_Lock;

    procedure Query_EC (Query : out AML.Byte; Outcome : out AML.Region_Outcome)
        with Refined_Global => (In_Out => (EC_Request, Controller, Devices.State, Lock, Query_Holds),
                                Input  => (EC_Ports.Pair, EC_Locked, Fixed, Blocks))
    is
        Datum : AML.Word := 0;
        Taken : AML.Region_Outcome;
    begin
        Query := 0;

        --  The Global Lock first, if the EC needs it and no FACS is missing
        --  (then, as ACPICA's AcpiEvAcquireGlobalLock, there is none to
        --  take): AML holding \_GL, the query waits until it lets go.
        if EC_Locked and then Fixed.Lock_Word /= 0 and then not Query_Holds then
            if Lock = Holding then
                Outcome := AML.Busy;
                return;
            end if;

            Take_Lock (Taken);

            if Taken /= AML.Done then
                Outcome := AML.Busy;
                return;
            end if;

            Query_Holds := True;
        end if;

        Access_EC (AML.No_Execution, False, True, 0, Widths.Byte_Access, Datum, Outcome);
        Query := AML.Byte (Datum mod 2 ** 8);

        if Query_Holds and then Outcome /= AML.Busy then
            Give_Lock;
            Query_Holds := False;
        end if;
    end Query_EC;

    procedure Firmware_Released
        with Refined_Global => (In_Out => Lock)
    is
    begin
        if Lock = Waiting then
            Lock := Free;   --  the waiting take tries again (pending made firmware signal)
        end if;
    end Firmware_Released;

    procedure Forget (Who : AML.Execution_Index)
        with Refined_Global => (In_Out => (EC_Request, Controller))
    is
    begin
        if EC_Request.Active and then EC_Request.Who = Who then
            --  Its transaction finishes on its own (a stop drains it within
            --  its deadline); the next access takes the engine after.
            EC_Engine.Request_Stop (Controller);
            EC_Request.Active := False;
        end if;
    end Forget;

    procedure Set_Event_Block (Which : Event_Block; In_IO : Boolean; Base : AML.Word; Length : Block_Length)
        with Refined_Global => (In_Out => Blocks)
    is
    begin
        if Length >= 2 and then Length mod 2 = 0 and then Base <= AML.Word'Last - AML.Word (Length)
          and then (not In_IO or else Base + AML.Word (Length) - 1 <= Max_Port)
        then
            Blocks (Which) := (In_IO => In_IO, Base => Base, Length => Length);
        else
            Blocks (Which) := (others => <>);
        end if;
    end Set_Event_Block;

    function Length_Of (Which : Event_Block) return Block_Length is (Blocks (Which).Length)
        with Refined_Global => (Input => Blocks);

    --  Where a block's byte is (Fits False: past the block or a port's range).
    function Fits (Which : Event_Block; Offset : Natural) return Boolean is
        (Offset < Blocks (Which).Length
         and then Blocks (Which).Base <= AML.Word'Last - AML.Word (Offset)
         and then (not Blocks (Which).In_IO or else Blocks (Which).Base + AML.Word (Offset) <= Max_Port))
        with Global => (Input => Blocks);

    procedure Read_Event_Byte (Which : Event_Block; Offset : Natural; Datum : out AML.Byte; Done : out Boolean)
        with Refined_Global => (Input => Blocks, In_Out => Devices.State)
    is
        Word : AML.Word := 0;
    begin
        Done := False;

        if Fits (Which, Offset) then
            if Blocks (Which).In_IO then
                Devices.Read_Port
                    (Devices.Port_Number (Blocks (Which).Base + AML.Word (Offset)), Widths.Byte_Access, Word, Done);
            else
                Devices.Read_Memory (Blocks (Which).Base + AML.Word (Offset), Widths.Byte_Access, Word, Done);
            end if;
        end if;

        Datum := AML.Byte (Word mod 2 ** 8);
    end Read_Event_Byte;

    procedure Write_Event_Byte (Which : Event_Block; Offset : Natural; Datum : AML.Byte; Done : out Boolean)
        with Refined_Global => (Input => Blocks, In_Out => Devices.State)
    is
    begin
        Done := False;

        if Fits (Which, Offset) then
            if Blocks (Which).In_IO then
                Devices.Write_Port
                    (Devices.Port_Number (Blocks (Which).Base + AML.Word (Offset)), Widths.Byte_Access,
                     AML.Word (Datum), Done);
            else
                Devices.Write_Memory
                    (Blocks (Which).Base + AML.Word (Offset), Widths.Byte_Access, AML.Word (Datum), Done);
            end if;
        end if;
    end Write_Event_Byte;

    Word_Bytes : constant := 2;

    procedure Read_Event_Word (Which : Event_Block; Offset : Natural; Datum : out AML.Word; Done : out Boolean)
        with Refined_Global => (Input => Blocks, In_Out => Devices.State)
    is
    begin
        Datum := 0;
        Done := False;

        if Offset < Max_Block_Length and then Fits (Which, Offset + (Word_Bytes - 1)) then
            if Blocks (Which).In_IO then
                Devices.Read_Port
                    (Devices.Port_Number (Blocks (Which).Base + AML.Word (Offset)), Widths.Word_Access, Datum, Done);
            else
                Devices.Read_Memory (Blocks (Which).Base + AML.Word (Offset), Widths.Word_Access, Datum, Done);
            end if;
        end if;
    end Read_Event_Word;

    procedure Write_Event_Word (Which : Event_Block; Offset : Natural; Datum : AML.Word; Done : out Boolean)
        with Refined_Global => (Input => Blocks, In_Out => Devices.State)
    is
    begin
        Done := False;

        if Offset < Max_Block_Length and then Fits (Which, Offset + (Word_Bytes - 1)) then
            if Blocks (Which).In_IO then
                Devices.Write_Port
                    (Devices.Port_Number (Blocks (Which).Base + AML.Word (Offset)), Widths.Word_Access,
                     Datum mod 2 ** 16, Done);
            else
                Devices.Write_Memory
                    (Blocks (Which).Base + AML.Word (Offset), Widths.Word_Access, Datum mod 2 ** 16, Done);
            end if;
        end if;
    end Write_Event_Word;

    procedure Set_FACS (Address : AML.Word)
        with Refined_Global => (In_Out => Fixed)
    is
    begin
        Fixed.Lock_Word :=
            (if Address /= 0 and then Address <= AML.Word'Last - FACS_Lock_Offset then Address + FACS_Lock_Offset
             else 0);
    end Set_FACS;

    procedure Set_SMI (Command_Port : AML.Word; Enable_Value : AML.Byte)
        with Refined_Global => (In_Out => Fixed)
    is
    begin
        Fixed.SMI_Port := (if Command_Port <= Max_Port then Command_Port else 0);
        Fixed.SMI_Enable := Enable_Value;
    end Set_SMI;

    --  SCI_EN: PM1 control bit 0.
    SCI_Enabled_Bit : constant AML.Word := 16#01#;

    procedure Enable_ACPI (Tries : Positive; Enabled : out Boolean)
        with Refined_Global => (Input => (Fixed, Blocks), In_Out => Devices.State)
    is
        Word : AML.Word;
        Done : Boolean;
    begin
        Read_Control (PM1A_Control, Word, Done);
        Enabled := Done and then (Word and SCI_Enabled_Bit) /= 0;

        if Enabled or else Fixed.SMI_Port = 0 or else Fixed.SMI_Port > Max_Port or else Fixed.SMI_Enable = 0 then
            return;
        end if;

        Devices.Write_Port
            (Devices.Port_Number (Fixed.SMI_Port), Widths.Byte_Access, AML.Word (Fixed.SMI_Enable), Done);

        if not Done then
            return;
        end if;

        for Try in 1 .. Tries loop
            pragma Unreferenced (Try);
            Read_Control (PM1A_Control, Word, Done);
            Enabled := Done and then (Word and SCI_Enabled_Bit) /= 0;
            exit when Enabled;
        end loop;
    end Enable_ACPI;

    procedure Enter_Sleep (State : Natural; Type_A : AML.Word; Type_B : AML.Word; Done : out Boolean)
        with Refined_Global => (Input => Blocks, In_Out => Devices.State)
    is
    begin
        Devices.Enter_Sleep
            (State, Type_A, Type_B, (if Blocks (PM1A_Control).In_IO then Blocks (PM1A_Control).Base else 0), Done);
    end Enter_Sleep;

end ACPI_Server_Platform;
