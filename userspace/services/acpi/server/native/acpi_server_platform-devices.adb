-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The native devices under acpi.svc's platform: the launch grant's
-- windows (CuBit.ACPI_Windows: I/O ports, firmware memory: NVS, the FACS
-- page, PCI segment 0 bus 0's ECAM slice), the monotonic clock, the
-- kernel's sleep entry, and the service log.
--
-- @description
-- Each I/O window is its own IO_Ports capability, which the kernel holds
-- to exactly its range: a port no window covers is not reached (Done
-- False). A memory window is mapped the first time it is touched, whole,
-- at the next free place of the service's device area, read only when its
-- kind is (PCI configuration). Only these windows are reached: other
-- physical memory AML names is refused (AE_NOT_EXIST).
--
-- Not SPARK yet: it calls the runtime's capability operations, whose
-- specs are not in SPARK; its contract (the spec's) is assumed. The
-- volatile accesses themselves are ACPI_Server_Memory's.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server_Log;
with ACPI_Server_Memory;
with CuBit.ACPI_Memory_Classes;
with CuBit.ACPI_Windows;
with CuBit.Handles.Devices;
with CuBit.Handles.Power;
with CuBit.Handles.Startup;
with CuBit.Handles.Platform_Pools;
with Platform_Pool_ABI;
with CuBit.Firmware_Snapshot;
with Firmware_Tables;
with Firmware_Tables.MCFG;
with CuBit.Monotonic;
with Startup;

package body ACPI_Server_Platform.Devices
    with SPARK_Mode => Off
is

    use type AML.Word;
    use type Interfaces.Unsigned_32;
    use type CuBit.ACPI_Memory_Classes.Memory_Kind;

    package W renames CuBit.ACPI_Windows;

    Grant : constant W.Grant := Startup.Hardware;

    Page_Bytes     : constant := 4_096;
    Most_Per_Map   : constant := 1_024;   --  pages one Map_Device call maps
    Device_Area    : constant := 16#6000_0000_0000#;   --  where the service maps device memory
    Timer_Per_Usec : constant := 10;   --  AML's Timer counts 100 ns

    type Mapping is record
        Done    : Boolean := False;
        Failed  : Boolean := False;
        Virtual : AML.Word := 0;
    end record;

    --  The CMOS ports (manifest io-ports "cmos": 0x70.., two or four, as the
    --  launcher grants for the CMOS's layout), if granted.
    CMOS_Ports : constant CuBit.Handles.Startup.Optional_IO_Ports :=
        CuBit.Handles.Startup.Optional_IO_Ports_Named ("cmos");

    Mappings  : array (1 .. W.Maximum_Memory_Windows) of Mapping;
    Next_Free : AML.Word := Device_Area;

    function Octets_Of (Width : ACPI_FADT.Transactions.Access_Width) return Positive is
        (ACPI_FADT.Transactions.Octets (Width));

    function Hex_Of (Item : AML.Word) return String is
        Digits_Of : constant String := "0123456789ABCDEF";
        Nibbles   : constant := 16;
        Result    : String (1 .. Nibbles);
        Rest      : AML.Word := Item;
    begin
        for I in reverse Result'Range loop
            Result (I) := Digits_Of (Natural (Rest mod 16) + 1);
            Rest := Rest / 16;
        end loop;

        return Result;
    end Hex_Of;

    --  The first refusals are logged (what AML reached that the launch
    --  does not grant), so a missing grant shows; later ones only counted.
    Logged_Refusals : constant := 16;
    Refusals        : Natural := 0;

    procedure Note_Refusal (What : String; Address : AML.Word; Size : Positive) is
    begin
        if Refusals < Natural'Last then
            Refusals := Refusals + 1;
        end if;

        if Refusals <= Logged_Refusals then
            ACPI_Server_Log.Warning
                ("acpi: AML reached " & What & " 0x" & Hex_Of (Address) & " (" & Size'Image
                 & " bytes), which the launch does not grant: refused");
        end if;
    end Note_Refusal;

    function Clock return AML.Word is
        (AML.Word (CuBit.Monotonic.Microseconds) * Timer_Per_Usec);

    ---------------------------------------------------------------------------
    --  Ports.
    ---------------------------------------------------------------------------

    --  The window covering Count ports from Port (0: none).
    function IO_Window (Port : Port_Number; Count : Positive) return Natural is
    begin
        for I in 1 .. Grant.IO_Used loop
            if Port >= Grant.IO (I).First
              and then Interfaces.Unsigned_32 (Port) + Interfaces.Unsigned_32 (Count)
                       <= Interfaces.Unsigned_32 (Grant.IO (I).First) + Grant.IO (I).Count
            then
                return I;
            end if;
        end loop;

        return 0;
    end IO_Window;

    procedure Read_Port
        (Port  : Port_Number;
         Width : ACPI_FADT.Transactions.Access_Width;
         Datum : out AML.Word;
         Done  : out Boolean)
    is
        Size   : constant Positive := Octets_Of (Width);
        Window : constant Natural := (if Size <= 4 then IO_Window (Port, Size) else 0);
    begin
        Datum := 0;
        Done := Window /= 0;

        if not Done then
            Note_Refusal ("I/O port", AML.Word (Port), Size);
            return;
        end if;

        Datum := AML.Word
            (case Size is
                 when 1      => CuBit.Handles.Devices.In_8 (Grant.IO (Window).Ports, Port),
                 when 2      => CuBit.Handles.Devices.In_16 (Grant.IO (Window).Ports, Port),
                 when others => CuBit.Handles.Devices.In_32 (Grant.IO (Window).Ports, Port));
    end Read_Port;

    procedure Write_Port
        (Port  : Port_Number;
         Width : ACPI_FADT.Transactions.Access_Width;
         Datum : AML.Word;
         Done  : out Boolean)
    is
        Size   : constant Positive := Octets_Of (Width);
        Window : constant Natural := (if Size <= 4 then IO_Window (Port, Size) else 0);
    begin
        Done := False;

        if Window = 0 then
            Note_Refusal ("I/O port", AML.Word (Port), Size);
            return;
        end if;

        Done :=
            (case Size is
                 when 1      => CuBit.Handles.Devices.Out_8
                                    (Grant.IO (Window).Ports, Port, Interfaces.Unsigned_8 (Datum mod 2 ** 8)),
                 when 2      => CuBit.Handles.Devices.Out_16
                                    (Grant.IO (Window).Ports, Port, Interfaces.Unsigned_16 (Datum mod 2 ** 16)),
                 when others => CuBit.Handles.Devices.Out_32
                                    (Grant.IO (Window).Ports, Port, Interfaces.Unsigned_32 (Datum mod 2 ** 32)));
    end Write_Port;

    ---------------------------------------------------------------------------
    --  Memory.
    ---------------------------------------------------------------------------

    ---------------------------------------------------------------------------
    --  The platform-register pool (ACPI-POOL-001): the chipset and firmware
    --  MMIO devmgr discovered (no BAR a bound driver holds), installed at
    --  launch in Grant.Pool (no runtime call to devmgr). A page of it is
    --  mapped when first touched; the kernel checks, at map time, that the
    --  page lies in a member. Pages it refused are remembered too.
    ---------------------------------------------------------------------------

    Most_Pool_Pages : constant := 64;

    type Pool_Page is record
        Page    : AML.Word := 0;   --  physical page number
        Virtual : AML.Word := 0;   --  0: the kernel refused it
    end record;

    Pool_Pages : array (1 .. Most_Pool_Pages) of Pool_Page;
    Pool_Count : Natural := 0;

    --  The virtual address of Size bytes at Address in the pool (0: not in
    --  it, or not mappable); an access does not cross a page.
    function Pool_Virtual (Address : AML.Word; Size : Positive) return AML.Word is
        Page : constant AML.Word := Address / Page_Bytes;
        Why  : Platform_Pool_ABI.Refusal_Record;
    begin
        if not Grant.Pool.Present or else (Address mod Page_Bytes) + AML.Word (Size) > Page_Bytes then
            return 0;
        end if;

        for I in 1 .. Pool_Count loop
            if Pool_Pages (I).Page = Page then
                return (if Pool_Pages (I).Virtual = 0 then 0
                        else Pool_Pages (I).Virtual + Address mod Page_Bytes);
            end if;
        end loop;

        if Pool_Count = Most_Pool_Pages then
            return 0;
        end if;

        Pool_Count := Pool_Count + 1;

        if CuBit.Handles.Platform_Pools.Map
            (Grant.Pool.Memory, Page * Page_Bytes, Next_Free, 1, Read_Only => False, Why => Why) = 0
        then
            Pool_Pages (Pool_Count) := (Page => Page, Virtual => Next_Free);
            Next_Free := Next_Free + Page_Bytes;
            return Pool_Pages (Pool_Count).Virtual + Address mod Page_Bytes;
        end if;

        Pool_Pages (Pool_Count) := (Page => Page, Virtual => 0);
        return 0;
    end Pool_Virtual;

    --  The memory window covering Size bytes at Address (0: none).
    function Memory_Window (Address : AML.Word; Size : Positive) return Natural is
        First, Last : AML.Word;
    begin
        for I in 1 .. Grant.Memory_Used loop
            First := Grant.Memory (I).First_Page * Page_Bytes;
            Last := First + Grant.Memory (I).Pages * Page_Bytes - 1;

            if Address >= First and then Address <= Last and then Last - Address >= AML.Word (Size - 1) then
                return I;
            end if;
        end loop;

        return 0;
    end Memory_Window;

    --  Maps a window whole, the first time (True: mapped).
    function Mapped (Window : Positive) return Boolean is
        Item  : W.Memory_Window renames Grant.Memory (Window);
        Done  : AML.Word := 0;
        Chunk : AML.Word;
    begin
        if Mappings (Window).Done or else Mappings (Window).Failed then
            return Mappings (Window).Done;
        end if;

        while Done < Item.Pages loop
            Chunk := AML.Word'Min (Item.Pages - Done, Most_Per_Map);

            if not CuBit.Handles.Devices.Map_Device
                (Item.Memory, (Item.First_Page + Done) * Page_Bytes, Next_Free + Done * Page_Bytes, Chunk,
                 Read_Only => not CuBit.ACPI_Memory_Classes.Writable_Of (Item.Kind))
            then
                --  Advance Next_Free past any already-mapped chunks so later
                --  mappings never collide with the partial VA range.
                Next_Free := Next_Free + Done * Page_Bytes;
                Mappings (Window).Failed := True;
                ACPI_Server_Log.Warning ("acpi: a firmware memory window could not be mapped; it is not used");
                return False;
            end if;

            Done := Done + Chunk;
        end loop;

        Mappings (Window) := (Done => True, Failed => False, Virtual => Next_Free);
        Next_Free := Next_Free + Item.Pages * Page_Bytes;
        return True;
    end Mapped;

    --  The virtual address of Address in its window (0: not reachable).
    function Virtual_Of (Address : AML.Word; Size : Positive; Writing : Boolean) return AML.Word is
        Window : constant Natural := Memory_Window (Address, Size);
    begin
        if Window = 0 and then Size in 1 | 2 | 4 | 8 then
            return Pool_Virtual (Address, Size);   --  outside the grant: the pool, if it holds it
        elsif Window = 0 or else Size not in 1 | 2 | 4 | 8
          or else (Writing and then not CuBit.ACPI_Memory_Classes.Writable_Of (Grant.Memory (Window).Kind))
          or else not Mapped (Window)
        then
            return 0;
        end if;

        return Mappings (Window).Virtual + (Address - Grant.Memory (Window).First_Page * Page_Bytes);
    end Virtual_Of;

    function All_Ones (Size : Positive) return AML.Word is
        (case Size is
             when 1      => 16#FF#,
             when 2      => 16#FFFF#,
             when 4      => 16#FFFF_FFFF#,
             when others => AML.Word'Last);

    function In_MCFG (Address : AML.Word; Size : Positive) return Boolean;

    procedure Read_Memory
        (Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Done    : out Boolean)
    is
        Size    : constant Positive := Octets_Of (Width);
        Window  : constant Natural := Memory_Window (Address, Size);
        Virtual : constant AML.Word := Virtual_Of (Address, Size, Writing => False);
    begin
        Datum := 0;
        Done := Virtual /= 0;

        if Done then
            ACPI_Server_Memory.Read (Virtual, Size, Datum);
        elsif Window = 0 and then In_MCFG (Address, Size) then
            --  An unpopulated PCIe ECAM bus inside a granted MCFG allocation
            --  (devmgr grants PCI_Config windows only for buses with
            --  discovered functions): standard PCIe read semantics return
            --  all-ones. Granted windows whose mapping failed (Window /= 0)
            --  do not fall through here.
            Datum := All_Ones (Size);
            Done := True;
        else
            Note_Refusal ("memory", Address, Size);
        end if;
    end Read_Memory;

    procedure Write_Memory
        (Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : AML.Word;
         Done    : out Boolean)
    is
        Virtual : constant AML.Word := Virtual_Of (Address, Octets_Of (Width), Writing => True);
    begin
        Done := Virtual /= 0;

        if not Done then
            Note_Refusal ("memory (write)", Address, Octets_Of (Width));
        end if;

        if Done then
            ACPI_Server_Memory.Write (Virtual, Octets_Of (Width), Datum);
        end if;
    end Write_Memory;

    ---------------------------------------------------------------------------
    --  PCI configuration, read only, from the launch grant (user decision
    --  2026-12-01: reads from read-only windows granted at launch): devmgr
    --  gives acpi.svc's launcher its PCI configuration roots (the MCFG
    --  allocations, read only) as firmware-memory windows of kind
    --  PCI_Config. A bus's ECAM address comes from the MCFG (ACPI 6.5,
    --  5.2.6; PCI Firmware 3.3, 4.1.2: the allocation's base plus the bus
    --  number times 1 MiB); its slice of the covering window is mapped on
    --  first use, once a bus. No call to devmgr.
    ---------------------------------------------------------------------------

    package FM renames Firmware_Tables.MCFG;

    Most_Buses     : constant := 64;
    Most_MCFG      : constant := 8;
    Bus_Bytes      : constant := 1_048_576;   --  32 devices x 8 functions x 4 KiB
    Pages_Per_Bus  : constant := Bus_Bytes / Page_Bytes;
    MCFG_Most_Bytes : constant := 4_096;

    type Bus_Row is record
        Segment : Segment_Number := 0;
        Bus     : Bus_Number := 0;
        Virtual : AML.Word := 0;   --  0: not covered by the grant
    end record;

    Bus_Rows   : array (1 .. Most_Buses) of Bus_Row;
    Bus_Count  : Natural := 0;

    Allocations : array (1 .. Most_MCFG) of FM.Allocation;
    Allocation_Count : Natural := 0;
    MCFG_Read : Boolean := False;

    --  True when an MCFG entry has valid, non-wrapping physical bounds and
    --  intersects at least one granted PCI_Config window (so ungranted or
    --  malformed MCFG rows can never spoof all-ones for non-ECAM memory).
    function Valid_Granted_Allocation (Entry_Row : FM.Allocation) return Boolean is
        use type FM.Bus_Number;
        Base, First_Addr, Span : AML.Word;
        Last_Plus_One : AML.Word;
    begin
        if Entry_Row.Base = 0
          or else (AML.Word (Entry_Row.Base) mod Page_Bytes) /= 0
          or else Entry_Row.First_Bus > Entry_Row.Last_Bus
        then
            return False;
        end if;

        Base := AML.Word (Entry_Row.Base);
        Last_Plus_One := AML.Word (Natural (Entry_Row.Last_Bus) + 1) * Bus_Bytes;

        if Base > AML.Word'Last - Last_Plus_One then
            return False;
        end if;

        First_Addr := Base + AML.Word (Entry_Row.First_Bus) * Bus_Bytes;
        Span := AML.Word (Natural (Entry_Row.Last_Bus) - Natural (Entry_Row.First_Bus) + 1) * Bus_Bytes;

        for I in 1 .. Grant.Memory_Used loop
            declare
                Item : W.Memory_Window renames Grant.Memory (I);
                W_First : AML.Word;
                W_Span  : AML.Word;
            begin
                if Item.Kind = CuBit.ACPI_Memory_Classes.PCI_Config
                  and then Item.Pages > 0
                then
                    W_First := Item.First_Page * Page_Bytes;
                    W_Span := Item.Pages * Page_Bytes;

                    if W_First <= AML.Word'Last - W_Span
                      and then W_First < First_Addr + Span
                      and then First_Addr < W_First + W_Span
                    then
                        return True;
                    end if;
                end if;
            end;
        end loop;

        return False;
    end Valid_Granted_Allocation;

    --  The MCFG's allocations, from this process's table snapshot.
    procedure Read_MCFG is
        package Snap renames CuBit.Firmware_Snapshot;
        use type Snap.Outcome;
        use type Snap.Byte_Count;
        Catalog : Snap.Catalog_Info;
        Status  : Snap.Outcome;
        Item    : Snap.Table_Description;
    begin
        MCFG_Read := True;
        Snap.Info (Startup.Tables, Catalog, Status);

        if Status /= Snap.Ok then
            return;
        end if;

        for ID in 1 .. Snap.Table_ID (Catalog.Table_Count) loop
            Snap.Describe (Startup.Tables, ID, Item, Status);

            if Status = Snap.Ok
              and then String'([for I in Snap.Signature_Index => Character'Val (Item.Signature (I))]) = "MCFG"
              and then Item.Extent <= MCFG_Most_Bytes
            then
                declare
                    Chunk  : Snap.Byte_Array (1 .. Natural (Item.Extent));
                    Copied : Snap.Byte_Count;
                    Data   : Firmware_Tables.Bytes (1 .. Natural (Item.Extent));
                begin
                    Snap.Copy_Part (Startup.Tables, ID, 0, Chunk, Copied, Status);

                    if Status = Snap.Ok and then Copied = Item.Extent then
                        for I in Data'Range loop
                            Data (I) := Firmware_Tables.Byte (Chunk (I));
                        end loop;

                        declare
                            Meta : constant FM.Table_Metadata := FM.Decode (Data);
                        begin
                            if Meta.Valid then
                                for K in 1 .. Meta.Count loop
                                    exit when Allocation_Count = Most_MCFG;
                                    declare
                                        One : constant FM.Allocation_Result := FM.Read_Allocation (Data, K);
                                    begin
                                        if One.Valid and then Valid_Granted_Allocation (One.Value) then
                                            Allocation_Count := Allocation_Count + 1;
                                            Allocations (Allocation_Count) := One.Value;
                                        end if;
                                    end;
                                end loop;
                            end if;
                        end;
                    end if;
                end;

                return;
            end if;
        end loop;
    end Read_MCFG;

    function In_MCFG (Address : AML.Word; Size : Positive) return Boolean is
        Base, Span : AML.Word;
    begin
        if Size not in 1 | 2 | 4 | 8 or else (Address mod Page_Bytes) + AML.Word (Size) > Page_Bytes then
            return False;
        end if;

        if not MCFG_Read then
            Read_MCFG;
        end if;

        for K in 1 .. Allocation_Count loop
            Base := AML.Word (Allocations (K).Base) + AML.Word (Allocations (K).First_Bus) * Bus_Bytes;
            Span := AML.Word (Natural (Allocations (K).Last_Bus) - Natural (Allocations (K).First_Bus) + 1) * Bus_Bytes;

            if Address >= Base and then Address - Base <= Span - AML.Word (Size) then
                return True;
            end if;
        end loop;

        return False;
    end In_MCFG;

    --  A bus's mapped ECAM slice (0: no MCFG allocation for it, or no
    --  granted PCI_Config window covers it). Unpopulated buses (Virtual = 0)
    --  are not cached in Bus_Rows so probing many empty buses cannot evict
    --  or block populated buses.
    procedure Find_Bus_Window
        (Segment     : Segment_Number;
         Bus         : Bus_Number;
         Virtual     : out AML.Word;
         Unpopulated : out Boolean)
    is
        use type FM.Bus_Number;
        Physical : AML.Word := 0;
        Covered  : Boolean := False;
        Matched_Grant : Boolean := False;
    begin
        Virtual := 0;
        Unpopulated := False;

        for I in 1 .. Bus_Count loop
            if Bus_Rows (I).Segment = Segment and then Bus_Rows (I).Bus = Bus then
                Virtual := Bus_Rows (I).Virtual;
                return;
            end if;
        end loop;

        if not MCFG_Read then
            Read_MCFG;
        end if;

        for K in 1 .. Allocation_Count loop
            if Allocations (K).Segment = FM.Segment_Number (Segment)
              and then FM.Bus_Number (Bus) >= Allocations (K).First_Bus
              and then FM.Bus_Number (Bus) <= Allocations (K).Last_Bus
            then
                Physical := AML.Word (Allocations (K).Base) + AML.Word (Bus) * Bus_Bytes;
                Covered := True;
                exit;
            end if;
        end loop;

        if Covered then
            for I in 1 .. Grant.Memory_Used loop
                declare
                    Item  : W.Memory_Window renames Grant.Memory (I);
                    First : AML.Word;
                    Span  : AML.Word;
                begin
                    if Item.Kind = CuBit.ACPI_Memory_Classes.PCI_Config
                      and then Item.Pages > 0
                    then
                        First := Item.First_Page * Page_Bytes;
                        Span := Item.Pages * Page_Bytes;

                        if Physical >= First
                          and then Physical - First <= Span
                          and then Span - (Physical - First) >= Bus_Bytes
                        then
                            Matched_Grant := True;

                            if Bus_Count < Most_Buses
                              and then CuBit.Handles.Devices.Map_Device
                                           (Item.Memory, Physical, Next_Free, Pages_Per_Bus, Read_Only => True)
                            then
                                Virtual := Next_Free;
                                Next_Free := Next_Free + Bus_Bytes;
                                Bus_Count := Bus_Count + 1;
                                Bus_Rows (Bus_Count) := (Segment => Segment, Bus => Bus, Virtual => Virtual);
                            end if;

                            exit;
                        end if;
                    end if;
                end;
            end loop;

            if not Matched_Grant then
                Unpopulated := True;
                return;
            end if;
        end if;

        if Virtual = 0 then
            ACPI_Server_Log.Warning
                ("acpi: PCI configuration of segment" & Segment'Image & " bus" & Bus'Image
                 & " is not in the launch grant; its reads are refused");
        end if;
    end Find_Bus_Window;

    --  A function's configuration space: its bus's slice of the launch
    --  grant (Find_Bus_Window), 4 KiB a function (PCI Express ECAM).
    procedure Read_Config
        (Segment : Segment_Number;
         Bus     : Bus_Number;
         Device  : Device_Number;
         Func    : Function_Number;
         Offset  : Config_Offset;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Done    : out Boolean)
    is
        Function_Bytes : constant := 4_096;
        Functions      : constant := 8;
        Size           : constant Positive := Octets_Of (Width);
        Window         : AML.Word;
        Unpopulated    : Boolean;
    begin
        Datum := 0;
        Done := False;

        if Offset > Config_Bytes - Size then
            return;
        end if;

        Find_Bus_Window (Segment, Bus, Window, Unpopulated);

        if Window /= 0 then
            ACPI_Server_Memory.Read
                (Window + AML.Word ((Device * Functions + Func) * Function_Bytes + Offset), Size, Datum);
            Done := True;
        elsif Unpopulated then
            Datum := All_Ones (Size);
            Done := True;
        end if;
    end Read_Config;

    procedure Read_Lock_Word (Address : AML.Word; Item : out Interfaces.Unsigned_32; Done : out Boolean) is
        Datum : AML.Word;
    begin
        Read_Memory (Address, ACPI_FADT.Transactions.Dword_Access, Datum, Done);
        Item := Interfaces.Unsigned_32 (Datum mod 2 ** 32);
    end Read_Lock_Word;

    procedure Exchange_Lock_Word
        (Address     : AML.Word;
         Expected    : Interfaces.Unsigned_32;
         Replacement : Interfaces.Unsigned_32;
         Seen        : out Interfaces.Unsigned_32;
         Swapped     : out Boolean;
         Done        : out Boolean)
    is
        Lock_Bytes : constant := 4;
        Virtual    : constant AML.Word := Virtual_Of (Address, Lock_Bytes, Writing => True);
    begin
        Seen := 0;
        Swapped := False;
        Done := Virtual /= 0;

        if Done then
            ACPI_Server_Memory.Exchange_32 (Virtual, Expected, Replacement, Seen);
            Swapped := Seen = Expected;
        end if;
    end Exchange_Lock_Word;

    --  S5 only (the kernel's Enter_State returns from it only refused, so
    --  a return here is a failure); other states are not entered yet.
    procedure Enter_Sleep
        (Target  : Natural;
         Type_A  : AML.Word;
         Type_B  : AML.Word;
         Control : AML.Word;
         Done    : out Boolean)
    is
        pragma Unreferenced (Control);   --  the kernel writes the sleep registers
        package P renames CuBit.Handles.Power;
        Soft_Off     : constant := 5;
        Type_Range   : constant := 8;
        Reply        : P.Outcome;
    begin
        Done := False;

        if Target /= Soft_Off then
            return;
        end if;

        Reply := P.Enter_State
            (Startup.Power, P.ABI.S5, P.ABI.Sleep_Type (Type_A mod Type_Range),
             P.ABI.Sleep_Type (Type_B mod Type_Range));

        if Reply.Answered then
            ACPI_Server_Log.Warning ("acpi: the kernel refused S5: " & Reply.Why'Image);
        else
            ACPI_Server_Log.Warning ("acpi: S5 returned without the kernel's answer");
        end if;
    end Enter_Sleep;

    function CMOS_Granted return Boolean is (CMOS_Ports.Present);

    --  The kernel refusing a port access (the grant does not cover it) is
    --  a refusal: nothing reached the data port.
    procedure CMOS_Transfer
        (Pair     : ACPI_CMOS_Profiles.Port_Pair;
         Selector : Interfaces.Unsigned_8;
         Writing  : Boolean;
         Value    : Interfaces.Unsigned_8;
         Read     : out Interfaces.Unsigned_8;
         Outcome  : out ACPI_CMOS_Transactions.Completion)
    is
        use type ACPI_CMOS_Profiles.Port_Pair;
        Standard_Index : constant := 16#70#;
        Extended_Index : constant := 16#72#;
        Index : constant Interfaces.Unsigned_16 :=
            (if Pair = ACPI_CMOS_Profiles.Standard_Pair then Standard_Index else Extended_Index);
        Data  : constant Interfaces.Unsigned_16 := Index + 1;
        Got   : Interfaces.Unsigned_64;
    begin
        Read := 0;
        Outcome := ACPI_CMOS_Transactions.Refused;

        if not CMOS_Ports.Present or else not CuBit.Handles.Devices.Out_8 (CMOS_Ports.Value, Index, Selector) then
            return;
        end if;

        if Writing then
            if CuBit.Handles.Devices.Out_8 (CMOS_Ports.Value, Data, Value) then
                Outcome := ACPI_CMOS_Transactions.Completed;
            end if;
        else
            Got := CuBit.Handles.Devices.In_8 (CMOS_Ports.Value, Data);

            if Got /= Interfaces.Unsigned_64'Last then
                Read := Interfaces.Unsigned_8 (Got mod 2 ** 8);
                Outcome := ACPI_CMOS_Transactions.Completed;
            end if;
        end if;
    end CMOS_Transfer;

    procedure Log (Text : String) is
    begin
        ACPI_Server_Log.Info (Text);
    end Log;

end ACPI_Server_Platform.Devices;
