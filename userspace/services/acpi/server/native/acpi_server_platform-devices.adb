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
        if Window = 0 or else Size not in 1 | 2 | 4 | 8
          or else (Writing and then not CuBit.ACPI_Memory_Classes.Writable_Of (Grant.Memory (Window).Kind))
          or else not Mapped (Window)
        then
            return 0;
        end if;

        return Mappings (Window).Virtual + (Address - Grant.Memory (Window).First_Page * Page_Bytes);
    end Virtual_Of;

    procedure Read_Memory
        (Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Done    : out Boolean)
    is
        Virtual : constant AML.Word := Virtual_Of (Address, Octets_Of (Width), Writing => False);
    begin
        Datum := 0;
        Done := Virtual /= 0;

        if not Done then
            Note_Refusal ("memory", Address, Octets_Of (Width));
        end if;

        if Done then
            ACPI_Server_Memory.Read (Virtual, Octets_Of (Width), Datum);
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

    --  Segment 0, bus 0: the grant's PCI configuration window, its first
    --  page bus 0 device 0 function 0 (PCI Express ECAM, 4 KiB a function).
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
    begin
        Datum := 0;
        Done := False;

        if Segment /= 0 or else Bus /= 0 then
            return;   --  the grant holds segment 0 bus 0 only
        end if;

        for I in 1 .. Grant.Memory_Used loop
            if Grant.Memory (I).Kind = CuBit.ACPI_Memory_Classes.PCI_Config then
                Read_Memory
                    (Grant.Memory (I).First_Page * Page_Bytes
                     + AML.Word ((Device * Functions + Func) * Function_Bytes + Offset),
                     Width, Datum, Done);
                return;
            end if;
        end loop;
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
        use type Interfaces.Unsigned_64;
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
