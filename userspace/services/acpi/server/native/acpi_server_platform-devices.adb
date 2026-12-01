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
with CuBit.Handles.IPC;
with CuBit.Handles.Platform_Pools;
with CuBit.Firmware_Data_Exchange;
with CuBit.Messages;
with CuBit.Platform_Pool_Exchange;
with Platform_Pool_ABI;
with ACPI_PCI_Window_Exchange;
with Capability_ABI;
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
    --  MMIO devmgr discovered (no BAR a bound driver holds), asked for once
    --  over the firmware-data endpoint (CuBit.Platform_Pool_Exchange) the
    --  first time AML names memory outside the grant's windows. A page of it
    --  is mapped when first touched; the kernel checks, at map time, that the
    --  page lies in a member. Pages it refused are remembered too.
    ---------------------------------------------------------------------------

    Pool       : CuBit.Handles.Device_Memory := CuBit.Handles.No_Device_Memory;
    Pool_Asked : Boolean := False;
    Pool_Held  : Boolean := False;

    Pool_Request_Id   : constant := 1;
    Pool_Deadline_Ms  : constant := 2_000;
    Most_Pool_Pages   : constant := 64;

    type Pool_Page is record
        Page    : AML.Word := 0;   --  physical page number
        Virtual : AML.Word := 0;   --  0: the kernel refused it
    end record;

    Pool_Pages : array (1 .. Most_Pool_Pages) of Pool_Page;
    Pool_Count : Natural := 0;

    procedure Ask_Pool is
        package IPC renames CuBit.Handles.IPC;
        package M renames CuBit.Messages;
        package X renames CuBit.Platform_Pool_Exchange;
        use type CuBit.Handles.ABI.Kind;
        use type CuBit.Handles.Rights;
        use type M.Call_Ending;
        Endpoint : constant CuBit.Handles.Startup.Optional_Endpoint := Startup.Hardware_Data;
        Msg      : M.Message := M.NULL_MESSAGE;
        Received : IPC.Carried;
    begin
        Pool_Asked := True;

        if not Endpoint.Present
          or else IPC.Describe (Endpoint.Value).Authority_Tag /= CuBit.Firmware_Data_Exchange.Authority_Tag
        then
            ACPI_Server_Log.Info ("acpi: no platform-register pool (no firmware-data endpoint)");
            return;
        end if;

        Msg.tag.label := X.Pool_Request;
        Msg.tag.length := X.Request_Words;
        Msg.words (X.Request_Word) := Pool_Request_Id;
        Msg.tag := IPC.Call_Accepting
            (Endpoint.Value, Msg, CuBit.Monotonic.Milliseconds + Pool_Deadline_Ms, Received);

        if M.Ending_Of (Msg.tag) = M.Call_Answered and then Msg.tag.label = X.Pool_Request
          and then Natural (Msg.tag.length) = X.Reply_Words
          and then Msg.words (X.Reply_Request_Word) = Pool_Request_Id
          and then Msg.words (X.Disposition_Word) = X.Disposition'Enum_Rep (X.Granted)
        then
            declare
                Taken : constant IPC.Accepted_Device_Memory := IPC.Accept_Device_Memory (Received);
            begin
                if Taken.OK then
                    declare
                        D : constant IPC.Description := IPC.Describe (Taken.Value);
                    begin
                        if D.Current and then D.Kind = CuBit.Handles.ABI.Device_Memory
                          and then D.Authority_Tag = Platform_Pool_ABI.Platform_Pool_Tag
                          and then D.Held = CuBit.Handles.Read_Write
                        then
                            Pool := Taken.Value;
                            Pool_Held := True;
                            ACPI_Server_Log.Info ("acpi: platform-register pool held, members="
                                                  & Msg.words (X.Members_Word)'Image);
                            return;
                        end if;
                    end;
                end if;
            end;
        end if;

        declare
            Closed : constant IPC.Close_Result := IPC.Close (Received);
            pragma Unreferenced (Closed);
        begin
            ACPI_Server_Log.Warning ("acpi: platform-register pool not granted (disposition"
                                     & Msg.words (X.Disposition_Word)'Image & ")");
        end;
    end Ask_Pool;

    --  The virtual address of Size bytes at Address in the pool (0: not in
    --  it, or not mappable); an access does not cross a page.
    function Pool_Virtual (Address : AML.Word; Size : Positive) return AML.Word is
        Page : constant AML.Word := Address / Page_Bytes;
        Why  : Platform_Pool_ABI.Refusal_Record;
    begin
        if not Pool_Asked then
            Ask_Pool;
        end if;

        if not Pool_Held or else (Address mod Page_Bytes) + AML.Word (Size) > Page_Bytes then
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

        if CuBit.Handles.Platform_Pools.Map (Pool, Page * Page_Bytes, Next_Free, 1, Read_Only => False, Why => Why) = 0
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

    ---------------------------------------------------------------------------
    --  PCI configuration beyond the grant's ECAM slice: devmgr's PCI-window
    --  broker (acpi-pci-windows, ACPI_PCI_Window_Exchange) gives a bus's
    --  ECAM window, read only, as a capability; asked for once a bus, the
    --  window checked (its tag, rights, base and size) and mapped whole.
    ---------------------------------------------------------------------------

    package PW renames ACPI_PCI_Window_Exchange;

    Most_Buses       : constant := 16;
    Broker_Deadline  : constant := 1_000;
    Pages_Per_Bus    : constant := PW.Bus_Bytes / PW.Page_Bytes;

    type Bus_Row is record
        Segment : Segment_Number := 0;
        Bus     : Bus_Number := 0;
        Virtual : AML.Word := 0;   --  0: refused
    end record;

    Bus_Rows   : array (1 .. Most_Buses) of Bus_Row;
    Bus_Count  : Natural := 0;
    Next_Asked : PW.Request_ID := 1;

    --  A bus's mapped window (0: none, or refused).
    function Bus_Window (Segment : Segment_Number; Bus : Bus_Number) return AML.Word is
        package IPC renames CuBit.Handles.IPC;
        package M renames CuBit.Messages;
        use type PW.Request_ID;
        use type PW.Disposition;
        use type CuBit.Handles.ABI.Kind;
        use type IPC.Carried_Kind;
        Endpoint : constant CuBit.Handles.Startup.Optional_Endpoint := Startup.Pci_Windows;
        Asked    : PW.Request;
        Packet   : PW.Packet;
        Msg      : M.Message := M.NULL_MESSAGE;
        Received : IPC.Carried;
        Virtual  : AML.Word := 0;
        Answered : Boolean := False;   --  the broker decided: its answer is kept
    begin
        for I in 1 .. Bus_Count loop
            if Bus_Rows (I).Segment = Segment and then Bus_Rows (I).Bus = Bus then
                return Bus_Rows (I).Virtual;
            end if;
        end loop;

        if Bus_Count = Most_Buses or else not Endpoint.Present
          or else IPC.Describe (Endpoint.Value).Authority_Tag /= PW.Backend_Tag
        then
            return 0;
        end if;

        Asked := (ID => Next_Asked, Key => (PW.Segment_Number (Segment), PW.Bus_Number (Bus)),
                  Mode => PW.Read_Only);
        Next_Asked := Next_Asked + 1;
        Packet := PW.Encode (Asked);
        Msg.tag := (label => Packet.Label, length => Packet.Length, protocol => 0, ipc => <>, reserved => 0);
        Msg.words := M.MessageWords (Packet.Words);
        Msg.tag := IPC.Call_Accepting (Endpoint.Value, Msg, CuBit.Monotonic.Milliseconds + Broker_Deadline, Received);

        declare
            Decoded : constant PW.Decoded_Reply := PW.Decode
                ((Label    => Msg.tag.label,
                  Length   => Msg.tag.length,
                  Flags    => PW.Word (Capability_ABI.Flag_Byte (0, Capability_ABI.IPC_Flags (Msg.tag.ipc))),
                  Protocol => PW.Word (Msg.tag.protocol),
                  Reserved => PW.Word (Msg.tag.reserved),
                  Words    => PW.Word_Array (Msg.words)),
                 Asked.ID, Has_Capability => Received.Kind = IPC.Present);
        begin
            Answered := Decoded.Valid;

            if Decoded.Valid and then Decoded.Item.Status = PW.Granted then
                declare
                    Taken : constant IPC.Accepted_Device_Memory := IPC.Accept_Device_Memory (Received);
                begin
                    if Taken.OK then
                        declare
                            D : constant IPC.Description := IPC.Describe (Taken.Value);
                        begin
                            if D.Current and then D.Kind = CuBit.Handles.ABI.Device_Memory
                              and then D.Authority_Tag = Capability_ABI.Firmware_PCI_Config_Tag
                              and then D.Held.Read and then not D.Held.Write
                              and then D.Object = Decoded.Item.First and then D.Parameter = PW.Bus_Bytes
                              and then CuBit.Handles.Devices.Map_Device
                                           (Taken.Value, Decoded.Item.First, Next_Free, Pages_Per_Bus,
                                            Read_Only => True)
                            then
                                Virtual := Next_Free;
                                Next_Free := Next_Free + PW.Bus_Bytes;
                            end if;
                        end;
                    end if;
                end;
            else
                declare
                    Closed : constant IPC.Close_Result := IPC.Close (Received);
                    pragma Unreferenced (Closed);
                begin
                    ACPI_Server_Log.Warning
                        ("acpi: PCI window for bus" & Bus'Image & " not granted"
                         & (if Decoded.Valid then ": " & Decoded.Item.Status'Image else ""));
                end;
            end if;
        end;

        --  A call the broker did not answer (it timed out, as when devmgr is
        --  itself calling acpi.svc) is not a refusal: asked again next access.
        if Answered or else Virtual /= 0 then
            Bus_Count := Bus_Count + 1;
            Bus_Rows (Bus_Count) := (Segment => Segment, Bus => Bus, Virtual => Virtual);
        end if;

        return Virtual;
    end Bus_Window;

    --  Segment 0, bus 0: the grant's PCI configuration window, its first
    --  page bus 0 device 0 function 0 (PCI Express ECAM, 4 KiB a function);
    --  other buses, or no such window: the broker's (Bus_Window).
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

        if Segment = 0 and then Bus = 0 then
            for I in 1 .. Grant.Memory_Used loop
                if Grant.Memory (I).Kind = CuBit.ACPI_Memory_Classes.PCI_Config then
                    Read_Memory
                        (Grant.Memory (I).First_Page * Page_Bytes
                         + AML.Word ((Device * Functions + Func) * Function_Bytes + Offset),
                         Width, Datum, Done);
                    return;
                end if;
            end loop;
        end if;

        declare
            Window : constant AML.Word := Bus_Window (Segment, Bus);
        begin
            if Window /= 0 then
                ACPI_Server_Memory.Read
                    (Window + AML.Word ((Device * Functions + Func) * Function_Bytes + Offset), Octets_Of (Width),
                     Datum);
                Done := True;
            end if;
        end;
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
