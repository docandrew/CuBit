-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The hosted devices under acpi.svc's platform, for its tests: memory,
-- ports and configuration space as sparse bytes (as acpiexec simulates
-- regions), an Embedded Controller behind ports 16#62#/16#66# answering
-- read and write commands over 256 cells, a FACS lock word firmware can be
-- made to hold, the kernel's sleep entry, and the log printed.
--
-- @description
-- Hosted test scaffolding, not part of the service (the native body is
-- SPARK). The tests reach the simulated state through Simulated_Hardware.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Ada.Containers.Hashed_Maps;
with Ada.Real_Time;
with Ada.Text_IO;
with Simulated_Hardware;

package body ACPI_Server_Platform.Devices with SPARK_Mode => Off is

    use type AML.Word;
    use type AML.Byte;
    use type ACPI_FADT.Transactions.Access_Width;
    use type Ada.Real_Time.Time;
    use type Interfaces.Unsigned_32;

    Started : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;

    function Is_Event_Port (Port : Port_Number) return Boolean is
        (Natural (Port) in Simulated_Hardware.Event_Base
                           .. Simulated_Hardware.Event_Base + Simulated_Hardware.Event_Size - 1);

    --  The PM1 event block (its status and enable registers) decodes only
    --  16-bit accesses, as QEMU's (hw/acpi/core.c, impl.min_access_size 2):
    --  a byte access there reads 0 and writes nothing.
    PM1_Event_Bytes : constant := 4;

    function Is_PM1_Byte (Port : Port_Number; Width : ACPI_FADT.Transactions.Access_Width) return Boolean is
        (Width = ACPI_FADT.Transactions.Byte_Access
         and then Natural (Port)
                  in Simulated_Hardware.Event_Base .. Simulated_Hardware.Event_Base + PM1_Event_Bytes - 1);

    Ticks_Per_Second : constant := 10_000_000;

    type Place is (Memory_Bytes, Port_Bytes);

    type Cell is record
        Where   : Place;
        Address : AML.Word;
    end record;

    function Hash (Item : Cell) return Ada.Containers.Hash_Type is
        (Ada.Containers.Hash_Type'Mod (Item.Address * 16#9E37_79B9# + AML.Word (Place'Pos (Item.Where))));

    package Byte_Maps is new Ada.Containers.Hashed_Maps
        (Key_Type => Cell, Element_Type => AML.Byte, Hash => Hash, Equivalent_Keys => "=");

    Bytes : Byte_Maps.Map;

    function Get (Where : Place; Address : AML.Word; Width : ACPI_FADT.Transactions.Access_Width) return AML.Word is
        Datum : AML.Word := 0;
        Found : Byte_Maps.Cursor;
    begin
        for I in reverse 0 .. ACPI_FADT.Transactions.Octets (Width) - 1 loop
            Found := Bytes.Find ((Where, Address + AML.Word (I)));
            Datum := Datum * 256 + (if Byte_Maps.Has_Element (Found) then AML.Word (Byte_Maps.Element (Found)) else 0);
        end loop;

        return Datum;
    end Get;

    procedure Put (Where : Place; Address : AML.Word; Width : ACPI_FADT.Transactions.Access_Width; Datum : AML.Word) is
        Rest : AML.Word := Datum;
    begin
        for I in 0 .. ACPI_FADT.Transactions.Octets (Width) - 1 loop
            Bytes.Include ((Where, Address + AML.Word (I)), AML.Byte (Rest mod 256));
            Rest := Rest / 256;
        end loop;
    end Put;

    ---------------------------------------------------------------------------
    --  The simulated EC (ACPI 6.5, 12.2/12.3): status OBF (bit 0), IBF
    --  (bit 1: set for EC_Slowness status reads after each byte written);
    --  RD_EC 16#80#, WR_EC 16#81#.
    ---------------------------------------------------------------------------

    EC_Data_Port    : constant Port_Number := 16#62#;
    EC_Command_Port : constant Port_Number := 16#66#;
    Output_Full     : constant := 1;
    Input_Full      : constant := 2;
    Event_Pending   : constant := 16#20#;   --  SCI_EVT
    Query_Command   : constant := 16#84#;
    Read_Command    : constant := 16#80#;
    Write_Command   : constant := 16#81#;

    type EC_Phase is (Idle, Read_Address, Write_Address, Write_Value);

    EC_Cells renames Simulated_Hardware.EC_Cells;
    EC_Now    : EC_Phase := Idle;
    EC_Busy   : Natural := 0;   --  status reads still to report IBF
    EC_Target : AML.Byte := 0;
    EC_Out    : AML.Byte := 0;
    EC_Full   : Boolean := False;

    Lock_Word renames Simulated_Hardware.Lock_Word;

    function Clock return AML.Word is
        (AML.Word (Long_Long_Integer (Ada.Real_Time.To_Duration (Ada.Real_Time.Clock - Started) * Ticks_Per_Second)));

    procedure Read_Port
        (Port  : Port_Number;
         Width : ACPI_FADT.Transactions.Access_Width;
         Datum : out AML.Word;
         Done  : out Boolean)
    is
    begin
        Done := True;

        if Is_PM1_Byte (Port, Width) then
            Datum := 0;
        elsif Is_Event_Port (Port) then
            Datum := 0;

            for I in reverse 0 .. ACPI_FADT.Transactions.Octets (Width) - 1 loop
                Datum := Datum * 256
                    + AML.Word (Simulated_Hardware.Event_Ports (Natural (Port) - Simulated_Hardware.Event_Base + I));
            end loop;
        elsif Port = EC_Command_Port then
            Datum := (if EC_Full then Output_Full else 0) + (if EC_Busy > 0 then Input_Full else 0)
                     + (if Simulated_Hardware.EC_Query_Count > 0 then Event_Pending else 0);

            if EC_Busy > 0 then
                EC_Busy := EC_Busy - 1;
            end if;
        elsif Port = EC_Data_Port then
            Datum := AML.Word (EC_Out);
            EC_Full := False;
        else
            Datum := Get (Port_Bytes, AML.Word (Port), Width);
        end if;
    end Read_Port;

    procedure Write_Port
        (Port  : Port_Number;
         Width : ACPI_FADT.Transactions.Access_Width;
         Datum : AML.Word;
         Done  : out Boolean)
    is
        Value : constant AML.Byte := AML.Byte (Datum mod 256);
    begin
        Done := True;

        if Port in EC_Command_Port | EC_Data_Port then
            EC_Busy := Simulated_Hardware.EC_Slowness;
        end if;

        if Is_PM1_Byte (Port, Width) then
            return;
        elsif Is_Event_Port (Port) then
            if Width /= ACPI_FADT.Transactions.Byte_Access
              and then Simulated_Hardware.Word_Count < Simulated_Hardware.Max_Word_Writes
            then
                Simulated_Hardware.Word_Count := Simulated_Hardware.Word_Count + 1;
                Simulated_Hardware.Word_Writes (Simulated_Hardware.Word_Count) := (Natural (Port), Datum);
            end if;

            for I in 0 .. ACPI_FADT.Transactions.Octets (Width) - 1 loop
                declare
                    At_Byte : constant Simulated_Hardware.Event_Offset :=
                        Natural (Port) - Simulated_Hardware.Event_Base + I;
                    Part    : constant AML.Byte := AML.Byte (Datum / 256 ** I mod 256);
                begin
                    Simulated_Hardware.Event_Ports (At_Byte) :=
                        (if Simulated_Hardware.Status_Byte (At_Byte)
                         then Simulated_Hardware.Event_Ports (At_Byte) and not Part
                         else Part);
                end;
            end loop;

            return;
        end if;

        if Port = EC_Command_Port then
            EC_Now := (case Value is
                           when Read_Command  => Read_Address,
                           when Write_Command => Write_Address,
                           when others        => Idle);

            if Value = Query_Command then
                --  The next event, or 0 for none.
                if Simulated_Hardware.EC_Query_Count > 0 then
                    EC_Out := Simulated_Hardware.EC_Queries (1);
                    Simulated_Hardware.EC_Queries (1 .. Simulated_Hardware.Max_EC_Queries - 1) :=
                        Simulated_Hardware.EC_Queries (2 .. Simulated_Hardware.Max_EC_Queries);
                    Simulated_Hardware.EC_Query_Count := Simulated_Hardware.EC_Query_Count - 1;
                else
                    EC_Out := 0;
                end if;

                EC_Full := True;
            end if;
        elsif Port = EC_Data_Port then
            case EC_Now is
                when Read_Address =>
                    EC_Out := EC_Cells (Value);
                    EC_Full := True;
                    EC_Now := Idle;
                when Write_Address =>
                    EC_Target := Value;
                    EC_Now := Write_Value;
                when Write_Value =>
                    EC_Cells (EC_Target) := Value;
                    Simulated_Hardware.EC_Writes := Simulated_Hardware.EC_Writes + 1;
                    EC_Now := Idle;
                when Idle =>
                    null;
            end case;
        else
            Put (Port_Bytes, AML.Word (Port), Width, Datum);
        end if;
    end Write_Port;

    procedure Read_Memory
        (Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Done    : out Boolean)
    is
    begin
        Datum := Get (Memory_Bytes, Address, Width);
        Done := True;
    end Read_Memory;

    procedure Write_Memory
        (Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : AML.Word;
         Done    : out Boolean)
    is
    begin
        Put (Memory_Bytes, Address, Width, Datum);
        Done := True;
    end Write_Memory;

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
        pragma Unreferenced (Segment);
    begin
        Datum := 0;

        for I in reverse 0 .. ACPI_FADT.Transactions.Octets (Width) - 1 loop
            Datum := Datum * 256 + AML.Word (Simulated_Hardware.Config_Byte (Bus, Device, Func, Offset + I));
        end loop;

        Done := True;
    end Read_Config;

    procedure Read_Lock_Word (Address : AML.Word; Item : out Interfaces.Unsigned_32; Done : out Boolean) is
        pragma Unreferenced (Address);   --  one simulated FACS
    begin
        Item := Lock_Word;
        Done := True;
    end Read_Lock_Word;

    procedure Exchange_Lock_Word
        (Address     : AML.Word;
         Expected    : Interfaces.Unsigned_32;
         Replacement : Interfaces.Unsigned_32;
         Seen        : out Interfaces.Unsigned_32;
         Swapped     : out Boolean;
         Done        : out Boolean)
    is
        pragma Unreferenced (Address);
    begin
        Seen := Lock_Word;
        Swapped := Lock_Word = Expected;

        if Swapped then
            Lock_Word := Replacement;
        end if;

        Done := True;
    end Exchange_Lock_Word;

    --  As the kernel does natively (CuBit.Handles.Power.Enter_State): PM1a
    --  control written with SLP_TYP, then with SLP_TYP and SLP_EN, the
    --  register's other bits kept (ACPI 6.5, 4.8.3.2.1).
    procedure Enter_Sleep
        (Target  : Natural;
         Type_A  : AML.Word;
         Type_B  : AML.Word;
         Control : AML.Word;
         Done    : out Boolean)
    is
        pragma Unreferenced (Target, Type_B);   --  one PM1 control block simulated
        Type_Shift : constant := 2 ** 10;
        Type_Mask  : constant AML.Word := 16#1C00#;
        Enable_Bit : constant AML.Word := 16#2000#;
        Word       : AML.Word;
    begin
        Done := Control /= 0;

        if not Done then
            return;
        end if;

        Read_Port (Port_Number (Control), ACPI_FADT.Transactions.Word_Access, Word, Done);
        Word := (Word and not (Type_Mask or Enable_Bit)) or Type_A * Type_Shift;
        Write_Port (Port_Number (Control), ACPI_FADT.Transactions.Word_Access, Word, Done);

        if Done then
            Write_Port (Port_Number (Control), ACPI_FADT.Transactions.Word_Access, Word or Enable_Bit, Done);
        end if;
    end Enter_Sleep;

    function CMOS_Granted return Boolean is (True);

    procedure CMOS_Transfer
        (Pair     : ACPI_CMOS_Profiles.Port_Pair;
         Selector : Interfaces.Unsigned_8;
         Writing  : Boolean;
         Value    : Interfaces.Unsigned_8;
         Read     : out Interfaces.Unsigned_8;
         Outcome  : out ACPI_CMOS_Transactions.Completion)
    is
        use type ACPI_CMOS_Profiles.Port_Pair;
        Extended : constant Boolean := Pair = ACPI_CMOS_Profiles.Extended_Pair;
        Bank     : constant := 128;
        Index    : constant AML.Byte := AML.Byte (Selector mod Bank);
        Cell     : constant AML.Byte := (if Extended then Index + Bank else Index);
    begin
        Simulated_Hardware.CMOS_Index (Extended) := AML.Byte (Selector);

        if Writing then
            Simulated_Hardware.CMOS_Cells (Cell) := AML.Byte (Value);

            if Simulated_Hardware.CMOS_Write_Count < Simulated_Hardware.Max_CMOS_Writes then
                Simulated_Hardware.CMOS_Write_Count := Simulated_Hardware.CMOS_Write_Count + 1;
                Simulated_Hardware.CMOS_Writes (Simulated_Hardware.CMOS_Write_Count) := (Cell, AML.Byte (Value));
            end if;

            Read := 0;
        else
            Read := Interfaces.Unsigned_8 (Simulated_Hardware.CMOS_Cells (Cell));
        end if;

        Outcome := ACPI_CMOS_Transactions.Completed;
    end CMOS_Transfer;

    procedure Log (Text : String) is
    begin
        Ada.Text_IO.Put_Line (Text);
    end Log;

end ACPI_Server_Platform.Devices;
