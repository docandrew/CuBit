-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Smoke test of acpi.svc's service core, hosted: loads a DSDT through the
-- executions (Add_Table, then a Load_Code request run by Step), then
-- evaluates a few objects by path, each a Client_Work request, and prints
-- what came back. Usage: server_smoke [--ec] [--slow N] DSDT.aml PATH...
-- --ec: the EC is at ports 16#62#/16#66# (the simulated one); --slow N: it
-- reports busy for N status reads after each byte; --firmware-lock N:
-- firmware holds the FACS lock for N idle turns, then lets it go (GBL_STS
-- when it was wanted); PCI routes are found as the service finds them
-- (ACPI_Server.Routes, over a simulated configuration space with a bridge);
-- --together: every path is submitted first, then all run interleaved (as
-- the service runs its executions), results in submission order;
-- --startup: the table is loaded and the namespace initialized by the
-- startup walk (ACPI_Server.Startup) instead of a plain load; --devices:
-- then the device table is built and printed; --events: then the event
-- hardware (PM1a at 16#400#, GPE0 at 16#420#, 32 GPEs) is armed, GPEs 3, 5
-- and 7 and the power button fire, and what came of it is printed;
-- --ec-events: with --events, the EC holds events 16#20# and 16#31# and
-- its GPE (16#16#) fires too; --sleep N: with --events, sleep state N is
-- prepared and entered (PM1a control at 16#404#), and the PM1 control
-- writes and the GPE enables after are printed; --request ROLE: each path
-- is evaluated through ACPI_Server.Requests with that role (Devices,
-- Power, Inspect, Platform) and its encoded result printed in hex; and
-- once more with a stale generation.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Ada.Command_Line;
with Ada.Streams.Stream_IO;
with Ada.Strings.Unbounded;
with Ada.Text_IO;
with Interfaces;
with AML;
with AML.Exceptions;
with ACPI_Server;
with ACPI_Server.Executions;
with ACPI_Server.Devices;
with ACPI_Server.Events;
with ACPI_Server.Encoding;
with ACPI_Server.Requests;
with ACPI_Server.Routes;
with ACPI_Server.Interrupt_Routes;
with ACPI_Server.Power_Sources;
with ACPI_Server.Host_Bridges;
with ACPI_Server.GPIO_Admission;
with ACPI_Server.HID_Offers;
with HID_Offer_Payload;
with GPIO_Bootstrap_Payload;
with ACPI_Host_Bridge_Wire;
with ACPI_Cached_Battery_Values;
with ACPI_Cached_Power_Values;
with ACPI_Source_Paths;
with ACPI_Server.Sleep;
with ACPI_Server.Startup;
with ACPI_Server_Platform;
with ACPI_CMOS_Profiles;
with Simulated_Hardware;

procedure Server_Smoke is

    package Streams renames Ada.Streams.Stream_IO;
    package X renames ACPI_Server.Executions;
    package Core renames ACPI_Server.Core;
    package Machine renames ACPI_Server.Machine;

    use type AML.Exceptions.Exception_Kind;
    use type AML.Execution_Index;
    use type AML.Name_Segment;

    Fuel : constant := 100_000;

    --  Turns with nothing able to run, each a Poll (the EC moving on).
    Polls : Natural := 0;

    Firmware_Releases : Natural := 0;

    function Hex (Item : AML.Word) return String is
        Digits_Of : constant String := "0123456789ABCDEF";
        Text      : String (1 .. 16);
        Rest      : AML.Word := Item;
    begin
        for I in reverse Text'Range loop
            Text (I) := Digits_Of (Natural (Rest mod 16) + 1);
            Rest := Rest / 16;
        end loop;

        return " 0x" & Text;
    end Hex;

    Byte_Range : constant := 256;   --  one name character's worth of a segment

    --  GBL_RLS writes (PM1 control bit 2) the platform made.
    --  The PM1 control register the harness gives (only --sleep sets it).
    Control_Port : constant := 16#404#;

    --  GBL_RLS written to PM1 control (status and enable words are not it).
    function Release_Signals return Natural is
        GBL_RLS : constant := 4;
        Count   : Natural := 0;
    begin
        for I in 1 .. Simulated_Hardware.Word_Count loop
            if Simulated_Hardware.Word_Writes (I).Port = Control_Port
              and then Simulated_Hardware.Word_Writes (I).Datum / GBL_RLS mod 2 = 1
            then
                Count := Count + 1;
            end if;
        end loop;

        return Count;
    end Release_Signals;

    --  Firmware's side of the FACS lock (ACPI 6.5, 5.2.10.1): it holds it
    --  for a while, then releases it, and signals GBL_STS if it was wanted.
    procedure Firmware_Turn is
        Owned_Bit   : constant := 2;
        Pending_Bit : constant := 1;
        use type Interfaces.Unsigned_32;
    begin
        if Simulated_Hardware.Firmware_Lock_Turns = 0 then
            return;
        end if;

        Simulated_Hardware.Firmware_Lock_Turns := Simulated_Hardware.Firmware_Lock_Turns - 1;

        if Simulated_Hardware.Firmware_Lock_Turns = 0 then
            declare
                Wanted : constant Boolean := (Simulated_Hardware.Lock_Word and Pending_Bit) /= 0;
            begin
                Simulated_Hardware.Lock_Word := Simulated_Hardware.Lock_Word and not (Owned_Bit + Pending_Bit);
                Firmware_Releases := Firmware_Releases + 1;

                if Wanted then
                    Ada.Text_IO.Put_Line ("firmware: lets the lock go to its waiter");
                    ACPI_Server_Platform.Firmware_Released;
                end if;
            end;
        end if;
    end Firmware_Turn;

    --  Runs Item to its end and gives its result.
    procedure Run (Item : X.Request; Result : out Core.Value; Outcome : out X.Status) is
        Taken : X.Slot_Index;
        Ran   : Boolean;
    begin
        Result := Core.Uninitialized_Value;
        X.Submit (Item, Taken);

        if Taken = X.No_Slot then
            Outcome := AML.Exceptions.No_Memory;
            return;
        end if;

        while not X.Ended (X.Slot (Taken)) loop
            X.Step (Fuel, Ran);

            if not Ran then
                ACPI_Server_Platform.Poll;
                Polls := Polls + 1;
                Firmware_Turn;
                ACPI_Server.Routes.Advance;
            end if;
        end loop;

        X.Take (X.Slot (Taken), Result, Outcome);
    end Run;

    function Segment_Text (Name : AML.Name_Segment) return String is
        (Character'Val (Natural (Name mod Byte_Range)) & Character'Val (Natural (Name / Byte_Range mod Byte_Range))
         & Character'Val (Natural (Name / Byte_Range ** 2 mod Byte_Range))
         & Character'Val (Natural (Name / Byte_Range ** 3 mod Byte_Range)));

    --  A path such as \_SB.PCI0._HID as name segments.
    function Segments (Path : String) return Machine.Segment_List is
        Count : constant Natural := (Path'Length - 1 + 1) / 5;
        List  : Machine.Segment_List (1 .. Count);
        At_Char : Positive := Path'First + 1;
    begin
        for I in List'Range loop
            List (I) := 0;

            for J in reverse 0 .. 3 loop
                List (I) := List (I) * Byte_Range + AML.Name_Segment (Character'Pos (Path (At_Char + J)));
            end loop;

            At_Char := At_Char + 5;
        end loop;

        return List;
    end Segments;

    File   : Streams.File_Type;
    Status : X.Status;
    Handle : Core.Object_Index;
    Result : Core.Value;
    First  : Positive := 1;   --  the first argument after the options

    Together : Boolean := False;
    Startup  : Boolean := False;

    Show_Devices : Boolean := False;
    Show_Routes  : Boolean := False;
    Show_Power   : Boolean := False;
    Show_Bridges : Boolean := False;
    Show_GPIO    : Boolean := False;
    Show_HID     : Boolean := False;
    Show_Events  : Boolean := False;
    EC_Events    : Boolean := False;
    Sleep_State  : Integer := -1;   --  none
    Use_Requests : Boolean := False;
    Request_Role : ACPI_Server.Requests.Role := ACPI_Server.Requests.Devices_Role;

    --  Runs executions until none can go on for a while (Quiet_Turns idle
    --  turns in a row), moving events on each turn.
    procedure Settle_All is
        Quiet_Turns : constant := 50;
        Idle        : Natural := 0;
        Ran         : Boolean;
    begin
        --  Firmware runs alongside: until it lets the FACS lock go, the
        --  service may be waiting for it, so no turn counts as quiet.
        while Idle < Quiet_Turns loop
            Firmware_Turn;
            ACPI_Server.Events.Advance;
            X.Step (Fuel, Ran);

            if not Ran then
                ACPI_Server_Platform.Poll;
                ACPI_Server.Routes.Advance;
            end if;

            Idle := (if Ran or else Simulated_Hardware.Firmware_Lock_Turns > 0 then 0 else Idle + 1);
        end loop;
    end Settle_All;

    --  A turn's length when running together: short, so turns interleave.
    Small_Fuel : constant := 50;

    EC_Data_Port    : constant := 16#62#;
    EC_Command_Port : constant := 16#66#;
    Simulated_FACS : constant := 16#1000#;   --  any address: one simulated FACS
begin
    ACPI_Server_Platform.Set_FACS (Simulated_FACS);

    while Ada.Command_Line.Argument (First) (1) = '-' loop
        if Ada.Command_Line.Argument (First) = "--ec" then
            ACPI_Server_Platform.Set_EC (EC_Data_Port, EC_Command_Port);
            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--cmos" then
            --  An Intel-compatible CMOS, one bank, the century at 0x32,
            --  NMI's mask known and clear; RTC seconds reading 0x37, NVRAM
            --  at 0x40 holding 0x11.
            declare
                Century  : constant := 16#32#;
                Accepted : Boolean;
            begin
                Simulated_Hardware.CMOS_Cells (0) := 16#37#;
                Simulated_Hardware.CMOS_Cells (16#40#) := 16#11#;
                ACPI_Server_Platform.Set_CMOS
                    ((ACPI_CMOS_Profiles.Intel_Compatible, Extended_Enabled => False), Century,
                     Known => True, NMI_Disabled => False, Accepted => Accepted);
                Ada.Text_IO.Put_Line ("cmos: " & (if Accepted then "served" else "refused"));
            end;

            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--firmware-lock" then
            Simulated_Hardware.Firmware_Lock_Turns := Natural'Value (Ada.Command_Line.Argument (First + 1));
            Simulated_Hardware.Lock_Word := 2;   --  owned by firmware
            First := First + 2;
        elsif Ada.Command_Line.Argument (First) = "--startup" then
            Startup := True;
            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--devices" then
            Show_Devices := True;
            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--gpio" then
            --  The GPIO controller observed before any _INI; its request
            --  printed when ready, then released (as devmgr's answer would).
            Show_GPIO := True;
            Startup := True;
            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--hid" then
            --  Startup (with GPIO admission), the device table, the host
            --  bridges, then the HID-over-I2C offers.
            Show_GPIO := True;
            Startup := True;
            Show_Devices := True;
            Show_Bridges := True;
            Show_HID := True;
            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--bridges" then
            --  The device table, then the host bridges' windows.
            Show_Devices := True;
            Show_Bridges := True;
            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--power" then
            --  The device table, then one power-source pass.
            Show_Devices := True;
            Show_Power := True;
            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--routes" then
            --  The device table, then the PCI interrupt routes.
            Show_Devices := True;
            Show_Routes := True;
            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--events" then
            Show_Events := True;
            Show_Devices := True;
            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--sleep" then
            Sleep_State := Natural'Value (Ada.Command_Line.Argument (First + 1));
            First := First + 2;
        elsif Ada.Command_Line.Argument (First) = "--request" then
            Request_Role := ACPI_Server.Requests.Role'Value (Ada.Command_Line.Argument (First + 1) & "_Role");
            Use_Requests := True;
            First := First + 2;
        elsif Ada.Command_Line.Argument (First) = "--ec-events" then
            EC_Events := True;
            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--together" then
            Together := True;
            First := First + 1;
        elsif Ada.Command_Line.Argument (First) = "--slow" then
            Simulated_Hardware.EC_Slowness := Natural'Value (Ada.Command_Line.Argument (First + 1));
            First := First + 2;
        else
            raise Program_Error with "unknown option " & Ada.Command_Line.Argument (First);
        end if;
    end loop;

    Streams.Open (File, Streams.In_File, Ada.Command_Line.Argument (First));

    declare
        Length : constant Natural := Natural (Streams.Size (File));
        Raw    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Length));
        Table  : Machine.Text.Byte_String (1 .. Length);
        Last   : Ada.Streams.Stream_Element_Offset;
    begin
        Streams.Read (File, Raw, Last);
        Streams.Close (File);

        for I in Table'Range loop
            Table (I) := AML.Byte (Raw (Ada.Streams.Stream_Element_Offset (I)));
        end loop;

        X.Initialize (Status);
        X.Add_Table (Table, Handle, Status);
        Ada.Text_IO.Put_Line ("installed: " & AML.Exceptions.Name (Status));
    end;

    if Startup then
        declare
            Accepted : Boolean;
            Finished : Boolean := False;
            Ran      : Boolean;
        begin
            ACPI_Server.Startup.Add_Table (Handle, Accepted);

            if Show_GPIO then
                ACPI_Server.GPIO_Admission.Start (Epoch => 1);
            end if;

            while not Finished loop
                ACPI_Server.Startup.Advance (Finished);
                X.Step (Fuel, Ran);

                if ACPI_Server.GPIO_Admission.Ready then
                    declare
                        package GP renames GPIO_Bootstrap_Payload;
                        R : constant GP.Request := ACPI_Server.GPIO_Admission.Request;
                        Path : Ada.Strings.Unbounded.Unbounded_String;
                        use Ada.Strings.Unbounded;
                    begin
                        for I in 1 .. R.Segments loop
                            Append (Path, "\" & R.Path (I));
                        end loop;

                        Ada.Text_IO.Put_Line
                            ("gpio " & R.HID & " path " & To_String (Path) & " table " & R.Table & " " & R.Table_ID
                             & " uid " & R.UID_Type'Image & R.UID'Image & " sta " & R.STA_From'Image & R.STA'Image
                             & " spans" & R.Spans'Image & " irq " & R.IRQ.Present'Image & R.IRQ.GSI'Image & " "
                             & R.IRQ.Mode'Image & " " & R.IRQ.Level_Of'Image);

                        for I in 1 .. R.Spans loop
                            Ada.Text_IO.Put_Line
                                ("  span" & Hex (R.Items (I).Base) & Hex (R.Items (I).Length) & " "
                                 & R.Items (I).From'Image & " writable " & R.Items (I).Writable'Image);
                        end loop;
                    end;

                    ACPI_Server.GPIO_Admission.Release;
                end if;

                if not Ran then
                    ACPI_Server_Platform.Poll;
                    Polls := Polls + 1;
                    Firmware_Turn;
                    ACPI_Server.Routes.Advance;
                end if;
            end loop;

            Ada.Text_IO.Put_Line ("loaded: AE_OK");
        end;
    else
        Run ((Kind => X.Setup_Work, Does => X.Load_Code, Table => Handle, others => <>), Result, Status);
        Ada.Text_IO.Put_Line ("loaded: " & AML.Exceptions.Name (Status));
        X.Release (Result);
    end if;

    if Show_Devices then
        declare
            package D renames ACPI_Server.Devices;
            Finished : Boolean := False;
            Ran      : Boolean;
        begin
            D.Rebuild;

            while not Finished loop
                D.Advance (Finished);
                X.Step (Fuel, Ran);

                if not Ran then
                    ACPI_Server_Platform.Poll;
                    ACPI_Server.Routes.Advance;
                end if;
            end loop;

            for I in 1 .. D.Count loop
                declare
                    Item : constant D.Device := D.Get (I);
                    Line : Ada.Strings.Unbounded.Unbounded_String :=
                        Ada.Strings.Unbounded.To_Unbounded_String
                            ("device " & Segment_Text (Machine.Names.Name_Of (X.Data.Space, Item.Node)) & " "
                             & AML.Value_Kind'Image (Item.Kind) & " hid=" & D.Image (Item.Hid));
                    use Ada.Strings.Unbounded;
                begin
                    for C in 1 .. Item.Cid_Total loop
                        Append (Line, " cid=" & D.Image (Item.Cids (C)));
                    end loop;

                    Append (Line, " uid=" & D.Image (Item.Uid));

                    if Item.Has_Adr then
                        Append (Line, " adr=" & Hex (Item.Adr));
                    end if;

                    Append (Line, " sta=" & Hex (Item.Status));
                    Ada.Text_IO.Put_Line (To_String (Line));
                end;
            end loop;
        end;
    end if;

    if Show_Bridges then
        declare
            package HB renames ACPI_Server.Host_Bridges;
            package WW renames ACPI_Host_Bridge_Wire;
            Finished : Boolean := False;
            Ran      : Boolean;
        begin
            HB.Start;

            while not Finished loop
                HB.Advance (Finished);
                X.Step (Fuel, Ran);
            end loop;

            for I in 1 .. HB.Count loop
                declare
                    Info : constant HB.S.Header := HB.Header (I);
                begin
                    Ada.Text_IO.Put_Line
                        ("bridge " & Segment_Text (Machine.Names.Name_Of (X.Data.Space, HB.Node_Of (I)))
                         & " root" & Info.Root_ID'Image & " " & Info.State'Image & " " & Info.Reason'Image
                         & " seg" & Info.Segment.Value'Image & " bus" & Info.Base_Bus.Value'Image
                         & " rows" & HB.Rows_Of (I)'Image & " source" & HB.Source_Of (I)'Image);

                    for R in 1 .. HB.Rows_Of (I) loop
                        declare
                            Item : constant WW.Row := HB.Row (I, R);
                        begin
                            Ada.Text_IO.Put_Line
                                ("  window kind" & Item (WW.Kind)'Image & Hex (Item (WW.Minimum))
                                 & Hex (Item (WW.Maximum)) & " length" & Hex (Item (WW.Length)));
                        end;
                    end loop;
                end;
            end loop;
        end;
    end if;

    if Show_HID then
        declare
            package HO renames ACPI_Server.HID_Offers;
            package HP renames HID_Offer_Payload;
            Finished : Boolean := False;
            Ran      : Boolean;

            function Path_Text (Path : HP.Canonical_Path) return String is
                (if Path.Count = 0 then "" else
                    [for I in 1 .. Path.Count * 5 =>
                        (if I mod 5 = 1 then '\' else Path.Names ((I - 1) / 5 + 1) ((I - 1) mod 5))]);

            function Span_Text (Span : HP.Owned_Span) return String is
                ([for I in 1 .. Span.Length =>
                    (if Span.Data (I) in 16#20# .. 16#7E# then Character'Val (Span.Data (I)) else '.')]);
        begin
            HO.Start (Epoch => 1);

            while not Finished loop
                HO.Advance (Finished);
                X.Step (Fuel, Ran);
            end loop;

            Ada.Text_IO.Put_Line ("hid offers" & HO.Count'Image);

            for I in 1 .. HO.Count loop
                declare
                    R : constant HP.Request := HO.Offer (I);
                begin
                    Ada.Text_IO.Put_Line
                        ("hid " & Path_Text (R.Device_Path) & " valid " & HP.Valid (R)'Image
                         & " seq" & R.Observation_Sequence'Image & " table " & R.Table & " " & R.Table_ID
                         & " descriptor" & R.Descriptor_Register'Image);
                    Ada.Text_IO.Put_Line
                        ("  i2c " & Path_Text (R.I2C_Path) & " source " & Span_Text (R.I2C_Source)
                         & " addr" & R.Address'Image & " " & R.Addressing'Image & " hz" & R.Maximum_Hz'Image
                         & " rev" & R.I2C_Revision'Image & " pci " & R.PCI.Has_SEG'Image & R.PCI.SEG'Image
                         & " " & R.PCI.Has_BBN'Image & R.PCI.BBN'Image & " " & R.PCI.Has_ADR'Image
                         & Hex (R.PCI.ADR));
                    Ada.Text_IO.Put_Line
                        ("  gpio " & Path_Text (R.GPIO_Path) & " source " & Span_Text (R.GPIO_Source)
                         & " hid " & R.GPIO_HID & " uid " & R.GPIO_UID_Kind'Image & R.GPIO_UID'Image
                         & " pin" & R.Pin'Image & " " & R.IRQ_Trigger'Image & " " & R.IRQ_Polarity'Image
                         & " wake " & R.Wake_Capable'Image);
                end;
            end loop;
        end;
    end if;

    if Show_Power then
        declare
            package PS renames ACPI_Server.Power_Sources;
            package BV renames ACPI_Cached_Battery_Values;
            Ran : Boolean;
        begin
            PS.Discover;

            while PS.Busy loop
                PS.Advance;
                X.Step (Fuel, Ran);
            end loop;

            declare
                Power : constant ACPI_Cached_Power_Values.Snapshot := PS.Power;
                Bats  : constant BV.View := PS.Batteries;
            begin
                Ada.Text_IO.Put_Line ("power generation" & PS.Generation'Image);
                Ada.Text_IO.Put_Line ("lid " & Power.Lid.Status'Image & " " & Power.Lid.Value.State'Image);
                declare
                    AC_P : constant ACPI_Source_Paths.Path := PS.AC_Path;
                begin
                    Ada.Text_IO.Put_Line
                        ("ac " & Power.Source.Status'Image & " " & Power.Source.Value.State'Image
                         & " path " & AC_P.Text (1 .. AC_P.Length));
                end;

                Ada.Text_IO.Put_Line ("batteries " & Bats.Status'Image & Bats.Count'Image);

                for I in 1 .. Bats.Count loop
                    declare
                        E : constant BV.Entry_Value := Bats.Items (I);
                        P : constant ACPI_Source_Paths.Path := PS.Battery_Path (I);
                    begin
                        Ada.Text_IO.Put_Line
                            ("battery" & I'Image & " " & E.Status'Image & " " & E.Reason'Image & " "
                             & E.Value.Source'Image & " " & E.Value.Units'Image & " design"
                             & E.Value.Design_Capacity.Value'Image & " full" & E.Value.Last_Full_Capacity.Value'Image
                             & " " & E.Value.Dynamic.Flow'Image & " remaining"
                             & E.Value.Dynamic.Remaining_Capacity.Value'Image & " rate"
                             & E.Value.Dynamic.Rate.Value'Image & " path " & P.Text (1 .. P.Length));
                    end;
                end loop;
            end;
        end;
    end if;

    if Show_Routes then
        declare
            package R renames ACPI_Server.Interrupt_Routes;
            Pins     : constant array (R.Pin_Number) of Character := "ABCD";
            Finished : Boolean := False;
            Ran      : Boolean;
        begin
            R.Start;

            while not Finished loop
                R.Advance (Finished);
                X.Step (Fuel, Ran);
            end loop;

            for I in 1 .. R.Count loop
                declare
                    Item : constant R.Route := R.Get (I);
                begin
                    Ada.Text_IO.Put_Line
                        ("route " & Segment_Text (Machine.Names.Name_Of (X.Data.Space, Item.Bridge))
                         & " dev" & Hex (Item.Device) & " INT" & Pins (Item.Pin)
                         & (if Item.Link = Core.No_Node then " fixed"
                            else " link " & Segment_Text (Machine.Names.Name_Of (X.Data.Space, Item.Link)))
                         & (if Item.Resolved
                            then " gsi" & Hex (Item.GSI) & (if Item.Edge then " edge" else " level")
                                 & (if Item.Active_Low then " low" else " high")
                                 & (if Item.Shared then " shared" else "")
                            else " unresolved"));
                end;
            end loop;

            Ada.Text_IO.Put_Line ("routes dropped:" & R.Dropped'Image);
        end;
    end if;

    if Show_Events then
        declare
            package E renames ACPI_Server.Events;
            package S renames Simulated_Hardware;
            PM1_Port : constant := 16#400#;
            GPE_Port : constant := 16#420#;
            PM1_Length : constant := 4;
            GPE_Length : constant := 8;
            Finished : Boolean := False;
            Ran      : Boolean;
            Item     : E.Event;
            Found    : Boolean;
            Wanted   : Boolean;
            Line     : Ada.Strings.Unbounded.Unbounded_String;
            use Ada.Strings.Unbounded;
        begin
            for I in 0 .. 1 loop
                S.Status_Byte (PM1_Port - S.Event_Base + I) := True;
            end loop;

            for I in 0 .. GPE_Length / 2 - 1 loop
                S.Status_Byte (GPE_Port - S.Event_Base + I) := True;
            end loop;

            ACPI_Server_Platform.Set_Event_Block (ACPI_Server_Platform.PM1A, True, PM1_Port, PM1_Length);
            ACPI_Server_Platform.Set_Event_Block (ACPI_Server_Platform.GPE0_Block, True, GPE_Port, GPE_Length);
            E.Configure (0, Power_Button => True, Sleep_Button => False, Global_Lock => True);

            while not Finished loop
                E.Arm (Finished);
                X.Step (Fuel, Ran);
            end loop;

            for N in 0 .. 31 loop
                if E.Enabled (N) then
                    Append (Line, " " & Hex (AML.Word (N)) (18 .. 19));
                end if;
            end loop;

            Ada.Text_IO.Put_Line ("enabled:" & To_String (Line));
            Line := Null_Unbounded_String;

            for N in 0 .. 31 loop
                if E.Wakes (N) then
                    Append (Line, " " & Hex (AML.Word (N)) (18 .. 19));
                end if;
            end loop;

            Ada.Text_IO.Put_Line ("wake:" & To_String (Line));

            --  GPEs 3, 5 and 7 and the power button fire.
            S.Event_Ports (GPE_Port - S.Event_Base) := 16#A8#;
            S.Event_Ports (PM1_Port - S.Event_Base + 1) := 16#01#;

            if EC_Events then
                S.EC_Queries (1 .. 2) := [16#20#, 16#31#];
                S.EC_Query_Count := 2;
                S.Event_Ports (GPE_Port - S.Event_Base + 2) := 16#40#;   --  GPE 16#16#
            end if;

            E.Handle_SCI;
            Settle_All;

            loop
                E.Take_Event (Item, Found);
                exit when not Found;
                Ada.Text_IO.Put_Line
                    ("event " & E.Event_Kind'Image (Item.Kind)
                     & (if Item.Node /= Core.No_Node
                        then " " & Segment_Text (Machine.Names.Name_Of (X.Data.Space, Item.Node)) else "")
                     & Hex (Item.Value));
            end loop;

            if EC_Events then
                Ada.Text_IO.Put_Line
                    ("ec: queries left" & S.EC_Query_Count'Image & ", gpe 16 enabled " & E.Enabled (16#16#)'Image
                     & ", gpe 16 status" & Hex (AML.Word (S.Event_Ports (GPE_Port - S.Event_Base + 2))));
            end if;

            if Sleep_State in ACPI_Server.Sleep.Sleep_Number then
                declare
                    Control_Bytes : constant := 2;
                    Result  : ACPI_Server.Sleep.Preparation;
                    Entered : Boolean;
                    Ran_Now : Boolean;
                    use type ACPI_Server.Sleep.Preparation;
                begin
                    ACPI_Server_Platform.Set_Event_Block
                        (ACPI_Server_Platform.PM1A_Control, True, Control_Port, Control_Bytes);
                    ACPI_Server.Sleep.Begin_Prepare (Sleep_State);

                    loop
                        ACPI_Server.Sleep.Advance (Result);
                        exit when Result /= ACPI_Server.Sleep.Preparing;
                        X.Step (Fuel, Ran_Now);
                    end loop;

                    Ada.Text_IO.Put_Line ("prepare: " & Result'Image);
                    ACPI_Server.Sleep.Enter (Entered);
                    Ada.Text_IO.Put_Line ("entered: " & Entered'Image);

                    for I in 1 .. S.Word_Count loop
                        if S.Word_Writes (I).Port = Control_Port then   --  PM1 status/enable writes are words too
                            Ada.Text_IO.Put_Line
                                ("pm1 control write" & Hex (AML.Word (S.Word_Writes (I).Port))
                                 & Hex (S.Word_Writes (I).Datum));
                        end if;
                    end loop;

                    Line := Null_Unbounded_String;

                    for N in 0 .. 31 loop
                        if E.Enabled (N) then
                            Append (Line, " " & Hex (AML.Word (N)) (18 .. 19));
                        end if;
                    end loop;

                    Ada.Text_IO.Put_Line ("enabled after:" & To_String (Line));
                end;
            end if;

            E.Take_Rebuild (Wanted);
            Ada.Text_IO.Put_Line ("rebuild: " & Wanted'Image);
            Ada.Text_IO.Put_Line
                ("gpe status:" & Hex (AML.Word (S.Event_Ports (GPE_Port - S.Event_Base)))
                 & ", enables:" & Hex (AML.Word (S.Event_Ports (GPE_Port - S.Event_Base + GPE_Length / 2)))
                 & ", pm1 status:" & Hex (AML.Word (S.Event_Ports (PM1_Port - S.Event_Base + 1))));
        end;
    end if;

    if Use_Requests then
        for I in First + 1 .. Ada.Command_Line.Argument_Count loop
            for Stale in Boolean loop
                declare
                    package R renames ACPI_Server.Requests;
                    Path   : constant String := Ada.Command_Line.Argument (I);
                    Node   : constant Core.Node_Index := Machine.Find (X.Data, Segments (Path));
                    Taken  : R.Ticket_Index;
                    Asked  : R.Submission;
                    Done   : R.Ticket;
                    Found  : Boolean := False;
                    Ran    : Boolean;
                    Bytes  : ACPI_Server.Encoding.Byte_Array (0 .. 4095) := [others => 0];
                    Used   : ACPI_Server.Encoding.Encoded_Length;
                    Fits   : Boolean;
                    Needed : ACPI_Server.Encoding.Encoded_Length;
                    Outcome : AML.Exceptions.Exception_Kind;
                    Line   : Ada.Strings.Unbounded.Unbounded_String;
                    use type R.Submission;
                    use Ada.Strings.Unbounded;
                    Generation : constant AML.Word :=
                        (if Node = Core.No_Node then 0
                         else AML.Word (Machine.Names.Generation_Of (X.Data.Space, Node)));
                begin
                    R.Evaluate
                        (Request_Role, Node, (if Stale then Generation + 1 else Generation), [others => 0], 0, Taken,
                         Asked);

                    if Asked /= R.Accepted then
                        Ada.Text_IO.Put_Line
                            ("request " & Path & (if Stale then " (stale)" else "") & ": " & Asked'Image);
                    else
                        while not Found loop
                            X.Step (Fuel, Ran);
                            R.Next_Ended (Done, Found);
                        end loop;

                        R.Finish (Done, Outcome, Bytes, Used, Fits, Needed);

                        for B in 0 .. Used - 1 loop
                            Append (Line, Hex (AML.Word (Bytes (B))) (18 .. 19));
                        end loop;

                        Ada.Text_IO.Put_Line
                            ("request " & Path & ": " & AML.Exceptions.Name (Outcome) & " " & To_String (Line));
                    end if;
                end;
            end loop;
        end loop;
    end if;

    if Together then
        declare
            Count : constant Natural := Ada.Command_Line.Argument_Count - First;
            Taken : array (1 .. Count) of X.Slot_Index;
            Ran   : Boolean;
            Path  : array (1 .. Count) of Natural;
        begin
            for I in 1 .. Count loop
                Path (I) := First + I;
                X.Submit
                    ((Kind => X.Client_Work, Does => X.Evaluate_Node,
                      Node => Machine.Find (X.Data, Segments (Ada.Command_Line.Argument (First + I))), others => <>),
                     Taken (I));
            end loop;

            while (for some T of Taken => T /= X.No_Slot and then not X.Ended (X.Slot (T))) loop
                X.Step (Small_Fuel, Ran);

                if not Ran then
                    ACPI_Server_Platform.Poll;
                    Polls := Polls + 1;
                    Firmware_Turn;
                    ACPI_Server.Routes.Advance;
                end if;
            end loop;

            for I in 1 .. Count loop
                X.Take (X.Slot (Taken (I)), Result, Status);
                Ada.Text_IO.Put_Line
                    (Ada.Command_Line.Argument (Path (I)) & ": " & AML.Exceptions.Name (Status) & " "
                     & AML.Value_Kind'Image (Result.Kind) & Hex (Result.Number));
                X.Release (Result);
            end loop;
        end;
    end if;

    for I in First + 1 .. (if Together or else Use_Requests then First else Ada.Command_Line.Argument_Count) loop
        declare
            Path : constant String := Ada.Command_Line.Argument (I);
            Node : constant Core.Node_Index := Machine.Find (X.Data, Segments (Path));
        begin
            Run ((Kind => X.Client_Work, Does => X.Evaluate_Node, Node => Node, others => <>), Result, Status);
            Ada.Text_IO.Put_Line
                (Path & ": " & AML.Exceptions.Name (Status) & " " & AML.Value_Kind'Image (Result.Kind)
                 & Hex (Result.Number));
            X.Release (Result);
        end;
    end loop;
    Ada.Text_IO.Put_Line ("polls:" & Polls'Image);
    Ada.Text_IO.Put_Line
        ("firmware releases:" & Firmware_Releases'Image
         & ", GBL_RLS signals:" & Release_Signals'Image & ", lock word:"
         & Simulated_Hardware.Lock_Word'Image & ", EC writes:" & Simulated_Hardware.EC_Writes'Image);
end Server_Smoke;
