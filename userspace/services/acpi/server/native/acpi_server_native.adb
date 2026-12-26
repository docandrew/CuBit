-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc natively (see the spec).
--
-- @description
-- Glue between the proved service core (ACPI_Server.*) and the runtime's
-- IPC, snapshot and interrupt operations, whose specs are not in SPARK:
-- not SPARK yet (SERVICE-DESIGN.md, 6b).
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;
with AML;
with AML.Exceptions;
with ACPI_FADT;
with ACPI_FADT.Registers;
with ACPI_EC_Boot_Table;
with ACPI_CMOS_Profiles;
with Firmware_Tables;
with ACPI_Server;
with ACPI_Server.Devices;
with ACPI_Server.Events;
with ACPI_Server.Executions;
with ACPI_Server.Interrupt_Routes;
with ACPI_Server.Power_Sources;
with ACPI_Server.Host_Bridges;
with ACPI_Server.GPIO_Admission;
with ACPI_Server.HID_Offers;
with CuBit.ACPI_Devices;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.ACPI;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Log;
with CuBit.Memory_Loans;
with GPIO_Bootstrap_Payload;
with HID_Offer_Payload;
with ACPI_Host_Bridge_Snapshot;
with System;
with ACPI_Battery_Observation_Protocol;
with ACPI_Power_Identity_Protocol;
with ACPI_Power_Watch_Protocol;
with ACPI_Source_Paths;
with ACPI_Cached_Battery_Codec;
with ACPI_Cached_Battery_Dispatch;
with ACPI_Cached_Battery_Values;
with ACPI_Cached_Power_Codec;
with ACPI_Cached_Power_Dispatch;
with ACPI_Cached_Power_Values;
with ACPI_Observation_Values;
with ACPI_Power_Observation_Protocol;
with ACPI_Protocol;
with ACPI_Server.Routes;
with ACPI_Server.Sleep;
with ACPI_Server.Startup;
with ACPI_Server_Log;
with ACPI_Server_Platform;
with CuBit.ACPI_Windows;
with CuBit.Firmware_Snapshot;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Lines;
with CuBit.Messages;
with CuBit.Power_Event_Exchange;
with Parameters;
with Startup;

package body ACPI_Server_Native is   --  glue to the runtime, not SPARK yet (see the description)

    use Interfaces;
    use type AML.Exceptions.Exception_Kind;
    use type ACPI_FADT.Registers.Status;
    use type ACPI_FADT.Registers.Space_Kind;
    use type CuBit.Firmware_Snapshot.Outcome;
    use type CuBit.Firmware_Snapshot.Byte_Count;
    use type ACPI_Server.Events.Event_Kind;
    use type ACPI_Server.Sleep.Preparation;
    use type CuBit.Foundation.Milliseconds;

    package CA renames CuBit.Foundation.Contracts.ACPI;
    package RT renames CuBit.Foundation.Runtime;
    package X renames ACPI_Server.Executions;
    package Platform renames ACPI_Server_Platform;
    package Snap renames CuBit.Firmware_Snapshot;
    package PE renames CuBit.Power_Event_Exchange;
    package M renames CuBit.Messages;
    package Log renames ACPI_Server_Log;

    Fuel : constant := 20_000;   --  machine steps a turn

    Hex_Digits : constant String := "0123456789ABCDEF";

    function Hex (Item : Unsigned_64) return String is
        Text : String (1 .. 16);
        Rest : Unsigned_64 := Item;
        First : Positive := Text'Last;
    begin
        for I in reverse Text'Range loop
            Text (I) := Hex_Digits (Natural (Rest mod 16) + 1);
            Rest := Rest / 16;
            First := I;
            exit when Rest = 0;
        end loop;

        return "0x" & Text (First .. Text'Last);
    end Hex;

    function Image (Item : Natural) return String is
        Text : constant String := Item'Image;
    begin
        return Text (Text'First + 1 .. Text'Last);
    end Image;

    ---------------------------------------------------------------------------
    --  Tables.
    ---------------------------------------------------------------------------

    Max_Table       : constant := 4 * 1024 * 1024;
    Max_Fixed_Table : constant := 4_096;

    Table_Bytes : ACPI_Server.Machine.Text.Byte_String (1 .. Max_Table);

    --  Copies table ID (Length bytes) into Table_Bytes (Done: all of it).
    procedure Read_Table (ID : Snap.Table_ID; Length : Natural; Done : out Boolean) is
        Chunk  : Snap.Byte_Array (1 .. Snap.Chunk_Max);
        Copied : Snap.Byte_Count;
        Status : Snap.Outcome;
        At_Byte : Natural := 0;
    begin
        Done := Length <= Max_Table;

        while Done and then At_Byte < Length loop
            Snap.Copy_Part
                (Startup.Tables, ID, Snap.Byte_Count (At_Byte),
                 Chunk (1 .. Natural'Min (Snap.Chunk_Max, Length - At_Byte)), Copied, Status);
            Done := Status = Snap.Ok and then Copied > 0;

            if Done then
                for I in 1 .. Natural (Copied) loop
                    Table_Bytes (At_Byte + I) := AML.Byte (Chunk (I));
                end loop;

                At_Byte := At_Byte + Natural (Copied);
            end if;
        end loop;
    end Read_Table;

    FADT       : ACPI_FADT.Description;
    Have_FADT  : Boolean := False;
    Table_Load : Natural := 0;

    --  The snapshot's tables: how many it has, and how many of them the
    --  service read (the metrics' captured and installed counts).
    Tables_Captured : Natural := 0;
    Tables_Read     : Natural := 0;

    --  The ECDT (ACPI 6.5, 5.2.16): the boot EC's ports, usable before the
    --  namespace is (an _INI may read the EC), as Linux's
    --  acpi_ec_ecdt_probe. The DSDT's EC device, found by the startup walk,
    --  sets its _CRS's ports after, and its _REG runs then. Only byte I/O
    --  registers, both nonzero, are taken (the EC engine drives ports).
    procedure Boot_EC (Length : Natural) is
        System_IO : constant := 1;
        Bytes     : Firmware_Tables.Bytes (1 .. Length);
    begin
        for I in Bytes'Range loop
            Bytes (I) := Firmware_Tables.Byte (Table_Bytes (I));
        end loop;

        declare
            use type ACPI_EC_Boot_Table.Register_Status;
            use type ACPI_EC_Boot_Table.Decode_Status;
            Checked : constant ACPI_EC_Boot_Table.Register_Status := ACPI_EC_Boot_Table.Check_Registers (Bytes);
            Item    : constant ACPI_EC_Boot_Table.Description := ACPI_EC_Boot_Table.Decode (Bytes);
        begin
            if Checked /= ACPI_EC_Boot_Table.Byte_Registers_Described
              or else Item.Status /= ACPI_EC_Boot_Table.Decoded
            then
                Log.Warning ("acpi: the ECDT is not used: " & Checked'Image);
            elsif Item.Data.Space /= System_IO or else Item.Control.Space /= System_IO
              or else Item.Data.Address = 0 or else Item.Control.Address = 0
            then
                Log.Warning ("acpi: the ECDT's EC is not at two I/O ports; not used");
            else
                Platform.Set_EC (AML.Word (Item.Data.Address), AML.Word (Item.Control.Address));
                Log.Info ("acpi: boot EC from the ECDT data=" & Hex (Item.Data.Address) & " command="
                          & Hex (Item.Control.Address));
            end if;
        end;
    end Boot_EC;

    --  The DSDT first, then the SSDTs in the snapshot's order; and the FADT.
    procedure Load_Tables is
        Catalog : Snap.Catalog_Info;
        Status  : Snap.Outcome;
        Item    : Snap.Table_Description;
        Done    : Boolean;
        Handle  : ACPI_Server.Core.Object_Index;
        Added   : X.Status;
        Taken   : Boolean;

        function Signature return String is
            ([for I in Snap.Signature_Index => Character'Val (Item.Signature (I))]);
    begin
        Snap.Info (Startup.Tables, Catalog, Status);

        if Status /= Snap.Ok then
            Log.Warning ("acpi: stage snapshot fail " & Status'Image);
            return;
        end if;

        Tables_Captured := Natural (Catalog.Table_Count);

        --  Every table is described and readable (the metrics' installed).
        for ID in 1 .. Snap.Table_ID (Catalog.Table_Count) loop
            Snap.Describe (Startup.Tables, ID, Item, Status);

            if Status = Snap.Ok then
                Read_Table (ID, Natural (Item.Extent), Done);
                Tables_Read := Tables_Read + (if Done then 1 else 0);
            end if;
        end loop;

        for Pass in 1 .. 3 loop   --  1: FADT, ECDT; 2: DSDT; 3: SSDTs
            for ID in 1 .. Snap.Table_ID (Catalog.Table_Count) loop
                Snap.Describe (Startup.Tables, ID, Item, Status);

                if Status = Snap.Ok
                  and then ((Pass = 1 and then Signature in "FACP" | "ECDT")
                            or else (Pass = 2 and then Signature = "DSDT")
                            or else (Pass = 3 and then Signature = "SSDT"))
                then
                    Read_Table (ID, Natural (Item.Extent), Done);

                    if not Done then
                        Log.Warning ("acpi: table " & Signature & " could not be read");
                    elsif Signature = "ECDT" then
                        if Item.Extent <= Max_Fixed_Table then
                            Boot_EC (Natural (Item.Extent));
                        else
                            Log.Warning ("acpi: the ECDT exceeds maximum fixed-table size; not used");
                        end if;
                    elsif Pass = 1 then
                        if Item.Extent > Max_Fixed_Table then
                            Log.Warning ("acpi: the FADT exceeds maximum fixed-table size; not used");
                        else
                            declare
                                Bytes  : Firmware_Tables.Bytes (1 .. Natural (Item.Extent));
                                Result : ACPI_FADT.Result (Valid => True);
                            begin
                                for I in Bytes'Range loop
                                    Bytes (I) := Firmware_Tables.Byte (Table_Bytes (I));
                                end loop;

                                declare
                                    Decoded : constant ACPI_FADT.Result := ACPI_FADT.Decode (Bytes);
                                begin
                                    if Decoded.Valid then
                                        Result := Decoded;
                                        FADT := Result.Value;
                                        Have_FADT := True;
                                    else
                                        Log.Warning ("acpi: the FADT is malformed");
                                    end if;
                                end;
                            end;
                        end if;
                    else
                        X.Add_Table (Table_Bytes (1 .. Natural (Item.Extent)), Handle, Added);

                        if Added = AML.Exceptions.Ok then
                            ACPI_Server.Startup.Add_Table (Handle, Taken);
                            Table_Load := Table_Load + (if Taken then 1 else 0);
                        else
                            Log.Warning ("acpi: table " & Signature & " refused: " & AML.Exceptions.Name (Added));
                        end if;
                    end if;
                end if;
            end loop;
        end loop;

        Log.Info ("acpi: stage snapshot ok tables=" & Image (Natural (Catalog.Table_Count)) & " aml="
                  & Image (Table_Load));
    end Load_Tables;

    ---------------------------------------------------------------------------
    --  The FADT's fixed hardware.
    ---------------------------------------------------------------------------

    PWR_BUTTON_Flag : constant := 16#10#;
    SLP_BUTTON_Flag : constant := 16#20#;

    --  Where the FADT puts a fixed block (0: absent).
    function Block_Base (Kind : ACPI_FADT.Block_Kind) return Unsigned_64 is
    begin
        if Have_FADT then
            declare
                Described : constant ACPI_FADT.Registers.Block_Result :=
                    ACPI_FADT.Registers.Describe (FADT, Kind, Unsigned_64'Last);
            begin
                if Described.Code = ACPI_FADT.Registers.Described then
                    return Described.Base;
                end if;
            end;
        end if;

        return 0;
    end Block_Base;

    procedure Configure_Fixed is
        type Pair is record
            Kind  : ACPI_FADT.Block_Kind;
            Block : Platform.Event_Block;
        end record;

        Pairs : constant array (1 .. 6) of Pair :=
            [(ACPI_FADT.PM1A_Event, Platform.PM1A), (ACPI_FADT.PM1B_Event, Platform.PM1B),
             (ACPI_FADT.GPE0, Platform.GPE0_Block), (ACPI_FADT.GPE1, Platform.GPE1_Block),
             (ACPI_FADT.PM1A_Control, Platform.PM1A_Control), (ACPI_FADT.PM1B_Control, Platform.PM1B_Control)];
        FACS : Unsigned_64;
    begin
        if not Have_FADT then
            return;
        end if;

        for P of Pairs loop
            declare
                Described : constant ACPI_FADT.Registers.Block_Result :=
                    ACPI_FADT.Registers.Describe (FADT, P.Kind, Unsigned_64'Last);
            begin
                if Described.Code = ACPI_FADT.Registers.Described then
                    Platform.Set_Event_Block
                        (P.Block, Described.Space = ACPI_FADT.Registers.System_IO, Described.Base, Described.Length);
                end if;
            end;
        end loop;

        Platform.Set_SMI (Unsigned_64 (FADT.SMI_Command), FADT.Enable);
        FACS := ACPI_FADT.Select_Pointer (FADT.FACS, FADT.X_FACS, Unsigned_64'Last);
        Platform.Set_FACS (FACS);
        ACPI_Server.Events.Configure
            (Natural (FADT.GPE1_Base),
             Power_Button => (FADT.Flags and PWR_BUTTON_Flag) = 0,
             Sleep_Button => (FADT.Flags and SLP_BUTTON_Flag) = 0,
             Global_Lock  => FACS /= 0);
    end Configure_Fixed;

    --  The CMOS (SystemCMOS regions): its layout as the launch's firmware
    --  profile declares it, the FADT's century cell, the NMI mask state
    --  the launcher handed over; served only with the CMOS port grant.
    procedure Configure_CMOS is
        package CP renames ACPI_CMOS_Profiles;
        Declared : constant Parameters.ACPI_Firmware_Profile_Value := Parameters.Value;
        Profile  : CP.Profile;
        Century  : constant AML.Byte := (if Have_FADT then AML.Byte (FADT.Century) else 0);
        Accepted : Boolean;
    begin
        case Declared.kind is
            when Parameters.Neutral =>
                Platform.Set_Known_Windows (False);
                Log.Info ("acpi: _OSI profile Neutral");
            when Parameters.Known_Windows =>
                Platform.Set_Known_Windows (True);
                Log.Info ("acpi: _OSI profile Known_Windows");
        end case;

        case Declared.cmos_profile is
            when Parameters.No_CMOS =>
                Log.Info ("acpi: stage cmos none declared");
                return;
            when Parameters.PC_AT_64 =>
                Profile := (CP.PC_AT_64, Extended_Enabled => False);
            when Parameters.Intel_128 =>
                Profile := (CP.Intel_Compatible, Extended_Enabled => False);
            when Parameters.Intel_256 =>
                Profile := (CP.Intel_Compatible, Extended_Enabled => True);
        end case;

        Platform.Set_CMOS (Profile, Century, Declared.cmos_known, Declared.cmos_nmi_disabled, Accepted);
        Log.Info ("acpi: stage cmos " & (if Accepted then "ok" else "fail"));
    end Configure_CMOS;

    ---------------------------------------------------------------------------
    --  power.svc's exchange.
    ---------------------------------------------------------------------------

    Presses      : Unsigned_64 := 0;
    Last_Source  : PE.Press_Source := PE.No_Press;
    Has_Button   : Boolean := False;

    Watch_Kept         : Boolean := False;
    Watch_Reply        : CuBit.Handles.Reply;
    Watch_Id           : Unsigned_64 := 0;
    Button_Watch_Waker : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;

    Prepare_Kept  : Boolean := False;
    Prepare_Reply : CuBit.Handles.Reply;
    Prepare_Id    : Unsigned_64 := 0;
    Prepared      : Boolean := False;

    Ready : Boolean := False;   --  the namespace is up (startup done)

    ---------------------------------------------------------------------------
    --  Power sources (power.svc): the lid, AC and battery pages on the
    --  observer's Read_Metrics (the existing page codecs, over
    --  ACPI_Server.Power_Sources' published views), and the watch.
    ---------------------------------------------------------------------------

    package PS renames ACPI_Server.Power_Sources;
    package PV renames ACPI_Cached_Power_Values;
    package BV renames ACPI_Cached_Battery_Values;

    use type PV.Microseconds;
    use type PV.Availability;
    use type ACPI_Observation_Values.Lid_State;

    type Owner is null record;

    Server_State : constant Owner := (null record);

    Microseconds_Per_Tick : constant := 10;   --  Platform.Read_Timer counts 100 ns

    function Now_Microseconds return PV.Microseconds is
        (PV.Microseconds (Platform.Read_Timer / Microseconds_Per_Tick));

    --  A view older than Maximum_Age is Too_Old (and a new pass is wanted).
    function Aged (Time : PV.Sample_Time; Maximum_Age : PV.Microseconds) return Boolean is
        (Time.Known and then Now_Microseconds > Time.Value and then Now_Microseconds - Time.Value > Maximum_Age);

    procedure Read_Power (Server : Owner; Maximum_Age : PV.Microseconds; Value : out PV.Snapshot) is
        pragma Unreferenced (Server);
    begin
        Value := PS.Power;

        if Aged (Value.Source.Time, Maximum_Age) or else Aged (Value.Lid.Time, Maximum_Age) then
            PS.Want_Pass;

            if Value.Source.Status = PV.Available then
                Value.Source.Status := PV.Too_Old;
            end if;

            if Value.Lid.Status = PV.Available then
                Value.Lid.Status := PV.Too_Old;
            end if;
        end if;
    end Read_Power;

    procedure Read_Batteries (Server : Owner; Maximum_Age : PV.Microseconds; Value : out BV.View) is
        pragma Unreferenced (Server);
    begin
        Value := PS.Batteries;

        if Aged (Value.Time, Maximum_Age) then
            PS.Want_Pass;

            if Value.Status = PV.Available then
                Value.Status := PV.Too_Old;
            end if;
        end if;
    end Read_Batteries;

    package Power_Codec is new ACPI_Cached_Power_Codec
        (ACPI_Power_Observation_Protocol.Read_Metrics_Label, ACPI_Power_Observation_Protocol.Lid_Page,
         ACPI_Power_Observation_Protocol.Source_Page);
    package Power_Pages is new ACPI_Cached_Power_Dispatch (Owner, Power_Codec, Read_Power);
    package Battery_Codec is new ACPI_Cached_Battery_Codec
        (ACPI_Battery_Observation_Protocol.Read_Metrics_Label, ACPI_Battery_Observation_Protocol.Battery_Page);
    package Battery_Pages is new ACPI_Cached_Battery_Dispatch (Owner, Battery_Codec, Read_Batteries);

    --  The replies (ACPI_Endpoint's envelope): OK with four words, or an
    --  error with the outcome's position (ACPI_Requests.Outcome: Denied 1,
    --  Malformed 2, Stale 3, Index_Out_Of_Range 10).
    Reply_Error : constant Unsigned_32 := 16#F001#;
    Denied_Outcome    : constant Unsigned_64 := 1;
    Malformed_Outcome : constant Unsigned_64 := 2;
    Stale_Outcome     : constant Unsigned_64 := 3;
    Range_Outcome     : constant Unsigned_64 := 10;
    Page_Words        : constant := 4;

    type Words_4 is array (0 .. Page_Words - 1) of Unsigned_64;

    --  The power-source watch (ACPI_Power_Watch_Protocol: label 29,
    --  [id, seen]), answered [id, status, generation, schema]: Changed at once
    --  when seen is behind, else kept and answered when a pass publishes.
    package PW renames ACPI_Power_Watch_Protocol;
    package PI renames ACPI_Power_Identity_Protocol;
    subtype Watch_Status is PW.Status;
    Watch_Label  : constant Unsigned_32 := PW.Watch;
    Watch_Schema : constant Unsigned_64 := PW.Schema;

    Power_Watch_Kept       : Boolean := False;
    Power_Watch_Reply      : CuBit.Handles.Reply;
    Power_Watch_Id         : Unsigned_64 := 0;
    Power_Watch_Seen       : Unsigned_64 := 0;
    Power_Watch_Waker      : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;
    Power_Watch_Waker_Seen : Unsigned_64 := 0;

    --  One kept demand read (an aged Battery_Page Inventory request held while
    --  a fresh EC/AML pass runs, so power.svc receives fresh readings directly
    --  without an intermediate Stale flicker).
    Demand_Kept       : Boolean := False;
    Demand_Reply      : CuBit.Handles.Reply;
    Demand_Request    : M.Message := M.NULL_MESSAGE;
    Demand_Generation : Unsigned_64 := 0;

    Last_Lid_Known : Boolean := False;
    Last_Lid_State : ACPI_Observation_Values.Lid_State := ACPI_Observation_Values.Unknown;

    --  The metrics request (label 0) and its reply (REPLY_OK, four words),
    --  as acpi-metrics-check reads them.
    Read_Metrics     : constant Unsigned_32 := 0;
    Reply_OK         : constant Unsigned_32 := 16#F000#;
    Metrics_Words    : constant := 4;
    Metrics_Revision : constant Unsigned_64 := 1;
    Phase_Starting   : constant Unsigned_64 := 1;
    Phase_Complete   : constant Unsigned_64 := 2;

    function Reply_Message (Label : Unsigned_32; Length : Natural; Words : M.MessageWords) return M.Message is
        ((tag          => (label => Label, length => Unsigned_8 (Length), reserved => 0, others => <>),
          authorityTag => 0,
          words        => Words,
          senderDomain => <>));

    function Watch_Answer (Id : Unsigned_64; Status : PE.Watch_Status) return M.Message is
        Words : M.MessageWords := [others => 0];
    begin
        Words (PE.Reply_Request_Word) := Id;
        Words (PE.Watch_Status_Word) := Unsigned_64 (PE.Watch_Status'Enum_Rep (Status));
        Words (PE.Count_Word) := Presses;
        Words (PE.Source_Word) := Unsigned_64 (PE.Press_Source'Enum_Rep (Last_Source));
        return Reply_Message (PE.Button_Watch, PE.Watch_Reply_Words, Words);
    end Watch_Answer;

    procedure Answer_Kept (Reply : CuBit.Handles.Reply; Answer : M.Message) is
    begin
        RT.Answer_Saved (Reply, Answer);
    end Answer_Kept;

    --  Keeps the current request's reply (False: the kernel would not).
    function Keep (Into : out CuBit.Handles.Reply) return Boolean is
        Kept : Boolean;
    begin
        RT.Keep_Reply (Into, Kept);
        return Kept;
    end Keep;

    --  Closes what a request offered and acpi.svc does not take.
    procedure Discard_Offered (From : M.Process_ID) is
        Max_Offered : constant := 2;
        Taken       : constant CuBit.Handles.IPC.Received_Handles :=
            CuBit.Handles.IPC.Take_Offered (From, Max_Offered);
        Ignore      : CuBit.Handles.IPC.Close_Result;
        pragma Unreferenced (Ignore);
    begin
        for K in 1 .. Taken.Count loop
            Ignore := CuBit.Handles.IPC.Close (CuBit.Handles.IPC.Carried_At (Taken, K));
        end loop;
    end Discard_Offered;

    procedure Accept_Watch_Waker
      (From     : M.Process_ID;
       Target   : in out CuBit.Handles.Notifications.Waker;
       Taken_OK : out Boolean)
    is
        Max_Offered : constant := 2;
        Taken       : constant CuBit.Handles.IPC.Received_Handles :=
            CuBit.Handles.IPC.Take_Offered (From, Max_Offered);
        Accepted    : CuBit.Handles.IPC.Accepted_Waker;
        Ignore      : Boolean;
        Ignore_C    : CuBit.Handles.IPC.Close_Result;
        pragma Unreferenced (Ignore, Ignore_C);
    begin
        Taken_OK := False;

        if Taken.Count = 1 then
            Accepted := CuBit.Handles.IPC.Accept_Waker (CuBit.Handles.IPC.Carried_At (Taken, 1));

            if Accepted.OK then
                if CuBit.Handles.Notifications.Valid (Target) then
                    declare
                        Wake_Ignore : constant Unsigned_64 := CuBit.Handles.Notifications.Wake (Target);
                        pragma Unreferenced (Wake_Ignore);
                    begin
                        Ignore := CuBit.Handles.Notifications.Close (Target);
                    end;
                end if;

                Target := Accepted.Value;
                Taken_OK := True;
            else
                Ignore_C := CuBit.Handles.IPC.Close (CuBit.Handles.IPC.Carried_At (Taken, 1));
            end if;
        else
            for K in 1 .. Taken.Count loop
                Ignore_C := CuBit.Handles.IPC.Close (CuBit.Handles.IPC.Carried_At (Taken, K));
            end loop;
        end if;
    end Accept_Watch_Waker;

    procedure Ring_Waker (Target : CuBit.Handles.Notifications.Waker) is
        Ignore : Unsigned_64;
        pragma Unreferenced (Ignore);
    begin
        if CuBit.Handles.Notifications.Valid (Target) then
            Ignore := CuBit.Handles.Notifications.Wake (Target);
        end if;
    end Ring_Waker;

    procedure Stop_Waker (Target : in out CuBit.Handles.Notifications.Waker) is
        Closed : Boolean;
        pragma Unreferenced (Closed);
    begin
        if CuBit.Handles.Notifications.Valid (Target) then
            Ring_Waker (Target);
            Closed := CuBit.Handles.Notifications.Close (Target);
            Target := CuBit.Handles.Notifications.No_Waker;
        end if;
    end Stop_Waker;

    procedure Note_Press (Source : PE.Press_Source) is
    begin
        if Presses < Unsigned_64'Last then
            Presses := Presses + 1;
        end if;

        Last_Source := Source;
        Log.Info ("acpi: power-button presses= " & Image (Natural (Presses)) & " source=" & Source'Image);

        if Watch_Kept then
            Answer_Kept (Watch_Reply, Watch_Answer (Watch_Id, PE.Pressed));
            Watch_Kept := False;
        end if;

        Ring_Waker (Button_Watch_Waker);
    end Note_Press;

    --  Observer page 23 (ACPI_Power_Identity_Protocol): canonical namespace
    --  path of AC (index 0) or battery slot (1 .. 16) in 7-byte chunks.
    procedure Serve_Power_Identity (Request : M.Message; Answer : out M.Message) is
        use type ACPI_Source_Paths.Status;
        Stamp : constant ACPI_Protocol.Role_Tag := ACPI_Protocol.Role_Tag (Request.authorityTag);
        Words : M.MessageWords := [others => 0];
    begin
        if not ACPI_Protocol.Is_Observer (Stamp) then
            Words (0) := Denied_Outcome;
            Answer := Reply_Message (Reply_Error, Page_Words, Words);
            return;
        elsif Natural (Request.tag.length) /= Page_Words or else M.Flag_Byte (Request.tag) /= 0
          or else Request.tag.reserved /= 0
        then
            Words (0) := Malformed_Outcome;
            Answer := Reply_Message (Reply_Error, Page_Words, Words);
            return;
        end if;

        declare
            Index    : constant Unsigned_64 := Request.words (1);
            Offset   : constant Unsigned_64 := Request.words (2);
            Expected : constant Unsigned_64 := Request.words (3);
            Current  : Unsigned_64 := 0;
            Code     : PI.Result_Code := PI.Not_Ready;
            Total    : Unsigned_64 := 0;
            Chunk    : Unsigned_64 := 0;
            Path     : ACPI_Source_Paths.Path := ACPI_Source_Paths.Empty;
        begin
            if Index > PI.Maximum_Battery_Index then
                Code := PI.Index_Out_Of_Range;
            elsif Index = 0 then
                declare
                    View : constant PV.Snapshot := PS.Power;
                begin
                    Current := Unsigned_64 (View.Source.Revision);
                    if Current = 0 or else View.Source.Status = PV.Not_Ready then
                        Code := PI.Not_Ready;
                    elsif Expected /= Current then
                        Code := PI.Stale;
                    elsif View.Source.Status /= PV.Available then
                        Code := PI.Not_Ready;
                    else
                        Path := PS.AC_Path;
                        case Path.State is
                            when ACPI_Source_Paths.Unknown =>
                                Code := PI.Not_Ready;
                            when ACPI_Source_Paths.Too_Long =>
                                Code := PI.Too_Long;
                            when ACPI_Source_Paths.Known =>
                                if Offset > Unsigned_64 (Path.Length) then
                                    Code := PI.Bad_Offset;
                                else
                                    Code := PI.OK;
                                    Total := Unsigned_64 (Path.Length);
                                    Chunk := ACPI_Source_Paths.Chunk (Path, Offset);
                                end if;
                        end case;
                    end if;
                end;
            else
                declare
                    View : constant BV.View := PS.Batteries;
                    Slot : constant BV.Slot := BV.Slot (Index);
                begin
                    Current := Unsigned_64 (View.Revision);
                    if Current = 0 or else View.Status = PV.Not_Ready then
                        Code := PI.Not_Ready;
                    elsif Expected /= Current then
                        Code := PI.Stale;
                    elsif View.Status /= PV.Available or else Natural (Index) > Natural (View.Count) then
                        Code := PI.Index_Out_Of_Range;
                    else
                        Path := PS.Battery_Path (Slot);
                        case Path.State is
                            when ACPI_Source_Paths.Unknown =>
                                Code := PI.Not_Ready;
                            when ACPI_Source_Paths.Too_Long =>
                                Code := PI.Too_Long;
                            when ACPI_Source_Paths.Known =>
                                if Offset > Unsigned_64 (Path.Length) then
                                    Code := PI.Bad_Offset;
                                else
                                    Code := PI.OK;
                                    Total := Unsigned_64 (Path.Length);
                                    Chunk := ACPI_Source_Paths.Chunk (Path, Offset);
                                end if;
                        end case;
                    end if;
                end;
            end if;

            Words := [0 => Current,
                      1 => Unsigned_64 (PI.Result_Code'Enum_Rep (Code)),
                      2 => Total,
                      3 => Chunk];
            Answer := Reply_Message (Reply_OK, Page_Words, Words);
        end;
    end Serve_Power_Identity;

    procedure Serve_Battery_Page (Request : M.Message; Answer : out M.Message) is
        Stamp  : constant ACPI_Protocol.Role_Tag := ACPI_Protocol.Role_Tag (Request.authorityTag);
        Words  : M.MessageWords := [others => 0];
        Result : Battery_Pages.Reply;
    begin
        Battery_Pages.Dispatch
            (Server_State, Stamp,
             (Label => Request.tag.label, Length => Request.tag.length, Flags => M.Flag_Byte (Request.tag),
              Reserved => Request.tag.reserved,
              Data => Battery_Codec.Words (Request.words (0 .. 3))),
             Result, Read_Allowed => True);

        case Result.Status is
            when Battery_Pages.OK =>
                for I in 0 .. 3 loop
                    Words (I) := Unsigned_64 (Result.Data (I));
                end loop;
                Answer := Reply_Message (Reply_OK, Page_Words, Words);
            when Battery_Pages.Denied =>
                Words (0) := Denied_Outcome;
                Answer := Reply_Message (Reply_Error, Page_Words, Words);
            when Battery_Pages.Stale =>
                Words (0) := Stale_Outcome;
                Answer := Reply_Message (Reply_Error, Page_Words, Words);
            when Battery_Pages.Index_Out_Of_Range =>
                Words (0) := Range_Outcome;
                Answer := Reply_Message (Reply_Error, Page_Words, Words);
            when Battery_Pages.Malformed | Battery_Pages.Not_Handled =>
                Words (0) := Malformed_Outcome;
                Answer := Reply_Message (Reply_Error, Page_Words, Words);
        end case;
    end Serve_Battery_Page;

    --  A request: answered now (Answer, Now True) or kept.
    procedure Serve (From : M.Process_ID; Request : M.Message; Answer : out M.Message; Now : out Boolean) is
        Words  : M.MessageWords := [others => 0];
        Id     : constant Unsigned_64 := Request.words (PE.Request_Word);
        Label  : constant Unsigned_32 := Request.tag.label;
    begin
        Now := True;
        Answer := Reply_Message (Label, 0, Words);

        if Label not in Watch_Label | PE.Button_Watch then
            Discard_Offered (From);
        end if;

        if Label = Read_Metrics and then Request.words (0) = PI.Identity_Page then
            Serve_Power_Identity (Request, Answer);
            return;
        elsif Label = Read_Metrics and then Request.words (0) = ACPI_Battery_Observation_Protocol.Battery_Page then
            declare
                Stamp : constant ACPI_Protocol.Role_Tag := ACPI_Protocol.Role_Tag (Request.authorityTag);
            begin
                --  Demand read on an aged battery inventory: trigger a fresh
                --  AML pass and hold this reply until it publishes (bounded by
                --  one pass, ~60ms on real EC hardware), avoiding a transient
                --  Stale flicker on power.svc's Read_Now.
                if Ready and then not Demand_Kept
                  and then ACPI_Protocol.Is_Observer (Stamp)
                  and then Natural (Request.tag.length) = Page_Words
                  and then M.Flag_Byte (Request.tag) = 0
                  and then Request.tag.reserved = 0
                  and then Request.words (2) = 0
                  and then Request.words (3) = 0
                  and then Aged (PS.Batteries.Time, PV.Microseconds (Request.words (1)))
                  and then Keep (Demand_Reply)
                then
                    Demand_Kept := True;
                    Demand_Request := Request;
                    Demand_Generation := Unsigned_64 (PS.Generation);
                    PS.Want_Pass;
                    Now := False;
                    return;
                end if;
            end;

            Serve_Battery_Page (Request, Answer);
        elsif Label = Read_Metrics and then Request.words (0) in ACPI_Power_Observation_Protocol.Lid_Page
                                                                | ACPI_Power_Observation_Protocol.Source_Page
        then
            declare
                Stamp  : constant ACPI_Protocol.Role_Tag := ACPI_Protocol.Role_Tag (Request.authorityTag);
                Data   : Words_4 := [others => 0];
                Error  : Unsigned_64 := 0;
                Is_OK  : Boolean := False;
                Result : Power_Pages.Reply;
            begin
                Power_Pages.Dispatch
                    (Server_State, Stamp,
                     (Label => Label, Length => Request.tag.length, Flags => M.Flag_Byte (Request.tag),
                      Reserved => Request.tag.reserved,
                      Data => Power_Codec.Words (Request.words (0 .. 3))),
                     Result, Read_Allowed => True);

                case Result.Status is
                    when Power_Pages.OK =>
                        Is_OK := True;
                        Data := [for I in 0 .. 3 => Unsigned_64 (Result.Data (I))];
                    when Power_Pages.Denied => Error := Denied_Outcome;
                    when Power_Pages.Stale => Error := Stale_Outcome;
                    when Power_Pages.Malformed | Power_Pages.Not_Handled => Error := Malformed_Outcome;
                end case;

                if Is_OK then
                    for I in Data'Range loop
                        Words (I) := Data (I);
                    end loop;

                    Answer := Reply_Message (Reply_OK, Page_Words, Words);
                else
                    Words (0) := Error;
                    Answer := Reply_Message (Reply_Error, Page_Words, Words);
                end if;
            end;

        elsif Label = Watch_Label then
            Id_Of_Watch : declare
                Id        : constant Unsigned_64 := Request.words (0);
                Seen      : constant Unsigned_64 := Request.words (1);
                Gen       : constant Unsigned_64 := Unsigned_64 (PS.Generation);
                Got_Waker : Boolean := False;

                function Watch_Answer (Status : Watch_Status) return M.Message is
                    (Reply_Message (Watch_Label, Page_Words,
                                    [0 => Id, 1 => Unsigned_64 (PW.Status'Enum_Rep (Status)), 2 => Gen,
                                     3 => Watch_Schema]));
            begin
                if Id = 0 or else Natural (Request.tag.length) /= Page_Words then
                    Discard_Offered (From);
                    Answer := Watch_Answer (PW.Malformed);
                elsif Request.authorityTag /= Unsigned_64 (ACPI_Protocol.Observer_Tag) then
                    Discard_Offered (From);
                    Answer := Watch_Answer (PW.Denied);
                elsif Seen > Gen then
                    Discard_Offered (From);
                    Answer := Watch_Answer (PW.Future_Generation);
                elsif Seen < Gen then
                    Discard_Offered (From);
                    Answer := Watch_Answer (PW.Changed);
                elsif CuBit.Handles.IPC.Offers (Request) then
                    Accept_Watch_Waker (From, Power_Watch_Waker, Got_Waker);

                    if Got_Waker then
                        if Power_Watch_Kept then
                            Answer_Kept (Power_Watch_Reply,
                                         Reply_Message (Watch_Label, Page_Words,
                                                        [0 => Power_Watch_Id,
                                                         1 => Unsigned_64 (PW.Status'Enum_Rep (PW.Superseded)),
                                                         2 => Gen, 3 => Watch_Schema]));
                            Power_Watch_Kept := False;
                        end if;

                        Power_Watch_Waker_Seen := Seen;
                        Answer := Watch_Answer (PW.Superseded);
                    else
                        Answer := Watch_Answer (PW.Malformed);
                    end if;
                else
                    Stop_Waker (Power_Watch_Waker);

                    if Power_Watch_Kept then
                        Answer_Kept (Power_Watch_Reply,
                                     Reply_Message (Watch_Label, Page_Words,
                                                    [0 => Power_Watch_Id,
                                                     1 => Unsigned_64 (PW.Status'Enum_Rep (PW.Superseded)),
                                                     2 => Gen, 3 => Watch_Schema]));
                        Power_Watch_Kept := False;
                    end if;

                    if Keep (Power_Watch_Reply) then
                        Power_Watch_Kept := True;
                        Power_Watch_Id := Id;
                        Power_Watch_Seen := Seen;
                        Now := False;
                    else
                        Answer := Watch_Answer (PW.Unavailable);
                    end if;
                end if;
            end Id_Of_Watch;

        elsif Label = Read_Metrics then
            --  The observer's census (acpi-metrics-check): page 0, observer
            --  badge, 4 words. Other pages or callers are refused.
            if not ACPI_Protocol.Is_Observer (ACPI_Protocol.Role_Tag (Request.authorityTag)) then
                Words (0) := Denied_Outcome;
                Answer := Reply_Message (Reply_Error, Metrics_Words, Words);
            elsif Natural (Request.tag.length) /= Metrics_Words or else Request.words (0) /= 0
              or else M.Flag_Byte (Request.tag) /= 0 or else Request.tag.reserved /= 0
            then
                Words (0) := Malformed_Outcome;
                Answer := Reply_Message (Reply_Error, Metrics_Words, Words);
            else
                Words (0) := Metrics_Revision;
                Words (1) := (if Ready then Phase_Complete else Phase_Starting);
                Words (2) := Unsigned_64 (Tables_Captured);
                Words (3) := Unsigned_64 (Tables_Read);
                Answer := Reply_Message (Reply_OK, Metrics_Words, Words);
            end if;

        elsif Label = PE.Button_Watch then
            if Request.authorityTag /= PE.Authority_Tag then
                Discard_Offered (From);
                Answer := Watch_Answer (Id, PE.Not_Approved);
            elsif Id = 0 or else Natural (Request.tag.length) /= PE.Watch_Request_Words then
                Discard_Offered (From);
                Answer := Watch_Answer (Id, PE.Malformed);
            elsif Ready and then not Has_Button then
                Discard_Offered (From);
                Answer := Watch_Answer (Id, PE.No_Power_Button);
            elsif Presses > Request.words (PE.Seen_Word) then
                Discard_Offered (From);
                Answer := Watch_Answer (Id, PE.Pressed);
            elsif Presses < Request.words (PE.Seen_Word) then
                Discard_Offered (From);
                Answer := Watch_Answer (Id, PE.Counter_Reset);
            elsif CuBit.Handles.IPC.Offers (Request) then
                declare
                    Got_Waker : Boolean := False;
                begin
                    Accept_Watch_Waker (From, Button_Watch_Waker, Got_Waker);

                    if Got_Waker then
                        if Watch_Kept then
                            Answer_Kept (Watch_Reply, Watch_Answer (Watch_Id, PE.Superseded));
                            Watch_Kept := False;
                        end if;

                        Answer := Watch_Answer (Id, PE.Superseded);
                    else
                        Answer := Watch_Answer (Id, PE.Malformed);
                    end if;
                end;
            else
                Stop_Waker (Button_Watch_Waker);

                if Watch_Kept then
                    Answer_Kept (Watch_Reply, Watch_Answer (Watch_Id, PE.Superseded));
                    Watch_Kept := False;
                end if;

                if Keep (Watch_Reply) then
                    Watch_Kept := True;
                    Watch_Id := Id;
                    Now := False;
                else
                    Answer := Watch_Answer (Id, PE.Watch_Unavailable);
                end if;
            end if;

        elsif Label in PE.Prepare_To_Sleep | PE.Enter_Sleep_State then
            Words (PE.Reply_Request_Word) := Id;

            if Request.authorityTag /= PE.Authority_Tag then
                Words (1) :=
                    (if Label = PE.Prepare_To_Sleep then Unsigned_64 (PE.Prepare_Status'Enum_Rep (PE.Not_Approved))
                     else Unsigned_64 (PE.Enter_Status'Enum_Rep (PE.Enter_Not_Approved)));
            elsif Id = 0 or else Natural (Request.tag.length) /= PE.Sleep_Request_Words
              or else Request.words (PE.State_Word) /= Unsigned_64 (PE.Sleep_State'Enum_Rep (PE.S5))
              or else Request.words (PE.Confirm_Word) /= PE.Sleep_Confirmation
            then
                Words (1) :=
                    (if Label = PE.Prepare_To_Sleep then Unsigned_64 (PE.Prepare_Status'Enum_Rep (PE.Malformed))
                     else Unsigned_64 (PE.Enter_Status'Enum_Rep (PE.Enter_Malformed)));
            elsif Label = PE.Prepare_To_Sleep and then (not Ready or else Prepare_Kept) then
                Words (1) := Unsigned_64 (PE.Prepare_Status'Enum_Rep (PE.Not_Ready));
            elsif Label = PE.Prepare_To_Sleep then
                if Keep (Prepare_Reply) then
                    Prepare_Kept := True;
                    Prepare_Id := Id;
                    Prepared := False;
                    ACPI_Server.Sleep.Begin_Prepare (5);
                    Now := False;
                    return;
                end if;

                Words (1) := Unsigned_64 (PE.Prepare_Status'Enum_Rep (PE.Not_Ready));
            elsif not Prepared then
                Words (1) := Unsigned_64 (PE.Enter_Status'Enum_Rep (PE.Not_Prepared));
            else
                declare
                    Entered : Boolean;
                begin
                    Prepared := False;
                    Log.Info ("acpi: entering S5");
                    ACPI_Server.Sleep.Enter (Entered);
                    Words (1) := Unsigned_64 (PE.Enter_Status'Enum_Rep (PE.Write_Refused));
                end;
            end if;

            Answer := Reply_Message
                (Label, (if Label = PE.Prepare_To_Sleep then PE.Prepare_Reply_Words else PE.Enter_Reply_Words), Words);
        end if;
    end Serve;

    --  The preparation, once its methods ran.
    procedure Finish_Prepare (Result : ACPI_Server.Sleep.Preparation) is
        Words : M.MessageWords := [others => 0];
    begin
        Prepared := Result = ACPI_Server.Sleep.Ready;
        Words (PE.Reply_Request_Word) := Prepare_Id;
        Words (PE.Prepare_Status_Word) := Unsigned_64
            (PE.Prepare_Status'Enum_Rep (if Prepared then PE.Prepared else PE.No_Sleep_Package));
        Words (PE.Sleep_Types_Word) :=
            (if Prepared then ACPI_Server.Sleep.Type_A_Of + ACPI_Server.Sleep.Type_B_Of * 256 else 0);
        Log.Info ("acpi: prepare S5 " & Result'Image & " types=" & Hex (Words (PE.Sleep_Types_Word)));
        Answer_Kept (Prepare_Reply, Reply_Message (PE.Prepare_To_Sleep, PE.Prepare_Reply_Words, Words));
        Prepare_Kept := False;
    end Finish_Prepare;

    ---------------------------------------------------------------------------
    --  Events.
    ---------------------------------------------------------------------------

    --  The device table's entry for a node with ID (a Notify's source).
    function Is_Device (Node : ACPI_Server.Core.Node_Index; Id : String) return Boolean is
    begin
        for I in 1 .. ACPI_Server.Devices.Count loop
            if ACPI_Server.Devices.Get (I).Node = Node then
                return ACPI_Server.Devices.Has (ACPI_Server.Devices.Get (I), Id);
            end if;
        end loop;

        return False;
    end Is_Device;

    Button_Notify : constant := 16#80#;
    Intel_Power   : constant := 16#CE#;

    --  The fixed events one SCI brought, for its log line.
    type Fixed_Seen is record
        Power : Boolean := False;
        Sleep : Boolean := False;
    end record;

    function Image (Seen : Fixed_Seen) return String is
        ((if Seen.Power then "PWRBTN " else "") & (if Seen.Sleep then "SLPBTN " else ""));

    --  Takes the events' records (Fixed: the fixed events among them).
    procedure Drain_Events (Fixed : in out Fixed_Seen) is
        Item  : ACPI_Server.Events.Event;
        Found : Boolean;
    begin
        loop
            ACPI_Server.Events.Take_Event (Item, Found);
            exit when not Found;

            case Item.Kind is
                when ACPI_Server.Events.Power_Button =>
                    Fixed.Power := True;
                    Note_Press (PE.Fixed_Event);
                when ACPI_Server.Events.Sleep_Button =>
                    Fixed.Sleep := True;
                when ACPI_Server.Events.Notify =>
                    if PS.Is_Source (Item.Node) then
                        PS.Want_Pass;   --  a lid, adapter or battery changed
                    end if;

                    if Item.Value = Button_Notify and then Is_Device (Item.Node, "PNP0C0C") then
                        Note_Press (PE.Control_Method);
                    elsif Item.Value = Intel_Power and then Is_Device (Item.Node, "INTC1070") then
                        Note_Press (PE.Intel_HID);
                    end if;
            end case;
        end loop;
    end Drain_Events;

    ---------------------------------------------------------------------------
    --  The loop.
    ---------------------------------------------------------------------------

    type Phase is (Starting, Building, Routing, Bridging, Offering, Arming, Serving);

    --  A name segment's four characters (trailing underscores kept).
    use type AML.Name_Segment;

    Byte_Range : constant := 256;

    function Segment_Text (Name : AML.Name_Segment) return String is
        (Character'Val (Natural (Name mod Byte_Range)) & Character'Val (Natural (Name / Byte_Range mod Byte_Range))
         & Character'Val (Natural (Name / Byte_Range ** 2 mod Byte_Range))
         & Character'Val (Natural (Name / Byte_Range ** 3 mod Byte_Range)));

    ---------------------------------------------------------------------------
    --  The Devices role (CuBit.ACPI_Devices): devmgr pulls what startup
    --  observed. acpi.svc never calls devmgr (a leaf server): it wakes
    --  devmgr's waker when the setup state changes, and answers devmgr's
    --  calls, writing each fact into the memory devmgr lends with the call.
    ---------------------------------------------------------------------------

    package DV renames CuBit.ACPI_Devices;
    use type DV.Phase;
    use type DV.GPIO_State;
    use type DV.Status;
    package HB renames ACPI_Server.Host_Bridges;
    package GP renames GPIO_Bootstrap_Payload;
    package HP renames HID_Offer_Payload;
    package HS renames ACPI_Host_Bridge_Snapshot;

    Devices_Waker   : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;
    Setup_Phase     : DV.Phase := DV.Starting;
    Setup_Generation : Unsigned_64 := 0;
    GPIO_State      : DV.GPIO_State := DV.None;
    GPIO_Deadline   : CuBit.Foundation.Milliseconds := 0;
    Bridges_Ready   : Boolean := False;
    Offers_Ready    : Boolean := False;

    --  The setup state changed: a new generation, and devmgr is woken.
    procedure Note_Setup (Phase_Now : DV.Phase) is
        Ignore : Unsigned_64;
    begin
        Setup_Phase := Phase_Now;
        Setup_Generation := Setup_Generation + 1;

        if CuBit.Handles.Notifications.Valid (Devices_Waker) then
            Ignore := CuBit.Handles.Notifications.Wake (Devices_Waker);
        end if;
    end Note_Setup;

    function Devices_Reply (Label : Unsigned_32; Length : Natural; Id : Unsigned_64; State : DV.Status;
                            Third : Unsigned_64 := 0) return M.Message is
        (Reply_Message (Label, Length, [DV.Reply_Request_Word => Id,
                                        DV.Status_Word        => Unsigned_64 (DV.Status'Enum_Rep (State)),
                                        DV.Length_Word        => Third,
                                        others                => 0]));

    --  Writes Bytes into the memory From lent with the request (Written:
    --  the whole of it fitted and was written).
    generic
        Op : CA.Op_Kind;
        type Byte_Array is array (Natural range <>) of Unsigned_8;
        Max_Bytes : Natural;
        with procedure Fill (Into : out Byte_Array; Length : out Natural; Done : out Boolean);
    procedure Write_Loan (From : M.Process_ID; Length : out Natural; Result : out DV.Status);

    procedure Write_Loan (From : M.Process_ID; Length : out Natural; Result : out DV.Status) is
        Mem    : CuBit.Handles.Memory_Objects.Memory;
        Base   : System.Address;
        Mapped : Unsigned_64;
        OK     : Boolean;
    begin
        Length := 0;
        if not CuBit.Foundation.Needs_Loan (CA.Contract (Op).Loan) then
            Result := DV.Malformed;
            return;
        end if;
        CuBit.Memory_Loans.Map_Offered
          (From, Unsigned_64 (Max_Bytes),
           Writable     => CuBit.Foundation.Loan_Writable (CA.Contract (Op).Loan),
           Mem          => Mem,
           Base         => Base,
           Mapped_Bytes => Mapped,
           OK           => OK);

        if not OK then
            Result := DV.Malformed;   --  no loan, or one too small
            return;
        end if;

        declare
            --  SEC-025: own write-only output into a loan devmgr made for this call; acpi.svc never reads it.
            Window : Byte_Array (0 .. Max_Bytes - 1) with Import, Address => Base;
            Done   : Boolean;
        begin
            Fill (Window, Length, Done);
            Result := (if Done then DV.OK else DV.Copy_Failed);
        end;

        CuBit.Memory_Loans.Close_Mapped (Mem);
    end Write_Loan;

    Wanted_Offer  : Natural := 0;
    Wanted_Bridge : Natural := 0;

    procedure Fill_GPIO (Into : out GP.Byte_Array; Length : out Natural; Done : out Boolean) is
        Item : constant GP.Request := ACPI_Server.GPIO_Admission.Described_Request;
    begin
        Into := [others => 0];
        Length := GP.Encoded_Length (Item.Spans);
        GP.Encode (Item, Into (0 .. Length - 1));
        Done := True;
    end Fill_GPIO;

    procedure Fill_Offer (Into : out HP.Byte_Array; Length : out Natural; Done : out Boolean) is
        Item : constant HP.Request := ACPI_Server.HID_Offers.Offer (Wanted_Offer);
    begin
        Into := [others => 0];
        Length := 0;
        Done := HP.Valid (Item);

        if Done then
            Length := HP.Encoded_Length (Item);
            HP.Encode (Item, Into (0 .. Length - 1));
        end if;
    end Fill_Offer;

    type Snapshot_Bytes is array (Natural range <>) of Unsigned_8;

    procedure Fill_Bridge (Into : out Snapshot_Bytes; Length : out Natural; Done : out Boolean) is
        use type HS.Outcome;
        I      : constant HB.Root_Index := Wanted_Bridge;
        Items  : HS.W.Rows (1 .. HB.Rows_Of (I));
        Source : HS.Bytes (1 .. HB.Source_Of (I));
        Bytes  : constant Natural := HS.Header_Bytes + Items'Length * HS.Row_Bytes + Source'Length;
    begin
        Into := [others => 0];
        Length := 0;
        Done := False;

        if Bytes > Into'Length then
            return;
        end if;

        for R in Items'Range loop
            Items (R) := HB.Row (I, R);
        end loop;

        for B in Source'Range loop
            Source (B) := HB.Source_Byte (I, B);
        end loop;

        declare
            Packet : HS.Bytes (1 .. Bytes);
            Result : HS.Report;
        begin
            HS.Encode (HB.Header (I), Items, Source, Packet, Result);

            if Result.Status = HS.Done then
                for K in Packet'Range loop
                    Into (Into'First + K - 1) := Unsigned_8 (Packet (K));
                end loop;

                Length := Bytes;
                Done := True;
            end if;
        end;
    end Fill_Bridge;

    procedure Write_GPIO   is new Write_Loan (CA.Op_Devices_Read_GPIO, GP.Byte_Array, GP.Max_Payload_Bytes, Fill_GPIO);
    procedure Write_Offer  is new Write_Loan (CA.Op_Devices_Read_HID_Offer, HP.Byte_Array, HP.Max_Payload_Bytes, Fill_Offer);
    procedure Write_Bridge is new Write_Loan (CA.Op_Devices_Read_Host_Bridge, Snapshot_Bytes, DV.Max_Bridge_Bytes, Fill_Bridge);

    --  A Devices-role request (its label in CuBit.ACPI_Devices' block).
    function Is_Devices_Request (Label : Unsigned_32) return Boolean is
        (Label in DV.Subscribe | DV.Setup_Status | DV.Read_GPIO | DV.Release_GPIO | DV.Read_HID_Offer
                | DV.Read_Host_Bridge);

    procedure Serve_Devices (From : M.Process_ID; Request : M.Message; Answer : out M.Message) is
        Label  : constant Unsigned_32 := Request.tag.label;
        Id     : constant Unsigned_64 := Request.words (DV.Request_Word);
        Length : constant Natural := Natural (Request.tag.length);
        Index  : constant Unsigned_64 := Request.words (DV.Index_Word);
        Wrote  : Natural;
        Result : DV.Status;
    begin
        if Request.authorityTag /= DV.Authority_Tag then
            Discard_Offered (From);
            Answer := Devices_Reply (Label, DV.Reply_Words, Id, DV.Not_Approved);
            return;
        elsif Id = 0
          or else Length /= (if Label in DV.Release_GPIO | DV.Read_HID_Offer | DV.Read_Host_Bridge
                             then DV.Indexed_Words else DV.Request_Words)
        then
            Discard_Offered (From);
            Answer := Devices_Reply (Label, DV.Reply_Words, Id, DV.Malformed);
            return;
        end if;

        if Label = DV.Subscribe then
            declare
                Max_Offered : constant := 2;
                Taken       : constant CuBit.Handles.IPC.Received_Handles :=
                    CuBit.Handles.IPC.Take_Offered (From, Max_Offered);
                Accepted    : CuBit.Handles.IPC.Accepted_Waker;
                Ignore      : Boolean;
                Ignore_C    : CuBit.Handles.IPC.Close_Result;
                pragma Unreferenced (Ignore, Ignore_C);
            begin
                Result := DV.Malformed;

                if Taken.Count = 1 then
                    Accepted := CuBit.Handles.IPC.Accept_Waker (CuBit.Handles.IPC.Carried_At (Taken, 1));

                    if Accepted.OK then
                        if CuBit.Handles.Notifications.Valid (Devices_Waker) then
                            Ignore := CuBit.Handles.Notifications.Close (Devices_Waker);
                        end if;

                        Devices_Waker := Accepted.Value;
                        Result := DV.OK;
                        Log.Info ("acpi: devmgr subscribed to the setup state");
                    else
                        Ignore_C := CuBit.Handles.IPC.Close (CuBit.Handles.IPC.Carried_At (Taken, 1));
                    end if;
                else
                    for K in 1 .. Taken.Count loop
                        Ignore_C := CuBit.Handles.IPC.Close (CuBit.Handles.IPC.Carried_At (Taken, K));
                    end loop;
                end if;

                Answer := Devices_Reply (Label, DV.Reply_Words, Id, Result);
            end;
            return;
        end if;

        if Label /= DV.Read_GPIO and then Label /= DV.Read_HID_Offer and then Label /= DV.Read_Host_Bridge then
            Discard_Offered (From);
        end if;

        case Label is
            when DV.Setup_Status =>
                Answer := Reply_Message
                    (Label, DV.Status_Reply_Words,
                     [DV.Reply_Request_Word => Id,
                      DV.Status_Word        => Unsigned_64 (DV.Status'Enum_Rep (DV.OK)),
                      DV.State_Word         =>
                          DV.Pack (Setup_Phase, GPIO_State,
                                   (if Offers_Ready then ACPI_Server.HID_Offers.Count else 0),
                                   (if Bridges_Ready then HB.Count else 0)),
                      DV.Generation_Word    => Setup_Generation]);

            when DV.Read_GPIO =>
                if GPIO_State = DV.None or else not ACPI_Server.GPIO_Admission.Described then
                    Discard_Offered (From);
                    Answer := Devices_Reply (Label, DV.Read_Reply_Words, Id, DV.Not_Ready);
                else
                    Write_GPIO (From, Wrote, Result);
                    Answer := Devices_Reply (Label, DV.Read_Reply_Words, Id, Result, Unsigned_64 (Wrote));
                end if;

            when DV.Release_GPIO =>
                if GPIO_State /= DV.Described or else not DV.Valid_Answer (Index) then
                    Answer := Devices_Reply (Label, DV.Reply_Words, Id,
                                             (if GPIO_State /= DV.Described then DV.Not_Ready else DV.Malformed));
                else
                    Log.Info ("acpi: stage gpio-admission "
                              & (if Index = Unsigned_64 (DV.GPIO_Answer'Enum_Rep (DV.Admitted)) then "ADMITTED"
                                 else "REFUSED") & " (devmgr)");
                    GPIO_State := DV.Released;
                    Answer := Devices_Reply (Label, DV.Reply_Words, Id, DV.OK);
                end if;

            when DV.Read_HID_Offer =>
                if not Offers_Ready or else Index = 0 or else Index > Unsigned_64 (ACPI_Server.HID_Offers.Count) then
                    Discard_Offered (From);
                    Answer := Devices_Reply (Label, DV.Read_Reply_Words, Id, DV.Not_Ready);
                else
                    Wanted_Offer := Natural (Index);
                    Write_Offer (From, Wrote, Result);
                    Answer := Devices_Reply (Label, DV.Read_Reply_Words, Id, Result, Unsigned_64 (Wrote));
                end if;

            when DV.Read_Host_Bridge =>
                if not Bridges_Ready or else Index = 0 or else Index > Unsigned_64 (HB.Count) then
                    Discard_Offered (From);
                    Answer := Devices_Reply (Label, DV.Read_Reply_Words, Id, DV.Not_Ready);
                else
                    Wanted_Bridge := Natural (Index);
                    Write_Bridge (From, Wrote, Result);
                    Answer := Devices_Reply (Label, DV.Read_Reply_Words, Id, Result, Unsigned_64 (Wrote));
                end if;

            when others =>
                Answer := Devices_Reply (Label, DV.Reply_Words, Id, DV.Malformed);
        end case;
    end Serve_Devices;

    --  The GPIO step: described, devmgr woken; startup goes on once devmgr
    --  released it, or the wait ran out (logged).
    procedure Advance_GPIO (Now : CuBit.Foundation.Milliseconds) is
    begin
        if not ACPI_Server.GPIO_Admission.Ready then
            return;
        end if;

        if GPIO_State = DV.None then
            GPIO_State := DV.Described;
            GPIO_Deadline := Now + CuBit.Foundation.Milliseconds (DV.GPIO_Release_Budget_Milliseconds);
            Note_Setup (DV.GPIO_Waiting);
            Log.Info ("acpi: stage gpio-described (devmgr to read and release it)");
        elsif GPIO_State = DV.Described and then Now >= GPIO_Deadline then
            GPIO_State := DV.Released;
            Log.Warning ("acpi: the GPIO controller was not released by devmgr in time; device _INI goes on");
        end if;

        if GPIO_State = DV.Released then
            ACPI_Server.GPIO_Admission.Release;
            Note_Setup (DV.Initializing);
        end if;
    end Advance_GPIO;

    --  The PCI interrupt routes (_PIC (1), _PRT, link devices): each, then
    --  the stage's line.
    procedure Log_Routes is
        package R renames ACPI_Server.Interrupt_Routes;
        Pins       : constant array (R.Pin_Number) of Character := "ABCD";
        Unresolved : Natural := 0;

        function Name (Node : ACPI_Server.Core.Node_Index) return String is
            (Segment_Text (ACPI_Server.Machine.Names.Name_Of (X.Data.Space, Node)));
    begin
        for I in 1 .. R.Count loop
            declare
                Item : constant R.Route := R.Get (I);
            begin
                if not Item.Resolved then
                    Unresolved := Unresolved + 1;
                end if;

                Log.Info ("acpi: PCI route " & Name (Item.Bridge) & " dev=" & Image (Natural (Item.Device)) & " INT"
                          & Pins (Item.Pin)
                          & (if Item.Link = ACPI_Server.Core.No_Node then "" else " link=" & Name (Item.Link))
                          & (if Item.Resolved
                             then " gsi=" & Image (Natural (Item.GSI)) & (if Item.Edge then " edge" else " level")
                                  & (if Item.Active_Low then " low" else " high")
                             else " unresolved"));
            end;
        end loop;

        Log.Info ("acpi: stage pci-routes ok routes=" & Image (R.Count) & " unresolved=" & Image (Unresolved)
                  & " dropped=" & Image (R.Dropped));
    end Log_Routes;

    Now_Phase  : Phase := Starting;
    Grant      : CuBit.ACPI_Windows.Grant;
    SCI        : RT.IRQ_Handle := RT.No_IRQ_Handle;
    Interrupts : Natural := 0;
    Enabled    : Boolean := False;
    Last_Ran   : Boolean := False;

    procedure Init_ACPI (OK : out Boolean) is
        Status : X.Status;
    begin
        Now_Phase  := Starting;
        Grant      := Startup.Hardware;
        SCI        := RT.No_IRQ_Handle;
        Interrupts := 0;
        Enabled    := False;
        Last_Ran   := False;

        Log.Info ("acpi: stage service-start ok new-core");

        Log.Info ("acpi: stage hardware-config ok io=" & Image (Grant.IO_Used)
                  & " mem=" & Image (Grant.Memory_Used)
                  & " sci=" & (if Grant.SCI.Present then Image (Natural (Grant.SCI.Vector)) else "none")
                  & " pool=" & (if Grant.Pool.Present then "1" else "0"));

        if Grant.Pool.Present then
            Log.Info ("acpi: platform-register pool held (launch grant)");
        end if;

        X.Initialize (Status);
        Load_Tables;
        ACPI_Server.GPIO_Admission.Start (Epoch => M.To_Word (M.Own_Process));
        Configure_Fixed;
        Configure_CMOS;
        Platform.Enable_ACPI (Tries => 1_000, Enabled => Enabled);
        Log.Info ("acpi: stage acpi-mode " & (if Enabled then "ok" else "fail"));
        OK := True;
    end Init_ACPI;

    procedure On_ACPI_Registered is
    begin
        Log.Info ("acpi: stage registration ok");
    end On_ACPI_Registered;

    procedure Quiesce_ACPI is
    begin
        if Watch_Kept then
            Answer_Kept (Watch_Reply, Watch_Answer (Watch_Id, PE.Stopping));
            Watch_Kept := False;
        end if;

        if Power_Watch_Kept then
            Answer_Kept (Power_Watch_Reply,
                         Reply_Message (Watch_Label, Page_Words,
                                        [0 => Power_Watch_Id,
                                         1 => Unsigned_64 (PW.Status'Enum_Rep (PW.Stopping)),
                                         2 => Unsigned_64 (PS.Generation), 3 => Watch_Schema]));
            Power_Watch_Kept := False;
        end if;

        if Prepare_Kept then
            Answer_Kept (Prepare_Reply,
                         Reply_Message (PE.Prepare_To_Sleep, PE.Prepare_Reply_Words,
                                        [PE.Reply_Request_Word  => Prepare_Id,
                                         PE.Prepare_Status_Word => Unsigned_64
                                             (PE.Prepare_Status'Enum_Rep (PE.Not_Ready)),
                                         others                 => 0]));
            Prepare_Kept := False;
        end if;

        if Demand_Kept then
            Answer_Kept (Demand_Reply,
                         Reply_Message (Reply_Error, Page_Words, [0 => Stale_Outcome, others => 0]));
            Demand_Kept := False;
        end if;

        Stop_Waker (Button_Watch_Waker);
        Stop_Waker (Power_Watch_Waker);
        Stop_Waker (Devices_Waker);
        RT.Close_IRQ (SCI);

        Log.Info ("acpi: stop");
        Log.Info ("acpi: stage stop ok QUIESCENT");
        CuBit.Log.Flush;
    end Quiesce_ACPI;

    procedure Tick_ACPI
      (Now  : CuBit.Foundation.Milliseconds;
       Done : in out Boolean)
    is
        pragma Unreferenced (Done);
        Finished    : Boolean;
        Preparation : ACPI_Server.Sleep.Preparation;
        Rebuild     : Boolean;
    begin
        --  The SCI.
        if RT.Is_IRQ_Open (SCI) and then RT.Poll_IRQ (SCI) /= 0 then
            Interrupts := Interrupts + 1;
            ACPI_Server.Events.Handle_SCI;

            declare
                Fixed    : Fixed_Seen;
                Gpe_Text : String (1 .. 128) := [others => ' '];
                Gpe_Len  : Natural := 0;
            begin
                Drain_Events (Fixed);

                for G in ACPI_Server.Events.Gpe_Number loop
                    if ACPI_Server.Events.Last_SCI_Gpe_Fired (G) then
                        declare
                            Tag : constant String := Hex (Unsigned_64 (G)) & " ";
                        begin
                            if Gpe_Len + Tag'Length <= Gpe_Text'Length then
                                Gpe_Text (Gpe_Len + 1 .. Gpe_Len + Tag'Length) := Tag;
                                Gpe_Len := Gpe_Len + Tag'Length;
                            end if;
                        end;
                    end if;
                end loop;

                Log.Info ("acpi: SCI" & Interrupts'Image & " fixed=[" & Image (Fixed)
                          & "] gpe=[" & Gpe_Text (1 .. Gpe_Len) & "]");
            end;

            declare
                Ack : constant CuBit.Handles.Lines.Acknowledgement :=
                    CuBit.Handles.Lines.Acknowledge (Grant.SCI.Line, Grant.SCI.Vector);
                pragma Unreferenced (Ack);
            begin
                null;
            end;
        end if;

        --  The service's own work.
        case Now_Phase is
            when Starting =>
                ACPI_Server.Startup.Advance (Finished);
                Advance_GPIO (Now);

                if Finished then
                    Log.Info ("acpi: stage aml-startup ok");

                    if Setup_Phase = CuBit.ACPI_Devices.Starting then
                        Note_Setup (CuBit.ACPI_Devices.Initializing);   --  no GPIO controller
                    end if;

                    ACPI_Server.Devices.Rebuild;
                    Now_Phase := Building;
                end if;

            when Building =>
                ACPI_Server.Devices.Advance (Finished);

                if Finished then
                    Has_Button := (Have_FADT and then (FADT.Flags and PWR_BUTTON_Flag) = 0);

                    for I in 1 .. ACPI_Server.Devices.Count loop
                        Has_Button := Has_Button
                            or else ACPI_Server.Devices.Has (ACPI_Server.Devices.Get (I), "PNP0C0C")
                            or else ACPI_Server.Devices.Has (ACPI_Server.Devices.Get (I), "INTC1070");
                    end loop;

                    Log.Info ("acpi: stage devices ok count=" & Image (ACPI_Server.Devices.Count));
                    ACPI_Server.Interrupt_Routes.Start;
                    Now_Phase := Routing;
                end if;

            when Routing =>
                ACPI_Server.Interrupt_Routes.Advance (Finished);

                if Finished then
                    Log_Routes;
                    ACPI_Server.Host_Bridges.Start;
                    Now_Phase := Bridging;
                end if;

            when Bridging =>
                ACPI_Server.Host_Bridges.Advance (Finished);

                if Finished then
                    Bridges_Ready := True;
                    Log.Info ("acpi: stage host-bridges ok roots=" & Image (ACPI_Server.Host_Bridges.Count));
                    ACPI_Server.HID_Offers.Start (Epoch => M.To_Word (M.Own_Process));
                    Note_Setup (CuBit.ACPI_Devices.Offering);
                    Now_Phase := Offering;
                end if;

            when Offering =>
                ACPI_Server.HID_Offers.Advance (Finished);

                if Finished then
                    Offers_Ready := True;
                    Log.Info ("acpi: stage hid-offers ok offers=" & Image (ACPI_Server.HID_Offers.Count));
                    Note_Setup (CuBit.ACPI_Devices.Complete);   --  device setup ran to its end
                    Now_Phase := Arming;
                end if;

            when Arming =>
                ACPI_Server.Events.Arm (Finished);

                if Finished then
                    if Grant.SCI.Present then
                        SCI := RT.Open_IRQ (Grant.SCI.Line);
                    end if;

                    --  The events' statuses are clear now (Arm): the line
                    --  is unmasked, in case it fired before it was bound
                    --  (a level line the kernel masked stays so until
                    --  acknowledged).
                    if not RT.Is_IRQ_Open (SCI) then
                        Log.Warning ("acpi: SCI unavailable");
                    elsif not CuBit.Handles.Lines.Acknowledge (Grant.SCI.Line, Grant.SCI.Vector).Accepted then
                        Log.Info ("acpi: SCI first acknowledgement not taken (the line was not masked)");
                    end if;

                    Log.Info ("acpi: SCI armed line=" & Image (Natural (Grant.SCI.Vector)) & " pm1a="
                              & Hex (Block_Base (ACPI_FADT.PM1A_Event)) & " gpe0="
                              & Hex (Block_Base (ACPI_FADT.GPE0)) & "+"   --  its status bytes
                              & Image (Platform.Length_Of (Platform.GPE0_Block) / 2));
                    Log.Info ("acpi: acpi_mode=" & (if Enabled then "ON" else "OFF") & " acpi_mode_switch="
                              & (if Have_FADT and then FADT.SMI_Command /= 0 then "SMI" else "NONE")
                              & (if Has_Button then " fixed=[POWER_BUTTON]" else " fixed=[]"));
                    Ready := True;
                    if not Has_Button then
                        Ring_Waker (Button_Watch_Waker);
                    end if;
                    PS.Discover;   --  the lid, adapter and batteries; a first pass
                    Now_Phase := Serving;
                end if;

            when Serving =>
                ACPI_Server.Events.Advance;
                ACPI_Server.Power_Sources.Advance;

                if PS.Power.Lid.Status = PV.Available
                  and then (not Last_Lid_Known or else PS.Power.Lid.Value.State /= Last_Lid_State)
                then
                    Last_Lid_Known := True;
                    Last_Lid_State := PS.Power.Lid.Value.State;
                    Log.Info ("acpi: lid " & PS.Power.Lid.Value.State'Image);
                end if;

                if Demand_Kept and then (Unsigned_64 (PS.Generation) > Demand_Generation or else not PS.Busy) then
                    declare
                        Demand_Answer : M.Message;
                    begin
                        Serve_Battery_Page (Demand_Request, Demand_Answer);
                        Answer_Kept (Demand_Reply, Demand_Answer);
                        Demand_Kept := False;
                    end;
                end if;

                --  A pass published: the kept power-source watch learns it.
                if Power_Watch_Kept and then Unsigned_64 (PS.Generation) > Power_Watch_Seen then
                    Answer_Kept (Power_Watch_Reply,
                                 Reply_Message (Watch_Label, Page_Words,
                                                [0 => Power_Watch_Id,
                                                 1 => Unsigned_64 (PW.Status'Enum_Rep (PW.Changed)),
                                                 2 => Unsigned_64 (PS.Generation), 3 => Watch_Schema]));
                    Power_Watch_Kept := False;
                end if;

                if CuBit.Handles.Notifications.Valid (Power_Watch_Waker)
                  and then Unsigned_64 (PS.Generation) > Power_Watch_Waker_Seen
                then
                    Power_Watch_Waker_Seen := Unsigned_64 (PS.Generation);
                    Ring_Waker (Power_Watch_Waker);
                end if;

                declare
                    Fixed : Fixed_Seen;
                begin
                    Drain_Events (Fixed);   --  Notify records from GPE and EC methods
                end;

                ACPI_Server.Events.Take_Rebuild (Rebuild);

                if Rebuild then
                    ACPI_Server.Devices.Rebuild;
                end if;

                ACPI_Server.Devices.Advance (Finished);

                if Prepare_Kept then
                    ACPI_Server.Sleep.Advance (Preparation);

                    if Preparation /= ACPI_Server.Sleep.Preparing then
                        Finish_Prepare (Preparation);
                    end if;
                end if;
        end case;

        ACPI_Server.Routes.Advance;
        X.Step (Fuel, Last_Ran);
        Platform.Poll;
    end Tick_ACPI;

    procedure Handle_ACPI_Request
      (From    : M.Process_ID;
       Request : M.Message;
       Done    : in out Boolean)
    is
        pragma Unreferenced (Done);
        Answer     : M.Message;
        Answer_Now : Boolean;
    begin
        if Is_Devices_Request (Request.tag.label) then
            Serve_Devices (From, Request, Answer);
            RT.Send_Reply (From, Answer);
        else
            Serve (From, Request, Answer, Answer_Now);
            if Answer_Now then
                RT.Send_Reply (From, Answer);
            end if;
        end if;
    end Handle_ACPI_Request;

    procedure Before_Sleep_ACPI
      (Skip_Sleep  : out Boolean;
       From        : out M.Process_ID;
       Request     : out M.Message;
       Got_Request : out Boolean;
       Done        : in out Boolean)
    is
        pragma Unreferenced (Done);
        Should_Sleep : constant Boolean :=
          (not Last_Ran)
          and then ((Now_Phase = Starting and then GPIO_State = DV.Described)
                    or else (Now_Phase = Serving
                             and then (not PS.Busy
                                       or else X.Next_Wake /= Unsigned_64'Last
                                       or else Platform.Next_Poll /= Unsigned_64'Last)));
    begin
        Skip_Sleep  := not Should_Sleep;
        From        := M.No_Process;
        Request     := M.NULL_MESSAGE;
        Got_Request := False;
    end Before_Sleep_ACPI;

    function Next_Deadline_ACPI
      (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
    is
        Ticks_Per_Millisecond : constant := 10_000;
    begin
        if Now_Phase = Starting and then GPIO_State = DV.Described then
            return GPIO_Deadline;
        elsif Now_Phase = Serving then
            declare
                Next : constant Unsigned_64 := Unsigned_64'Min (X.Next_Wake, Platform.Next_Poll);
            begin
                if Next = Unsigned_64'Last then
                    return RT.Wait_Forever_Ms;
                else
                    declare
                        Clock_Now : constant Unsigned_64 := Platform.Read_Timer;
                        Delta_Ms  : constant Unsigned_64 :=
                          Unsigned_64'Max
                            (1,
                             (if Next > Clock_Now then (Next - Clock_Now) / Ticks_Per_Millisecond
                              else 0));
                    begin
                        if CuBit.Foundation.Milliseconds (Delta_Ms) > RT.Wait_Forever_Ms - Now then
                            return RT.Wait_Forever_Ms;
                        end if;
                        return Now + CuBit.Foundation.Milliseconds (Delta_Ms);
                    end;
                end if;
            end;
        else
            return RT.Wait_Forever_Ms;
        end if;
    end Next_Deadline_ACPI;

    package ACPI_Service is new CuBit.Foundation.Service
      (Service_Role              => CuBit.Foundation.Role_ID (M.DRIVER_ACPI),
       Max_Carried_Handles       => 2,
       Route_Console_To_Logstore => True,
       Enable_Main_Wake          => False,
       Deliver_Control_Events    => False,
       Init                      => Init_ACPI,
       On_Registered             => On_ACPI_Registered,
       Handle_Request            => Handle_ACPI_Request,
       Tick                      => Tick_ACPI,
       Next_Deadline             => Next_Deadline_ACPI,
       Quiesce                   => Quiesce_ACPI,
       Use_Before_Request_Tick   => True,
       Before_Sleep              => Before_Sleep_ACPI);

    procedure Run (Stopped : out Boolean) is
    begin
        ACPI_Service.Run (Startup.Registration);
        Stopped := RT.Stop_Requested;
    end Run;

end ACPI_Server_Native;
