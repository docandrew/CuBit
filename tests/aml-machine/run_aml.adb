-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Hosted runner for the AML core: loads one AML table, runs its
-- module-level code and MN00, and reports in the ASLTS corpus runner's
-- format, so tests/acpi-aslts-corpus and tests/aml-bench can drive it.
--
-- The core is instantiated here at run time, with capacities computed from
-- the table's size, as a service does.
--
-- Output lines:
--   ASLTS_RECORD <record text>   one per RP0P status record, in order
--   ASLTS_RESULT <json>          exactly one, the payload outcome
-------------------------------------------------------------------------------
pragma Ada_2022;

with Ada.Command_Line;
with Ada.Containers.Hashed_Maps;
with Ada.Exceptions;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Text_IO;

with ACPI_FADT.Transactions;
with Acpiexec_Tables;
with AML;
with AML.Core;
with AML.Core.Machine;
with AML.Exceptions;

procedure Run_AML is

    package Streams renames Ada.Streams.Stream_IO;

    use type Streams.Count;
    use type Ada.Streams.Stream_Element_Offset;
    use type Ada.Real_Time.Time;
    use type AML.Word;
    use type AML.Byte;
    use type AML.Name_Segment;

    Minimum_Table_Bytes : constant := 36;
    Maximum_Table_Bytes : constant := 64 * 1024 * 1024;

    --  Opcode budget for module-level code and for MN00 (ASLTS's biggest
    --  collections run hundreds of millions of steps).
    --  Steps an evaluation runs a turn before the runner gives it another;
    --  a runaway While ends by its deadline (Loop_Timeout), not by this.
    Fuel : constant Natural := 1_000_000;

    --  asltsrun runs acpiexec with -to 60: a While times out after 60 s.
    Loop_Timeout : constant := 60;

    --  Region waits taken up in a row before the runner gives up on a
    --  provider that stays Busy.
    Region_Retry_Limit : constant := 100_000;

    Record_Length_Limit : constant := 4_096;

    Started : constant Ada.Real_Time.Time := Ada.Real_Time.Clock;

    --  100 ns ticks since the runner started.
    Ticks_Per_Second : constant := 10_000_000;

    function Clock return AML.Word is
        (AML.Word (Long_Long_Integer (Ada.Real_Time.To_Duration (Ada.Real_Time.Clock - Started) * Ticks_Per_Second)));

    ---------------------------------------------------------------------------
    --  Operation regions: a sparse byte memory per address space, as
    --  acpiexec simulates them. Unwritten bytes read as zero.
    ---------------------------------------------------------------------------

    type Cell is record
        Space   : AML.Byte;
        Address : AML.Word;
    end record;

    function Hash (Item : Cell) return Ada.Containers.Hash_Type is
        (Ada.Containers.Hash_Type'Mod (Item.Address * 16#9E37_79B9# + AML.Word (Item.Space)));

    package Memories is new Ada.Containers.Hashed_Maps
        (Key_Type => Cell, Element_Type => AML.Byte, Hash => Hash, Equivalent_Keys => "=");

    Memory : Memories.Map;

    --  A test space that waits, as an EC does: every other access to it is
    --  answered Busy (nothing done), the next one Done. The space beside it
    --  reads, at the same address, how many accesses were really done there,
    --  so a fixture can see that none was done twice.
    Waiting_Space : constant AML.Byte := 16#99#;
    Counting_Space : constant AML.Byte := 16#9A#;

    package Counts is new Ada.Containers.Hashed_Maps
        (Key_Type => Cell, Element_Type => Natural, Hash => Hash, Equivalent_Keys => "=");

    Performed : Counts.Map;
    Refuse_Next : Boolean := True;

    --  Busy for every other access to the waiting space.
    function Busy_Now (Space : AML.Byte) return Boolean is
    begin
        if Space /= Waiting_Space then
            return False;
        end if;

        Refuse_Next := not Refuse_Next;
        return not Refuse_Next;
    end Busy_Now;

    procedure Count (Space : AML.Byte; Address : AML.Word) is
    begin
        if Space = Waiting_Space then
            Performed.Include
                ((Space, Address),
                 (if Performed.Contains ((Space, Address)) then Performed.Element ((Space, Address)) else 0) + 1);
        end if;
    end Count;

    --  The FACS Global Lock, as firmware might hold it: Lock_Mode at
    --  address 0 of space 0x9B (0, the default, as acpiexec's: always free;
    --  1: always held by firmware; 2: held every other time it is taken);
    --  takes, releases and whether it is held read at addresses 1, 2 and 3.
    Lock_Space    : constant AML.Byte := 16#9B#;
    Lock_Mode     : AML.Word := 0;
    Lock_Takes    : AML.Word := 0;
    Lock_Releases : AML.Word := 0;
    Lock_Held     : Boolean  := False;
    Lock_Refuse   : Boolean  := False;

    --  acpiexec has a handler for every space.
    function Has_Handler (Space : AML.Byte) return Boolean is
        pragma Unreferenced (Space);
    begin
        return True;
    end Has_Handler;

    procedure Global_Lock (Take : Boolean; Outcome : out AML.Region_Outcome) is
    begin
        if not Take then
            Lock_Releases := Lock_Releases + 1;
            Lock_Held := False;
            Outcome := AML.Done;
            return;
        end if;

        Lock_Refuse := (case Lock_Mode is when 0 => False, when 1 => True, when others => not Lock_Refuse);

        if Lock_Refuse then
            Outcome := AML.Busy;
        else
            Lock_Takes := Lock_Takes + 1;
            Lock_Held := True;
            Outcome := AML.Done;
        end if;
    end Global_Lock;

    procedure Read_Region
        (Who        : AML.Execution_Index;
         Region     : Natural;
         Generation : AML.Word;   --  the region's node: unused here
         Space   : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Outcome : out AML.Region_Outcome)
    is
        Octets : constant Positive := ACPI_FADT.Transactions.Octets (Width);
        Found  : Memories.Cursor;
        pragma Unreferenced (Who, Region, Generation);   --  no route or retry needed here
    begin
        Datum := 0;

        if Busy_Now (Space) then
            Outcome := AML.Busy;
            return;
        elsif Space = Lock_Space then
            Datum := (case Address is
                          when 0 => Lock_Mode, when 1 => Lock_Takes, when 2 => Lock_Releases,
                          when 3 => (if Lock_Held then 1 else 0), when others => 0);
            Outcome := AML.Done;
            return;
        elsif Space = Counting_Space then
            Datum := AML.Word (if Performed.Contains ((Waiting_Space, Address))
                               then Performed.Element ((Waiting_Space, Address)) else 0);
            Outcome := AML.Done;
            return;
        end if;

        for I in reverse 0 .. Octets - 1 loop
            Found := Memory.Find ((Space, Address + AML.Word (I)));
            Datum := Datum * 256 + (if Memories.Has_Element (Found) then AML.Word (Memories.Element (Found)) else 0);
        end loop;

        Count (Space, Address);
        Outcome := AML.Done;
    end Read_Region;

    procedure Write_Region
        (Who        : AML.Execution_Index;
         Region     : Natural;
         Generation : AML.Word;   --  the region's node: unused here
         Space   : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : AML.Word;
         Outcome : out AML.Region_Outcome)
    is
        Rest : AML.Word := Datum;
        pragma Unreferenced (Who, Region, Generation);   --  no route or retry needed here
    begin
        if Busy_Now (Space) then
            Outcome := AML.Busy;
            return;
        elsif Space = Lock_Space then
            if Address = 0 then
                Lock_Mode := Datum;
            end if;

            Outcome := AML.Done;
            return;
        end if;

        for I in 0 .. ACPI_FADT.Transactions.Octets (Width) - 1 loop
            Memory.Include ((Space, Address + AML.Word (I)), AML.Byte (Rest mod 256));
            Rest := Rest / 256;
        end loop;

        Count (Space, Address);
        Outcome := AML.Done;
    end Write_Region;

    procedure Debug_Output (Text : String) is
    begin
        Ada.Text_IO.Put_Line ("ACPI Debug:  """ & Text & """");
    end Debug_Output;

    procedure Report_Fatal (Kind : AML.Byte; Code : AML.Word; Argument : AML.Word) is
    begin
        Ada.Text_IO.Put_Line ("ACPI Fatal: type" & Kind'Image & " code" & Code'Image & " argument" & Argument'Image);
    end Report_Fatal;

    function Supports_Interface (Name : String) return Boolean is
        pragma Unreferenced (Name);
    begin
        return False;
    end Supports_Interface;

    function Image (Value : Natural) return String is
        (Ada.Strings.Fixed.Trim (Value'Image, Ada.Strings.Left));

    function Escape (Text : String) return String is
        Copy : String := Text;
    begin
        for I in Copy'Range loop
            if Copy (I) = '"' or else Copy (I) = '\' or else Character'Pos (Copy (I)) < 32 then
                Copy (I) := ' ';
            end if;
        end loop;

        return Copy;
    end Escape;

    procedure Emit (Status, Phase, Reason : String; Records, Passed, Failed, Skipped : Natural := 0) is
    begin
        Ada.Text_IO.Put_Line
            ("ASLTS_RESULT {""status"":""" & Status & """,""phase"":""" & Phase &
             """,""reason"":""" & Escape (Reason) & """,""records"":" & Image (Records) &
             ",""passed"":" & Image (Passed) & ",""failed"":" & Image (Failed) &
             ",""skipped"":" & Image (Skipped) & "}");
    end Emit;

    File : Streams.File_Type;

    --  Room in the code arena beyond the file for acpiexec's own tables.
    Extra_Code_Bytes : constant Natural :=
        Acpiexec_Tables.Local_Dsdt'Length + Acpiexec_Tables.Ssdt1'Length + Acpiexec_Tables.Ssdt2'Length
        + Acpiexec_Tables.Oem1'Length + Acpiexec_Tables.Oemx'Length;

    Usage        : constant String := "usage: run_aml [--error-method] [--test-tables] [--threads N] TABLE.aml";
    Error_Method : Boolean := False;
    Test_Tables  : Boolean := False;

    --  acpiexec's thr,N,1 (asltsrun's mt_* cases): N executions each call
    --  MN00 (N, id, index) once.
    Max_Threads : constant := 32;

    subtype Thread_Count is Positive range 1 .. Max_Threads;

    Threads : Thread_Count := 1;

begin
    --  run_aml [--error-method] [--test-tables] TABLE.aml. --error-method
    --  routes exceptions through \_ERR, as acpiexec does for ASLTS;
    --  --test-tables also loads the SSDTs acpiexec -el installs.
    if Ada.Command_Line.Argument_Count = 0 then
        Emit ("BLOCKED", "harness", Usage);
        return;
    end if;

    declare
        I : Positive := 1;
    begin
        while I < Ada.Command_Line.Argument_Count loop
            if Ada.Command_Line.Argument (I) = "--error-method" then
                Error_Method := True;
            elsif Ada.Command_Line.Argument (I) = "--test-tables" then
                Test_Tables := True;
            elsif Ada.Command_Line.Argument (I) = "--threads" and then I + 1 < Ada.Command_Line.Argument_Count then
                I := I + 1;
                Threads := Thread_Count'Value (Ada.Command_Line.Argument (I));
            else
                Emit ("BLOCKED", "harness", Usage);
                return;
            end if;

            I := I + 1;
        end loop;
    end;

    Streams.Open (File, Streams.In_File, Ada.Command_Line.Argument (Ada.Command_Line.Argument_Count));

    declare
        Size : constant Streams.Count := Streams.Size (File);
    begin
        if Size < Minimum_Table_Bytes or else Size > Maximum_Table_Bytes then
            Emit ("BLOCKED", "harness", "table size outside harness bound");
            return;
        end if;

        declare
            Length : constant Positive := Positive (Size);

            package Core is new AML.Core
                (Object_Count     => Positive'Min (AML.Object_Capacity'Last, Length * 4 + 65_536),
                 Node_Count       => Positive'Min (AML.Node_Capacity'Last, Length + 4_096),
                 Byte_Granules    => Positive'Min (AML.Granule_Capacity'Last, Length * 2 + 4_096),
                 Element_Granules => Positive'Min (AML.Granule_Capacity'Last, Length / 2 + 4_096),
                 Code_Bytes       => Length + Extra_Code_Bytes);

            package Machines is new Core.Machine
                (Pending_Depth => 4_096,
                 Block_Depth   => 4_096,
                 Call_Depth    => 256,
                 Notice_Depth  => 256,
                 Executions    => AML.Execution_Id (Max_Threads),
                 Global_Lock   => Global_Lock,
                 Has_Handler   => Has_Handler,
                 Read_Timer    => Clock,
                 Read_Region   => Read_Region,
                 Write_Region  => Write_Region,
                 Debug_Output  => Debug_Output,
                 Report_Fatal       => Report_Fatal,
                 Supports_Interface => Supports_Interface);

            use type AML.Exceptions.Exception_Kind;
            use type AML.Value_Kind;

            type Data_Access is access Machines.Data_State;
            type Context_Access is access Machines.Execution;

            D      : constant Data_Access := new Machines.Data_State;
            C      : constant Context_Access := new Machines.Execution;
            Table  : Machines.Text.Byte_String (1 .. Length);
            Raw    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Length));
            Last   : Ada.Streams.Stream_Element_Offset;
            Status : Machines.Status;
            Item   : Core.Value;
            Node   : Core.Node_Index;
            Installed : Core.Object_Index;   --  acpiexec's installed tables: LoadTable finds them by name
            None   : constant Machines.Arg_Values := [others => Core.Uninitialized_Value];

            Records, Passed, Failed, Skipped : Natural := 0;

            --  "\_SB_.PCI0" or "MN00" as name segments from the root.
            function Path (Text : String) return Machines.Segment_List is
                Start : constant Positive := (if Text (Text'First) = '\' then Text'First + 1 else Text'First);
                Count : constant Natural := (Text'Last - Start + 2) / 5;
                List  : Machines.Segment_List (1 .. Count);
                At_Position : Positive;
            begin
                for I in List'Range loop
                    At_Position := Start + (I - 1) * 5;
                    List (I) := AML.Name_Segment (Character'Pos (Text (At_Position)))
                        + AML.Name_Segment (Character'Pos (Text (At_Position + 1))) * 16#100#
                        + AML.Name_Segment (Character'Pos (Text (At_Position + 2))) * 16#1_0000#
                        + AML.Name_Segment (Character'Pos (Text (At_Position + 3))) * 16#100_0000#;
                end loop;

                return List;
            end Path;

            function Status_Name (Item : Machines.Status) return String is
                (if Item = AML.Exceptions.AML_Loop_Timeout then "TIMEOUT" else "UNSUPPORTED");

            --  The status, and for Unsupported the opcode the machine refused.
            function Reason (Item : Machines.Status) return String is
                 (AML.Exceptions.Name (Item)
                 & (if Item = AML.Exceptions.Not_Implemented then " opcode" & Natural'Image (C.Fault) else ""));

            --  Takes every waiting Notify, as the service would, and shows it
            --  as acpiexec's notify handler does.
            procedure Drain_Notices is
                Node  : Core.Node_Index;
                Value : AML.Word;
                Found : Boolean;
            begin
                loop
                    Machines.Take_Notice (D.all, Node, Value, Found);
                    exit when not Found;
                    Ada.Text_IO.Put_Line
                        ("ACPI Notify: node" & Node'Image & " value" & Value'Image);
                end loop;
            end Drain_Notices;

            --  Gives the evaluation turns until it ends. While a Sleep, Stall,
            --  Wait or Acquire has it blocked, waits for its wake time first. Like acpiexec's AcpiOsStall
            --  (usleep), this host sleeps for a Stall too rather than spin,
            --  and ASLTS's Stall timings assume that overshoot. With one
            --  evaluation at a time nothing else can signal an Event, so a
            --  wait with no deadline ends the run (AE_TIME).
            procedure Finish (Item : in out Core.Value; Result : in out Machines.Status) is
                Wake    : AML.Word;
                Forever : Boolean;   --  blocked with no deadline before this turn
                Retries : Natural := 0;   --  region waits taken up in a row
            begin
                while Result = AML.Exceptions.Ok and then not Machines.Idle (C.all) loop
                    --  A Notify waiting for room goes on once these are taken.
                    Drain_Notices;
                    Forever := False;

                    if Machines.Blocked (C.all) and then not Machines.On_Region (C.all) then
                        --  (This host's waiting space is ready at once.)
                        Wake := Machines.Wake_Time (C.all);
                        Forever := Wake = AML.Word'Last;

                        if not Forever then
                            delay until Started + Ada.Real_Time.To_Time_Span (Duration (Wake) / Ticks_Per_Second);
                        end if;
                    end if;

                    Machines.Release (D.all, Item);
                    Machines.Resume (D.all, C.all, Fuel, Item, Result);

                    --  Still blocked for ever after a turn: nothing here can
                    --  ever release it.
                    if Forever and then Machines.Blocked (C.all) and then not Machines.On_Region (C.all)
                      and then Machines.Wake_Time (C.all) = AML.Word'Last
                    then
                        Result := AML.Exceptions.Time;
                    end if;

                    --  A provider that stays Busy (firmware never letting the
                    --  lock go) ends the run, as nothing here would free it.
                    Retries := (if Machines.On_Region (C.all) then Retries + 1 else 0);

                    if Retries > Region_Retry_Limit then
                        Result := AML.Exceptions.Time;
                    end if;
                end loop;

                Drain_Notices;
            end Finish;

            --  Runs MN00 (Threads, id, index) in Threads executions over the
            --  one namespace, as acpiexec's thr command does under ACPICA's
            --  interpreter lock: an execution runs until it blocks or ends
            --  (a Stall spins in place, as AcpiOsStall does with the lock
            --  held), then the next ready one runs. When every one is
            --  blocked the runner sleeps until the earliest wake time; when
            --  none can ever wake, that is a deadlock (AE_TIME). Status is
            --  the first failure.
            procedure Run_Threads (Node : Core.Node_Id; Status : out Machines.Status) is
                type Execution_Array is array (Thread_Count range <>) of Context_Access;
                type Value_Array is array (Thread_Count range <>) of Core.Value;
                type Status_Array is array (Thread_Count range <>) of Machines.Status;

                Runs     : constant Execution_Array (1 .. Threads) := [others => new Machines.Execution];
                Results  : Value_Array (1 .. Threads) := [others => Core.Uninitialized_Value];
                Outcomes : Status_Array (1 .. Threads) := [others => AML.Exceptions.Ok];
                Args     : Machines.Arg_Values := [others => Core.Uninitialized_Value];
                Wake     : AML.Word;
                Moved    : Boolean;
                Rounds   : Natural := 0;   --  rounds over every execution

                --  Runs execution I until it blocks (not in a Stall) or ends.
                procedure Turn (I : Thread_Count) is
                begin
                    while Outcomes (I) = AML.Exceptions.Ok and then not Machines.Idle (Runs (I).all) loop
                        if Machines.Blocked (Runs (I).all) then
                            exit when not Machines.Spinning (Runs (I).all);
                            delay until Started + Ada.Real_Time.To_Time_Span
                                (Duration (Machines.Wake_Time (Runs (I).all)) / Ticks_Per_Second);
                        end if;

                        Machines.Release (D.all, Results (I));
                        Machines.Resume (D.all, Runs (I).all, Fuel, Results (I), Outcomes (I));
                    end loop;
                end Turn;
            begin
                for I in Runs'Range loop
                    Runs (I).Id := AML.Execution_Id (I);
                    Args (0) := (Kind => AML.Integer_Kind, Number => AML.Word (Threads), others => <>);
                    Args (1) := (Kind => AML.Integer_Kind, Number => AML.Word (I), others => <>);
                    Args (2) := (Kind => AML.Integer_Kind, Number => AML.Word (I - 1), others => <>);
                    Machines.Evaluate (D.all, Runs (I).all, Node, Args, 3, Fuel, Results (I), Outcomes (I));
                    Turn (I);
                end loop;

                loop
                    Drain_Notices;
                    Moved := False;
                    Wake := AML.Word'Last;
                    Rounds := Rounds + 1;

                    --  Providers that stay Busy end the run (nothing here frees them).
                    if Rounds > Region_Retry_Limit * Max_Threads then
                        Outcomes (Outcomes'First) := AML.Exceptions.Time;
                        exit;
                    end if;

                    for I in Runs'Range loop
                        if Outcomes (I) = AML.Exceptions.Ok and then not Machines.Idle (Runs (I).all) then
                            Machines.Release (D.all, Results (I));
                            Machines.Resume (D.all, Runs (I).all, Fuel, Results (I), Outcomes (I));

                            if not Machines.Blocked (Runs (I).all) or else Machines.On_Region (Runs (I).all) then
                                Moved := True;
                                Turn (I);
                            elsif Outcomes (I) = AML.Exceptions.Ok then
                                Wake := AML.Word'Min (Wake, Machines.Wake_Time (Runs (I).all));
                            end if;
                        end if;
                    end loop;

                    exit when (for all I in Runs'Range =>
                                   Outcomes (I) /= AML.Exceptions.Ok or else Machines.Idle (Runs (I).all));

                    if not Moved then
                        if Wake = AML.Word'Last then
                            Outcomes (Outcomes'First) := AML.Exceptions.Time;
                            exit;
                        end if;

                        delay until Started + Ada.Real_Time.To_Time_Span (Duration (Wake) / Ticks_Per_Second);
                    end if;
                end loop;

                Drain_Notices;
                Status := AML.Exceptions.Ok;

                for I in Runs'Range loop
                    if Status = AML.Exceptions.Ok then
                        Status := Outcomes (I);
                    end if;

                    Machines.Release (D.all, Results (I));
                end loop;
            end Run_Threads;

            --  The tables installed to load, in order.
            Most_Tables   : constant := 64;
            To_Load       : array (1 .. Most_Tables) of Core.Object_Index := [others => Core.No_Object];
            To_Load_Count : Natural := 0;

            --  Installs a table to load later.
            procedure Install (Bytes : Machines.Text.Byte_String; Result : out Machines.Status) is
                Rebased : constant Machines.Text.Byte_String (1 .. Bytes'Length) := Bytes;
                Handle  : Core.Object_Index;
            begin
                if To_Load_Count = Most_Tables then
                    Result := AML.Exceptions.No_Memory;
                    return;
                end if;

                Machines.Install_Table (D.all, Rebased, Handle, Result);

                if Result = AML.Exceptions.Ok then
                    To_Load_Count := To_Load_Count + 1;
                    To_Load (To_Load_Count) := Handle;
                end if;
            end Install;

            --  Loads an installed table and runs its module-level code to the end.
            procedure Load (Handle : Core.Object_Index; Result : out Machines.Status) is
                Module_Result : Core.Value := Core.Uninitialized_Value;
            begin
                Machines.Load_Installed (D.all, C.all, Handle, Fuel, Result);
                Finish (Module_Result, Result);
                Machines.Release (D.all, Module_Result);
            end Load;

            function Bytes_Of (Table : Acpiexec_Tables.Table_Bytes) return Machines.Text.Byte_String is
                Result : Machines.Text.Byte_String (1 .. Table'Length);
            begin
                for I in Table'Range loop
                    Result (I - Table'First + 1) := Table (I);
                end loop;

                return Result;
            end Bytes_Of;

            --  An integer-valued name, or 0 if absent.
            function Integer_Of (Name : String) return AML.Word is
                Found  : constant Core.Node_Index := Machines.Find (D.all, Path (Name));
                Held   : Core.Value;
                Result : Machines.Status;
                Number : AML.Word := 0;
            begin
                if Found = Core.No_Node then
                    return 0;
                end if;

                Machines.Evaluate (D.all, C.all, Found, None, 0, Fuel, Held, Result);
                Finish (Held, Result);

                if Result = AML.Exceptions.Ok and then Held.Kind = AML.Integer_Kind then
                    Number := Held.Number;
                end if;

                Machines.Release (D.all, Held);
                return Number;
            end Integer_Of;

            procedure Read_Records is
                Stored  : constant AML.Word := Integer_Of ("RMRC");
                Found   : constant Core.Node_Index := Machines.Find (D.all, Path ("RP0P"));
                Package_Value : Core.Value;
                Result  : Machines.Status;
                Element : Core.Value;
                Length  : Natural;
            begin
                if Found = Core.No_Node then
                    return;
                end if;

                Machines.Evaluate (D.all, C.all, Found, None, 0, Fuel, Package_Value, Result);
                Finish (Package_Value, Result);

                if Result /= AML.Exceptions.Ok or else Package_Value.Kind /= AML.Package_Kind then
                    Machines.Release (D.all, Package_Value);
                    return;
                end if;

                for I in 0 .. Natural (AML.Word'Min (Stored, 65_536)) - 1 loop
                    exit when I >= Machines.Pool.Element_Count (D.Objects, Package_Value.Object);
                    Element := Machines.Pool.Element_At (D.Objects, Package_Value.Object, I);

                    if Element.Kind = AML.String_Kind and then Element.Object /= Core.No_Object then
                        Length := Natural'Min (Machines.Pool.Byte_Length (D.Objects, Element.Object),
                                               Record_Length_Limit);

                        declare
                            Text : String (1 .. Length);
                        begin
                            for J in 0 .. Length - 1 loop
                                Text (J + 1) := Character'Val
                                    (Machines.Pool.Byte_At
                                        (D.Objects.Bytes.Data, D.Objects.Records (Element.Object).Bytes, J));
                            end loop;

                            Ada.Text_IO.Put_Line ("ASLTS_RECORD " & Escape (Text));
                            Records := Records + 1;

                            if Ada.Strings.Fixed.Index (Text, ":PASS:") > 0 then
                                Passed := Passed + 1;
                            elsif Ada.Strings.Fixed.Index (Text, ":FAIL:") > 0 then
                                Failed := Failed + 1;
                            elsif Ada.Strings.Fixed.Index (Text, ":SKIPPED:") > 0 then
                                Skipped := Skipped + 1;
                            end if;
                        end;
                    end if;
                end loop;

                Machines.Release (D.all, Package_Value);
            end Read_Records;

        begin
            Streams.Read (File, Raw, Last);
            Streams.Close (File);

            for I in Table'Range loop
                Table (I) := AML.Byte (Raw (Ada.Streams.Stream_Element_Offset (I)));
            end loop;

            Machines.Initialize (D.all, Status);
            Machines.Set_Loop_Timeout (D.all, Loop_Timeout);

            if Status /= AML.Exceptions.Ok then
                Emit ("BLOCKED", "harness", "machine capacities too small: " & Reason (Status));
                return;
            end if;

            if Error_Method then
                Machines.Enable_Error_Method (D.all);
            end if;

            --  Every table in the file, one after another, as acpiexec loads
            --  a file iasl compiled from several DefinitionBlocks; and before
            --  them, when none is a DSDT, acpiexec's own empty one, which
            --  also sets the integer width ("Use the local DSDT").
            declare
                Header_Bytes  : constant := 36;
                Length_Offset : constant := 4;
                DSDT          : constant Machines.Text.Byte_String (1 .. 4) :=
                    [Character'Pos ('D'), Character'Pos ('S'), Character'Pos ('D'), Character'Pos ('T')];

                --  The length of the table at Start, or 0 if none fits there.
                function Size_At (Start : Positive) return Natural is
                    Size : Natural := 0;
                begin
                    if Table'Last - Start + 1 < Header_Bytes then
                        return 0;
                    end if;

                    for I in reverse 0 .. 3 loop
                        Size := Size * 256 + Natural (Table (Start + Length_Offset + I));
                    end loop;

                    return (if Size < Header_Bytes or else Size > Table'Last - Start + 1 then 0 else Size);
                end Size_At;

                use type Machines.Text.Byte_String;

                Start    : Positive := Table'First;
                Size     : Natural;
                Has_DSDT : Boolean := False;
            begin
                loop
                    Size := Size_At (Start);
                    exit when Size = 0;
                    Has_DSDT := Has_DSDT or else Table (Start .. Start + 3) = DSDT;
                    exit when Start + Size > Table'Last;
                    Start := Start + Size;
                end loop;

                --  As acpiexec: every table is installed (its XSDT) before
                --  any loads, so module-level code finds them all (a
                --  DataTableRegion over SSDT1); then each loads in order.
                if not Has_DSDT then
                    Install (Bytes_Of (Acpiexec_Tables.Local_Dsdt), Status);
                end if;

                Start := Table'First;

                while Status = AML.Exceptions.Ok loop
                    Size := Size_At (Start);
                    exit when Size = 0;
                    Install (Table (Start .. Start + Size - 1), Status);
                    exit when Start + Size > Table'Last;
                    Start := Start + Size;
                end loop;
            end;

            --  As acpiexec -el: its two test SSDTs load after the DSDT.
            if Test_Tables and then Status = AML.Exceptions.Ok then
                Install (Bytes_Of (Acpiexec_Tables.Ssdt1), Status);
            end if;

            if Test_Tables and then Status = AML.Exceptions.Ok then
                Install (Bytes_Of (Acpiexec_Tables.Ssdt2), Status);
            end if;

            for I in 1 .. To_Load_Count loop
                exit when Status /= AML.Exceptions.Ok;
                Load (To_Load (I), Status);
            end loop;

            --  And OEM1 and OEMX, installed for LoadTable to find, not loaded.
            if Test_Tables and then Status = AML.Exceptions.Ok then
                Machines.Install_Table (D.all, Bytes_Of (Acpiexec_Tables.Oem1), Installed, Status);
            end if;

            if Test_Tables and then Status = AML.Exceptions.Ok then
                Machines.Install_Table (D.all, Bytes_Of (Acpiexec_Tables.Oemx), Installed, Status);
            end if;

            if Status /= AML.Exceptions.Ok then
                Emit (Status_Name (Status), "module", Reason (Status));
                return;
            end if;

            --  The namespace is initialized, as acpiexec's AcpiInitializeObjects
            --  leaves it before MN00 runs.
            Machines.Set_Initialized (D.all);
            Node := Machines.Find (D.all, Path ("MN00"));

            if Node = Core.No_Node then
                Emit ("BLOCKED", "entry", "payload has no MN00 entry");
                return;
            end if;

            if Threads = 1 then
                Machines.Evaluate (D.all, C.all, Node, None, 0, Fuel, Item, Status);
                Finish (Item, Status);
            else
                Run_Threads (Node, Status);
            end if;

            Read_Records;

            declare
                Errors : constant AML.Word := Integer_Of ("ERRS");
            begin
                if Status /= AML.Exceptions.Ok then
                    Emit (Status_Name (Status), "MN00", Reason (Status), Records, Passed, Failed,
                          Skipped);
                elsif Errors /= 0 or else Failed /= 0
                  or else (Item.Kind = AML.Integer_Kind and then Item.Number /= 0)
                then
                    Emit ("FAIL", "report", "assertion errors or nonzero MN00", Records, Passed, Failed, Skipped);
                elsif Records = 0 then
                    Emit ("BLOCKED", "report", "no status records");
                else
                    Emit ("PASS", "report", "MN00 and ERRS zero; no FAIL record", Records, Passed, Failed, Skipped);
                end if;
            end;

            Machines.Release (D.all, Item);
        end;
    end;

exception
    when E : others =>
        Ada.Text_IO.Put_Line
            ("ASLTS_RESULT {""status"":""BLOCKED"",""phase"":""harness"",""reason"":""harness exception " &
             Escape (Ada.Exceptions.Exception_Name (E) & " " & Ada.Exceptions.Exception_Message (E)) & """}");
end Run_AML;
