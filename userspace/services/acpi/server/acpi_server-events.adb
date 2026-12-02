-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's events (see the spec for the rules, ACPICA's).
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Exceptions;
with ACPI_Server.Walks;

package body ACPI_Server.Events
    with SPARK_Mode,
         Refined_State => (Event_State => (Gpes, Fired_In_SCI, Gpe1_First, Fixed_Power, Fixed_Sleep, Fixed_Lock,
                                           Arming, Prw_At, Prw_Waiting, Running, Running_Gpe, Ring, Ring_Head,
                                           Ring_Count, Lost_Count, Rebuild, EC_Node, Has_EC_Gpe, EC_Gpe, EC_Wanted,
                                           EC_Running, EC_Held))
is

    use type AML.Byte;
    use type AML.Value_Kind;
    use type AML.Exceptions.Exception_Kind;
    use type Executions.Slot_Index;
    use type ACPI_Server_Platform.Event_Block;

    package Platform renames ACPI_Server_Platform;
    package Names renames Walks.Names;

    ---------------------------------------------------------------------------
    --  The hardware's bits (ACPI 6.5, 4.8.3.1: PM1 status and enable).
    ---------------------------------------------------------------------------

    Bits_Per_Byte : constant := 8;

    --  PM1 status and enable bits (ACPI 6.5, 4.8.3.1), in the 16-bit register.
    Global_Lock_Bit  : constant AML.Word := 16#0020#;   --  GBL_STS/GBL_EN: bit 5
    Power_Button_Bit : constant AML.Word := 16#0100#;   --  PWRBTN: bit 8
    Sleep_Button_Bit : constant AML.Word := 16#0200#;   --  SLPBTN: bit 9
    PM1_All_Bits     : constant AML.Word := 16#FFFF#;
    All_Bits         : constant AML.Byte := 16#FF#;

    --  Notify values that change what devices there are (ACPI 6.5, 5.6.6).
    Bus_Check    : constant AML.Word := 0;
    Device_Check : constant AML.Word := 1;

    ---------------------------------------------------------------------------
    --  The state.
    ---------------------------------------------------------------------------

    type Gpe_State is record
        Method  : Core.Node_Index := Core.No_Node;
        Edge    : Boolean := False;
        Wake    : Boolean := False;
        Enabled : Boolean := False;
        Pending : Boolean := False;   --  fired, its method not yet started
    end record;

    type Gpe_Table is array (Gpe_Number) of Gpe_State;
    type Gpe_Mask is array (Gpe_Number) of Boolean with Pack;

    Gpes         : Gpe_Table := [others => (others => <>)];
    Fired_In_SCI : Gpe_Mask := [others => False];
    Gpe1_First : Gpe_Number := 0;

    Fixed_Power : Boolean := False;
    Fixed_Sleep : Boolean := False;
    Fixed_Lock  : Boolean := False;

    type Arm_Phase is (Unarmed, Methods, Wake_Scan, EC_Scan, Enabling, Armed);

    Arming      : Arm_Phase := Unarmed;
    Prw_At      : Devices.Device_Count := 0;   --  devices whose _PRW was read
    Prw_Waiting : Executions.Slot_Index := Executions.No_Slot;

    Running     : Executions.Slot_Index := Executions.No_Slot;
    Running_Gpe : Gpe_Number := 0;

    --  The Embedded Controller's events (ACPI 6.5, 12.3.5, 12.11): its GPE
    --  (its _GPE, an integer) fires; QR_EC says which event; the EC
    --  device's _Qxx runs; again until the EC has none, as Linux's EC
    --  driver, which takes the GPE as edge.
    EC_Node    : Core.Node_Index := Core.No_Node;
    Has_EC_Gpe : Boolean := False;
    EC_Gpe     : Gpe_Number := 0;
    EC_Wanted  : Boolean := False;   --  a query to make
    EC_Running : Executions.Slot_Index := Executions.No_Slot;   --  a _Qxx running
    EC_Held    : AML.Byte := 0;   --  a query the EC answered whose _Qxx has not started (0: none)

    Ring_Size : constant := 256;

    subtype Ring_Index is Natural range 0 .. Ring_Size - 1;
    subtype Ring_Count_Type is Natural range 0 .. Ring_Size;

    type Ring_Array is array (Ring_Index) of Event;

    Ring       : Ring_Array := [others => (others => <>)];
    Ring_Head  : Ring_Index := 0;
    Ring_Count : Ring_Count_Type := 0;
    Lost_Count : Natural := 0;
    Rebuild    : Boolean := False;

    ---------------------------------------------------------------------------
    --  GPE registers.
    ---------------------------------------------------------------------------

    --  GPEs a block holds: 8 per status byte, half the block status.
    function Block_Gpes (Which : Platform.Event_Block) return Natural is
        (Platform.Length_Of (Which) / 2 * Bits_Per_Byte)
        with Global => (Input => Platform.Hardware);

    --  Where GPE Number is (Found False: in no block).
    procedure Locate
        (Number : Gpe_Number;
         Which  : out Platform.Event_Block;
         Index  : out Natural;
         Found  : out Boolean)
        with Global => (Input => (Platform.Hardware, Gpe1_First)),
             Post   => (if Found then Index < Platform.Length_Of (Which) / 2 * Bits_Per_Byte)
    is
    begin
        Which := Platform.GPE0_Block;
        Index := 0;
        Found := False;

        if Number < Block_Gpes (Platform.GPE0_Block) then
            Index := Number;
            Found := True;
        elsif Number >= Gpe1_First and then Number - Gpe1_First < Block_Gpes (Platform.GPE1_Block) then
            Which := Platform.GPE1_Block;
            Index := Number - Gpe1_First;
            Found := True;
        end if;
    end Locate;

    function Bit_Of (Index : Natural) return AML.Byte is
        (AML.Byte (2 ** (Index mod Bits_Per_Byte)));

    --  Sets or clears a GPE's enable bit.
    procedure Set_Enable (Number : Gpe_Number; On : Boolean)
        with Global => (In_Out => (Platform.Hardware, Gpes), Input => Gpe1_First)
    is
        Which : Platform.Event_Block;
        Index : Natural;
        Found : Boolean;
        Byte  : AML.Byte;
        Done  : Boolean;
        Half  : Natural;
    begin
        Locate (Number, Which, Index, Found);

        if not Found then
            return;
        end if;

        Half := Platform.Length_Of (Which) / 2;
        Platform.Read_Event_Byte (Which, Half + Index / Bits_Per_Byte, Byte, Done);

        if Done then
            Byte := (if On then Byte or Bit_Of (Index) else Byte and not Bit_Of (Index));
            Platform.Write_Event_Byte (Which, Half + Index / Bits_Per_Byte, Byte, Done);
            Gpes (Number).Enabled := On and then Done;
        end if;
    end Set_Enable;

    --  Clears a GPE's status (writing its bit, which clears it alone).
    procedure Clear_Status (Number : Gpe_Number)
        with Global => (In_Out => Platform.Hardware, Input => Gpe1_First)
    is
        Which : Platform.Event_Block;
        Index : Natural;
        Found : Boolean;
        Done  : Boolean;
    begin
        Locate (Number, Which, Index, Found);

        if Found then
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "a status not cleared fires again: nothing is lost");
            Platform.Write_Event_Byte (Which, Index / Bits_Per_Byte, Bit_Of (Index), Done);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;
    end Clear_Status;

    --  Every GPE status cleared, every enable off; every PM1 status cleared
    --  (ACPICA's AcpiHwClearAcpiStatus, AcpiHwDisableAllGpes).
    procedure Clear_All
        with Global => (In_Out => Platform.Hardware)
    is
        Done : Boolean;
    begin
        for Which in Platform.Status_Block loop
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "a register that cannot be written is the firmware's own");

            if Which in Platform.PM1A | Platform.PM1B then
                --  PM1 status whole, at its width (as ACPICA): QEMU, for one,
                --  decodes only 16-bit accesses there.
                Platform.Write_Event_Word (Which, 0, PM1_All_Bits, Done);
            else
                for Offset in 0 .. Platform.Length_Of (Which) / 2 - 1 loop
                    Platform.Write_Event_Byte (Which, Offset, All_Bits, Done);
                    Platform.Write_Event_Byte (Which, Platform.Length_Of (Which) / 2 + Offset, 0, Done);
                end loop;
            end if;
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end loop;
    end Clear_All;

    ---------------------------------------------------------------------------
    --  PM1 fixed events: status in the first half of PM1a and PM1b, enable
    --  in the second, each a 16-bit register accessed whole (as ACPICA's
    --  AcpiHwRegisterRead/Write: a byte access to the upper half is not
    --  decoded by every chipset, QEMU's among them); a and b are read as one
    --  (ORed) and written alike.
    ---------------------------------------------------------------------------

    type PM1_Register is (PM1_Status, PM1_Enable);

    function PM1_Half return Natural is
        (Platform.Length_Of (Platform.PM1A) / 2)
        with Global => (Input => Platform.Hardware);

    function PM1_Offset (Register : PM1_Register) return Natural is
        (if Register = PM1_Status then 0 else PM1_Half)
        with Global => (Input => Platform.Hardware);

    procedure Read_PM1 (Register : PM1_Register; Datum : out AML.Word)
        with Global => (In_Out => Platform.Hardware)
    is
        Offset         : constant Natural := PM1_Offset (Register);
        A, B           : AML.Word;
        A_Done, B_Done : Boolean;
    begin
        Platform.Read_Event_Word (Platform.PM1A, Offset, A, A_Done);
        Platform.Read_Event_Word (Platform.PM1B, Offset, B, B_Done);
        Datum := (if A_Done then A else 0) or (if B_Done then B else 0);
    end Read_PM1;

    procedure Write_PM1 (Register : PM1_Register; Datum : AML.Word)
        with Global => (In_Out => Platform.Hardware)
    is
        Offset         : constant Natural := PM1_Offset (Register);
        A_Done, B_Done : Boolean;
    begin
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "PM1b is often absent; a status not cleared fires again");
        Platform.Write_Event_Word (Platform.PM1A, Offset, Datum, A_Done);
        Platform.Write_Event_Word (Platform.PM1B, Offset, Datum, B_Done);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Write_PM1;

    ---------------------------------------------------------------------------
    --  The ring.
    ---------------------------------------------------------------------------

    procedure Put (Item : Event)
        with Global => (In_Out => (Ring, Ring_Count, Lost_Count), Input => Ring_Head)
    is
        At_Slot : Ring_Index;
    begin
        if Ring_Count < Ring_Size then
            Ring ((Ring_Head + Ring_Count) mod Ring_Size) := Item;
            Ring_Count := Ring_Count + 1;
            return;
        end if;

        for K in Ring_Index loop
            At_Slot := (Ring_Head + K) mod Ring_Size;

            if Ring (At_Slot).Kind = Item.Kind and then Ring (At_Slot).Node = Item.Node
              and then Ring (At_Slot).Value = Item.Value
            then
                if Ring (At_Slot).Merged < Natural'Last then
                    Ring (At_Slot).Merged := Ring (At_Slot).Merged + 1;
                end if;

                return;
            end if;
        end loop;

        if Lost_Count < Natural'Last then
            Lost_Count := Lost_Count + 1;
        end if;
    end Put;

    ---------------------------------------------------------------------------
    --  Arming.
    ---------------------------------------------------------------------------

    Hex : constant String := "0123456789ABCDEF";

    function Gpe_Method_Name (Kind : Character; Number : Gpe_Number) return AML.Name_Segment is
        (Segment_Of ("_" & Kind & Hex (1 + Number / 16) & Hex (1 + Number mod 16)));

    --  Each GPE's method under \_GPE: _Lxx (level) or _Exx (edge).
    procedure Find_Methods
        with Global => (Input => Executions.Data, In_Out => Gpes)
    is
        Scope : constant Core.Node_Index := Walks.Child (Names.Root, Segment_Of ("_GPE"));
        Level : Core.Node_Index;
        Edge  : Core.Node_Index;
    begin
        for N in Gpe_Number loop
            Level := Walks.Child (Scope, Gpe_Method_Name ('L', N));
            Edge := Walks.Child (Scope, Gpe_Method_Name ('E', N));

            if Walks.Live (Level) then
                Gpes (N).Method := Level;
                Gpes (N).Edge := False;
            elsif Walks.Live (Edge) then
                Gpes (N).Method := Edge;
                Gpes (N).Edge := True;
            else
                Gpes (N).Method := Core.No_Node;
            end if;
        end loop;
    end Find_Methods;

    --  A _PRW value: its first element names the wake GPE (an integer: a
    --  GPE of the FADT's blocks; a GPE block device's is not handled).
    procedure Mark_Wake (Item : Core.Value)
        with Global => (Input => Executions.Data, In_Out => Gpes),
             Pre    => Machine.Data_Valid (Executions.Data)
    is
        First : Core.Value;
    begin
        if Item.Kind = AML.Package_Kind and then Item.Object /= Core.No_Object
          and then Machine.Pool.Element_Count (Executions.Data.Objects, Item.Object) > 0
        then
            First := Machine.Pool.Element_At (Executions.Data.Objects, Item.Object, 0);

            if First.Kind = AML.Integer_Kind and then First.Number < Max_Gpes then
                Gpes (Gpe_Number (First.Number)).Wake := True;
            end if;
        end if;
    end Mark_Wake;

    --  The EC device (PNP0C09 in the device table) and its _GPE: a data
    --  integer (a method _GPE, or a GPE block device's package form, is not
    --  handled: logged).
    procedure Find_EC_Gpe
        with Global => (Input  => (Executions.Data, Devices.Device_State),
                        Output => (EC_Node, Has_EC_Gpe, EC_Gpe),
                        In_Out => Platform.Hardware)
    is
        Gpe  : Core.Node_Index;
        Item : Core.Value;
    begin
        EC_Node := Core.No_Node;
        Has_EC_Gpe := False;
        EC_Gpe := 0;

        for I in 1 .. Devices.Count loop
            if Devices.Has (Devices.Get (I), "PNP0C09") then
                EC_Node := Devices.Get (I).Node;
                Gpe := Walks.Child (EC_Node, Segment_Of ("_GPE"));

                if Walks.Live (Gpe) then
                    Item := Names.Value_Of (Executions.Data.Space, Gpe);

                    if Item.Kind = AML.Integer_Kind and then Item.Number < Max_Gpes then
                        EC_Gpe := Gpe_Number (Item.Number);
                        Has_EC_Gpe := True;
                    else
                        Platform.Log ("ACPI: the EC's _GPE is not a plain GPE number; EC events are not taken");
                    end if;
                end if;

                return;
            end if;
        end loop;
    end Find_EC_Gpe;

    procedure Configure (Gpe1_Base : Gpe_Number; Power_Button, Sleep_Button, Global_Lock : Boolean)
        with Refined_Global => (Output => (Gpe1_First, Fixed_Power, Fixed_Sleep, Fixed_Lock))
    is
    begin
        Gpe1_First := Gpe1_Base;
        Fixed_Power := Power_Button;
        Fixed_Sleep := Sleep_Button;
        Fixed_Lock := Global_Lock;
    end Configure;

    --  Enables the fixed events and the runtime GPEs.
    procedure Enable_All
        with Global => (In_Out => (Platform.Hardware, Gpes),
                        Input  => (Gpe1_First, Fixed_Power, Fixed_Sleep, Fixed_Lock))
    is
        Enables : AML.Word := 0;
    begin
        if Fixed_Lock then
            Enables := Enables or Global_Lock_Bit;
        end if;

        if Fixed_Power then
            Enables := Enables or Power_Button_Bit;
        end if;

        if Fixed_Sleep then
            Enables := Enables or Sleep_Button_Bit;
        end if;

        Write_PM1 (PM1_Enable, Enables);

        for N in Gpe_Number loop
            if Gpes (N).Method /= Core.No_Node and then not Gpes (N).Wake then
                Set_Enable (N, True);
            end if;
        end loop;
    end Enable_All;

    procedure Arm (Finished : out Boolean)
        with Refined_Global => (In_Out => (Executions.Execution_State, Executions.Data, Platform.Hardware, Gpes,
                                           Arming, Prw_At, Prw_Waiting, EC_Node, Has_EC_Gpe, EC_Gpe),
                                Input  => (Gpe1_First, Fixed_Power, Fixed_Sleep, Fixed_Lock, Devices.Device_State))
    is
        Result  : Core.Value;
        Outcome : Executions.Status;
        Prw     : Core.Node_Index;
        Taken   : Executions.Slot_Index;
    begin
        Finished := False;

        if Arming = Unarmed then
            Clear_All;
            Arming := Methods;
        end if;

        if Arming = Methods then
            Find_Methods;
            Prw_At := 0;
            Arming := Wake_Scan;
        end if;

        if Arming = Wake_Scan and then Prw_Waiting /= Executions.No_Slot then
            if not Executions.Ended (Prw_Waiting) then
                return;
            end if;

            Executions.Take (Prw_Waiting, Result, Outcome);

            if Outcome = AML.Exceptions.Ok then
                Mark_Wake (Result);
            end if;

            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "Release clears what it lets go");
            Executions.Release (Result);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            Prw_Waiting := Executions.No_Slot;
        end if;

        while Arming = Wake_Scan loop
            pragma Loop_Invariant (Executions.Consistent and then Prw_Waiting = Executions.No_Slot);
            pragma Loop_Variant (Increases => Prw_At);

            if Prw_At >= Devices.Count then
                Arming := EC_Scan;
            else
                Prw_At := Prw_At + 1;
                Prw := Walks.Child (Devices.Get (Prw_At).Node, Segment_Of ("_PRW"));

                if Walks.Live (Prw) and then Machine.Kind_Of (Executions.Data, Prw) = AML.Method_Kind then
                    Executions.Submit
                        ((Kind => Executions.Setup_Work, Does => Executions.Evaluate_Node, Node => Prw,
                          Args => [others => Core.Uninitialized_Value], Count => 0, Table => Core.No_Object),
                         Taken);

                    if Taken = Executions.No_Slot then
                        Prw_At := Prw_At - 1;   --  no execution free: this device again next time
                    else
                        Prw_Waiting := Taken;
                    end if;

                    return;
                elsif Walks.Live (Prw) then
                    Mark_Wake (Names.Value_Of (Executions.Data.Space, Prw));
                end if;
            end if;
        end loop;

        if Arming = EC_Scan then
            Find_EC_Gpe;
            Arming := Enabling;
        end if;

        if Arming = Enabling then
            Enable_All;

            if Has_EC_Gpe then
                Set_Enable (EC_Gpe, True);
            end if;

            Arming := Armed;
        end if;

        Finished := Arming = Armed;
    end Arm;

    procedure Arm_For_Sleep
        with Refined_Global => (In_Out => (Platform.Hardware, Gpes))
    is
    begin
        Clear_All;

        for N in Gpe_Number loop
            Gpes (N).Enabled := False;   --  Clear_All disabled each; none is armed for wake
        end loop;
    end Arm_For_Sleep;

    ---------------------------------------------------------------------------
    --  An SCI.
    ---------------------------------------------------------------------------

    procedure Handle_SCI
        with Refined_Global => (In_Out => (Platform.Hardware, Gpes, Ring, Ring_Count, Lost_Count, EC_Wanted),
                                Output => Fired_In_SCI,
                                Input  => (Gpe1_First, Fixed_Power, Fixed_Sleep, Fixed_Lock, Ring_Head, Has_EC_Gpe,
                                           EC_Gpe))
    is
        Fixed_Status : AML.Word;
        Status   : AML.Byte;
        Enable   : AML.Byte;
        Done     : Boolean;
        Fired    : AML.Byte;
        Number   : Natural;
        Half     : Natural;
        First_Of : Natural;
    begin
        Fired_In_SCI := [others => False];

        --  Fixed events.
        Read_PM1 (PM1_Status, Fixed_Status);

        if Fixed_Lock and then (Fixed_Status and Global_Lock_Bit) /= 0 then
            Write_PM1 (PM1_Status, Global_Lock_Bit);
            Platform.Firmware_Released;
        end if;

        if Fixed_Power and then (Fixed_Status and Power_Button_Bit) /= 0 then
            Write_PM1 (PM1_Status, Power_Button_Bit);
            Put ((Kind => Power_Button, others => <>));
        end if;

        if Fixed_Sleep and then (Fixed_Status and Sleep_Button_Bit) /= 0 then
            Write_PM1 (PM1_Status, Sleep_Button_Bit);
            Put ((Kind => Sleep_Button, others => <>));
        end if;

        --  GPEs.
        for Which in Platform.GPE0_Block .. Platform.GPE1_Block loop
            Half := Platform.Length_Of (Which) / 2;
            First_Of := (if Which = Platform.GPE0_Block then 0 else Gpe1_First);

            for Offset in 0 .. Half - 1 loop
                Platform.Read_Event_Byte (Which, Offset, Status, Done);

                if Done then
                    Platform.Read_Event_Byte (Which, Half + Offset, Enable, Done);
                    Fired := (if Done then Status and Enable else 0);

                    for Bit in 0 .. Bits_Per_Byte - 1 loop
                        Number := First_Of + Offset * Bits_Per_Byte + Bit;

                        if (Fired and AML.Byte (2 ** Bit)) /= 0 and then Number < Max_Gpes then
                            Fired_In_SCI (Number) := True;
                            Set_Enable (Number, False);

                            if Has_EC_Gpe and then Number = EC_Gpe then
                                Clear_Status (Number);   --  edge, as Linux's EC driver takes it
                                EC_Wanted := True;
                            elsif Gpes (Number).Method /= Core.No_Node then
                                if Gpes (Number).Edge then
                                    Clear_Status (Number);
                                end if;

                                Gpes (Number).Pending := True;
                            end if;
                        end if;
                    end loop;
                end if;
            end loop;
        end loop;
    end Handle_SCI;

    ---------------------------------------------------------------------------
    --  The GPE methods, and Notify.
    ---------------------------------------------------------------------------

    --  The EC's events: a _Qxx that ended asks the EC again; a query the EC
    --  answers runs its _Qxx; none left, the EC's GPE is enabled again.
    procedure Advance_EC
        with Global => (In_Out => (Executions.Execution_State, Executions.Data, Platform.Hardware, Gpes, EC_Wanted,
                                   EC_Running, EC_Held),
                        Input  => (Gpe1_First, EC_Node, Has_EC_Gpe, EC_Gpe)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent
    is
        Result  : Core.Value;
        Outcome : Executions.Status;
        Query   : AML.Byte;
        Asked   : AML.Region_Outcome;
        Method  : Core.Node_Index;
        Taken   : Executions.Slot_Index;
    begin
        if EC_Running /= Executions.No_Slot then
            if not Executions.Ended (EC_Running) then
                return;
            end if;

            Executions.Take (EC_Running, Result, Outcome);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "Release clears what it lets go");
            Executions.Release (Result);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            EC_Running := Executions.No_Slot;

            if Outcome /= AML.Exceptions.Ok then
                Platform.Log ("ACPI: an EC query method failed: " & AML.Exceptions.Name (Outcome));
            end if;

            EC_Wanted := True;   --  the EC may hold more
        end if;

        if EC_Held = 0 then
            if not EC_Wanted then
                return;
            end if;

            Platform.Query_EC (Query, Asked);
        else
            Query := EC_Held;   --  answered before, its method not yet started
            Asked := AML.Done;
        end if;

        case Asked is
            when AML.Busy =>
                null;   --  a transaction is under way: ask again later

            when AML.Refused =>
                EC_Wanted := False;

                if Has_EC_Gpe then
                    Clear_Status (EC_Gpe);
                    Set_Enable (EC_Gpe, True);
                end if;

            when AML.Done =>
                if Query = 0 then
                    EC_Wanted := False;   --  none left

                    if Has_EC_Gpe then
                        Clear_Status (EC_Gpe);
                        Set_Enable (EC_Gpe, True);
                    end if;

                    return;
                end if;

                Method := Walks.Child (EC_Node, Segment_Of ("_Q" & Hex (1 + Natural (Query) / 16)
                                                            & Hex (1 + Natural (Query) mod 16)));

                if Walks.Live (Method) then
                    Executions.Submit
                        ((Kind => Executions.Event_Work, Does => Executions.Evaluate_Node, Node => Method,
                          Args => [others => Core.Uninitialized_Value], Count => 0, Table => Core.No_Object),
                         Taken);

                    if Taken /= Executions.No_Slot then
                        EC_Running := Taken;
                        EC_Wanted := False;
                        EC_Held := 0;
                    else
                        EC_Held := Query;   --  no execution free: it waits, the EC asked no more meanwhile
                    end if;
                else
                    EC_Held := 0;   --  no method for it: ACPICA and Linux pass it over
                end if;
        end case;
    end Advance_EC;

    procedure Advance
        with Refined_Global => (In_Out => (Executions.Execution_State, Executions.Data, Platform.Hardware, Gpes,
                                           Running, Running_Gpe, Ring, Ring_Count, Lost_Count, Rebuild, EC_Wanted,
                                           EC_Running, EC_Held),
                                Input  => (Gpe1_First, Ring_Head, EC_Node, Has_EC_Gpe, EC_Gpe))
    is
        Result  : Core.Value;
        Outcome : Executions.Status;
        Taken   : Executions.Slot_Index;
        Node    : Core.Node_Index;
        Value   : AML.Word;
        Found   : Boolean;
    begin
        --  A GPE method that ended: a level GPE's status is cleared now
        --  (the method dealt with its cause), then it is enabled again.
        if Running /= Executions.No_Slot and then Executions.Ended (Running) then
            Executions.Take (Running, Result, Outcome);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "Release clears what it lets go");
            Executions.Release (Result);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

            if not Gpes (Running_Gpe).Edge then
                Clear_Status (Running_Gpe);
            end if;

            Set_Enable (Running_Gpe, True);

            if Outcome /= AML.Exceptions.Ok then
                Platform.Log ("ACPI: a GPE method failed: " & AML.Exceptions.Name (Outcome));
            end if;

            Running := Executions.No_Slot;
        end if;

        --  The next pending GPE's method.
        if Running = Executions.No_Slot then
            for N in Gpe_Number loop
                pragma Loop_Invariant (Executions.Consistent and then Running = Executions.No_Slot);

                if Gpes (N).Pending and then Walks.Live (Gpes (N).Method) then
                    Executions.Submit
                        ((Kind => Executions.Event_Work, Does => Executions.Evaluate_Node, Node => Gpes (N).Method,
                          Args => [others => Core.Uninitialized_Value], Count => 0, Table => Core.No_Object),
                         Taken);

                    if Taken /= Executions.No_Slot then
                        Gpes (N).Pending := False;
                        Running := Taken;
                        Running_Gpe := N;
                    end if;

                    exit;
                end if;
            end loop;
        end if;

        Advance_EC;

        --  Notify requests, in order.
        for Turn in 1 .. Notice_Depth loop
            pragma Loop_Invariant (Executions.Consistent);
            Executions.Take_Notice (Node, Value, Found);
            exit when not Found;

            Put ((Kind => Notify, Node => Node,
                  Generation =>
                      (if Walks.Live (Node) then AML.Word (Names.Generation_Of (Executions.Data.Space, Node)) else 0),
                  Value => Value, Merged => 0));

            if Value in Bus_Check | Device_Check then
                Rebuild := True;
            end if;
        end loop;
    end Advance;

    ---------------------------------------------------------------------------

    procedure Take_Event (Item : out Event; Found : out Boolean)
        with Refined_Global => (In_Out => (Ring_Head, Ring_Count), Input => Ring)
    is
    begin
        Found := Ring_Count > 0;
        Item := (if Found then Ring (Ring_Head) else (others => <>));

        if Found then
            Ring_Head := (Ring_Head + 1) mod Ring_Size;
            Ring_Count := Ring_Count - 1;
        end if;
    end Take_Event;

    function Lost return Natural is (Lost_Count)
        with Refined_Global => (Input => Lost_Count);

    procedure Take_Rebuild (Wanted : out Boolean)
        with Refined_Global => (In_Out => Rebuild)
    is
    begin
        Wanted := Rebuild;
        Rebuild := False;
    end Take_Rebuild;

    function Enabled (Number : Gpe_Number) return Boolean is (Gpes (Number).Enabled)
        with Refined_Global => (Input => Gpes);

    function Wakes (Number : Gpe_Number) return Boolean is (Gpes (Number).Wake)
        with Refined_Global => (Input => Gpes);

    function Last_SCI_Gpe_Fired (Number : Gpe_Number) return Boolean is (Fired_In_SCI (Number))
        with Refined_Global => (Input => Fired_In_SCI);

end ACPI_Server.Events;
