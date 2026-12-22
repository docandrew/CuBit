pragma Ada_2022;
with Interfaces; use Interfaces;
with Platform_Power_ABI;
with Firmware_Tables.Power_Registers;
with acpi;
with Platform_Power_Policy;
with CPU_Power;
with CPU_Power_Policy;
with CPU_Parking;
with PerCpuData;
with TextIO;
with Time;
with System.Machine_Code;
with x86;

package body Platform_Power is
    package ABI renames Platform_Power_ABI;
    package Pol renames Platform_Power_Policy;
    package PR  renames Firmware_Tables.Power_Registers;
    use type ABI.Power_State, CPU_Parking.Outcome, PR.Register_Space;

    function registers return PR.Description is (acpi.powerRegisters);

    Decimal_Digits : constant := 10;
    Radix          : constant := 10;

    function Decimal (Value : Natural) return String is
        Result : String (1 .. Decimal_Digits) := (others => '0');
        V : Natural := Value;
        First : Positive := Result'Last;
    begin
        for I in reverse Result'Range loop
            Result (I) := Character'Val (Character'Pos ('0') + V mod Radix);
            V := V / Radix;
            First := I;
            exit when V = 0;
        end loop;
        return Result (First .. Result'Last);
    end Decimal;

    procedure Pause is
    begin
        System.Machine_Code.Asm ("pause", Volatile => True);
    end Pause;

    function Port (R : PR.Register) return x86.IOPort is
      (x86.IOPort (R.Address))
    with Pre => R.Present and then R.Space = PR.System_IO
                and then R.Address <= PR.Port_Space_Last;

    function Answer (Request : Process.Message; Why : ABI.Refusal) return Process.Message is
        Reply : Process.Message := Process.NULL_MESSAGE;
    begin
        Reply.tag.label := Request.tag.label;
        Reply.tag.length := ABI.Reply_Words;
        Reply.words (ABI.Outcome_Word) := ABI.Refusal_Word (Why);
        return Reply;
    end Answer;

    procedure Announce (Item : Pol.Request) is
    begin
        if Item.State = ABI.Reset then
            TextIO.println ("platform power: reset (FADT reset register)");
        else
            TextIO.println ("platform power: entering S5 (SLP_TYPa " &
                            Decimal (Natural (Item.Type_A)) & ", SLP_TYPb " &
                            Decimal (Natural (Item.Type_B)) & ")");
        end if;
    end Announce;

    procedure Short_Delay (Us : Unsigned_64) is
        Started, Now : Unsigned_64;
        Clock : Boolean;
    begin
        Time.Read_Monotonic (Started, Clock);
        for Poll in 1 .. 50_000 loop
            if Clock then
                Time.Read_Monotonic (Now, Clock);
                exit when Clock and then Now - Started >= Us;
            end if;
            Pause;
        end loop;
    end Short_Delay;

    procedure Write_CF9_Reset (Reset_Val : Unsigned_8) is
        Cur   : Unsigned_8 := 0;
        Armed : Unsigned_8;
    begin
        --  AMD FCH (Ryzen AM4/AM5) and Intel PCH require SYS_RST (0x02) to be
        --  latched before asserting RST_CPU (0x04) on port 0xCF9.
        x86.in8 (16#0CF9#, Cur);
        Armed := (Cur and not 16#06#) or 16#02#;
        x86.out8 (16#0CF9#, Armed);
        Short_Delay (50);
        if Reset_Val /= 0 then
            x86.out8 (16#0CF9#, Reset_Val);
            Short_Delay (5_000);
        end if;
        x86.out8 (16#0CF9#, Armed or 16#04#); --  0x06 hard reset
        Short_Delay (10_000);
        x86.out8 (16#0CF9#, 16#0E#);          --  full cold reset
    end Write_CF9_Reset;

    procedure Perform_Hardware_Reset_Fallback is
        type Null_IDTR is record
            Limit : Unsigned_16 := 0;
            Base  : Unsigned_64 := 0;
        end record with Pack, Size => 80;
        Empty_IDT : Null_IDTR := (Limit => 0, Base => 0);
        pragma Volatile (Empty_IDT);
        CF9_Val   : constant Unsigned_8 :=
          (if registers.Reset.Present and then registers.Reset_Value /= 0
           then registers.Reset_Value else 16#06#);
    begin
        --  1. Standard PCI Reset Control (0xCF9) two-step sequence (works on
        --     AMD FCH AM4/AM5 and Intel PCH, including boards whose FADT uses
        --     MMIO 0xFED8_0CF9 or omits RESET_REG_SUP).
        TextIO.println ("platform power: reset fallback via PCI 0xCF9");
        Write_CF9_Reset (CF9_Val);
        Short_Delay (50_000);

        --  2. Legacy 8042 keyboard controller CPU reset pulse (0x64 <- 0xFE).
        TextIO.println ("platform power: reset fallback via 8042 KBC 0x64");
        x86.out8 (16#0064#, 16#FE#);
        Short_Delay (50_000);

        --  3. Guaranteed x86-64 hardware reset via triple fault (zero-limit IDT + INT3).
        TextIO.println ("platform power: reset fallback via triple fault");
        System.Machine_Code.Asm
          ("lidt %0; int3",
           Inputs   => Null_IDTR'Asm_Input ("m", Empty_IDT),
           Volatile => True);
    end Perform_Hardware_Reset_Fallback;

    -- Wait for the transition to take effect; False when the bound passed.
    procedure Settle is
        Started, Now : Unsigned_64;
        Clock : Boolean;
    begin
        Time.Read_Monotonic (Started, Clock);
        for Poll in 1 .. Settle_Polls_Without_Clock loop
            if Clock then
                Time.Read_Monotonic (Now, Clock);
                exit when Clock and then Now - Started >= Settle_Microseconds;
            end if;
            Pause;
        end loop;
    end Settle;

    procedure Perform (Item : Pol.Request; Steps : Pol.Plan_Type; Why : out ABI.Refusal) is
        Self : constant Natural := PerCpuData.getCPUNumber;
        Saved_A, Saved_B : Unsigned_16 := 0;
        Parking : CPU_Parking.Outcome;
        Online_CPUs : Natural := 0;
    begin
        Why := ABI.Did_Not_Take_Effect;
        if Self > CPU_Parking.CPU_Index'Last then
            Why := ABI.In_Progress;
            return;
        end if;
        for I in 1 .. Steps.Count loop
            case Steps.Steps (I) is
                when Pol.Drain_Console =>
                    -- Queued before the call, then this line: all of it
                    -- reaches the console before any register is written
                    -- (LOG-009). Output is direct from here on.
                    Announce (Item);
                    TextIO.stopAsynchronous;
                when Pol.Park_CPUs =>
                    CPU_Parking.Park_Others
                      (CPU_Parking.CPU_Index (Self), Process.cpuOnline, Parking);
                    if Parking = CPU_Parking.Busy then
                        TextIO.startAsynchronous;
                        Why := ABI.In_Progress;
                        return;
                    end if;
                    for C in CPU_Parking.CPU_Index loop
                        if Process.cpuOnline (C) and then C /= CPU_Parking.CPU_Index (Self) then
                            Online_CPUs := Online_CPUs + 1;
                        end if;
                    end loop;
                    TextIO.println ("platform power: " &
                                    Decimal (CPU_Parking.Parked_Count) & " of " &
                                    Decimal (Online_CPUs) & " other CPUs parked");
                when Pol.Read_A =>
                    x86.in16 (Port (registers.PM1A_Control), Saved_A);
                when Pol.Read_B =>
                    x86.in16 (Port (registers.PM1B_Control), Saved_B);
                when Pol.Stage_B =>
                    x86.out16 (Port (registers.PM1B_Control),
                               Pol.PM1_Value (Saved_B, Item.Type_B, Enable => False));
                when Pol.Stage_A =>
                    x86.out16 (Port (registers.PM1A_Control),
                               Pol.PM1_Value (Saved_A, Item.Type_A, Enable => False));
                when Pol.Enable_B =>
                    x86.out16 (Port (registers.PM1B_Control),
                               Pol.PM1_Value (Saved_B, Item.Type_B, Enable => True));
                when Pol.Enable_A =>
                    x86.out16 (Port (registers.PM1A_Control),
                               Pol.PM1_Value (Saved_A, Item.Type_A, Enable => True));
                when Pol.Reduced_Enable =>
                    x86.out8 (Port (registers.Sleep_Control), Pol.Reduced_Value (Item.Type_A));
                when Pol.Write_Reset =>
                    if Port (registers.Reset) = 16#0CF9# then
                        Write_CF9_Reset (registers.Reset_Value);
                    else
                        x86.out8 (Port (registers.Reset), registers.Reset_Value);
                    end if;
                when Pol.Settle =>
                    Settle;
                    if Item.State = ABI.Reset then
                        Perform_Hardware_Reset_Fallback;
                        Settle;
                    end if;
                    -- Still here: the machine did not go off.
                    CPU_Parking.Release;
                    TextIO.startAsynchronous;
                    TextIO.println ("platform power: still running after the write; CPUs released");
                    Why := ABI.Did_Not_Take_Effect;
            end case;
        end loop;
    end Perform;

    procedure Call (Writable : Boolean;
                    Request  : Process.Message;
                    Reply    : out Process.Message)
    is
    begin
        if Request.tag.label = ABI.Operation'Enum_Rep (ABI.Set_CPU_Profile) then
            declare
                Decoded : constant CPU_Power_Policy.Set_Profile_Request :=
                  CPU_Power_Policy.Decode_Set_Profile
                    (Writable, Request.tag.label, Request.tag.length,
                     Request.words (0), Request.words (1),
                     Request.words (2), Request.words (3));
                Status : ABI.CPU_Power_Status;
            begin
                Reply := Process.NULL_MESSAGE;
                Reply.tag.label  := Request.tag.label;
                Reply.tag.length := ABI.Set_Profile_Reply_Words;
                if not Decoded.Valid then
                    Status := Decoded.Status;
                else
                    Status := CPU_Power.Set_Profile (Decoded.Profile);
                end if;
                Reply.words (ABI.Set_Profile_Status_Word) := ABI.Status_Word (Status);
                return;
            end;
        elsif Request.tag.label = ABI.Operation'Enum_Rep (ABI.Get_CPU_Performance) then
            if not CPU_Power_Policy.Valid_Get_Performance
                     (Request.tag.label, Request.tag.length,
                      Request.words (0), Request.words (1),
                      Request.words (2), Request.words (3))
            then
                Reply := Answer (Request, ABI.Malformed);
                return;
            end if;
            declare
                Info : constant ABI.CPU_Performance_Info := CPU_Power.Query_Performance;
            begin
                Reply := Process.NULL_MESSAGE;
                Reply.tag.label  := Request.tag.label;
                Reply.tag.length := ABI.Get_Perf_Reply_Words;
                Reply.words (ABI.Perf_Flags_Word)       := ABI.Pack_Flags (Info);
                Reply.words (ABI.Perf_Frequencies_Word) := ABI.Pack_Frequencies (Info);
                Reply.words (ABI.Perf_Caps_Word)        := ABI.Pack_Capabilities (Info.Capabilities);
                Reply.words (ABI.Perf_Request_Word)     := ABI.Pack_Request (Info.Request, Info.Online_CPUs);
                return;
            end;
        end if;
        declare
            Item : constant Pol.Request :=
              Pol.Decode (Writable, Request.tag.label, Request.tag.length,
                          Request.words (ABI.State_Word), Request.words (ABI.Type_A_Word),
                          Request.words (ABI.Type_B_Word), Request.words (ABI.Unused_Word));
            Admitted : Pol.Admission;
            Why : ABI.Refusal;
        begin
            if not Item.Valid then
                Reply := Answer (Request, Item.Why);
                return;
            end if;
            Admitted := Pol.Admit (Item, registers);
            if not Admitted.Admitted then
                if Item.State = ABI.Reset
                  and then Admitted.Why in ABI.No_Reset_Register | ABI.Unsupported_Register
                then
                    --  No System_IO FADT reset register (e.g., AM5 MMIO FADT or omitted
                    --  RESET_REG_SUP): drain console, park other CPUs, and run x86-64 reset chain.
                    PerCpuData.pushCLI;
                    Announce (Item);
                    TextIO.stopAsynchronous;
                    declare
                        Self    : constant Natural := PerCpuData.getCPUNumber;
                        Parking : CPU_Parking.Outcome;
                    begin
                        if Self <= CPU_Parking.CPU_Index'Last then
                            CPU_Parking.Park_Others
                              (CPU_Parking.CPU_Index (Self), Process.cpuOnline, Parking);
                        end if;
                    end;
                    Perform_Hardware_Reset_Fallback;
                    Settle;
                    CPU_Parking.Release;
                    TextIO.startAsynchronous;
                    PerCpuData.popCLI;
                    Reply := Answer (Request, ABI.Did_Not_Take_Effect);
                    return;
                end if;
                Reply := Answer (Request, Admitted.Why);
                return;
            end if;
            PerCpuData.pushCLI;
            Perform (Item, Pol.Plan (Item, registers), Why);
            PerCpuData.popCLI;
            Reply := Answer (Request, Why);
        end;
    end Call;
end Platform_Power;
