-------------------------------------------------------------------------------
-- CuBitOS — AArch64 Platform Power (backed by PSCI HVC)
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Platform_Power_ABI;
with Platform_Power_Policy;
with CPU_Power;
with CPU_Power_Policy;
with CPU_Parking;
with PerCPUData;
with PSCI;
with TextIO;
with Time;
with System.Machine_Code;

package body Platform_Power is
    package ABI renames Platform_Power_ABI;
    package Pol renames Platform_Power_Policy;
    use type ABI.Power_State, CPU_Parking.Outcome;

    PSCI_SYSTEM_RESET : constant Unsigned_64 := 16#8400_0009#;

    Decimal_Digits : constant := 10;
    Radix          : constant := 10;

    function Decimal (Value : Natural) return String is
        Result : String (1 .. Decimal_Digits) := (others => '0');
        V      : Natural := Value;
        First  : Positive := Result'Last;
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
        System.Machine_Code.Asm ("yield", Volatile => True);
    end Pause;

    function Answer (Request : Process.Message; Why : ABI.Refusal) return Process.Message is
        Reply : Process.Message := Process.NULL_MESSAGE;
    begin
        Reply.tag.label  := Request.tag.label;
        Reply.tag.length := ABI.Reply_Words;
        Reply.words (ABI.Outcome_Word) := ABI.Refusal_Word (Why);
        return Reply;
    end Answer;

    procedure Announce (Item : Pol.Request) is
    begin
        if Item.State = ABI.Reset then
            TextIO.println ("platform power: reset (PSCI SYSTEM_RESET)");
        else
            TextIO.println ("platform power: power off (PSCI SYSTEM_OFF)");
        end if;
    end Announce;

    procedure Settle is
        Started, Now : Unsigned_64;
        Clock        : Boolean;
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

    procedure PSCI_Reset is
    begin
        System.Machine_Code.Asm
          ("mov x0, %0" & ASCII.LF & ASCII.HT &
           "hvc #0",
           Inputs   => Unsigned_64'Asm_Input ("r", PSCI_SYSTEM_RESET),
           Clobber  => "x0,x1,x2,x3,memory",
           Volatile => True);
    end PSCI_Reset;

    procedure Perform (Item : Pol.Request; Why : out ABI.Refusal) is
        Self        : constant Natural := PerCPUData.getCPUNumber;
        Parking     : CPU_Parking.Outcome;
        Online_CPUs : Natural := 0;
    begin
        Why := ABI.Did_Not_Take_Effect;
        if Self > CPU_Parking.CPU_Index'Last then
            Why := ABI.In_Progress;
            return;
        end if;

        Announce (Item);
        TextIO.stopAsynchronous;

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

        if Item.State = ABI.Reset then
            PSCI_Reset;
        else
            PSCI.System_Off;
        end if;

        Settle;
        CPU_Parking.Release;
        TextIO.startAsynchronous;
        TextIO.println ("platform power: still running after PSCI call; CPUs released");
        Why := ABI.Did_Not_Take_Effect;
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
            Why : ABI.Refusal;
        begin
            if not Item.Valid then
                Reply := Answer (Request, Item.Why);
                return;
            end if;
            if Item.State in ABI.S3 | ABI.S4 then
                Reply := Answer (Request, ABI.Not_Yet);
                return;
            end if;
            PerCPUData.pushCLI;
            Perform (Item, Why);
            PerCPUData.popCLI;
            Reply := Answer (Request, Why);
        end;
    end Call;
end Platform_Power;
