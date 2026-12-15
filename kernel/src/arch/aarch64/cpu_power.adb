-------------------------------------------------------------------------------
-- CuBitOS — AArch64 CPU Power Controller (cpu_power.ads)
-------------------------------------------------------------------------------
pragma Ada_2022;
with Config;
with TextIO; use TextIO;

package body CPU_Power with SPARK_Mode => Off is
    Hz_Per_MHz : constant Unsigned_64 := 1_000_000;

    Base_MHz : ABI.Megahertz := 0;

    subtype CPU_Slot is Natural range 0 .. Config.MAX_SMP_CPUS - 1;
    CPU_Seen : array (CPU_Slot) of Boolean := [others => False];

    procedure Init_BSP (TSC_Frequency_Hz : Unsigned_64) is
        MHz_Raw : constant Unsigned_64 := TSC_Frequency_Hz / Hz_Per_MHz;
    begin
        if MHz_Raw > Unsigned_64 (ABI.Megahertz'Last) then
            Base_MHz := ABI.Megahertz'Last;
        else
            Base_MHz := ABI.Megahertz (MHz_Raw);
        end if;
        CPU_Seen (0) := True;
        print ("cpu-power: AArch64 fixed counter ");
        printd (Unsigned_64 (Base_MHz));
        println (" MHz (HWP unavailable)");
    end Init_BSP;

    procedure Init_AP (CPU : Natural) is
    begin
        if CPU in CPU_Slot then
            CPU_Seen (CPU) := True;
        end if;
    end Init_AP;

    procedure Sync_Local (CPU : Natural) is
        pragma Unreferenced (CPU);
    begin
        null;
    end Sync_Local;

    procedure Sample_Local (CPU : Natural; Now_Ms : Unsigned_64) is
        pragma Unreferenced (CPU, Now_Ms);
    begin
        null;
    end Sample_Local;

    function Set_Profile (Profile : ABI.CPU_Profile) return ABI.CPU_Power_Status is
        pragma Unreferenced (Profile);
    begin
        return ABI.Unavailable;
    end Set_Profile;

    function Query_Performance return ABI.CPU_Performance_Info is
        Online : Natural := 0;
    begin
        for C in CPU_Slot loop
            if CPU_Seen (C) then
                Online := Online + 1;
            end if;
        end loop;
        return
          (Profile            => ABI.Balanced,
           HWP_Supported      => False,
           HWP_Active         => False,
           EPP_Supported      => False,
           Turbo_Supported    => False,
           Turbo_Enabled      => False,
           APERF_MPERF_Active => False,
           Effective_MHz      => Base_MHz,
           Base_MHz           => Base_MHz,
           Max_MHz            => Base_MHz,
           Min_MHz            => Base_MHz,
           Capabilities       => (others => 0),
           Request            => (others => <>),
           Online_CPUs        =>
             ABI.CPU_Count (Natural'Min (Online, Natural (ABI.CPU_Count'Last))));
    end Query_Performance;

end CPU_Power;
