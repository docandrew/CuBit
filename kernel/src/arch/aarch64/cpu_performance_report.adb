-------------------------------------------------------------------------------
-- CuBit OS — AArch64 CPU Performance Report (cpu_performance_report.ads)
-------------------------------------------------------------------------------
with System.Machine_Code; use System.Machine_Code;
with Interfaces; use Interfaces;
with TextIO; use TextIO;
with Time;
with x86;

package body CPU_Performance_Report with SPARK_Mode => Off is
    Adds_Per_Iteration : constant := 4;
    Iterations         : constant := 5_000_000;
    Hz_Per_MHz         : constant := 1_000_000;

    procedure Spin (Count : Unsigned_64) is
        N   : Unsigned_64 := Count;
        Acc : Unsigned_64 := 0;
    begin
        Asm ("1:" & ASCII.LF & ASCII.HT &
             "add %1, %1, #1" & ASCII.LF & ASCII.HT &
             "add %1, %1, #1" & ASCII.LF & ASCII.HT &
             "add %1, %1, #1" & ASCII.LF & ASCII.HT &
             "add %1, %1, #1" & ASCII.LF & ASCII.HT &
             "subs %0, %0, #1" & ASCII.LF & ASCII.HT &
             "b.ne 1b",
             Outputs  => [Unsigned_64'Asm_Output ("+r", N),
                          Unsigned_64'Asm_Output ("+r", Acc)],
             Clobber  => "cc",
             Volatile => True);
    end Spin;

    procedure Report is
        Start_TSC, End_TSC : Unsigned_64;
        TSC_Hz  : constant Unsigned_64 := Unsigned_64 (Time.tscFrequencyHz);
        Elapsed : Unsigned_64;
    begin
        Start_TSC := x86.rdtsc;
        Spin (Iterations);
        End_TSC := x86.rdtsc;
        Elapsed := End_TSC - Start_TSC;

        print ("cpu-perf: cntfrq-mhz=");
        printd (TSC_Hz / Hz_Per_MHz);
        print (" effective-mhz=");
        if Elapsed = 0 or else TSC_Hz = 0 then
            print ("unknown");
        else
            printd (Unsigned_64 (Adds_Per_Iteration * Iterations) *
                    (TSC_Hz / Hz_Per_MHz) / Elapsed);
        end if;
        println (" arch=aarch64");
    end Report;
end CPU_Performance_Report;
