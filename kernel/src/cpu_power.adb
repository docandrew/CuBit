-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
-------------------------------------------------------------------------------
pragma Ada_2022;
with Config;
with CPUID;
with CPU_Power_Policy;
with IPI;
with Msr_Safe;
with PerCPUData;
with TextIO; use TextIO;
with x86;

package body CPU_Power with SPARK_Mode => Off is
   package Pol renames CPU_Power_Policy;
   use type ABI.CPU_Profile, ABI.CPU_Power_Status, ABI.Megahertz,
            ABI.Performance_Level, ABI.EPP_Level;

   Hz_Per_MHz       : constant Unsigned_64 := 1_000_000;
   Sample_Period_Ms : constant Unsigned_64 := 250;

   --  Boot-initialized platform facts (read-only after Init_BSP).
   HWP_Supported      : Boolean := False;
   HWP_Active         : Boolean := False;
   EPP_Supported      : Boolean := False;
   Turbo_Supported    : Boolean := False;
   Turbo_Enabled      : Boolean := False;
   APERF_Active       : Boolean := False;
   Base_MHz           : ABI.Megahertz := 0;
   Capabilities       : ABI.HWP_Capabilities := (others => 0);

   --  Atomic profile state shared with all CPUs.
   Target_Profile_Word : Unsigned_32 :=
     Unsigned_32 (ABI.CPU_Profile'Enum_Rep (ABI.Balanced)) with Atomic;
   Profile_Generation  : Unsigned_64 := 0 with Atomic;

   subtype CPU_Slot is Natural range 0 .. Config.MAX_SMP_CPUS - 1;
   CPU_Seen           : array (CPU_Slot) of Boolean := [others => False];
   Applied_Generation : array (CPU_Slot) of Unsigned_64 := [others => 0];
   Last_APERF         : array (CPU_Slot) of Unsigned_64 := [others => 0];
   Last_MPERF         : array (CPU_Slot) of Unsigned_64 := [others => 0];
   Last_Sample_Ms     : array (CPU_Slot) of Unsigned_64 := [others => 0];
   Sample_Seeded      : array (CPU_Slot) of Boolean := [others => False];
   Effective_MHz_CPU  : array (CPU_Slot) of Unsigned_32 := [others => 0] with Volatile_Components;

   function Current_Profile return ABI.CPU_Profile is
      W : constant Unsigned_64 := Unsigned_64 (Target_Profile_Word);
   begin
      if ABI.Is_Profile_Word (W) then
         return ABI.To_Profile (W);
      end if;
      return ABI.Balanced;
   end Current_Profile;

   function Apply_Local_MSR (Profile : ABI.CPU_Profile) return Boolean is
      Req : constant ABI.HWP_Request :=
        Pol.Request_For (Profile, Capabilities, EPP_Supported);
   begin
      return Msr_Safe.Write (Unsigned_32 (x86.MSRs.HWP_REQUEST), Pol.Encode_Request (Req));
   end Apply_Local_MSR;

   procedure Seed_APERF_Local (CPU : CPU_Slot) is
      A, M : Unsigned_64 := 0;
      Ok_A, Ok_M : Boolean := False;
   begin
      if not APERF_Active then
         return;
      end if;
      Msr_Safe.Read (Unsigned_32 (x86.MSRs.APERF), A, Ok_A);
      Msr_Safe.Read (Unsigned_32 (x86.MSRs.MPERF), M, Ok_M);
      if Ok_A and then Ok_M then
         Last_APERF (CPU) := A;
         Last_MPERF (CPU) := M;
         Sample_Seeded (CPU) := True;
      end if;
   end Seed_APERF_Local;

   procedure Init_BSP (TSC_Frequency_Hz : Unsigned_64) is
      MHz_Raw   : constant Unsigned_64 := TSC_Frequency_Hz / Hz_Per_MHz;
      Misc_Val  : Unsigned_64 := 0;
      Caps_Raw  : Unsigned_64 := 0;
      A, M      : Unsigned_64 := 0;
      Ok, Ok_A, Ok_M : Boolean := False;
      Min_MHz, Max_MHz : ABI.Megahertz := 0;
   begin
      if MHz_Raw > Unsigned_64 (ABI.Megahertz'Last) then
         Base_MHz := ABI.Megahertz'Last;
      else
         Base_MHz := ABI.Megahertz (MHz_Raw);
      end if;

      CPU_Seen (0) := True;
      HWP_Supported   := CPUID.leaf6eax.hasHWP;
      EPP_Supported   := CPUID.leaf6eax.hasHWPEnergyPrefs;
      Turbo_Supported := CPUID.leaf6eax.hasTurboBoost;

      if Turbo_Supported then
         Msr_Safe.Read (Unsigned_32 (x86.MSRs.MISC_ENABLE), Misc_Val, Ok);
         Turbo_Enabled := (if Ok then Pol.Turbo_Allowed (Turbo_Supported, Misc_Val) else True);
      else
         Turbo_Enabled := False;
      end if;

      if HWP_Supported then
         --  Intel SDM Vol. 3B §15.4.1: IA32_HWP_* MSRs #GP until
         --  IA32_PM_ENABLE bit 0 is set.
         if Msr_Safe.Write (Unsigned_32 (x86.MSRs.PM_ENABLE), Pol.PM_Enable_HWP) then
            Msr_Safe.Read (Unsigned_32 (x86.MSRs.HWP_CAPABILITIES), Caps_Raw, Ok);
            if Ok and then Caps_Raw /= 0 then
               Capabilities := Pol.Decode_Capabilities (Caps_Raw);
               Target_Profile_Word := Unsigned_32 (ABI.CPU_Profile'Enum_Rep (ABI.Balanced));
               Profile_Generation  := 1;
               if Apply_Local_MSR (ABI.Balanced) then
                  HWP_Active := True;
                  Applied_Generation (0) := 1;
               end if;
            end if;
         end if;
      end if;

      if CPUID.leaf6ecx.hasHWPerfFeedback then
         Msr_Safe.Read (Unsigned_32 (x86.MSRs.APERF), A, Ok_A);
         Msr_Safe.Read (Unsigned_32 (x86.MSRs.MPERF), M, Ok_M);
         if Ok_A and then Ok_M then
            APERF_Active := True;
            Last_APERF (0) := A;
            Last_MPERF (0) := M;
            Sample_Seeded (0) := True;
         end if;
      end if;

      if HWP_Active then
         Min_MHz := Pol.Estimate_MHz (Capabilities.Lowest, Capabilities.Guaranteed, Base_MHz);
         Max_MHz := Pol.Estimate_MHz (Capabilities.Highest, Capabilities.Guaranteed, Base_MHz);
         print ("cpu-power: HWP active profile=");
         print (ABI.Profile_Name (ABI.Balanced));
         print (" caps=");
         printd (Unsigned_64 (Capabilities.Lowest)); print ("/");
         printd (Unsigned_64 (Capabilities.Efficient)); print ("/");
         printd (Unsigned_64 (Capabilities.Guaranteed)); print ("/");
         printd (Unsigned_64 (Capabilities.Highest));
         print (" range=");
         printd (Unsigned_64 (Min_MHz)); print ("-");
         printd (Unsigned_64 (Max_MHz)); print ("MHz");
         print (" turbo=");
         print ((if Turbo_Enabled then "on" elsif Turbo_Supported then "disabled" else "no"));
         print (" epp=");
         print ((if EPP_Supported then "yes" else "no"));
         print (" aperf-mperf=");
         println ((if APERF_Active then "yes" else "no"));
      else
         print ("cpu-power: HWP unavailable (supported=");
         print ((if HWP_Supported then "yes" else "no"));
         print (" turbo=");
         print ((if Turbo_Enabled then "on" elsif Turbo_Supported then "disabled" else "no"));
         print (" aperf-mperf=");
         print ((if APERF_Active then "yes" else "no"));
         println (")");
      end if;
   end Init_BSP;

   procedure Init_AP (CPU : Natural) is
      Ignore : Boolean;
      pragma Unreferenced (Ignore);
   begin
      if CPU not in CPU_Slot then
         return;
      end if;
      CPU_Seen (CPU) := True;
      if HWP_Active then
         --  Safe and idempotent on each logical processor.
         Ignore := Msr_Safe.Write (Unsigned_32 (x86.MSRs.PM_ENABLE), Pol.PM_Enable_HWP);
         Sync_Local (CPU);
      end if;
      Seed_APERF_Local (CPU);
   end Init_AP;

   procedure Sync_Local (CPU : Natural) is
      Gen : Unsigned_64;
   begin
      if not HWP_Active or else CPU not in CPU_Slot then
         return;
      end if;
      Gen := Profile_Generation;
      if Gen = 0 or else Applied_Generation (CPU) = Gen then
         return;
      end if;
      if Apply_Local_MSR (Current_Profile) then
         Applied_Generation (CPU) := Gen;
      end if;
   end Sync_Local;

   procedure Sample_Local (CPU : Natural; Now_Ms : Unsigned_64) is
      A, M : Unsigned_64 := 0;
      Ok_A, Ok_M : Boolean := False;
      Delta_A, Delta_M : Unsigned_64;
      MHz : ABI.Megahertz;
   begin
      if CPU not in CPU_Slot then
         return;
      end if;
      Sync_Local (CPU);
      if not APERF_Active then
         return;
      end if;
      if not Sample_Seeded (CPU) then
         Seed_APERF_Local (CPU);
         Last_Sample_Ms (CPU) := Now_Ms;
         return;
      end if;
      if Now_Ms < Last_Sample_Ms (CPU) + Sample_Period_Ms then
         return;
      end if;
      Last_Sample_Ms (CPU) := Now_Ms;
      Msr_Safe.Read (Unsigned_32 (x86.MSRs.APERF), A, Ok_A);
      Msr_Safe.Read (Unsigned_32 (x86.MSRs.MPERF), M, Ok_M);
      if not (Ok_A and then Ok_M) then
         return;
      end if;
      Delta_A := A - Last_APERF (CPU);
      Delta_M := M - Last_MPERF (CPU);
      Last_APERF (CPU) := A;
      Last_MPERF (CPU) := M;
      if Delta_M > 0 then
         MHz := Pol.Effective_MHz (Base_MHz, Delta_A, Delta_M);
         Effective_MHz_CPU (CPU) := Unsigned_32 (MHz);
      end if;
   end Sample_Local;

   --  Single-writer (power.svc holds the sole writable Platform_Power object);
   --  Target_Profile_Word -> Profile_Generation store ordering relies on x86-64 TSO.
   function Set_Profile (Profile : ABI.CPU_Profile) return ABI.CPU_Power_Status is
      Self : constant Natural := PerCPUData.getCPUNumber;
      Req  : ABI.HWP_Request;
   begin
      if not HWP_Active then
         return ABI.Unavailable;
      end if;
      Target_Profile_Word := Unsigned_32 (ABI.CPU_Profile'Enum_Rep (Profile));
      Profile_Generation  := Profile_Generation + 1;
      Sync_Local (Self);
      IPI.broadcastReschedule;
      Req := Pol.Request_For (Profile, Capabilities, EPP_Supported);
      print ("cpu-power: profile=");
      print (ABI.Profile_Name (Profile));
      print (" min="); printd (Unsigned_64 (Req.Minimum));
      print (" max="); printd (Unsigned_64 (Req.Maximum));
      print (" epp="); printd (Unsigned_64 (Req.EPP));
      println;
      return ABI.Applied;
   end Set_Profile;

   function Query_Performance return ABI.CPU_Performance_Info is
      Profile : constant ABI.CPU_Profile := Current_Profile;
      Req     : constant ABI.HWP_Request :=
        (if HWP_Active then Pol.Request_For (Profile, Capabilities, EPP_Supported)
         else (others => <>));
      Min_MHz : constant ABI.Megahertz :=
        (if HWP_Active then Pol.Estimate_MHz (Capabilities.Lowest, Capabilities.Guaranteed, Base_MHz)
         else Base_MHz);
      Max_MHz : constant ABI.Megahertz :=
        (if HWP_Active then Pol.Estimate_MHz (Capabilities.Highest, Capabilities.Guaranteed, Base_MHz)
         else Base_MHz);
      Peak_MHz : Unsigned_32 := 0;
      Online   : Natural := 0;
      Sample   : Unsigned_32;
   begin
      for C in CPU_Slot loop
         if CPU_Seen (C) then
            Online := Online + 1;
            Sample := Effective_MHz_CPU (C);
            if Sample > Peak_MHz then
               Peak_MHz := Sample;
            end if;
         end if;
      end loop;
      if Peak_MHz > Unsigned_32 (ABI.Megahertz'Last) then
         Peak_MHz := Unsigned_32 (ABI.Megahertz'Last);
      end if;
      return
        (Profile            => Profile,
         HWP_Supported      => HWP_Supported,
         HWP_Active         => HWP_Active,
         EPP_Supported      => EPP_Supported,
         Turbo_Supported    => Turbo_Supported,
         Turbo_Enabled      => Turbo_Enabled,
         APERF_MPERF_Active => APERF_Active,
         Effective_MHz      => ABI.Megahertz (Peak_MHz),
         Base_MHz           => Base_MHz,
         Max_MHz            => Max_MHz,
         Min_MHz            => Min_MHz,
         Capabilities       => Capabilities,
         Request            => Req,
         Online_CPUs        => ABI.CPU_Count (Natural'Min (Online, Natural (ABI.CPU_Count'Last))));
   end Query_Performance;

end CPU_Power;
