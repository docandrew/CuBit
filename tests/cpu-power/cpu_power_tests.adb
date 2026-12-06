pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Platform_Power_ABI;
with CPU_Power_Policy;
with CuBit.CPU_Power;
with CuBit.Power_Sources;
with Power_Protection_Policy;

procedure CPU_Power_Tests is
   package ABI renames Platform_Power_ABI;
   package Pol renames CPU_Power_Policy;
   package CP  renames CuBit.CPU_Power;
   package PS  renames CuBit.Power_Sources;
   package PPP renames Power_Protection_Policy;
   use type ABI.CPU_Profile, ABI.CPU_Power_Status, ABI.Megahertz,
            ABI.Performance_Level, ABI.EPP_Level, ABI.CPU_Count,
            ABI.CPU_Performance_Info, CP.Reply_Status,
            PPP.Threshold_Percent, PPP.Charge_Percent, PPP.Profile_Reason;

   Passed : Natural := 0;

   procedure Check (Cond : Boolean; Name : String) is
   begin
      if not Cond then
         Put_Line ("FAIL: " & Name);
         raise Program_Error with Name;
      end if;
      Passed := Passed + 1;
   end Check;

   --  Intel N150 Gracemont style HWP capabilities:
   --  Highest=36 (3.6 GHz), Guaranteed=8 (800 MHz), Efficient=8, Lowest=8.
   N150_Raw : constant Unsigned_64 :=
     36 or Shift_Left (8, 8) or Shift_Left (8, 16) or Shift_Left (8, 24);
   N150_Caps : constant ABI.HWP_Capabilities := Pol.Decode_Capabilities (N150_Raw);

   --  Desktop Core style: Highest=48, Guaranteed=24, Efficient=10, Lowest=4.
   Core_Raw : constant Unsigned_64 :=
     48 or Shift_Left (24, 8) or Shift_Left (10, 16) or Shift_Left (4, 24);
   Core_Caps : constant ABI.HWP_Capabilities := Pol.Decode_Capabilities (Core_Raw);

   --  Malformed firmware: Lowest > Highest (200 > 40).
   Bad_Raw  : constant Unsigned_64 :=
     40 or Shift_Left (250, 8) or Shift_Left (10, 16) or Shift_Left (200, 24);
   Bad_Caps : constant ABI.HWP_Capabilities := Pol.Decode_Capabilities (Bad_Raw);

   Req : ABI.HWP_Request;
   Encoded : Unsigned_64;
   Decoded : Pol.Set_Profile_Request;
begin
   Check (N150_Caps.Lowest = 8 and N150_Caps.Efficient = 8
          and N150_Caps.Guaranteed = 8 and N150_Caps.Highest = 36,
          "N150 capabilities decode");
   Check (Core_Caps.Lowest = 4 and Core_Caps.Efficient = 10
          and Core_Caps.Guaranteed = 24 and Core_Caps.Highest = 48,
          "Core capabilities decode");
   Check (Bad_Caps.Lowest <= Bad_Caps.Highest
          and Bad_Caps.Guaranteed in Bad_Caps.Lowest .. Bad_Caps.Highest
          and Bad_Caps.Efficient in Bad_Caps.Lowest .. Bad_Caps.Highest,
          "Malformed capabilities clamped safely");

   --  Profile requests on Core
   Req := Pol.Request_For (ABI.Performance, Core_Caps, EPP_Supported => True);
   Check (Req.Minimum = 10 and Req.Maximum = 48 and Req.Desired = 0 and Req.EPP = 16#00#,
          "Performance profile request");
   Encoded := Pol.Encode_Request (Req);
   Check ((Encoded and 16#FF#) = 10
          and (Shift_Right (Encoded, 8) and 16#FF#) = 48
          and (Shift_Right (Encoded, 16) and 16#FF#) = 0
          and (Shift_Right (Encoded, 24) and 16#FF#) = 0
          and Shift_Right (Encoded, 32) = 0,
          "Encode_Request Performance");

   Req := Pol.Request_For (ABI.Balanced, Core_Caps, EPP_Supported => True);
   Check (Req.Minimum = 4 and Req.Maximum = 48 and Req.Desired = 0 and Req.EPP = 16#80#,
          "Balanced profile request");

   Req := Pol.Request_For (ABI.Efficiency, Core_Caps, EPP_Supported => True);
   Check (Req.Minimum = 4 and Req.Maximum = 24 and Req.Desired = 0 and Req.EPP = 16#C0#,
          "Efficiency profile caps at Guaranteed");

   Req := Pol.Request_For (ABI.Efficiency, Core_Caps, EPP_Supported => False);
   Check (Req.EPP = 0, "No EPP clears EPP byte");

   --  MHz estimation (N150 806 MHz base, Guaranteed=8, Highest=36 => 3627 MHz)
   Check (Pol.Estimate_MHz (36, 8, 806) = 3627, "N150 max turbo MHz estimate");
   Check (Pol.Estimate_MHz (8, 8, 806) = 806, "N150 base MHz estimate");
   Check (Pol.Estimate_MHz (36, 0, 806) = 0, "Zero guaranteed does not divide by zero");
   Check (Pol.Estimate_MHz (255, 1, 65_535) = ABI.Megahertz'Last, "Estimate saturates cleanly");

   --  APERF / MPERF effective MHz
   Check (Pol.Effective_MHz (806, 3_600_000, 806_000) = 3600, "APERF/MPERF 3.6 GHz turbo");
   Check (Pol.Effective_MHz (806, 0, 806_000) = 0, "APERF=0 -> 0 MHz");
   Check (Pol.Effective_MHz (806, 806_000, 0) = 0, "MPERF=0 -> 0 MHz");
   Check (Pol.Effective_MHz (806, Unsigned_64'Last, Unsigned_64'Last) = 806,
          "Huge APERF/MPERF no overflow");
   Check (Pol.Effective_MHz (806, Unsigned_64'Last, 1) = ABI.Megahertz'Last,
          "Extreme APERF/MPERF saturates");

   --  IA32_MISC_ENABLE turbo disable bit 38
   Check (Pol.Turbo_Allowed (True, 0), "Turbo allowed when bit 38 clear");
   Check (not Pol.Turbo_Allowed (True, Shift_Left (1, 38)), "Turbo disabled when bit 38 set");
   Check (not Pol.Turbo_Allowed (False, 0), "Turbo disallowed when unsupported");

   --  Set_CPU_Profile request decoding
   Decoded := Pol.Decode_Set_Profile
     (True, ABI.Operation'Enum_Rep (ABI.Set_CPU_Profile), ABI.Set_Profile_Request_Words,
      ABI.Profile_Word (ABI.Performance), 0, 0, 0);
   Check (Decoded.Valid and then Decoded.Profile = ABI.Performance, "Valid Set_CPU_Profile");

   Decoded := Pol.Decode_Set_Profile
     (False, ABI.Operation'Enum_Rep (ABI.Set_CPU_Profile), ABI.Set_Profile_Request_Words,
      ABI.Profile_Word (ABI.Performance), 0, 0, 0);
   Check (not Decoded.Valid and then Decoded.Status = ABI.Not_Permitted, "Read-only handle refused");

   Decoded := Pol.Decode_Set_Profile
     (True, ABI.Operation'Enum_Rep (ABI.Set_CPU_Profile), ABI.Set_Profile_Request_Words,
      99, 0, 0, 0);
   Check (not Decoded.Valid and then Decoded.Status = ABI.Malformed, "Invalid profile word refused");

   Decoded := Pol.Decode_Set_Profile
     (True, ABI.Operation'Enum_Rep (ABI.Set_CPU_Profile), ABI.Set_Profile_Request_Words,
      ABI.Profile_Word (ABI.Balanced), 1, 0, 0);
   Check (not Decoded.Valid and then Decoded.Status = ABI.Malformed, "Nonzero trailing word refused");

   --  Pack / Unpack round-trip
   declare
      Original : constant ABI.CPU_Performance_Info :=
        (Profile            => ABI.Performance,
         HWP_Supported      => True,
         HWP_Active         => True,
         EPP_Supported      => True,
         Turbo_Supported    => True,
         Turbo_Enabled      => True,
         APERF_MPERF_Active => True,
         Effective_MHz      => 3412,
         Base_MHz           => 806,
         Max_MHz            => 3627,
         Min_MHz            => 806,
         Capabilities       => N150_Caps,
         Request            => Pol.Request_For (ABI.Performance, N150_Caps, True),
         Online_CPUs        => 4);
      W0 : constant Unsigned_64 := ABI.Pack_Flags (Original);
      W1 : constant Unsigned_64 := ABI.Pack_Frequencies (Original);
      W2 : constant Unsigned_64 := ABI.Pack_Capabilities (Original.Capabilities);
      W3 : constant Unsigned_64 := ABI.Pack_Request (Original.Request, Original.Online_CPUs);
   begin
      Check (ABI.Valid_Flags_Word (W0), "Packed flags valid");
      Check (ABI.Unpack_Performance (W0, W1, W2, W3) = Original, "Pack/Unpack round-trip");
   end;

   --  CuBit.CPU_Power status mapping
   Check (CP.From_Kernel_Status (ABI.Applied) = CP.Applied, "Kernel Applied maps to Applied");
   Check (CP.From_Kernel_Status (ABI.Unavailable) = CP.Unavailable, "Kernel Unavailable maps");
   Check (CP.From_Kernel_Status (ABI.Not_Permitted) = CP.Not_Approved, "Kernel Not_Permitted maps");

   --  Power_Protection_Policy evaluation, charge step-up ladder & config parsers
   declare
      Prot_On : constant PPP.Protection_Policy :=
        (Enabled                    => True,
         Low_Percent                => 10,
         Auto_Efficiency_On_Battery => True,
         Balanced_Percent           => 25,
         Performance_Percent        => 80);
      Prot_Off : constant PPP.Protection_Policy :=
        (Enabled                    => False,
         Low_Percent                => 10,
         Auto_Efficiency_On_Battery => True,
         Balanced_Percent           => 25,
         Performance_Percent        => 80);
      Charging_Low : constant PS.Summary :=
        (Batteries => 1, Runs_On => PS.Mains, State => PS.Charging, Fresh => PS.Fresh,
         Charge => (Known => True, Value => 150), Low => PS.Set, others => <>);
      Charging_Mid : constant PS.Summary :=
        (Batteries => 1, Runs_On => PS.Mains, State => PS.Charging, Fresh => PS.Fresh,
         Charge => (Known => True, Value => 500), Low => PS.Clear, others => <>);
      Charging_High : constant PS.Summary :=
        (Batteries => 1, Runs_On => PS.Mains, State => PS.Charging, Fresh => PS.Fresh,
         Charge => (Known => True, Value => 850), Low => PS.Clear, others => <>);
      Mains_Full : constant PS.Summary :=
        (Batteries => 1, Runs_On => PS.Mains, State => PS.Full, Fresh => PS.Fresh,
         Charge => (Known => True, Value => 1000), Low => PS.Clear, others => <>);
      Desktop_Mains : constant PS.Summary :=
        (Batteries => 0, Runs_On => PS.Mains, State => PS.Online, Fresh => PS.Fresh,
         others => <>);
      Batt_Normal : constant PS.Summary :=
        (Batteries => 1, Runs_On => PS.Battery, State => PS.Discharging, Fresh => PS.Fresh,
         Charge => (Known => True, Value => 500), Low => PS.Clear, others => <>);
      Batt_Critical : constant PS.Summary :=
        (Batteries => 1, Runs_On => PS.Battery, State => PS.Discharging, Fresh => PS.Fresh,
         Charge => (Known => True, Value => 90), Low => PS.Clear, others => <>);
      Batt_Stale : constant PS.Summary :=
        (Batteries => 1, Runs_On => PS.Battery, State => PS.Discharging, Fresh => PS.Stale,
         Charge => (Known => True, Value => 50), Low => PS.Clear, others => <>);
      V : PPP.Policy_Verdict;
   begin
      V := PPP.Evaluate (Prot_On, ABI.Performance, Charging_Low);
      Check (not V.Trigger_Shutdown
             and then V.Profile_Override
             and then V.Reason = PPP.Charging_Step_Up
             and then V.Desired_Profile = ABI.Efficiency,
             "Mains at 15% never shuts down and holds Efficiency below 25%");
      V := PPP.Evaluate (Prot_On, ABI.Performance, Charging_Mid);
      Check (not V.Trigger_Shutdown
             and then V.Profile_Override
             and then V.Reason = PPP.Charging_Step_Up
             and then V.Desired_Profile = ABI.Balanced,
             "Mains at 50% steps up to Balanced (25%..79%)");
      V := PPP.Evaluate (Prot_On, ABI.Performance, Charging_High);
      Check (not V.Trigger_Shutdown
             and then not V.Profile_Override
             and then V.Reason = PPP.Preferred
             and then V.Desired_Profile = ABI.Performance,
             "Mains at 85% steps up to Performance (>= 80%)");
      V := PPP.Evaluate (Prot_On, ABI.Balanced, Charging_High);
      Check (not V.Profile_Override and then V.Desired_Profile = ABI.Balanced,
             "Balanced preference is never promoted above Balanced");
      V := PPP.Evaluate (Prot_On, ABI.Performance, Mains_Full);
      Check (not V.Profile_Override and then V.Desired_Profile = ABI.Performance,
             "Full battery always restores preferred profile");
      V := PPP.Evaluate (Prot_On, ABI.Performance, Desktop_Mains);
      Check (not V.Profile_Override and then V.Desired_Profile = ABI.Performance,
             "Desktop without battery uses preferred profile");
      V := PPP.Evaluate (Prot_On, ABI.Performance, Batt_Normal);
      Check (not V.Trigger_Shutdown and then V.Profile_Override
             and then V.Reason = PPP.On_Battery_Efficiency
             and then V.Desired_Profile = ABI.Efficiency,
             "Battery auto-switches to Efficiency");
      V := PPP.Evaluate (Prot_On, ABI.Balanced, Batt_Critical);
      Check (V.Trigger_Shutdown, "Fresh battery below 10% triggers shutdown when enabled");
      V := PPP.Evaluate (Prot_Off, ABI.Balanced, Batt_Critical);
      Check (not V.Trigger_Shutdown, "Disabled protection never triggers shutdown");
      V := PPP.Evaluate (Prot_On, ABI.Balanced, Batt_Stale);
      Check (not V.Trigger_Shutdown, "Stale battery without Low flag never triggers shutdown");
      Check (PPP.Parse_Profile ("performance") = ABI.Performance, "Parse performance");
      Check (PPP.Parse_Profile ("efficiency") = ABI.Efficiency, "Parse efficiency");
      Check (PPP.Parse_Profile ("garbage", ABI.Balanced) = ABI.Balanced, "Parse invalid profile default");
      Check (PPP.Parse_Boolean ("true") and then not PPP.Parse_Boolean ("false"), "Parse booleans");
      Check (PPP.Parse_Threshold ("15") = 15 and then PPP.Parse_Threshold ("99", 10) = 10, "Parse thresholds");
      Check (PPP.Parse_Charge_Percent ("0", 25) = 0
             and then PPP.Parse_Charge_Percent ("80", 25) = 80
             and then PPP.Parse_Charge_Percent ("100", 25) = 100
             and then PPP.Parse_Charge_Percent ("150", 25) = 25,
             "Parse charge step-up percentages");
   end;

   Put_Line ("cpu-power hosted tests:" & Natural'Image (Passed) & " passed");
end CPU_Power_Tests;
