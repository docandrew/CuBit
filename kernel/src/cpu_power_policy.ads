-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Pure, SPARK-proved Intel HWP policy, MSR encoding/decoding, APERF/MPERF
-- effective frequency math, and Platform_Power_ABI request decoding for
-- CPU power profiles (PWR-002).
--
-- @description
-- Hardware MSR reads and writes live in CPU_Power (SPARK_Mode => Off, via
-- Msr_Safe). Every calculation, clamping rule, bitfield layout, and message
-- validation lives here with zero side effects and zero exceptions.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Platform_Power_ABI;

package CPU_Power_Policy with SPARK_Mode => On, Pure is
   package ABI renames Platform_Power_ABI;
   use type ABI.CPU_Profile, ABI.CPU_Power_Status, ABI.Megahertz,
            ABI.Performance_Level, ABI.EPP_Level;

   EPP_Performance : constant ABI.EPP_Level := 16#00#;
   EPP_Balanced    : constant ABI.EPP_Level := 16#80#;
   EPP_Efficiency  : constant ABI.EPP_Level := 16#C0#;

   --  IA32_MISC_ENABLE (0x1A0) bit 38: Turbo Mode Disable (1 = disabled).
   Misc_Enable_Turbo_Disable : constant Unsigned_64 := 16#0000_0040_0000_0000#;

   --  IA32_PM_ENABLE (0x770) bit 0: HWP_Enable.
   PM_Enable_HWP : constant Unsigned_64 := 1;

   function Turbo_Allowed (Turbo_Supported : Boolean; Misc_Enable : Unsigned_64) return Boolean is
     (Turbo_Supported and then (Misc_Enable and Misc_Enable_Turbo_Disable) = 0);

   --  Decode IA32_HWP_CAPABILITIES (0x771):
   --    [7:0]   Highest_Performance
   --    [15:8]  Guaranteed_Performance
   --    [23:16] Most_Efficient_Performance
   --    [31:24] Lowest_Performance
   --  Normalizes bounds defensively so Lowest <= Highest always holds.
   function Decode_Capabilities (MSR_Value : Unsigned_64) return ABI.HWP_Capabilities
   with Post => Decode_Capabilities'Result.Lowest <= Decode_Capabilities'Result.Highest
                and then Decode_Capabilities'Result.Guaranteed >= Decode_Capabilities'Result.Lowest
                and then Decode_Capabilities'Result.Guaranteed <= Decode_Capabilities'Result.Highest
                and then Decode_Capabilities'Result.Efficient >= Decode_Capabilities'Result.Lowest
                and then Decode_Capabilities'Result.Efficient <= Decode_Capabilities'Result.Highest;

   --  Compute IA32_HWP_REQUEST fields for a chosen profile and CPU capabilities.
   --  When EPP_Supported is False, EPP is 0 (bits 31:24 reserved 0 per SDM).
   function Request_For
     (Profile       : ABI.CPU_Profile;
      Capabilities  : ABI.HWP_Capabilities;
      EPP_Supported : Boolean) return ABI.HWP_Request
   with Pre  => Capabilities.Lowest <= Capabilities.Highest
                and then Capabilities.Guaranteed in Capabilities.Lowest .. Capabilities.Highest
                and then Capabilities.Efficient in Capabilities.Lowest .. Capabilities.Highest,
        Post => Request_For'Result.Minimum >= Capabilities.Lowest
                and then Request_For'Result.Maximum <= Capabilities.Highest
                and then Request_For'Result.Minimum <= Request_For'Result.Maximum
                and then Request_For'Result.Desired = 0
                and then (if not EPP_Supported then Request_For'Result.EPP = 0);

   --  Encode IA32_HWP_REQUEST (0x774):
   --    [7:0]   Minimum_Performance
   --    [15:8]  Maximum_Performance
   --    [23:16] Desired_Performance
   --    [31:24] Energy_Performance_Preference
   --    [63:32] 0 (Activity_Window = 0 hardware default, Package_Control = 0)
   function Encode_Request (Req : ABI.HWP_Request) return Unsigned_64 is
     (Unsigned_64 (Req.Minimum)
      or Shift_Left (Unsigned_64 (Req.Maximum), 8)
      or Shift_Left (Unsigned_64 (Req.Desired), 16)
      or Shift_Left (Unsigned_64 (Req.EPP), 24))
   with Post =>
     (Encode_Request'Result and 16#FF#) = Unsigned_64 (Req.Minimum)
     and then (Shift_Right (Encode_Request'Result, 8) and 16#FF#) = Unsigned_64 (Req.Maximum)
     and then (Shift_Right (Encode_Request'Result, 16) and 16#FF#) = Unsigned_64 (Req.Desired)
     and then (Shift_Right (Encode_Request'Result, 24) and 16#FF#) = Unsigned_64 (Req.EPP)
     and then Shift_Right (Encode_Request'Result, 32) = 0;

   --  Estimate frequency in MHz for a performance level relative to the
   --  guaranteed level and TSC/base frequency. Saturates at Megahertz'Last;
   --  returns 0 when Guaranteed or Base_MHz is 0.
   function Estimate_MHz
     (Level      : ABI.Performance_Level;
      Guaranteed : ABI.Performance_Level;
      Base_MHz   : ABI.Megahertz) return ABI.Megahertz
   with Post =>
     (if Guaranteed = 0 or else Base_MHz = 0 or else Level = 0 then Estimate_MHz'Result = 0);

   --  Compute effective clock frequency in MHz from an APERF/MPERF counter
   --  delta pair: Base_MHz * Delta_APERF / Delta_MPERF, overflow-safe and
   --  clamped to Megahertz'Last. Returns 0 if Base_MHz = 0 or Delta_MPERF = 0.
   function Effective_MHz
     (Base_MHz    : ABI.Megahertz;
      Delta_APERF : Unsigned_64;
      Delta_MPERF : Unsigned_64) return ABI.Megahertz
   with Post =>
     (if Base_MHz = 0 or else Delta_MPERF = 0 or else Delta_APERF = 0 then Effective_MHz'Result = 0);

   --  Decode a Set_CPU_Profile request arriving via Platform_Power.Call.
   type Set_Profile_Request (Valid : Boolean := False) is record
      case Valid is
         when True =>
            Profile : ABI.CPU_Profile := ABI.Balanced;
         when False =>
            Status  : ABI.CPU_Power_Status := ABI.Malformed;
      end case;
   end record;

   function Decode_Set_Profile
     (Writable : Boolean;
      Label    : Unsigned_32;
      Length   : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64) return Set_Profile_Request
   with Post =>
     (if Decode_Set_Profile'Result.Valid then
        Writable
        and then Label = ABI.Operation'Enum_Rep (ABI.Set_CPU_Profile)
        and then Length = ABI.Set_Profile_Request_Words
        and then ABI.Is_Profile_Word (W0)
        and then W1 = 0 and then W2 = 0 and then W3 = 0
      else
        (if not Writable then Decode_Set_Profile'Result.Status = ABI.Not_Permitted
         else Decode_Set_Profile'Result.Status = ABI.Malformed));

   --  Validate a Get_CPU_Performance request arriving via Platform_Power.Call.
   function Valid_Get_Performance
     (Label  : Unsigned_32;
      Length : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64) return Boolean is
     (Label = ABI.Operation'Enum_Rep (ABI.Get_CPU_Performance)
      and then Length = ABI.Get_Perf_Request_Words
      and then W0 = 0 and then W1 = 0 and then W2 = 0 and then W3 = 0);

end CPU_Power_Policy;
