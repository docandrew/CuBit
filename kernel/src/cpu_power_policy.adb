-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
-------------------------------------------------------------------------------
pragma Ada_2022;

package body CPU_Power_Policy with SPARK_Mode => On is

   function Clamp
     (Value, Low, High : ABI.Performance_Level) return ABI.Performance_Level
   is
     (if Value < Low then Low
      elsif Value > High then High
      else Value)
   with Pre  => Low <= High,
        Post => Clamp'Result in Low .. High;

   function Decode_Capabilities (MSR_Value : Unsigned_64) return ABI.HWP_Capabilities is
      Raw_Highest    : constant ABI.Performance_Level :=
        ABI.Performance_Level (MSR_Value and 16#FF#);
      Raw_Guaranteed : constant ABI.Performance_Level :=
        ABI.Performance_Level (Shift_Right (MSR_Value, 8) and 16#FF#);
      Raw_Efficient  : constant ABI.Performance_Level :=
        ABI.Performance_Level (Shift_Right (MSR_Value, 16) and 16#FF#);
      Raw_Lowest     : constant ABI.Performance_Level :=
        ABI.Performance_Level (Shift_Right (MSR_Value, 24) and 16#FF#);
      Highest        : constant ABI.Performance_Level :=
        (if Raw_Highest >= Raw_Lowest then Raw_Highest else Raw_Lowest);
      Lowest         : constant ABI.Performance_Level :=
        (if Raw_Lowest <= Highest then Raw_Lowest else Highest);
   begin
      return
        (Lowest     => Lowest,
         Efficient  => Clamp (Raw_Efficient, Lowest, Highest),
         Guaranteed => Clamp (Raw_Guaranteed, Lowest, Highest),
         Highest    => Highest);
   end Decode_Capabilities;

   function Request_For
     (Profile       : ABI.CPU_Profile;
      Capabilities  : ABI.HWP_Capabilities;
      EPP_Supported : Boolean) return ABI.HWP_Request
   is
      Eff_Cap : constant ABI.Performance_Level :=
        (if Capabilities.Guaranteed >= Capabilities.Efficient
         then Capabilities.Guaranteed
         else Capabilities.Efficient);
   begin
      case Profile is
         when ABI.Efficiency =>
            return
              (Minimum => Capabilities.Lowest,
               Maximum => Eff_Cap,
               Desired => 0,
               EPP     => (if EPP_Supported then EPP_Efficiency else 0));
         when ABI.Balanced =>
            return
              (Minimum => Capabilities.Lowest,
               Maximum => Capabilities.Highest,
               Desired => 0,
               EPP     => (if EPP_Supported then EPP_Balanced else 0));
         when ABI.Performance =>
            return
              (Minimum => Capabilities.Efficient,
               Maximum => Capabilities.Highest,
               Desired => 0,
               EPP     => (if EPP_Supported then EPP_Performance else 0));
      end case;
   end Request_For;

   function Estimate_MHz
     (Level      : ABI.Performance_Level;
      Guaranteed : ABI.Performance_Level;
      Base_MHz   : ABI.Megahertz) return ABI.Megahertz
   is
      Product : Unsigned_64;
      Scaled  : Unsigned_64;
   begin
      if Guaranteed = 0 or else Base_MHz = 0 or else Level = 0 then
         return 0;
      end if;
      --  Base_MHz <= 65_535, Level <= 255 => Product <= 16_711_425 (zero overflow).
      Product := Unsigned_64 (Base_MHz) * Unsigned_64 (Level);
      Scaled  := Product / Unsigned_64 (Guaranteed);
      if Scaled > Unsigned_64 (ABI.Megahertz'Last) then
         return ABI.Megahertz'Last;
      end if;
      return ABI.Megahertz (Scaled);
   end Estimate_MHz;

   function Effective_MHz
     (Base_MHz    : ABI.Megahertz;
      Delta_APERF : Unsigned_64;
      Delta_MPERF : Unsigned_64) return ABI.Megahertz
   is
      Max_Safe_APERF : constant Unsigned_64 :=
        Unsigned_64'Last / Unsigned_64 (ABI.Megahertz'Last);
      Scaled : Unsigned_64;
   begin
      if Base_MHz = 0 or else Delta_MPERF = 0 or else Delta_APERF = 0 then
         return 0;
      end if;
      if Delta_APERF <= Max_Safe_APERF then
         Scaled := (Unsigned_64 (Base_MHz) * Delta_APERF) / Delta_MPERF;
      else
         declare
            Quot : constant Unsigned_64 := Delta_APERF / Delta_MPERF;
         begin
            if Quot > Unsigned_64 (ABI.Megahertz'Last) then
               return ABI.Megahertz'Last;
            end if;
            Scaled := Unsigned_64 (Base_MHz) * Quot;
         end;
      end if;
      if Scaled > Unsigned_64 (ABI.Megahertz'Last) then
         return ABI.Megahertz'Last;
      end if;
      return ABI.Megahertz (Scaled);
   end Effective_MHz;

   function Decode_Set_Profile
     (Writable : Boolean;
      Label    : Unsigned_32;
      Length   : Unsigned_8;
      W0, W1, W2, W3 : Unsigned_64) return Set_Profile_Request
   is
   begin
      if not Writable then
         return (Valid => False, Status => ABI.Not_Permitted);
      end if;
      if Label /= ABI.Operation'Enum_Rep (ABI.Set_CPU_Profile)
        or else Length /= ABI.Set_Profile_Request_Words
        or else not ABI.Is_Profile_Word (W0)
        or else W1 /= 0 or else W2 /= 0 or else W3 /= 0
      then
         return (Valid => False, Status => ABI.Malformed);
      end if;
      return (Valid => True, Profile => ABI.To_Profile (W0));
   end Decode_Set_Profile;

end CPU_Power_Policy;
