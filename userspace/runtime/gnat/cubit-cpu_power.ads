------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  CPU performance profiles and live HWP/turbo telemetry over power.svc
--  (PWR-002).
--
--  @description
--  Served by power.svc on the same endpoint as CuBit.Power_Requests:
--    * Set_Profile_Label (16#0274#): requires a Desktop_Tag or Console_Tag
--      badge (CuBit.Power_Requests); applies the chosen profile via the
--      kernel's Platform_Power object and answers immediately.
--    * Get_Performance_Label (16#0275#): returns the kernel's current
--      Platform_Power_ABI.CPU_Performance_Info packed in 4 message words.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Platform_Power_ABI;

package CuBit.CPU_Power with Pure, SPARK_Mode is
   package ABI renames Platform_Power_ABI;

   subtype CPU_Profile          is ABI.CPU_Profile;
   subtype CPU_Power_Status     is ABI.CPU_Power_Status;
   subtype Megahertz            is ABI.Megahertz;
   subtype Performance_Level    is ABI.Performance_Level;
   subtype EPP_Level            is ABI.EPP_Level;
   subtype CPU_Performance_Info is ABI.CPU_Performance_Info;

   --  Catalog role (native-runtime-services.ccl: "power-profile") and
   --  kernel-stamped badge ("PWRPRO") for CPU profile control, telemetry, and
   --  policy reload without shutdown authority.
   Profile_Role : constant := 55;
   Profile_Tag  : constant Unsigned_64 := 16#5057_5250_524F_0001#;

   function Is_Profile_Controller (Tag : Unsigned_64) return Boolean is
     (Tag = Profile_Tag);

   --  Labels directly following CuBit.Power_Requests.Request_Label (16#0273#).
   Set_Profile_Label     : constant Unsigned_32 := 16#0274#;
   Get_Performance_Label : constant Unsigned_32 := 16#0275#;
   Reload_Policy_Label   : constant Unsigned_32 := 16#0276#;

   --  Reload_Policy request (1 word): Request_Word
   --  Reload_Policy reply   (2 words): Reply_Request_Word, Reply_Status_Word
   Reload_Request_Words : constant := 1;
   Reload_Reply_Words   : constant := 2;

   --  Set_Profile request (2 words): Request_Word, Profile_Word
   --  Set_Profile reply   (2 words): Reply_Request_Word, Reply_Status_Word
   Set_Request_Words  : constant := 2;
   Request_Word       : constant := 0;
   Profile_Word       : constant := 1;
   Set_Reply_Words    : constant := 2;
   Reply_Request_Word : constant := 0;
   Reply_Status_Word  : constant := 1;

   --  Get_Performance request (0 words)
   --  Get_Performance reply   (4 words, same packed layout as Platform_Power_ABI)
   Get_Request_Words : constant := 0;
   Get_Reply_Words   : constant := ABI.Get_Perf_Reply_Words;

   --  Bounded client deadline: power.svc executes an in-kernel Call (~us).
   Call_Budget_Milliseconds : constant := 500;

   type Reply_Status is
     (Applied,
      Unavailable,
      Not_Approved,
      Malformed);
   for Reply_Status use
     (Applied      => 1,
      Unavailable  => 2,
      Not_Approved => 3,
      Malformed    => 4);

   function Encode_Reply_Status (S : Reply_Status) return Unsigned_64 is
     (Unsigned_64 (Reply_Status'Enum_Rep (S)));

   function Valid_Reply_Status (Word : Unsigned_64) return Boolean is
     (Word in Encode_Reply_Status (Reply_Status'First) .. Encode_Reply_Status (Reply_Status'Last));

   function To_Reply_Status (Word : Unsigned_64) return Reply_Status is
     (if Word = Encode_Reply_Status (Applied) then Applied
      elsif Word = Encode_Reply_Status (Unavailable) then Unavailable
      elsif Word = Encode_Reply_Status (Not_Approved) then Not_Approved
      else Malformed)
   with Pre => Valid_Reply_Status (Word);

   function From_Kernel_Status (S : ABI.CPU_Power_Status) return Reply_Status is
     (case S is
        when ABI.Applied       => Applied,
        when ABI.Unavailable   => Unavailable,
        when ABI.Not_Permitted => Not_Approved,
        when ABI.Malformed     => Malformed);

   function Status_Name (S : Reply_Status) return String is
     (case S is
        when Applied      => "APPLIED",
        when Unavailable  => "UNAVAILABLE",
        when Not_Approved => "NOT_APPROVED",
        when Malformed    => "MALFORMED");

end CuBit.CPU_Power;
