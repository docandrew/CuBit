------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The platform power object (KERN-004): its one operation, Enter_State,
--  as a Call on a CAP_PLATFORM_POWER handle. Shared by the kernel
--  (Platform_Power_Policy, Platform_Power) and the runtime
--  (CuBit.Handles.Power).
--
--  @description
--  A kernel object reached through the ordinary Call (ABI-002): the caller
--  passes the handle and a message exactly as for an endpoint call. The
--  kernel resolves the handle (type, generation, rights: Write) and, for
--  a platform power handle, runs the operation in ring 0 with no process
--  switch, then writes the reply into the caller's message.
--
--  Request (MessageTag.label = Operation'Enum_Rep, length = Request_Words):
--     words (State_Word)  Power_State'Enum_Rep
--     words (Type_A_Word) SLP_TYPa, 0 .. Sleep_Type'Last (S5 only, else 0)
--     words (Type_B_Word) SLP_TYPb, 0 .. Sleep_Type'Last (S5 only, else 0)
--     words (Unused_Word) 0
--  The sleep types are the values acpi.svc evaluated from \_S5; the
--  register targets are the kernel's own, from the FADT it parsed at boot.
--  The caller never names a register.
--
--  Reply (label = the request's, length = Reply_Words):
--     words (Outcome_Word) Refusal'Enum_Rep
--  S5 and Reset do not return when they take effect. Every reply is a
--  refusal; nothing has been written to a register unless the reply is
--  Did_Not_Take_Effect.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Platform_Power_ABI with Pure, SPARK_Mode is

   type Operation is (Enter_State, Set_CPU_Profile, Get_CPU_Performance);
   for Operation use
     (Enter_State         => 1,
      Set_CPU_Profile     => 2,
      Get_CPU_Performance => 3);

   --  The system states the object knows. Wire codes are fixed.
   type Power_State is (S3, S4, S5, Reset);
   for Power_State use (S3 => 3, S4 => 4, S5 => 5, Reset => 16);

   --  SLP_TYPx is a three-bit field (ACPI 6.5, 4.8.3.2.1 and 4.8.3.7).
   Sleep_Type_Bits : constant := 3;
   subtype Sleep_Type is Unsigned_64 range 0 .. 2 ** Sleep_Type_Bits - 1;

   --  Word positions in the Enter_State request and reply.
   State_Word    : constant := 0;
   Type_A_Word   : constant := 1;
   Type_B_Word   : constant := 2;
   Unused_Word   : constant := 3;
   Request_Words : constant := 3;
   Outcome_Word  : constant := 0;
   Reply_Words   : constant := 1;

   --  Why Enter_State came back. Codes start at 1 and are fixed.
   type Refusal is
     (Malformed,               --  wrong length, an unknown state, a nonzero unused word
      Unknown_Operation,       --  the label is no Operation
      Not_Permitted,           --  the handle lacks Write
      Sleep_Type_Out_Of_Range, --  SLP_TYPx wider than its field, or set for Reset
      Not_Yet,                 --  S3 and S4: not implemented (no resume path yet)
      No_Sleep_Registers,      --  the FADT names no usable PM1 or sleep control
      No_Reset_Register,       --  the FADT names no usable reset register
      Unsupported_Register,    --  a register outside system I/O space
      Did_Not_Take_Effect,     --  written; the machine is still running
      In_Progress);            --  another transition holds the CPUs
   for Refusal use
     (Malformed               => 1,
      Unknown_Operation       => 2,
      Not_Permitted           => 3,
      Sleep_Type_Out_Of_Range => 4,
      Not_Yet                 => 5,
      No_Sleep_Registers      => 6,
      No_Reset_Register       => 7,
      Unsupported_Register    => 8,
      Did_Not_Take_Effect     => 9,
      In_Progress             => 10);

   function Refusal_Word (Why : Refusal) return Unsigned_64 is
     (Unsigned_64 (Refusal'Enum_Rep (Why)));

   function Is_Refusal_Word (Word : Unsigned_64) return Boolean is
     (Word in Refusal_Word (Refusal'First) .. Refusal_Word (Refusal'Last));

   ---------------------------------------------------------------------------
   --  CPU HWP / turbo power profiles and live frequency telemetry (PWR-002)
   ---------------------------------------------------------------------------

   type CPU_Profile is (Efficiency, Balanced, Performance);
   for CPU_Profile use
     (Efficiency  => 1,
      Balanced    => 2,
      Performance => 3);

   function Profile_Word (Profile : CPU_Profile) return Unsigned_64 is
     (Unsigned_64 (CPU_Profile'Enum_Rep (Profile)));

   function Is_Profile_Word (Word : Unsigned_64) return Boolean is
     (Word in Profile_Word (CPU_Profile'First) .. Profile_Word (CPU_Profile'Last));

   function To_Profile (Word : Unsigned_64) return CPU_Profile is
     (if Word = Profile_Word (Efficiency) then Efficiency
      elsif Word = Profile_Word (Performance) then Performance
      else Balanced)
   with Pre => Is_Profile_Word (Word);

   function Profile_Name (Profile : CPU_Profile) return String is
     (case Profile is
        when Efficiency  => "EFFICIENCY",
        when Balanced    => "BALANCED",
        when Performance => "PERFORMANCE");

   function Profile_Label (Profile : CPU_Profile) return String is
     (case Profile is
        when Efficiency  => "Efficiency",
        when Balanced    => "Balanced",
        when Performance => "Performance");

   type CPU_Power_Status is (Applied, Unavailable, Not_Permitted, Malformed);
   for CPU_Power_Status use
     (Applied       => 1,
      Unavailable   => 2,
      Not_Permitted => 3,
      Malformed     => 4);

   function Status_Word (Status : CPU_Power_Status) return Unsigned_64 is
     (Unsigned_64 (CPU_Power_Status'Enum_Rep (Status)));

   function Is_Status_Word (Word : Unsigned_64) return Boolean is
     (Word in Status_Word (CPU_Power_Status'First) .. Status_Word (CPU_Power_Status'Last));

   function To_Status (Word : Unsigned_64) return CPU_Power_Status is
     (if Word = Status_Word (Applied) then Applied
      elsif Word = Status_Word (Unavailable) then Unavailable
      elsif Word = Status_Word (Not_Permitted) then Not_Permitted
      else Malformed)
   with Pre => Is_Status_Word (Word);

   type Megahertz is range 0 .. 65_535;
   type Performance_Level is range 0 .. 255;
   type EPP_Level is range 0 .. 255;
   type CPU_Count is range 0 .. 255;

   type HWP_Capabilities is record
      Lowest     : Performance_Level := 0;
      Efficient  : Performance_Level := 0;
      Guaranteed : Performance_Level := 0;
      Highest    : Performance_Level := 0;
   end record;

   type HWP_Request is record
      Minimum : Performance_Level := 0;
      Maximum : Performance_Level := 0;
      Desired : Performance_Level := 0;
      EPP     : EPP_Level         := 16#80#;
   end record;

   type CPU_Performance_Info is record
      Profile            : CPU_Profile      := Balanced;
      HWP_Supported      : Boolean          := False;
      HWP_Active         : Boolean          := False;
      EPP_Supported      : Boolean          := False;
      Turbo_Supported    : Boolean          := False;
      Turbo_Enabled      : Boolean          := False;
      APERF_MPERF_Active : Boolean          := False;
      Effective_MHz      : Megahertz        := 0;
      Base_MHz           : Megahertz        := 0;
      Max_MHz            : Megahertz        := 0;
      Min_MHz            : Megahertz        := 0;
      Capabilities       : HWP_Capabilities := (others => 0);
      Request            : HWP_Request      := (others => <>);
      Online_CPUs        : CPU_Count        := 0;
   end record;

   --  Set_CPU_Profile message layout
   Set_Profile_Word          : constant := 0;
   Set_Profile_Request_Words : constant := 1;
   Set_Profile_Status_Word   : constant := 0;
   Set_Profile_Reply_Words   : constant := 1;

   --  Get_CPU_Performance message layout
   Get_Perf_Request_Words : constant := 0;
   Perf_Flags_Word        : constant := 0;
   Perf_Frequencies_Word  : constant := 1;
   Perf_Caps_Word         : constant := 2;
   Perf_Request_Word      : constant := 3;
   Get_Perf_Reply_Words   : constant := 4;

   --  Flag bit positions inside Perf_Flags_Word (bits 0..7 carry Profile).
   Flag_HWP_Supported      : constant Unsigned_64 := 16#0100#;
   Flag_HWP_Active         : constant Unsigned_64 := 16#0200#;
   Flag_EPP_Supported      : constant Unsigned_64 := 16#0400#;
   Flag_Turbo_Supported    : constant Unsigned_64 := 16#0800#;
   Flag_Turbo_Enabled      : constant Unsigned_64 := 16#1000#;
   Flag_APERF_MPERF_Active : constant Unsigned_64 := 16#2000#;

   function Pack_Flags (Info : CPU_Performance_Info) return Unsigned_64 is
     (Profile_Word (Info.Profile)
      or (if Info.HWP_Supported      then Flag_HWP_Supported      else 0)
      or (if Info.HWP_Active         then Flag_HWP_Active         else 0)
      or (if Info.EPP_Supported      then Flag_EPP_Supported      else 0)
      or (if Info.Turbo_Supported    then Flag_Turbo_Supported    else 0)
      or (if Info.Turbo_Enabled      then Flag_Turbo_Enabled      else 0)
      or (if Info.APERF_MPERF_Active then Flag_APERF_MPERF_Active else 0));

   function Pack_Frequencies (Info : CPU_Performance_Info) return Unsigned_64 is
     (Unsigned_64 (Info.Effective_MHz)
      or Shift_Left (Unsigned_64 (Info.Base_MHz), 16)
      or Shift_Left (Unsigned_64 (Info.Max_MHz), 32)
      or Shift_Left (Unsigned_64 (Info.Min_MHz), 48));

   function Pack_Capabilities (Caps : HWP_Capabilities) return Unsigned_64 is
     (Unsigned_64 (Caps.Lowest)
      or Shift_Left (Unsigned_64 (Caps.Efficient), 8)
      or Shift_Left (Unsigned_64 (Caps.Guaranteed), 16)
      or Shift_Left (Unsigned_64 (Caps.Highest), 24));

   function Pack_Request (Req : HWP_Request; Online : CPU_Count) return Unsigned_64 is
     (Unsigned_64 (Req.Minimum)
      or Shift_Left (Unsigned_64 (Req.Maximum), 8)
      or Shift_Left (Unsigned_64 (Req.Desired), 16)
      or Shift_Left (Unsigned_64 (Req.EPP), 24)
      or Shift_Left (Unsigned_64 (Online), 32));

   function Valid_Flags_Word (Word : Unsigned_64) return Boolean is
     (Is_Profile_Word (Word and 16#FF#));

   function Unpack_Performance
     (Flags_Word, Freq_Word, Caps_Word, Req_Word : Unsigned_64)
      return CPU_Performance_Info
   is
     ((Profile            => To_Profile (Flags_Word and 16#FF#),
       HWP_Supported      => (Flags_Word and Flag_HWP_Supported) /= 0,
       HWP_Active         => (Flags_Word and Flag_HWP_Active) /= 0,
       EPP_Supported      => (Flags_Word and Flag_EPP_Supported) /= 0,
       Turbo_Supported    => (Flags_Word and Flag_Turbo_Supported) /= 0,
       Turbo_Enabled      => (Flags_Word and Flag_Turbo_Enabled) /= 0,
       APERF_MPERF_Active => (Flags_Word and Flag_APERF_MPERF_Active) /= 0,
       Effective_MHz      => Megahertz (Freq_Word and 16#FFFF#),
       Base_MHz           => Megahertz (Shift_Right (Freq_Word, 16) and 16#FFFF#),
       Max_MHz            => Megahertz (Shift_Right (Freq_Word, 32) and 16#FFFF#),
       Min_MHz            => Megahertz (Shift_Right (Freq_Word, 48) and 16#FFFF#),
       Capabilities       =>
         (Lowest     => Performance_Level (Caps_Word and 16#FF#),
          Efficient  => Performance_Level (Shift_Right (Caps_Word, 8) and 16#FF#),
          Guaranteed => Performance_Level (Shift_Right (Caps_Word, 16) and 16#FF#),
          Highest    => Performance_Level (Shift_Right (Caps_Word, 24) and 16#FF#)),
       Request            =>
         (Minimum => Performance_Level (Req_Word and 16#FF#),
          Maximum => Performance_Level (Shift_Right (Req_Word, 8) and 16#FF#),
          Desired => Performance_Level (Shift_Right (Req_Word, 16) and 16#FF#),
          EPP     => EPP_Level (Shift_Right (Req_Word, 24) and 16#FF#)),
       Online_CPUs        => CPU_Count (Shift_Right (Req_Word, 32) and 16#FF#)))
   with Pre => Valid_Flags_Word (Flags_Word);

end Platform_Power_ABI;
