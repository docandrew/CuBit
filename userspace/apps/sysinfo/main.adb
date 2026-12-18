------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  sysinfo.app: lightweight typed system info tool returning Sysinfo_Result
--  via CuBit's manifest-declared Process_Result channel.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Monotonic;
with CuBit.System_Facts;
with Parameters;
with Process_Result;

procedure Main is
   Params  : constant Parameters.Sysinfo_Parameters_Value := Parameters.Value;
   Reading : constant CuBit.Monotonic.Reading := CuBit.Monotonic.Read;
   Ms      : constant Integer_64 :=
     (if Reading.Available then Integer_64 (Reading.Microseconds / 1_000)
      else Integer_64 (CuBit.Monotonic.Milliseconds));
   Secs    : constant Integer_64 := Ms / 1_000;
   Detail  : constant String :=
     (if Params.verbose then "CuBit SPARK microkernel + capability userspace (fast published clock)"
      else "CuBit OS");
begin
   Process_Result.Return_Value
     ((os        => Process_Result.To_Text ("CuBit"),
       arch      => Process_Result.To_Text
         (case CuBit.System_Facts.Architecture is
            when CuBit.System_Facts.SP.X86_64  => "x86_64",
            when CuBit.System_Facts.SP.AArch64 => "aarch64",
            when CuBit.System_Facts.SP.Unknown => "unknown"),
       uptime_ms => Ms,
       uptime_s  => Secs,
       clock_ok  => Reading.Available,
       detail    => Process_Result.To_Text (Detail)));
end Main;
