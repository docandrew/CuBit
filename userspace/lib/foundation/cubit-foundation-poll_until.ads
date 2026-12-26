------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded monotonic MMIO/hardware readiness probe (FOUND-001.3).
--
--  @description
--  Requires an explicit monotonic millisecond budget and honors Stop_Requested
--  so missing or wedged hardware can never cause unbounded iteration spins
--  (such as tpm.drv's former 4M-read probe loop).
------------------------------------------------------------------------------
pragma Ada_2022;

generic
   with function Condition return Boolean;
procedure CuBit.Foundation.Poll_Until
  (Budget_Ms      : Milliseconds;
   Timed_Out      : out Boolean;
   Check_Interval : Positive := 64);
