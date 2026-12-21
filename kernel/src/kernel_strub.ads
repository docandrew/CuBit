------------------------------------------------------------------------------
--  CuBit Kernel
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Interrupt-safe Ring-0 GCC stack-scrubbing runtime hooks (__strub_enter,
--  __strub_update, __strub_leave) required by SPARKTLSCrypto strub functions.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Kernel_Strub with SPARK_Mode => Off is

   procedure Strub_Enter (Watermark : access Unsigned_64)
     with Export, Convention => C, External_Name => "__strub_enter";

   procedure Strub_Update (Watermark : access Unsigned_64)
     with Export, Convention => C, External_Name => "__strub_update";

   procedure Strub_Leave (Watermark : access Unsigned_64)
     with Export, Convention => C, External_Name => "__strub_leave";

end Kernel_Strub;
