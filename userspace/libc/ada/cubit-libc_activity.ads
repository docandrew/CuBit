------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  This process's activity wait for C programs (<cubit/activity.h>) on IPC
--  revision 2 (Notification_ABI.Endpoint_Activity + bound notification).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Interfaces.C; use type Interfaces.C.int;

package CuBit.Libc_Activity is

   --  <cubit/activity.h> cubit_activity_result.
   Activity_Work        : constant Interfaces.C.int := 1;
   Activity_Deadline    : constant Interfaces.C.int := 2;
   Activity_Unavailable : constant Interfaces.C.int := -1;

   --  Wait until there is work or Deadline (absolute kernel milliseconds,
   --  as cubit_channel_now; CUBIT_CHANNEL_FOREVER: none) passes.
   function Wait_Activity (Deadline : Unsigned_64) return Interfaces.C.int
   with Export, Convention => C, External_Name => "cubit_wait_activity";

   --  End this process's activity wait (another thread's, or the next one).
   procedure Wake_Activity
   with Export, Convention => C, External_Name => "cubit_wake_activity";

end CuBit.Libc_Activity;
