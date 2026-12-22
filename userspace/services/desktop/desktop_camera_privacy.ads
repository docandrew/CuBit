------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Unforgeable Deskbar Camera Privacy Observer (polls camera.svc's ground-truth
--  Op_Camera_Privacy_Status via Desktop's optional "camera" capability).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Desktop_Camera_Privacy is
   --  Poll camera.svc at most every 500 ms (bounded 50 ms IPC timeout; no-op
   --  when the optional "camera" endpoint is absent). Sets Changed = True when
   --  Active, Present, Sessions, or the ~1 Hz active pulse phase flips.
   procedure Poll (Now_Ms : Unsigned_64; Changed : out Boolean);

   function Present return Boolean;
   function Active return Boolean;
   function Active_Sessions return Natural;
   function Pulse_Phase return Boolean;
   function Next_Due_Ms return Unsigned_64;

   function Row_Text return String;
end Desktop_Camera_Privacy;
