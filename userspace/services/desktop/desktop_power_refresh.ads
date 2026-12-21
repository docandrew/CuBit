------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The Deskbar's Battery item talking to power.svc (PWR-004 slice 1),
--  never waiting on it: Watch and Read_Now IPCs run asynchronously on
--  Desktop_Async_Worker Lane 2 signaling Badge_Async_Worker (16#0100#).
------------------------------------------------------------------------------
with Interfaces;
with CuBit.Power_Sources;
with Desktop_Async_Worker;

package Desktop_Power_Refresh with SPARK_Mode => On is
   use type Interfaces.Unsigned_64;
   Worker_Wake_Badge : constant Interfaces.Unsigned_64 :=
     Desktop_Async_Worker.Worker_Wake_Badge;

   function Granted return Boolean
   with Global => (Input => Desktop_Async_Worker.Lock_Held),
        Pre    => not Desktop_Async_Worker.Lock_Held;

   --  Arm the waker watch and poll whenever the leaf notification fires
   --  (or Next_Due retry expires). Non-blocking on the main loop.
   procedure Start (Now : Interfaces.Unsigned_64; Sequence : in out Interfaces.Unsigned_64)
   with Pre  => not Desktop_Async_Worker.Lock_Held,
        Post => not Desktop_Async_Worker.Lock_Held;

   --  The panel opened: enqueue an asynchronous source read.
   procedure Read_Now (Sequence : in out Interfaces.Unsigned_64)
   with Pre  => not Desktop_Async_Worker.Lock_Held,
        Post => not Desktop_Async_Worker.Lock_Held;

   function Has_Ready return Boolean
   with Global => (Input => Desktop_Async_Worker.Lock_Held),
        Pre    => not Desktop_Async_Worker.Lock_Held;

   --  The newest summary. Have: one was decoded and power.svc still
   --  answers; Fresh is cleared by Take.
   procedure Take (Value : out CuBit.Power_Sources.Summary; Have, Fresh : out Boolean)
   with Pre  => not Desktop_Async_Worker.Lock_Held,
        Post => not Desktop_Async_Worker.Lock_Held;

   --  When Start must run again for a retry (0: nothing due).
   function Next_Due return Interfaces.Unsigned_64
   with Global => (Input => Desktop_Async_Worker.Lock_Held),
        Pre    => not Desktop_Async_Worker.Lock_Held;

   procedure Stop
   with Pre  => not Desktop_Async_Worker.Lock_Held,
        Post => not Desktop_Async_Worker.Lock_Held;
end Desktop_Power_Refresh;
