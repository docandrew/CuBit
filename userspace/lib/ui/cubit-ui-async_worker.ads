------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Reusable asynchronous background worker for CuBit.UI applications.
--  Runs blocking I/O, network fetches, media decoding, or long computations
--  off the UI thread with 0% idle CPU and automatically wakes CuBit.UI.App
--  (`Activity_Wait => True`, `On_Activity`) whenever a job completes.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Threads;

generic
   type Job_Type is private;
   type Result_Type is private;
   Empty_Job    : Job_Type;
   Empty_Result : Result_Type;
   with procedure Execute (Job : Job_Type; Result : out Result_Type);
   Queue_Capacity : Positive := 16;
   Stack_Bytes    : CuBit.Threads.Stack_Size_Bytes := CuBit.Threads.Default_Stack_Bytes;
package CuBit.UI.Async_Worker is

   --  Start the dedicated background worker thread (idempotent).
   --  Returns Started = True when the worker is ready to accept jobs.
   procedure Start (Started : out Boolean);

   --  Signal the worker to stop cleanly after finishing its current job.
   procedure Stop;

   --  Non-blocking O(1) submission from the UI thread.
   --  Never blocks the UI loop; returns Accepted = False only if the bounded
   --  queue is full or the worker has not been started.
   procedure Submit (Job : Job_Type; Accepted : out Boolean);

   --  Non-blocking O(1) drain of one completed result on the UI thread
   --  (typically called in a loop inside `On_Activity`).
   procedure Take_Result (Result : out Result_Type; Available : out Boolean);

   function Is_Running return Boolean;
   function Pending_Count return Natural;
   function Is_Busy return Boolean;

private
   procedure Worker_Loop (Arg : Interfaces.Unsigned_64);
   Worker_Entry : constant CuBit.Threads.Entry_Procedure := Worker_Loop'Access;
end CuBit.UI.Async_Worker;
