-------------------------------------------------------------------------------
--  CuBit models.svc — Native Multicore CuBit.Threads Parallel Worker Pool
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Dispatches Models.Transformer_Core.Parallel_Job slices across native CuBit
--  OS kernel threads (CuBit.Threads), dynamically sized to
--  CuBit.System_Facts.Processor_Count, with Acquire/Release cache-line-padded
--  barriers and zero-syscall spin-burst / 0%-CPU futex parking.
-------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Models.Inkling2_Core;
with Models.Transformer_Core;

package Cubit_MatVec_Pool is
   package I2 renames Models.Inkling2_Core;
   package TC renames Models.Transformer_Core;

   Max_Threads : constant := 16;

   --  Spawn up to Total_Threads - 1 native CuBit worker threads.
   --  Pass Total_Threads = 0 to auto-size to CuBit.System_Facts.Processor_Count.
   procedure Init (Total_Threads : Natural := 0);

   --  Active thread count (1 = main only, >1 = multicore CuBit.Threads pool).
   function Thread_Count return Positive;

   --  Hint workers to stay spinning between back-to-back dispatches during
   --  token generation (zero wake syscalls), returning to 0%-CPU futex sleep
   --  on End_Burst.
   procedure Begin_Burst;
   procedure End_Burst;

   --  Matches Models.Transformer_Core.Parallel_Dispatch_Proc.
   procedure Dispatch (Job : TC.Parallel_Job);

   --  Matches Models.Inkling2_Core.Parallel_Run_Proc.
   procedure Run_Parallel
     (Ctx : System.Address;
      Fn  : I2.Worker_Slice_Proc);

end Cubit_MatVec_Pool;
