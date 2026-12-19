-------------------------------------------------------------------------------
--  CuBit models.svc — Native Multicore CuBit.Threads MatVec Worker Pool
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Dispatches Models.Quant_Kernels MatVec row ranges across native CuBit OS
--  kernel threads (CuBit.Threads) with 64-byte cache-line-padded atomic
--  barriers and zero-CPU futex parking (CuBit.Futex_Locks.Event) when idle.
-------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Models.GGUF;
with Models.Quant_Kernels;

package Cubit_MatVec_Pool is
   package QK renames Models.Quant_Kernels;

   Max_Threads : constant := 8;

   --  Spawn up to Total_Threads - 1 native CuBit worker threads.
   procedure Init (Total_Threads : Positive := 4);

   --  Active thread count (1 = main only, >1 = multicore CuBit.Threads pool).
   function Thread_Count return Positive;

   --  Hint workers to briefly spin between back-to-back MatVecs during a
   --  token generation burst, then return to 0%-CPU futex sleep on End_Burst.
   procedure Begin_Burst;
   procedure End_Burst;

   --  Matches Models.Transformer_Core.MatVec_Dispatch_Proc.
   procedure Dispatch
     (Weights_Addr : System.Address;
      Weights_Len  : Positive;
      Base_Off     : Natural;
      Quant        : Models.GGUF.GGML_Quant_Type;
      Stride       : Natural;
      Cols         : Positive;
      Rows         : Positive;
      X_F32        : QK.Float_Array_Access;
      X_Q8         : QK.Q8_Act_Access;
      X_Q8K        : QK.Q8K_Act_Access;
      Y            : QK.Float_Array_Access);

end Cubit_MatVec_Pool;
