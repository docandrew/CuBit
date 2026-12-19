-------------------------------------------------------------------------------
--  CuBit models.svc — Native Multicore CuBit.Threads MatVec Worker Pool
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Deadlines;
with CuBit.Futex_Locks;
with CuBit.Threads;

package body Cubit_MatVec_Pool is

   type Pad_15 is array (1 .. 15) of Unsigned_32;
   type Cache_Line_Atomic is record
      Val : Unsigned_32 := 0 with Atomic;
      Pad : Pad_15      := [others => 0];
   end record with Alignment => 64;

   type Job_Desc is record
      Weights_Addr : System.Address            := System.Null_Address;
      Weights_Len  : Positive                  := 1;
      Base_Off     : Natural                   := 0;
      Quant        : Models.GGUF.GGML_Quant_Type := Models.GGUF.Quant_F32;
      Stride       : Natural                   := 0;
      Cols         : Positive                  := 1;
      Rows         : Positive                  := 1;
      X_F32        : QK.Float_Array_Access     := null;
      X_Q8         : QK.Q8_Act_Access          := null;
      X_Q8K        : QK.Q8K_Act_Access         := null;
      Y            : QK.Float_Array_Access     := null;
   end record;

   N_Threads   : Positive := 1;
   Initialized : Boolean  := False;
   In_Burst    : Boolean  := False with Atomic;
   Cur_Job     : Job_Desc;
   Epoch_CL    : Cache_Line_Atomic;
   Done        : array (1 .. Max_Threads - 1) of Cache_Line_Atomic;
   Wake_Event  : CuBit.Futex_Locks.Event;

   procedure Worker_Main (Arg : Unsigned_64) is
      Id         : constant Positive := Positive (Arg);
      Last_Epoch : Unsigned_32 := 0;
      Cur_Epoch  : Unsigned_32;
      Seen_Wake  : Unsigned_32;
      Ignore_W   : Boolean;
      pragma Unreferenced (Ignore_W);
      Chunk      : Natural;
      My_First   : Natural;
      My_Last    : Natural;
   begin
      loop
         --  Fast path: short spin during active token generation burst.
         Cur_Epoch := Epoch_CL.Val;
         if Cur_Epoch = Last_Epoch and then In_Burst then
            for Spin in 1 .. 4096 loop
               Cur_Epoch := Epoch_CL.Val;
               exit when Cur_Epoch /= Last_Epoch or else not In_Burst;
            end loop;
         end if;

         --  Idle path: sleep at 0% CPU on CuBit private futex until signaled.
         while Cur_Epoch = Last_Epoch loop
            Seen_Wake := CuBit.Futex_Locks.Current (Wake_Event);
            Cur_Epoch := Epoch_CL.Val;
            exit when Cur_Epoch /= Last_Epoch;
            Ignore_W := CuBit.Futex_Locks.Wait
              (Wake_Event, Seen_Wake, CuBit.Deadlines.Forever);
            Cur_Epoch := Epoch_CL.Val;
         end loop;

         Chunk    := (Cur_Job.Rows + N_Threads - 1) / N_Threads;
         My_First := Id * Chunk;
         if My_First < Cur_Job.Rows then
            My_Last := Natural'Min (Cur_Job.Rows - 1, My_First + Chunk - 1);
            declare
               Data : Models.Byte_Array (0 .. Cur_Job.Weights_Len - 1)
                 with Import, Address => Cur_Job.Weights_Addr;
            begin
               QK.Compute_MatVec_Range
                 (Data      => Data,
                  Base_Off  => Cur_Job.Base_Off,
                  Quant     => Cur_Job.Quant,
                  Stride    => Cur_Job.Stride,
                  Cols      => Cur_Job.Cols,
                  Row_First => My_First,
                  Row_Last  => My_Last,
                  X_F32     => Cur_Job.X_F32.all,
                  X_Q8      => Cur_Job.X_Q8.all,
                  X_Q8K     => Cur_Job.X_Q8K.all,
                  Y         => Cur_Job.Y.all);
            end;
         end if;

         Last_Epoch     := Cur_Epoch;
         Done (Id).Val  := Cur_Epoch;
      end loop;
   end Worker_Main;

   procedure Init (Total_Threads : Positive := 4) is
      Target  : constant Positive := Positive'Min (Total_Threads, Max_Threads);
      Started : Boolean;
      Count   : Positive := 1;
   begin
      if Initialized then
         return;
      end if;
      Initialized := True;
      for W in 1 .. Target - 1 loop
         CuBit.Threads.Start (Worker_Main'Access, Unsigned_64 (W), Started);
         if Started then
            Count := Count + 1;
         else
            exit;
         end if;
      end loop;
      N_Threads := Count;
   end Init;

   function Thread_Count return Positive is (N_Threads);

   procedure Begin_Burst is
   begin
      In_Burst := True;
   end Begin_Burst;

   procedure End_Burst is
   begin
      In_Burst := False;
   end End_Burst;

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
      Y            : QK.Float_Array_Access)
   is
      Data : Models.Byte_Array (0 .. Weights_Len - 1)
        with Import, Address => Weights_Addr;
   begin
      if N_Threads = 1 or else Rows < 32 then
         QK.Compute_MatVec_Range
           (Data      => Data,
            Base_Off  => Base_Off,
            Quant     => Quant,
            Stride    => Stride,
            Cols      => Cols,
            Row_First => 0,
            Row_Last  => Rows - 1,
            X_F32     => X_F32.all,
            X_Q8      => X_Q8.all,
            X_Q8K     => X_Q8K.all,
            Y         => Y.all);
         return;
      end if;

      declare
         Chunk     : constant Natural     := (Rows + N_Threads - 1) / N_Threads;
         Next_Ep   : constant Unsigned_32 := Epoch_CL.Val + 1;
         Main_Last : constant Natural     := Natural'Min (Rows - 1, Chunk - 1);
      begin
         Cur_Job :=
           (Weights_Addr => Weights_Addr,
            Weights_Len  => Weights_Len,
            Base_Off     => Base_Off,
            Quant        => Quant,
            Stride       => Stride,
            Cols         => Cols,
            Rows         => Rows,
            X_F32        => X_F32,
            X_Q8         => X_Q8,
            X_Q8K        => X_Q8K,
            Y            => Y);
         Epoch_CL.Val := Next_Ep;
         CuBit.Futex_Locks.Signal (Wake_Event);

         QK.Compute_MatVec_Range
           (Data      => Data,
            Base_Off  => Base_Off,
            Quant     => Quant,
            Stride    => Stride,
            Cols      => Cols,
            Row_First => 0,
            Row_Last  => Main_Last,
            X_F32     => X_F32.all,
            X_Q8      => X_Q8.all,
            X_Q8K     => X_Q8K.all,
            Y         => Y.all);

         for W in 1 .. N_Threads - 1 loop
            while Done (W).Val /= Next_Ep loop
               null;
            end loop;
         end loop;
      end;
   end Dispatch;

end Cubit_MatVec_Pool;
