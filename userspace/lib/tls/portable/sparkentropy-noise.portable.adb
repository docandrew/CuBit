--  Noise source implementation for AArch64 (24 MHz cntvct_el0).
--
--  Upstream SPARKEntropy uses Hash_Loops = 1 and Mem_Loops = 128, which on
--  ~3 GHz x86-64 rdtsc produces ~10,000 ticks per sample with wide jitter.
--  On AArch64's 24 MHz cntvct_el0 (41.67 ns/tick, ~125x coarser), 1/128 loops
--  takes ~85 ticks (~3.5 us) with ~1 tick of variance, causing Stuck_Count > 90%
--  at power-up in quiet VMs. Scaling to 8/512 loops at -O0 keeps genuine
--  physical CPU/cache timing jitter (~715 ticks / ~30 us per sample) while
--  preserving all SP 800-90B RCT/APT/Lag health tests and FIPS integrity.

pragma Optimize (Off);

with SPARKEntropy.Jitter_Permute;
with SPARKEntropy.Timer;
with Keccak.Types;

package body SPARKEntropy.Noise with
   SPARK_Mode => On
is
   AArch64_Hash_Loops : constant := 8;
   AArch64_Mem_Loops  : constant := 512;

   ----------------------------------------------------------------------------
   --  xoshiro128** PRNG (for memory access randomization)
   ----------------------------------------------------------------------------

   function Rotl32 (X : Unsigned_32; K : Natural) return Unsigned_32 is
     (Rotate_Left (X, K));

   procedure Xoshiro_Next (Xo : in out Xoshiro_State;
                           Val : out Unsigned_32)
   is
      Result : constant Unsigned_32 :=
         Rotl32 (Xo.S1 * 5, 7) * 9;
      T : constant Unsigned_32 := Shift_Left (Xo.S1, 9);
   begin
      Val := Result;
      Xo.S2 := Xo.S2 xor Xo.S0;
      Xo.S3 := Xo.S3 xor Xo.S1;
      Xo.S1 := Xo.S1 xor Xo.S2;
      Xo.S0 := Xo.S0 xor Xo.S3;
      Xo.S2 := Xo.S2 xor T;
      Xo.S3 := Rotl32 (Xo.S3, 11);
   end Xoshiro_Next;

   ----------------------------------------------------------------------------
   --  Hash noise source
   ----------------------------------------------------------------------------

   procedure Hash_Loop
     (State : in out Entropy_State;
      Loops : Natural)
   is
      Scratch : Keccak_State := State.Jitter_State;
   begin
      for I in 1 .. Loops loop
         Jitter_Permute.Permute (Scratch);
      end loop;
      for I in Scratch'Range loop
         State.Jitter_State (I) :=
            State.Jitter_State (I) xor Scratch (I);
      end loop;
   end Hash_Loop;

   ----------------------------------------------------------------------------
   --  Memory noise source
   ----------------------------------------------------------------------------

   procedure Memory_Walk
     (State : in out Entropy_State;
      Loops : Natural)
   is
      Addr : Unsigned_32;
      Idx  : Natural;
   begin
      for I in 1 .. Loops loop
         Xoshiro_Next (State.Xo, Addr);
         Idx := Natural (Addr and Unsigned_32 (Memory_Mask));

         State.Mem (Idx) := State.Mem (Idx) xor
            State.Mem ((Idx + Mem_Block_Size) mod Memory_Size);

         State.Mem_Location :=
            (State.Mem_Location + Mem_Block_Size) mod Memory_Size;
         State.Mem (Idx) := State.Mem (Idx) xor
            State.Mem (State.Mem_Location);
      end loop;
   end Memory_Walk;

   ----------------------------------------------------------------------------
   --  Measure one jitter sample
   ----------------------------------------------------------------------------

   procedure Measure_Jitter
     (State  : in out Entropy_State;
      Dt_Out : out U64;
      Stuck  : out Boolean)
   is
      T1, T2 : U64;
      Dt  : U64;
      Dt2 : U64;
      Dt3 : U64;
   begin
      T1 := Timer.Read_Timestamp;

      Hash_Loop (State, AArch64_Hash_Loops);
      Memory_Walk (State, AArch64_Mem_Loops);

      T2 := Timer.Read_Timestamp;

      if T2 > T1 then
         Dt := T2 - T1;
      else
         Dt := T1 - T2;
      end if;

      if State.Timer_GCD > 1 and then Dt > 0 then
         Dt := Dt / State.Timer_GCD;
      end if;

      if Dt > State.Prev_Delta then
         Dt2 := Dt - State.Prev_Delta;
      else
         Dt2 := State.Prev_Delta - Dt;
      end if;

      if Dt2 > State.Prev_Delta2 then
         Dt3 := Dt2 - State.Prev_Delta2;
      else
         Dt3 := State.Prev_Delta2 - Dt2;
      end if;

      Stuck := (Dt = 0) or (Dt2 = 0) or (Dt3 = 0);

      State.Prev_Delta2 := Dt2;
      State.Prev_Delta := Dt;
      State.Prev_Time := T2;

      declare
         Buf : Keccak.Types.Byte_Array (1 .. 8);
         V   : U64 := Dt;
      begin
         for I in Buf'Range loop
            Buf (I) := Keccak.Types.Byte (V and 16#FF#);
            V := Shift_Right (V, 8);
         end loop;
         SHAKE.SHAKE256.Update (State.Pool, Buf);
      end;

      Dt_Out := Dt;
   end Measure_Jitter;

end SPARKEntropy.Noise;
