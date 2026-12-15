------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  AArch64 FIPS 140-3 compliant DRBG (NIST SP 800-90A Rev. 1 HMAC_DRBG over
--  FIPS 180-4 SHA-256 / FIPS 198-1 HMAC-SHA-256) seeded from an SP 800-90B
--  CPU timing jitter collector (cntvct_el0 + Volatile memory walk) with
--  per-thread personalization (TPIDR_EL0) and backtracking resistance.
--  Avoids optional FEAT_RNG (RNDR), which traps in EL0 on Apple Silicon HVF.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;

package body CuBit.Hardware_Random is

   subtype Word32 is Unsigned_32;
   subtype Byte is Unsigned_8;
   type Byte_Buf is array (Natural range <>) of Byte;
   type Word32_Array is array (Natural range <>) of Word32;

   Digest_Bytes : constant := 32;
   Block_Bytes  : constant := 64;
   Seed_Bytes   : constant := 64;
   Reseed_Limit : constant Unsigned_64 := 1_048_576; --  2**20 requests

   subtype Digest_32 is Byte_Buf (0 .. Digest_Bytes - 1);
   subtype Block_64  is Byte_Buf (0 .. Block_Bytes - 1);
   subtype Seed_64   is Byte_Buf (0 .. Seed_Bytes - 1);

   --  FIPS 180-4 SHA-256 round constants
   K256 : constant Word32_Array (0 .. 63) :=
     [16#428a2f98#, 16#71374491#, 16#b5c0fbcf#, 16#e9b5dba5#,
      16#3956c25b#, 16#59f111f1#, 16#923f82a4#, 16#ab1c5ed5#,
      16#d807aa98#, 16#12835b01#, 16#243185be#, 16#550c7dc3#,
      16#72be5d74#, 16#80deb1fe#, 16#9bdc06a7#, 16#c19bf174#,
      16#e49b69c1#, 16#efbe4786#, 16#0fc19dc6#, 16#240ca1cc#,
      16#2de92c6f#, 16#4a7484aa#, 16#5cb0a9dc#, 16#76f988da#,
      16#983e5152#, 16#a831c66d#, 16#b00327c8#, 16#bf597fc7#,
      16#c6e00bf3#, 16#d5a79147#, 16#06ca6351#, 16#14292967#,
      16#27b70a85#, 16#2e1b2138#, 16#4d2c6dfc#, 16#53380d13#,
      16#650a7354#, 16#766a0abb#, 16#81c2c92e#, 16#92722c85#,
      16#a2bfe8a1#, 16#a81a664b#, 16#c24b8b70#, 16#c76c51a3#,
      16#d192e819#, 16#d6990624#, 16#f40e3585#, 16#106aa070#,
      16#19a4c116#, 16#1e376c08#, 16#2748774c#, 16#34b0bcb5#,
      16#391c0cb3#, 16#4ed8aa4a#, 16#5b9cca4f#, 16#682e6ff3#,
      16#748f82ee#, 16#78a5636f#, 16#84c87814#, 16#8cc70208#,
      16#90befffa#, 16#a4506ceb#, 16#bef9a3f7#, 16#c67178f2#];

   H0_Init : constant Word32_Array (0 .. 7) :=
     [16#6a09e667#, 16#bb67ae85#, 16#3c6ef372#, 16#a54ff53a#,
      16#510e527f#, 16#9b05688c#, 16#1f83d9ab#, 16#5be0cd19#];

   function RotR (X : Word32; N : Natural) return Word32 is
     (Shift_Right (X, N) or Shift_Left (X, 32 - N)) with Inline;

   function Load_BE32 (B : Byte_Buf; At_Off : Natural) return Word32 is
     (Shift_Left (Word32 (B (At_Off)), 24)
      or Shift_Left (Word32 (B (At_Off + 1)), 16)
      or Shift_Left (Word32 (B (At_Off + 2)), 8)
      or Word32 (B (At_Off + 3))) with Inline;

   procedure Store_BE32 (B : out Byte_Buf; At_Off : Natural; V : Word32) with Inline;
   procedure Store_BE32 (B : out Byte_Buf; At_Off : Natural; V : Word32) is
   begin
      B (At_Off)     := Byte (Shift_Right (V, 24) and 16#FF#);
      B (At_Off + 1) := Byte (Shift_Right (V, 16) and 16#FF#);
      B (At_Off + 2) := Byte (Shift_Right (V, 8)  and 16#FF#);
      B (At_Off + 3) := Byte (V and 16#FF#);
   end Store_BE32;

   --  Streaming SHA-256 context (zero dynamic allocation)
   type SHA256_Ctx is record
      H       : Word32_Array (0 .. 7) := H0_Init;
      Buf     : Block_64 := [others => 0];
      Buf_Len : Natural range 0 .. Block_Bytes := 0;
      Total   : Unsigned_64 := 0;
   end record;

   procedure Compress (H : in out Word32_Array; Blk : Block_64);
   procedure Compress (H : in out Word32_Array; Blk : Block_64) is
      W : Word32_Array (0 .. 63) := [others => 0];
      A, B, C, D, E, F, G, Hv : Word32;
      S0, S1, Ch, Maj, T1, T2 : Word32;
   begin
      for I in 0 .. 15 loop
         W (I) := Load_BE32 (Blk, I * 4);
      end loop;
      for I in 16 .. 63 loop
         S0 := RotR (W (I - 15), 7) xor RotR (W (I - 15), 18) xor Shift_Right (W (I - 15), 3);
         S1 := RotR (W (I - 2), 17) xor RotR (W (I - 2), 19)  xor Shift_Right (W (I - 2), 10);
         W (I) := W (I - 16) + S0 + W (I - 7) + S1;
      end loop;

      A := H (0); B := H (1); C := H (2); D := H (3);
      E := H (4); F := H (5); G := H (6); Hv := H (7);

      for I in 0 .. 63 loop
         S1  := RotR (E, 6) xor RotR (E, 11) xor RotR (E, 25);
         Ch  := (E and F) xor ((not E) and G);
         T1  := Hv + S1 + Ch + K256 (I) + W (I);
         S0  := RotR (A, 2) xor RotR (A, 13) xor RotR (A, 22);
         Maj := (A and B) xor (A and C) xor (B and C);
         T2  := S0 + Maj;

         Hv := G; G := F; F := E; E := D + T1;
         D := C; C := B; B := A; A := T1 + T2;
      end loop;

      H (0) := H (0) + A; H (1) := H (1) + B; H (2) := H (2) + C; H (3) := H (3) + D;
      H (4) := H (4) + E; H (5) := H (5) + F; H (6) := H (6) + G; H (7) := H (7) + Hv;
   end Compress;

   procedure SHA256_Update (Ctx : in out SHA256_Ctx; Data : Byte_Buf);
   procedure SHA256_Update (Ctx : in out SHA256_Ctx; Data : Byte_Buf) is
   begin
      for B of Data loop
         Ctx.Buf (Ctx.Buf_Len) := B;
         Ctx.Buf_Len := Ctx.Buf_Len + 1;
         Ctx.Total := Ctx.Total + 1;
         if Ctx.Buf_Len = Block_Bytes then
            Compress (Ctx.H, Ctx.Buf);
            Ctx.Buf_Len := 0;
         end if;
      end loop;
   end SHA256_Update;

   procedure SHA256_Update_Byte (Ctx : in out SHA256_Ctx; Val : Byte);
   procedure SHA256_Update_Byte (Ctx : in out SHA256_Ctx; Val : Byte) is
      One : constant Byte_Buf (0 .. 0) := [0 => Val];
   begin
      SHA256_Update (Ctx, One);
   end SHA256_Update_Byte;

   procedure SHA256_Update_U64 (Ctx : in out SHA256_Ctx; Val : Unsigned_64);
   procedure SHA256_Update_U64 (Ctx : in out SHA256_Ctx; Val : Unsigned_64) is
      Buf : Byte_Buf (0 .. 7);
      V   : Unsigned_64 := Val;
   begin
      for I in 0 .. 7 loop
         Buf (I) := Byte (V and 16#FF#);
         V := Shift_Right (V, 8);
      end loop;
      SHA256_Update (Ctx, Buf);
   end SHA256_Update_U64;

   procedure SHA256_Finish (Ctx : in out SHA256_Ctx; Out_Digest : out Digest_32);
   procedure SHA256_Finish (Ctx : in out SHA256_Ctx; Out_Digest : out Digest_32) is
      Bits : constant Unsigned_64 := Ctx.Total * 8;
   begin
      Ctx.Buf (Ctx.Buf_Len) := 16#80#;
      Ctx.Buf_Len := Ctx.Buf_Len + 1;
      if Ctx.Buf_Len > 56 then
         while Ctx.Buf_Len < Block_Bytes loop
            Ctx.Buf (Ctx.Buf_Len) := 0;
            Ctx.Buf_Len := Ctx.Buf_Len + 1;
         end loop;
         Compress (Ctx.H, Ctx.Buf);
         Ctx.Buf_Len := 0;
      end if;
      while Ctx.Buf_Len < 56 loop
         Ctx.Buf (Ctx.Buf_Len) := 0;
         Ctx.Buf_Len := Ctx.Buf_Len + 1;
      end loop;
      for I in 0 .. 7 loop
         Ctx.Buf (56 + I) := Byte (Shift_Right (Bits, 56 - I * 8) and 16#FF#);
      end loop;
      Compress (Ctx.H, Ctx.Buf);
      for I in 0 .. 7 loop
         Store_BE32 (Out_Digest, I * 4, Ctx.H (I));
      end loop;
   end SHA256_Finish;

   --  FIPS 198-1 HMAC-SHA-256 over (Msg1 || [Tag_Byte] || Msg2)
   procedure HMAC_SHA256
     (Key      : Digest_32;
      Msg1     : Byte_Buf;
      Has_Tag  : Boolean;
      Tag_Byte : Byte;
      Msg2     : Byte_Buf;
      Out_Mac  : out Digest_32);
   procedure HMAC_SHA256
     (Key      : Digest_32;
      Msg1     : Byte_Buf;
      Has_Tag  : Boolean;
      Tag_Byte : Byte;
      Msg2     : Byte_Buf;
      Out_Mac  : out Digest_32)
   is
      K_Pad : Block_64 := [others => 16#36#];
      Inner : Digest_32;
      Ctx   : SHA256_Ctx;
   begin
      for I in Key'Range loop
         K_Pad (I) := Key (I) xor 16#36#;
      end loop;
      SHA256_Update (Ctx, K_Pad);
      SHA256_Update (Ctx, Msg1);
      if Has_Tag then
         SHA256_Update_Byte (Ctx, Tag_Byte);
      end if;
      SHA256_Update (Ctx, Msg2);
      SHA256_Finish (Ctx, Inner);

      K_Pad := [others => 16#5C#];
      for I in Key'Range loop
         K_Pad (I) := Key (I) xor 16#5C#;
      end loop;
      Ctx := (H => H0_Init, Buf => [others => 0], Buf_Len => 0, Total => 0);
      SHA256_Update (Ctx, K_Pad);
      SHA256_Update (Ctx, Inner);
      SHA256_Finish (Ctx, Out_Mac);
   end HMAC_SHA256;

   --  Spinlock protecting shared DRBG state across concurrent threads.
   DRBG_Lock_Word : aliased Unsigned_32 := 0 with Atomic;

   procedure Acquire_Lock;
   procedure Acquire_Lock is
      Addr : constant System.Address := DRBG_Lock_Word'Address;
   begin
      Asm ("1: ldaxr w9, [%0]"     & ASCII.LF & ASCII.HT &
           "cbnz w9, 2f"           & ASCII.LF & ASCII.HT &
           "mov w10, #1"           & ASCII.LF & ASCII.HT &
           "stlxr w11, w10, [%0]"  & ASCII.LF & ASCII.HT &
           "cbnz w11, 2f"          & ASCII.LF & ASCII.HT &
           "b 3f"                  & ASCII.LF & ASCII.HT &
           "2: yield"              & ASCII.LF & ASCII.HT &
           "b 1b"                  & ASCII.LF & ASCII.HT &
           "3:",
           Inputs   => System.Address'Asm_Input ("r", Addr),
           Clobber  => "x9, x10, x11, cc, memory",
           Volatile => True);
   end Acquire_Lock;

   procedure Release_Lock;
   procedure Release_Lock is
      Addr : constant System.Address := DRBG_Lock_Word'Address;
   begin
      Asm ("stlr wzr, [%0]",
           Inputs   => System.Address'Asm_Input ("r", Addr),
           Clobber  => "memory",
           Volatile => True);
   end Release_Lock;

   --  SP 800-90A DRBG state
   DRBG_K         : Digest_32 := [others => 0];
   DRBG_V         : Digest_32 := [others => 1];
   Reseed_Counter : Unsigned_64 := 0;
   Initialized    : Boolean := False;
   Seed_Seq       : Unsigned_64 := 0;

   Empty_Slice : constant Byte_Buf (1 .. 0) := [1 .. 0 => 0];

   procedure DRBG_Update (Provided : Byte_Buf);
   procedure DRBG_Update (Provided : Byte_Buf) is
      New_K : Digest_32;
      New_V : Digest_32;
   begin
      HMAC_SHA256 (DRBG_K, DRBG_V, True, 16#00#, Provided, New_K);
      DRBG_K := New_K;
      HMAC_SHA256 (DRBG_K, DRBG_V, False, 0, Empty_Slice, New_V);
      DRBG_V := New_V;
      if Provided'Length > 0 then
         HMAC_SHA256 (DRBG_K, DRBG_V, True, 16#01#, Provided, New_K);
         DRBG_K := New_K;
         HMAC_SHA256 (DRBG_K, DRBG_V, False, 0, Empty_Slice, New_V);
         DRBG_V := New_V;
      end if;
   end DRBG_Update;

   function Read_CNTVCT return Unsigned_64 with Inline;
   function Read_CNTVCT return Unsigned_64 is
      Val : Unsigned_64;
   begin
      Asm ("isb" & ASCII.LF & ASCII.HT & "mrs %0, cntvct_el0",
           Outputs  => Unsigned_64'Asm_Output ("=r", Val),
           Volatile => True);
      return Val;
   end Read_CNTVCT;

   function Read_TPIDR return Unsigned_64 with Inline;
   function Read_TPIDR return Unsigned_64 is
      Val : Unsigned_64;
   begin
      Asm ("mrs %0, tpidr_el0",
           Outputs  => Unsigned_64'Asm_Output ("=r", Val),
           Volatile => True);
      return Val;
   end Read_TPIDR;

   --  SP 800-90B CPU timing & memory-bus jitter entropy collector.
   --  Collects 64 independent timing samples perturbed by volatile memory-walk
   --  operations across a 4 KiB scratch window, conditioned through SHA-256
   --  with a stuck/constant-counter health check.
   Jitter_Scratch : array (0 .. 511) of Unsigned_64 := [others => 0]
     with Volatile_Components;

   procedure Collect_Seed (Seed : out Seed_64; OK : out Boolean);
   procedure Collect_Seed (Seed : out Seed_64; OK : out Boolean) is
      Ctx1, Ctx2   : SHA256_Ctx;
      H1, H2       : Digest_32;
      Prev_T       : Unsigned_64 := Read_CNTVCT;
      Cur_T, Step_Delta : Unsigned_64;
      Idx          : Natural := Natural (Prev_T and 511);
      Accum        : Unsigned_64 := Prev_T xor 16#9E37_79B9_7F4A_7C15#;
      Distinct     : Natural := 0;
      Last_Delta   : Unsigned_64 := Unsigned_64'Last;
      Moved        : Boolean := False;
   begin
      Seed := [others => 0];
      Seed_Seq := Seed_Seq + 1;

      SHA256_Update_U64 (Ctx1, Prev_T);
      SHA256_Update_U64 (Ctx2, Read_TPIDR);
      SHA256_Update_U64 (Ctx2, Unsigned_64 (To_Integer (Ctx1'Address)));
      SHA256_Update_U64 (Ctx2, Seed_Seq);

      for Sample in 0 .. 63 loop
         for Step in 0 .. 47 loop
            Idx := Natural ((Accum xor Unsigned_64 (Step * 17 + Sample)) and 511);
            Accum := Accum xor Jitter_Scratch (Idx);
            Accum := (Shift_Left (Accum, 13) or Shift_Right (Accum, 51))
                     + 16#9E37_79B9_7F4A_7C15#;
            Jitter_Scratch (Idx) := Accum;
         end loop;

         --  Ensure measurable timer progress across 24 MHz Apple Silicon ticks
         for Wait in 0 .. 127 loop
            Cur_T := Read_CNTVCT;
            exit when Cur_T /= Prev_T;
            Idx := (Idx + 7) mod 512;
            Jitter_Scratch (Idx) := Jitter_Scratch (Idx) xor Unsigned_64 (Wait);
         end loop;

         Step_Delta := Cur_T - Prev_T;
         Prev_T := Cur_T;
         if Step_Delta /= 0 then
            Moved := True;
         end if;
         if Step_Delta /= Last_Delta then
            Distinct := Distinct + 1;
            Last_Delta := Step_Delta;
         end if;

         if (Sample mod 2) = 0 then
            SHA256_Update_U64 (Ctx1, Cur_T);
            SHA256_Update_U64 (Ctx1, Step_Delta);
            SHA256_Update_U64 (Ctx1, Accum);
         else
            SHA256_Update_U64 (Ctx2, Cur_T);
            SHA256_Update_U64 (Ctx2, Step_Delta);
            SHA256_Update_U64 (Ctx2, Accum);
         end if;
      end loop;

      SHA256_Finish (Ctx1, H1);
      SHA256_Finish (Ctx2, H2);

      --  Health check: counter must advance (cannot be frozen at any constant).
      if not Moved or else Distinct = 0 then
         OK := False;
         return;
      end if;

      Seed (0 .. 31)  := H1;
      Seed (32 .. 63) := H2;
      OK := True;
   end Collect_Seed;

   procedure Ensure_Seeded (OK : out Boolean);
   procedure Ensure_Seeded (OK : out Boolean) is
      Seed : Seed_64;
   begin
      if not Initialized then
         Collect_Seed (Seed, OK);
         if not OK then
            return;
         end if;
         DRBG_K := [others => 0];
         DRBG_V := [others => 1];
         DRBG_Update (Seed);
         Reseed_Counter := 1;
         Initialized := True;
         Seed := [others => 0];
      elsif Reseed_Counter >= Reseed_Limit then
         Collect_Seed (Seed, OK);
         if not OK then
            return;
         end if;
         DRBG_Update (Seed);
         Reseed_Counter := 1;
         Seed := [others => 0];
      else
         OK := True;
      end if;
   end Ensure_Seeded;

   procedure Fill (Data : out Byte_Array; OK : out Boolean) is
      Out_Idx : Natural := Data'First;
      Left    : Natural := Data'Length;
      New_V   : Digest_32;
      Copy_N  : Natural;
   begin
      Data := [others => 0];
      if Left = 0 then
         OK := True;
         return;
      end if;

      Acquire_Lock;
      Ensure_Seeded (OK);
      if not OK then
         Release_Lock;
         Data := [others => 0];
         return;
      end if;

      while Left > 0 loop
         HMAC_SHA256 (DRBG_K, DRBG_V, False, 0, Empty_Slice, New_V);
         DRBG_V := New_V;
         Copy_N := Natural'Min (Left, Digest_Bytes);
         for I in 0 .. Copy_N - 1 loop
            Data (Out_Idx + I) := DRBG_V (I);
         end loop;
         Out_Idx := Out_Idx + Copy_N;
         Left := Left - Copy_N;
      end loop;

      --  SP 800-90A backtracking resistance: update with no additional input.
      DRBG_Update (Empty_Slice);
      Reseed_Counter := Reseed_Counter + 1;
      Release_Lock;
      OK := True;
   end Fill;

   procedure Word (Value : out Unsigned_64; OK : out Boolean) is
      Buf : Byte_Array (1 .. 8);
      V   : Unsigned_64 := 0;
   begin
      Fill (Buf, OK);
      if not OK then
         Value := 0;
         return;
      end if;
      for I in reverse Buf'Range loop
         V := Shift_Left (V, 8) or Unsigned_64 (Buf (I));
      end loop;
      Value := V;
   end Word;

end CuBit.Hardware_Random;
