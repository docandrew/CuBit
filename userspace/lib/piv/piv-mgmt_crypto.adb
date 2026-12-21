------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK FIPS 197 AES-192 + NIST SP 800-67 3DES-EDE3 single-block ECB
--  implementations for PIV Slot 9B management-key mutual authentication.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body PIV.Mgmt_Crypto with
   SPARK_Mode => On
is
   ---------------------------------------------------------------------------
   --  1. FIPS 197 AES-192 (Nk = 6, Nb = 4, Nr = 12)
   ---------------------------------------------------------------------------
   type Byte_256 is array (Unsigned_8) of Unsigned_8;

   SBox : constant Byte_256 :=
     [16#63#, 16#7C#, 16#77#, 16#7B#, 16#F2#, 16#6B#, 16#6F#, 16#C5#,
      16#30#, 16#01#, 16#67#, 16#2B#, 16#FE#, 16#D7#, 16#AB#, 16#76#,
      16#CA#, 16#82#, 16#C9#, 16#7D#, 16#FA#, 16#59#, 16#47#, 16#F0#,
      16#AD#, 16#D4#, 16#A2#, 16#AF#, 16#9C#, 16#A4#, 16#72#, 16#C0#,
      16#B7#, 16#FD#, 16#93#, 16#26#, 16#36#, 16#3F#, 16#F7#, 16#CC#,
      16#34#, 16#A5#, 16#E5#, 16#F1#, 16#71#, 16#D8#, 16#31#, 16#15#,
      16#04#, 16#C7#, 16#23#, 16#C3#, 16#18#, 16#96#, 16#05#, 16#9A#,
      16#07#, 16#12#, 16#80#, 16#E2#, 16#EB#, 16#27#, 16#B2#, 16#75#,
      16#09#, 16#83#, 16#2C#, 16#1A#, 16#1B#, 16#6E#, 16#5A#, 16#A0#,
      16#52#, 16#3B#, 16#D6#, 16#B3#, 16#29#, 16#E3#, 16#2F#, 16#84#,
      16#53#, 16#D1#, 16#00#, 16#ED#, 16#20#, 16#FC#, 16#B1#, 16#5B#,
      16#6A#, 16#CB#, 16#BE#, 16#39#, 16#4A#, 16#4C#, 16#58#, 16#CF#,
      16#D0#, 16#EF#, 16#AA#, 16#FB#, 16#43#, 16#4D#, 16#33#, 16#85#,
      16#45#, 16#F9#, 16#02#, 16#7F#, 16#50#, 16#3C#, 16#9F#, 16#A8#,
      16#51#, 16#A3#, 16#40#, 16#8F#, 16#92#, 16#9D#, 16#38#, 16#F5#,
      16#BC#, 16#B6#, 16#DA#, 16#21#, 16#10#, 16#FF#, 16#F3#, 16#D2#,
      16#CD#, 16#0C#, 16#13#, 16#EC#, 16#5F#, 16#97#, 16#44#, 16#17#,
      16#C4#, 16#A7#, 16#7E#, 16#3D#, 16#64#, 16#5D#, 16#19#, 16#73#,
      16#60#, 16#81#, 16#4F#, 16#DC#, 16#22#, 16#2A#, 16#90#, 16#88#,
      16#46#, 16#EE#, 16#B8#, 16#14#, 16#DE#, 16#5E#, 16#0B#, 16#DB#,
      16#E0#, 16#32#, 16#3A#, 16#0A#, 16#49#, 16#06#, 16#24#, 16#5C#,
      16#C2#, 16#D3#, 16#AC#, 16#62#, 16#91#, 16#95#, 16#E4#, 16#79#,
      16#E7#, 16#C8#, 16#37#, 16#6D#, 16#8D#, 16#D5#, 16#4E#, 16#A9#,
      16#6C#, 16#56#, 16#F4#, 16#EA#, 16#65#, 16#7A#, 16#AE#, 16#08#,
      16#BA#, 16#78#, 16#25#, 16#2E#, 16#1C#, 16#A6#, 16#B4#, 16#C6#,
      16#E8#, 16#DD#, 16#74#, 16#1F#, 16#4B#, 16#BD#, 16#8B#, 16#8A#,
      16#70#, 16#3E#, 16#B5#, 16#66#, 16#48#, 16#03#, 16#F6#, 16#0E#,
      16#61#, 16#35#, 16#57#, 16#B9#, 16#86#, 16#C1#, 16#1D#, 16#9E#,
      16#E1#, 16#F8#, 16#98#, 16#11#, 16#69#, 16#D9#, 16#8E#, 16#94#,
      16#9B#, 16#1E#, 16#87#, 16#E9#, 16#CE#, 16#55#, 16#28#, 16#DF#,
      16#8C#, 16#A1#, 16#89#, 16#0D#, 16#BF#, 16#E6#, 16#42#, 16#68#,
      16#41#, 16#99#, 16#2D#, 16#0F#, 16#B0#, 16#54#, 16#BB#, 16#16#];

   Inv_SBox : constant Byte_256 :=
     [16#52#, 16#09#, 16#6A#, 16#D5#, 16#30#, 16#36#, 16#A5#, 16#38#,
      16#BF#, 16#40#, 16#A3#, 16#9E#, 16#81#, 16#F3#, 16#D7#, 16#FB#,
      16#7C#, 16#E3#, 16#39#, 16#82#, 16#9B#, 16#2F#, 16#FF#, 16#87#,
      16#34#, 16#8E#, 16#43#, 16#44#, 16#C4#, 16#DE#, 16#E9#, 16#CB#,
      16#54#, 16#7B#, 16#94#, 16#32#, 16#A6#, 16#C2#, 16#23#, 16#3D#,
      16#EE#, 16#4C#, 16#95#, 16#0B#, 16#42#, 16#FA#, 16#C3#, 16#4E#,
      16#08#, 16#2E#, 16#A1#, 16#66#, 16#28#, 16#D9#, 16#24#, 16#B2#,
      16#76#, 16#5B#, 16#A2#, 16#49#, 16#6D#, 16#8B#, 16#D1#, 16#25#,
      16#72#, 16#F8#, 16#F6#, 16#64#, 16#86#, 16#68#, 16#98#, 16#16#,
      16#D4#, 16#A4#, 16#5C#, 16#CC#, 16#5D#, 16#65#, 16#B6#, 16#92#,
      16#6C#, 16#70#, 16#48#, 16#50#, 16#FD#, 16#ED#, 16#B9#, 16#DA#,
      16#5E#, 16#15#, 16#46#, 16#57#, 16#A7#, 16#8D#, 16#9D#, 16#84#,
      16#90#, 16#D8#, 16#AB#, 16#00#, 16#8C#, 16#BC#, 16#D3#, 16#0A#,
      16#F7#, 16#E4#, 16#58#, 16#05#, 16#B8#, 16#B3#, 16#45#, 16#06#,
      16#D0#, 16#2C#, 16#1E#, 16#8F#, 16#CA#, 16#3F#, 16#0F#, 16#02#,
      16#C1#, 16#AF#, 16#BD#, 16#03#, 16#01#, 16#13#, 16#8A#, 16#6B#,
      16#3A#, 16#91#, 16#11#, 16#41#, 16#4F#, 16#67#, 16#DC#, 16#EA#,
      16#97#, 16#F2#, 16#CF#, 16#CE#, 16#F0#, 16#B4#, 16#E6#, 16#73#,
      16#96#, 16#AC#, 16#74#, 16#22#, 16#E7#, 16#AD#, 16#35#, 16#85#,
      16#E2#, 16#F9#, 16#37#, 16#E8#, 16#1C#, 16#75#, 16#DF#, 16#6E#,
      16#47#, 16#F1#, 16#1A#, 16#71#, 16#1D#, 16#29#, 16#C5#, 16#89#,
      16#6F#, 16#B7#, 16#62#, 16#0E#, 16#AA#, 16#18#, 16#BE#, 16#1B#,
      16#FC#, 16#56#, 16#3E#, 16#4B#, 16#C6#, 16#D2#, 16#79#, 16#20#,
      16#9A#, 16#DB#, 16#C0#, 16#FE#, 16#78#, 16#CD#, 16#5A#, 16#F4#,
      16#1F#, 16#DD#, 16#A8#, 16#33#, 16#88#, 16#07#, 16#C7#, 16#31#,
      16#B1#, 16#12#, 16#10#, 16#59#, 16#27#, 16#80#, 16#EC#, 16#5F#,
      16#60#, 16#51#, 16#7F#, 16#A9#, 16#19#, 16#B5#, 16#4A#, 16#0D#,
      16#2D#, 16#E5#, 16#7A#, 16#9F#, 16#93#, 16#C9#, 16#9C#, 16#EF#,
      16#A0#, 16#E0#, 16#3B#, 16#4D#, 16#AE#, 16#2A#, 16#F5#, 16#B0#,
      16#C8#, 16#EB#, 16#BB#, 16#3C#, 16#83#, 16#53#, 16#99#, 16#61#,
      16#17#, 16#2B#, 16#04#, 16#7E#, 16#BA#, 16#77#, 16#D6#, 16#26#,
      16#E1#, 16#69#, 16#14#, 16#63#, 16#55#, 16#21#, 16#0C#, 16#7D#];

   function XTime (X : Unsigned_8) return Unsigned_8 is
     (Shift_Left (X, 1) xor (if (X and 16#80#) /= 0 then 16#1B# else 0))
   with Global => null;

   function GF_Mul (A, B : Unsigned_8) return Unsigned_8
   with Global => null
   is
      P : Unsigned_8 := 0;
      X : Unsigned_8 := A;
      Y : Unsigned_8 := B;
   begin
      for Bit in 0 .. 7 loop
         pragma Unreferenced (Bit);
         pragma Loop_Invariant (True);
         if (Y and 1) /= 0 then
            P := P xor X;
         end if;
         X := XTime (X);
         Y := Shift_Right (Y, 1);
      end loop;
      return P;
   end GF_Mul;

   type AES_State is array (0 .. 15) of Unsigned_8;
   type AES192_RK is array (0 .. 207) of Unsigned_8;

   procedure Add_Round_Key (S : in out AES_State; RK : AES192_RK; R : Natural)
   with Global => null,
        Pre    => R <= 12
   is
      Base : constant Natural := R * 16;
   begin
      for I in 0 .. 15 loop
         pragma Loop_Invariant (Base = R * 16);
         S (I) := S (I) xor RK (Base + I);
      end loop;
   end Add_Round_Key;

   procedure Shift_Rows (S : in out AES_State)
   with Global => null
   is
      T : Unsigned_8;
   begin
      T := S (1); S (1) := S (5); S (5) := S (9); S (9) := S (13); S (13) := T;
      T := S (2); S (2) := S (10); S (10) := T;
      T := S (6); S (6) := S (14); S (14) := T;
      T := S (15); S (15) := S (11); S (11) := S (7); S (7) := S (3); S (3) := T;
   end Shift_Rows;

   procedure Inv_Shift_Rows (S : in out AES_State)
   with Global => null
   is
      T : Unsigned_8;
   begin
      T := S (13); S (13) := S (9); S (9) := S (5); S (5) := S (1); S (1) := T;
      T := S (2); S (2) := S (10); S (10) := T;
      T := S (6); S (6) := S (14); S (14) := T;
      T := S (3); S (3) := S (7); S (7) := S (11); S (11) := S (15); S (15) := T;
   end Inv_Shift_Rows;

   procedure Mix_Columns (S : in out AES_State)
   with Global => null
   is
      A0, A1, A2, A3 : Unsigned_8;
   begin
      for C in 0 .. 3 loop
         pragma Loop_Invariant (True);
         A0 := S (C * 4);
         A1 := S (C * 4 + 1);
         A2 := S (C * 4 + 2);
         A3 := S (C * 4 + 3);
         S (C * 4)     := GF_Mul (A0, 2) xor GF_Mul (A1, 3) xor A2 xor A3;
         S (C * 4 + 1) := A0 xor GF_Mul (A1, 2) xor GF_Mul (A2, 3) xor A3;
         S (C * 4 + 2) := A0 xor A1 xor GF_Mul (A2, 2) xor GF_Mul (A3, 3);
         S (C * 4 + 3) := GF_Mul (A0, 3) xor A1 xor A2 xor GF_Mul (A3, 2);
      end loop;
   end Mix_Columns;

   procedure Inv_Mix_Columns (S : in out AES_State)
   with Global => null
   is
      A0, A1, A2, A3 : Unsigned_8;
   begin
      for C in 0 .. 3 loop
         pragma Loop_Invariant (True);
         A0 := S (C * 4);
         A1 := S (C * 4 + 1);
         A2 := S (C * 4 + 2);
         A3 := S (C * 4 + 3);
         S (C * 4)     := GF_Mul (A0, 14) xor GF_Mul (A1, 11) xor GF_Mul (A2, 13) xor GF_Mul (A3, 9);
         S (C * 4 + 1) := GF_Mul (A0, 9)  xor GF_Mul (A1, 14) xor GF_Mul (A2, 11) xor GF_Mul (A3, 13);
         S (C * 4 + 2) := GF_Mul (A0, 13) xor GF_Mul (A1, 9)  xor GF_Mul (A2, 14) xor GF_Mul (A3, 11);
         S (C * 4 + 3) := GF_Mul (A0, 11) xor GF_Mul (A1, 13) xor GF_Mul (A2, 9)  xor GF_Mul (A3, 14);
      end loop;
   end Inv_Mix_Columns;

   procedure Sub_Bytes (S : in out AES_State; Inverse : Boolean)
   with Global => null
   is
   begin
      for I in 0 .. 15 loop
         pragma Loop_Invariant (True);
         S (I) := (if Inverse then Inv_SBox (S (I)) else SBox (S (I)));
      end loop;
   end Sub_Bytes;

   procedure AES192_ECB_Block
     (Key     : in  Bytes;
      Input   : in  Bytes;
      Output  : out Bytes;
      Encrypt : in  Boolean)
   is
      --  AES-192: 13 round keys * 16 bytes = 208 bytes (52 32-bit words).
      RK     : AES192_RK := [others => 0];
      S      : AES_State := [others => 0];
      Rcon   : constant array (1 .. 8) of Unsigned_8 :=
        [16#01#, 16#02#, 16#04#, 16#08#, 16#10#, 16#20#, 16#40#, 16#80#];
      T0, T1, T2, T3 : Unsigned_8;
   begin
      Output := [others => 0];

      --  Key expansion (Nk = 6 -> 52 words = 208 bytes).
      for I in 0 .. 23 loop
         pragma Loop_Invariant (True);
         RK (I) := Unsigned_8 (Key (Index (I)));
      end loop;
      for W in 6 .. 51 loop
         pragma Loop_Invariant (True);
         T0 := RK ((W - 1) * 4);
         T1 := RK ((W - 1) * 4 + 1);
         T2 := RK ((W - 1) * 4 + 2);
         T3 := RK ((W - 1) * 4 + 3);
         if W mod 6 = 0 then
            declare
               Old0 : constant Unsigned_8 := T0;
            begin
               T0 := SBox (T1) xor Rcon (W / 6);
               T1 := SBox (T2);
               T2 := SBox (T3);
               T3 := SBox (Old0);
            end;
         end if;
         RK (W * 4)     := RK ((W - 6) * 4)     xor T0;
         RK (W * 4 + 1) := RK ((W - 6) * 4 + 1) xor T1;
         RK (W * 4 + 2) := RK ((W - 6) * 4 + 2) xor T2;
         RK (W * 4 + 3) := RK ((W - 6) * 4 + 3) xor T3;
      end loop;

      for I in 0 .. 15 loop
         pragma Loop_Invariant (True);
         S (I) := Unsigned_8 (Input (Index (I)));
      end loop;

      if Encrypt then
         Add_Round_Key (S, RK, 0);
         for R in 1 .. 11 loop
            pragma Loop_Invariant (True);
            Sub_Bytes (S, Inverse => False);
            Shift_Rows (S);
            Mix_Columns (S);
            Add_Round_Key (S, RK, R);
         end loop;
         Sub_Bytes (S, Inverse => False);
         Shift_Rows (S);
         Add_Round_Key (S, RK, 12);
      else
         Add_Round_Key (S, RK, 12);
         for R in reverse 1 .. 11 loop
            pragma Loop_Invariant (True);
            Inv_Shift_Rows (S);
            Sub_Bytes (S, Inverse => True);
            Add_Round_Key (S, RK, R);
            Inv_Mix_Columns (S);
         end loop;
         Inv_Shift_Rows (S);
         Sub_Bytes (S, Inverse => True);
         Add_Round_Key (S, RK, 0);
      end if;

      for I in 0 .. 15 loop
         pragma Loop_Invariant (True);
         Output (Index (I)) := Byte (S (I));
      end loop;

      pragma Warnings (GNATprove, Off, "unused assignment",
                       Reason => "scrub of AES-192 round keys and state");
      RK := [others => 0];
      S  := [others => 0];
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Inspection_Point (RK, S);
   end AES192_ECB_Block;

   ---------------------------------------------------------------------------
   --  2. NIST SP 800-67 3DES-EDE3 (legacy YubiKey NEO / 4 PIV Slot 9B only)
   ---------------------------------------------------------------------------
   type Bit_Pos_64 is range 1 .. 64;
   type Bit_Pos_56 is range 1 .. 56;
   type Bit_Pos_32 is range 1 .. 32;

   IP : constant array (0 .. 63) of Bit_Pos_64 :=
     [58, 50, 42, 34, 26, 18, 10, 2, 60, 52, 44, 36, 28, 20, 12, 4,
      62, 54, 46, 38, 30, 22, 14, 6, 64, 56, 48, 40, 32, 24, 16, 8,
      57, 49, 41, 33, 25, 17,  9, 1, 59, 51, 43, 35, 27, 19, 11, 3,
      61, 53, 45, 37, 29, 21, 13, 5, 63, 55, 47, 39, 31, 23, 15, 7];

   FP : constant array (0 .. 63) of Bit_Pos_64 :=
     [40, 8, 48, 16, 56, 24, 64, 32, 39, 7, 47, 15, 55, 23, 63, 31,
      38, 6, 46, 14, 54, 22, 62, 30, 37, 5, 45, 13, 53, 21, 61, 29,
      36, 4, 44, 12, 52, 20, 60, 28, 35, 3, 43, 11, 51, 19, 59, 27,
      34, 2, 42, 10, 50, 18, 58, 26, 33, 1, 41,  9, 49, 17, 57, 25];

   E_Tbl : constant array (0 .. 47) of Bit_Pos_32 :=
     [32,  1,  2,  3,  4,  5,  4,  5,  6,  7,  8,  9,
       8,  9, 10, 11, 12, 13, 12, 13, 14, 15, 16, 17,
      16, 17, 18, 19, 20, 21, 20, 21, 22, 23, 24, 25,
      24, 25, 26, 27, 28, 29, 28, 29, 30, 31, 32,  1];

   P_Tbl : constant array (0 .. 31) of Bit_Pos_32 :=
     [16,  7, 20, 21, 29, 12, 28, 17,  1, 15, 23, 26,  5, 18, 31, 10,
       2,  8, 24, 14, 32, 27,  3,  9, 19, 13, 30,  6, 22, 11,  4, 25];

   PC1 : constant array (0 .. 55) of Bit_Pos_64 :=
     [57, 49, 41, 33, 25, 17,  9,  1, 58, 50, 42, 34, 26, 18,
      10,  2, 59, 51, 43, 35, 27, 19, 11,  3, 60, 52, 44, 36,
      63, 55, 47, 39, 31, 23, 15,  7, 62, 54, 46, 38, 30, 22,
      14,  6, 61, 53, 45, 37, 29, 21, 13,  5, 28, 20, 12,  4];

   PC2 : constant array (0 .. 47) of Bit_Pos_56 :=
     [14, 17, 11, 24,  1,  5,  3, 28, 15,  6, 21, 10,
      23, 19, 12,  4, 26,  8, 16,  7, 27, 20, 13,  2,
      41, 52, 31, 37, 47, 55, 30, 40, 51, 45, 33, 48,
      44, 49, 39, 56, 34, 53, 46, 42, 50, 36, 29, 32];

   DES_Shifts : constant array (0 .. 15) of Natural :=
     [1, 1, 2, 2, 2, 2, 2, 2, 1, 2, 2, 2, 2, 2, 2, 1];

   type S_Row is array (0 .. 63) of Unsigned_8;
   DES_S : constant array (0 .. 7) of S_Row :=
     [0 => [14,  4, 13,  1,  2, 15, 11,  8,  3, 10,  6, 12,  5,  9,  0,  7,
             0, 15,  7,  4, 14,  2, 13,  1, 10,  6, 12, 11,  9,  5,  3,  8,
             4,  1, 14,  8, 13,  6,  2, 11, 15, 12,  9,  7,  3, 10,  5,  0,
            15, 12,  8,  2,  4,  9,  1,  7,  5, 11,  3, 14, 10,  0,  6, 13],
      1 => [15,  1,  8, 14,  6, 11,  3,  4,  9,  7,  2, 13, 12,  0,  5, 10,
             3, 13,  4,  7, 15,  2,  8, 14, 12,  0,  1, 10,  6,  9, 11,  5,
             0, 14,  7, 11, 10,  4, 13,  1,  5,  8, 12,  6,  9,  3,  2, 15,
            13,  8, 10,  1,  3, 15,  4,  2, 11,  6,  7, 12,  0,  5, 14,  9],
      2 => [10,  0,  9, 14,  6,  3, 15,  5,  1, 13, 12,  7, 11,  4,  2,  8,
            13,  7,  0,  9,  3,  4,  6, 10,  2,  8,  5, 14, 12, 11, 15,  1,
            13,  6,  4,  9,  8, 15,  3,  0, 11,  1,  2, 12,  5, 10, 14,  7,
             1, 10, 13,  0,  6,  9,  8,  7,  4, 15, 14,  3, 11,  5,  2, 12],
      3 => [ 7, 13, 14,  3,  0,  6,  9, 10,  1,  2,  8,  5, 11, 12,  4, 15,
            13,  8, 11,  5,  6, 15,  0,  3,  4,  7,  2, 12,  1, 10, 14,  9,
            10,  6,  9,  0, 12, 11,  7, 13, 15,  1,  3, 14,  5,  2,  8,  4,
             3, 15,  0,  6, 10,  1, 13,  8,  9,  4,  5, 11, 12,  7,  2, 14],
      4 => [ 2, 12,  4,  1,  7, 10, 11,  6,  8,  5,  3, 15, 13,  0, 14,  9,
            14, 11,  2, 12,  4,  7, 13,  1,  5,  0, 15, 10,  3,  9,  8,  6,
             4,  2,  1, 11, 10, 13,  7,  8, 15,  9, 12,  5,  6,  3,  0, 14,
            11,  8, 12,  7,  1, 14,  2, 13,  6, 15,  0,  9, 10,  4,  5,  3],
      5 => [12,  1, 10, 15,  9,  2,  6,  8,  0, 13,  3,  4, 14,  7,  5, 11,
            10, 15,  4,  2,  7, 12,  9,  5,  6,  1, 13, 14,  0, 11,  3,  8,
             9, 14, 15,  5,  2,  8, 12,  3,  7,  0,  4, 10,  1, 13, 11,  6,
             4,  3,  2, 12,  9,  5, 15, 10, 11, 14,  1,  7,  6,  0,  8, 13],
      6 => [ 4, 11,  2, 14, 15,  0,  8, 13,  3, 12,  9,  7,  5, 10,  6,  1,
            13,  0, 11,  7,  4,  9,  1, 10, 14,  3,  5, 12,  2, 15,  8,  6,
             1,  4, 11, 13, 12,  3,  7, 14, 10, 15,  6,  8,  0,  5,  9,  2,
             6, 11, 13,  8,  1,  4, 10,  7,  9,  5,  0, 15, 14,  2,  3, 12],
      7 => [13,  2,  8,  4,  6, 15, 11,  1, 10,  9,  3, 14,  5,  0, 12,  7,
             1, 15, 13,  8, 10,  3,  7,  4, 12,  5,  6, 11,  0, 14,  9,  2,
             7, 11,  4,  1,  9, 12, 14,  2,  0,  6, 10, 13, 15,  3,  5,  8,
             2,  1, 14,  7,  4, 10,  8, 13, 15, 12,  9,  0,  3,  5,  6, 11]];

   function Get_Bit_64 (W : Unsigned_64; Pos : Bit_Pos_64) return Unsigned_64 is
     (Shift_Right (W, 64 - Natural (Pos)) and 1)
   with Global => null;

   function Get_Bit_56 (W : Unsigned_64; Pos : Bit_Pos_56) return Unsigned_64 is
     (Shift_Right (W, 56 - Natural (Pos)) and 1)
   with Global => null;

   function Get_Bit_32 (W : Unsigned_32; Pos : Bit_Pos_32) return Unsigned_64 is
     (Unsigned_64 (Shift_Right (W, 32 - Natural (Pos)) and 1))
   with Global => null;

   function DES_Block (Key64, Block64 : Unsigned_64; Encrypt : Boolean) return Unsigned_64
   with Global => null
   is
      Subkeys : array (0 .. 15) of Unsigned_64 := [others => 0];
      K56     : Unsigned_64 := 0;
      C28, D28 : Unsigned_32;
      Perm    : Unsigned_64 := 0;
      L, R    : Unsigned_32;
      Out64   : Unsigned_64 := 0;
   begin
      --  PC1: 64 -> 56 bits (MSB-first FIPS 46-3 numbering).
      for I in 0 .. 55 loop
         pragma Loop_Invariant (True);
         K56 := Shift_Left (K56, 1) or Get_Bit_64 (Key64, PC1 (I));
      end loop;
      C28 := Unsigned_32 (Shift_Right (K56, 28) and 16#0FFF_FFFF#);
      D28 := Unsigned_32 (K56 and 16#0FFF_FFFF#);

      for Rnd in 0 .. 15 loop
         pragma Loop_Invariant (True);
         declare
            Sh : constant Natural := DES_Shifts (Rnd);
            CD : Unsigned_64;
            SK : Unsigned_64 := 0;
         begin
            C28 := (Shift_Left (C28, Sh) or Shift_Right (C28, 28 - Sh)) and 16#0FFF_FFFF#;
            D28 := (Shift_Left (D28, Sh) or Shift_Right (D28, 28 - Sh)) and 16#0FFF_FFFF#;
            CD  := Shift_Left (Unsigned_64 (C28), 28) or Unsigned_64 (D28);
            for I in 0 .. 47 loop
               pragma Loop_Invariant (True);
               SK := Shift_Left (SK, 1) or Get_Bit_56 (CD, PC2 (I));
            end loop;
            Subkeys (Rnd) := SK;
         end;
      end loop;

      --  Initial Permutation IP
      for I in 0 .. 63 loop
         pragma Loop_Invariant (True);
         Perm := Shift_Left (Perm, 1) or Get_Bit_64 (Block64, IP (I));
      end loop;
      L := Unsigned_32 (Shift_Right (Perm, 32));
      R := Unsigned_32 (Perm and 16#FFFF_FFFF#);

      --  16 Feistel rounds
      for Step in 0 .. 15 loop
         pragma Loop_Invariant (True);
         declare
            K_Idx : constant Natural := (if Encrypt then Step else 15 - Step);
            Exp48 : Unsigned_64 := 0;
            X48   : Unsigned_64;
            S_Out : Unsigned_32 := 0;
            F_Out : Unsigned_32 := 0;
            New_R : Unsigned_32;
         begin
            for I in 0 .. 47 loop
               pragma Loop_Invariant (True);
               Exp48 := Shift_Left (Exp48, 1) or Get_Bit_32 (R, E_Tbl (I));
            end loop;
            X48 := Exp48 xor Subkeys (K_Idx);
            for Box in 0 .. 7 loop
               pragma Loop_Invariant (True);
               declare
                  B6  : constant Unsigned_8 :=
                    Unsigned_8 (Shift_Right (X48, (7 - Box) * 6) and 16#3F#);
                  Row : constant Natural :=
                    Natural (Shift_Right (B6 and 16#20#, 4) or (B6 and 16#01#));
                  Col : constant Natural :=
                    Natural (Shift_Right (B6 and 16#1E#, 1));
               begin
                  S_Out := Shift_Left (S_Out, 4)
                    or Unsigned_32 (DES_S (Box) (Row * 16 + Col));
               end;
            end loop;
            for I in 0 .. 31 loop
               pragma Loop_Invariant (True);
               F_Out := Shift_Left (F_Out, 1) or Unsigned_32 (Get_Bit_32 (S_Out, P_Tbl (I)));
            end loop;
            New_R := L xor F_Out;
            L := R;
            R := New_R;
         end;
      end loop;

      --  Pre-output swap (R || L) followed by Final Permutation FP.
      Perm := Shift_Left (Unsigned_64 (R), 32) or Unsigned_64 (L);
      for I in 0 .. 63 loop
         pragma Loop_Invariant (True);
         Out64 := Shift_Left (Out64, 1) or Get_Bit_64 (Perm, FP (I));
      end loop;

      pragma Warnings (GNATprove, Off, "unused assignment",
                       Reason => "scrub of DES subkeys");
      Subkeys := [others => 0];
      pragma Warnings (GNATprove, On, "unused assignment");
      pragma Inspection_Point (Subkeys);
      return Out64;
   end DES_Block;

   function Read_BE64 (B : Bytes; Off : Index) return Unsigned_64
   with Pre => B'First = 0 and then B'Length >= 8 and then Off <= B'Last - 7
   is
      W : Unsigned_64 := 0;
   begin
      for I in Index range 0 .. 7 loop
         W := Shift_Left (W, 8) or Unsigned_64 (B (Off + I));
      end loop;
      return W;
   end Read_BE64;

   procedure Write_BE64 (W : Unsigned_64; B : out Bytes)
   with Pre => B'First = 0 and then B'Length = 8
   is
   begin
      B := [others => 0];
      for I in Index range 0 .. 7 loop
         B (I) := Byte (Shift_Right (W, (7 - Natural (I)) * 8) and 16#FF#);
      end loop;
   end Write_BE64;

   procedure Triple_DES_ECB_Block
     (Key     : in  Bytes;
      Input   : in  Bytes;
      Output  : out Bytes;
      Encrypt : in  Boolean)
   is
      K1  : constant Unsigned_64 := Read_BE64 (Key, 0);
      K2  : constant Unsigned_64 := Read_BE64 (Key, 8);
      K3  : constant Unsigned_64 := Read_BE64 (Key, 16);
      Blk : Unsigned_64 := Read_BE64 (Input, 0);
   begin
      if Encrypt then
         Blk := DES_Block (K1, Blk, Encrypt => True);
         Blk := DES_Block (K2, Blk, Encrypt => False);
         Blk := DES_Block (K3, Blk, Encrypt => True);
      else
         Blk := DES_Block (K3, Blk, Encrypt => False);
         Blk := DES_Block (K2, Blk, Encrypt => True);
         Blk := DES_Block (K1, Blk, Encrypt => False);
      end if;
      Write_BE64 (Blk, Output);
   end Triple_DES_ECB_Block;

end PIV.Mgmt_Crypto;
