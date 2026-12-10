------------------------------------------------------------------------------
--  CuBit Auth
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK ISO/IEC 18004 QR Code (Version 6-L, 41x41) encoder.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body Auth_QR with
   SPARK_Mode => On
is
   --  ISO/IEC 18004 Table 9, Version 6-L:
   --    Total codewords = 172 (2 RS blocks of 68 data + 18 EC each).
   Block_Data      : constant := 68;
   Block_EC        : constant := 18;
   Data_Codewords  : constant := 2 * Block_Data; --  136
   EC_Codewords    : constant := 2 * Block_EC;   --  36
   Total_Codewords : constant := Data_Codewords + EC_Codewords; --  172

   subtype Block_Data_Index is Natural range 0 .. Block_Data - 1;
   subtype Block_EC_Index is Natural range 0 .. Block_EC - 1;
   subtype Data_Index is Natural range 0 .. Data_Codewords - 1;
   subtype Total_Index is Natural range 0 .. Total_Codewords - 1;
   subtype Mask_Id is Natural range 0 .. 7;

   type Block_Data_Buffer is array (Block_Data_Index) of Unsigned_8;
   type Block_EC_Buffer is array (Block_EC_Index) of Unsigned_8;
   type Data_Buffer is array (Data_Index) of Unsigned_8;
   type Total_Buffer is array (Total_Index) of Unsigned_8;
   type Gen_Poly is array (0 .. Block_EC) of Unsigned_8;

   --  GF(256) multiplication modulo x^8 + x^4 + x^3 + x^2 + 1 (0x11D).
   function GF_Mul (X, Y : Unsigned_8) return Unsigned_8 is
      A   : Unsigned_8 := X;
      B   : Unsigned_8 := Y;
      Res : Unsigned_8 := 0;
   begin
      for Bit in 0 .. 7 loop
         if (B and 1) /= 0 then
            Res := Res xor A;
         end if;
         if (A and 16#80#) /= 0 then
            A := Shift_Left (A, 1) xor 16#1D#;
         else
            A := Shift_Left (A, 1);
         end if;
         B := Shift_Right (B, 1);
      end loop;
      return Res;
   end GF_Mul;

   procedure Compute_RS_Block
     (Block : Block_Data_Buffer;
      EC    : out Block_EC_Buffer)
   is
      Gen  : Gen_Poly := [0 => 1, others => 0];
      Root : Unsigned_8 := 1;
   begin
      for I in 0 .. Block_EC - 1 loop
         pragma Loop_Invariant (True);
         for J in reverse 1 .. I + 1 loop
            pragma Loop_Invariant (True);
            Gen (J) := Gen (J) xor GF_Mul (Gen (J - 1), Root);
         end loop;
         Root := GF_Mul (Root, 2);
      end loop;

      EC := [others => 0];
      for I in Block_Data_Index loop
         pragma Loop_Invariant (True);
         declare
            Factor : constant Unsigned_8 := Block (I) xor EC (0);
         begin
            for J in 0 .. Block_EC - 2 loop
               pragma Loop_Invariant (True);
               EC (J) := EC (J + 1) xor GF_Mul (Gen (J + 1), Factor);
            end loop;
            EC (Block_EC - 1) := GF_Mul (Gen (Block_EC), Factor);
         end;
      end loop;
   end Compute_RS_Block;

   procedure Build_Data_Codewords
     (Payload : String;
      Data    : out Data_Buffer)
   with
      Pre => Payload'Length <= Max_Payload
   is
      Bit_Pos : Natural range 0 .. Data_Codewords * 8 := 0;

      procedure Push_Bits (Val : Unsigned_32; Count : Positive)
      with
         Pre  => Count <= 8 and then Bit_Pos <= Data_Codewords * 8 - Count,
         Post => Bit_Pos = Bit_Pos'Old + Count
      is
         Start_Pos : constant Natural := Bit_Pos;
      begin
         for B in reverse 0 .. Count - 1 loop
            pragma Loop_Invariant (Bit_Pos = Start_Pos + (Count - 1 - B));
            declare
               Idx     : constant Data_Index := Bit_Pos / 8;
               Bit_Off : constant Natural := 7 - (Bit_Pos mod 8);
            begin
               if (Shift_Right (Val, B) and 1) /= 0 then
                  Data (Idx) := Data (Idx) or Shift_Left (Unsigned_8 (1), Bit_Off);
               end if;
               Bit_Pos := Bit_Pos + 1;
            end;
         end loop;
      end Push_Bits;

      Byte_Pos   : Natural;
      Pad_Toggle : Boolean := True;
   begin
      Data := [others => 0];
      --  Mode indicator: Byte mode (0100) + 8-bit character count.
      Push_Bits (2#0100#, 4);
      Push_Bits (Unsigned_32 (Payload'Length), 8);

      for I in 0 .. Payload'Length - 1 loop
         pragma Loop_Invariant (Bit_Pos = 12 + I * 8);
         Push_Bits (Unsigned_32 (Character'Pos (Payload (Payload'First + I))), 8);
      end loop;

      --  Terminator (up to 4 zero bits) and pad to next byte boundary.
      if Bit_Pos + 4 <= Data_Codewords * 8 then
         Bit_Pos := Bit_Pos + 4;
      else
         Bit_Pos := Data_Codewords * 8;
      end if;
      if Bit_Pos mod 8 /= 0 then
         Bit_Pos := Bit_Pos + (8 - (Bit_Pos mod 8));
      end if;

      Byte_Pos := Bit_Pos / 8;
      while Byte_Pos < Data_Codewords loop
         pragma Loop_Variant (Increases => Byte_Pos);
         Data (Byte_Pos) := (if Pad_Toggle then 16#EC# else 16#11#);
         Pad_Toggle := not Pad_Toggle;
         Byte_Pos := Byte_Pos + 1;
      end loop;
   end Build_Data_Codewords;

   procedure Place_Function_Patterns
     (Matrix : out Module_Matrix;
      Is_Fn  : out Module_Matrix)
   is
      procedure Set_Fn (R, C : Coord; Dark : Boolean) is
      begin
         Matrix (R, C) := Dark;
         Is_Fn (R, C) := True;
      end Set_Fn;

      procedure Place_Finder (Top, Left : Coord)
      with
         Pre => Top <= Matrix_Size - 7 and then Left <= Matrix_Size - 7
      is
      begin
         for DR in -1 .. 7 loop
            for DC in -1 .. 7 loop
               if Integer (Top) + DR in 0 .. Matrix_Size - 1
                 and then Integer (Left) + DC in 0 .. Matrix_Size - 1
               then
                  declare
                     R : constant Coord := Coord (Integer (Top) + DR);
                     C : constant Coord := Coord (Integer (Left) + DC);
                     Dark : constant Boolean :=
                       (DR in 0 .. 6 and then DC in 0 .. 6)
                       and then
                         (DR in 0 | 6 or else DC in 0 | 6
                          or else (DR in 2 .. 4 and then DC in 2 .. 4));
                  begin
                     Set_Fn (R, C, Dark);
                  end;
               end if;
            end loop;
         end loop;
      end Place_Finder;

      procedure Place_Alignment (Center_R, Center_C : Coord)
      with
         Pre => Center_R in 2 .. Matrix_Size - 3
                and then Center_C in 2 .. Matrix_Size - 3
      is
      begin
         for DR in -2 .. 2 loop
            for DC in -2 .. 2 loop
               declare
                  R : constant Coord := Coord (Integer (Center_R) + DR);
                  C : constant Coord := Coord (Integer (Center_C) + DC);
                  Dark : constant Boolean :=
                    abs (DR) = 2 or else abs (DC) = 2 or else (DR = 0 and then DC = 0);
               begin
                  Set_Fn (R, C, Dark);
               end;
            end loop;
         end loop;
      end Place_Alignment;
   begin
      Matrix := Empty_Matrix;
      Is_Fn := Empty_Matrix;

      --  Timing patterns (row 6 and column 6)
      for I in Coord loop
         pragma Loop_Invariant (True);
         Set_Fn (6, I, (I mod 2) = 0);
         Set_Fn (I, 6, (I mod 2) = 0);
      end loop;

      --  Three 7x7 finder patterns + 1-module white separators
      Place_Finder (0, 0);
      Place_Finder (0, Matrix_Size - 7);
      Place_Finder (Matrix_Size - 7, 0);

      --  Version 6 alignment pattern at (34, 34)
      Place_Alignment (34, 34);

      --  Reserve format information areas around top-left, bottom-left, top-right
      for I in 0 .. 8 loop
         if I /= 6 then
            Set_Fn (8, I, False);
            Set_Fn (I, 8, False);
         end if;
      end loop;
      for I in 0 .. 7 loop
         Set_Fn (8, Matrix_Size - 1 - I, False);
      end loop;
      for I in 0 .. 6 loop
         Set_Fn (Matrix_Size - 1 - I, 8, False);
      end loop;
      --  Fixed dark module at (4*V + 9, 8) = (33, 8)
      Set_Fn (33, 8, True);
   end Place_Function_Patterns;

   function Format_Bits_L (Mask : Mask_Id) return Unsigned_32 is
      --  EC Level L = 01 (2 bits), followed by 3-bit mask ID.
      Data  : constant Unsigned_32 := Shift_Left (Unsigned_32 (1), 3) or Unsigned_32 (Mask);
      Rem_V : Unsigned_32 := Shift_Left (Data, 10);
   begin
      for Bit in reverse 10 .. 14 loop
         if (Rem_V and Shift_Left (Unsigned_32 (1), Bit)) /= 0 then
            Rem_V := Rem_V xor Shift_Left (Unsigned_32 (16#537#), Bit - 10);
         end if;
      end loop;
      return (Shift_Left (Data, 10) or Rem_V) xor 16#5412#;
   end Format_Bits_L;

   procedure Write_Format_Info (Matrix : in out Module_Matrix; Mask : Mask_Id) is
      Bits : constant Unsigned_32 := Format_Bits_L (Mask);
      function Bit_Set (Pos : Natural) return Boolean is
        ((Shift_Right (Bits, Pos) and 1) /= 0)
      with
         Pre => Pos <= 14;
   begin
      --  Top-left horizontal (row 8, cols 0..5, 7, 8 <- bits 14..7)
      Matrix (8, 0) := Bit_Set (14);
      Matrix (8, 1) := Bit_Set (13);
      Matrix (8, 2) := Bit_Set (12);
      Matrix (8, 3) := Bit_Set (11);
      Matrix (8, 4) := Bit_Set (10);
      Matrix (8, 5) := Bit_Set (9);
      Matrix (8, 7) := Bit_Set (8);
      Matrix (8, 8) := Bit_Set (7);

      --  Top-left vertical (col 8, rows 7, 5..0 <- bits 6..0)
      Matrix (7, 8) := Bit_Set (6);
      Matrix (5, 8) := Bit_Set (5);
      Matrix (4, 8) := Bit_Set (4);
      Matrix (3, 8) := Bit_Set (3);
      Matrix (2, 8) := Bit_Set (2);
      Matrix (1, 8) := Bit_Set (1);
      Matrix (0, 8) := Bit_Set (0);

      --  Bottom-left vertical (col 8, rows 40..34 <- bits 14..8)
      for I in 0 .. 6 loop
         Matrix (Matrix_Size - 1 - I, 8) := Bit_Set (14 - I);
      end loop;
      Matrix (33, 8) := True;

      --  Top-right horizontal (row 8, cols 33..40 <- bits 7..0)
      for I in 0 .. 7 loop
         Matrix (8, Matrix_Size - 8 + I) := Bit_Set (7 - I);
      end loop;
   end Write_Format_Info;

   function Mask_Bit (Mask : Mask_Id; R, C : Coord) return Boolean is
     (case Mask is
         when 0 => ((R + C) mod 2) = 0,
         when 1 => (R mod 2) = 0,
         when 2 => (C mod 3) = 0,
         when 3 => ((R + C) mod 3) = 0,
         when 4 => (((R / 2) + (C / 3)) mod 2) = 0,
         when 5 => (((R * C) mod 2) + ((R * C) mod 3)) = 0,
         when 6 => ((((R * C) mod 2) + ((R * C) mod 3)) mod 2) = 0,
         when 7 => ((((R + C) mod 2) + ((R * C) mod 3)) mod 2) = 0);

   procedure Place_Codewords
     (All_Bytes : Total_Buffer;
      Is_Fn     : Module_Matrix;
      Matrix    : in out Module_Matrix)
   is
      Total_Bits : constant Natural := Total_Codewords * 8;
      Bit_Idx    : Natural := 0;
      Col        : Integer := Matrix_Size - 1;
      Upward     : Boolean := True;
   begin
      while Col > 0 loop
         pragma Loop_Variant (Decreases => Col);
         pragma Loop_Invariant (Col in 1 .. Matrix_Size - 1);
         pragma Loop_Invariant (Bit_Idx <= Total_Bits);
         if Col = 6 then
            Col := 5;
         end if;
         for Step in 0 .. Matrix_Size - 1 loop
            pragma Loop_Invariant (Bit_Idx <= Total_Bits);
            declare
               R : constant Coord :=
                 (if Upward then Matrix_Size - 1 - Step else Step);
            begin
               for DX in 0 .. 1 loop
                  pragma Loop_Invariant (Bit_Idx <= Total_Bits);
                  declare
                     C : constant Coord := Coord (Col - DX);
                  begin
                     if not Is_Fn (R, C) then
                        if Bit_Idx < Total_Bits then
                           declare
                              Byte_V : constant Unsigned_8 := All_Bytes (Bit_Idx / 8);
                              Shift  : constant Natural := 7 - (Bit_Idx mod 8);
                           begin
                              Matrix (R, C) := (Shift_Right (Byte_V, Shift) and 1) /= 0;
                           end;
                           Bit_Idx := Bit_Idx + 1;
                        else
                           Matrix (R, C) := False;
                        end if;
                     end if;
                  end;
               end loop;
            end;
         end loop;
         Upward := not Upward;
         if Col >= 2 then
            Col := Col - 2;
         else
            Col := 0;
         end if;
      end loop;
   end Place_Codewords;

   function Penalty_Score (M : Module_Matrix) return Natural is
      Score      : Natural := 0;
      Dark_Count : Natural := 0;
   begin
      for R in Coord loop
         pragma Loop_Invariant (Score <= R * Matrix_Size * 3);
         declare
            Run_Len : Natural := 1;
            Prev    : Boolean := M (R, 0);
         begin
            for C in 1 .. Matrix_Size - 1 loop
               pragma Loop_Invariant (Run_Len in 1 .. C);
               pragma Loop_Invariant (Score <= (R * Matrix_Size + C) * 3);
               if M (R, C) = Prev then
                  Run_Len := Run_Len + 1;
                  if Run_Len = 5 then
                     Score := Score + 3;
                  elsif Run_Len > 5 then
                     Score := Score + 1;
                  end if;
               else
                  Prev := M (R, C);
                  Run_Len := 1;
               end if;
            end loop;
         end;
      end loop;

      for C in Coord loop
         pragma Loop_Invariant (Score <= (Matrix_Size + C) * Matrix_Size * 3);
         declare
            Run_Len : Natural := 1;
            Prev    : Boolean := M (0, C);
         begin
            for R in 1 .. Matrix_Size - 1 loop
               pragma Loop_Invariant (Run_Len in 1 .. R);
               pragma Loop_Invariant (Score <= ((Matrix_Size + C) * Matrix_Size + R) * 3);
               if M (R, C) = Prev then
                  Run_Len := Run_Len + 1;
                  if Run_Len = 5 then
                     Score := Score + 3;
                  elsif Run_Len > 5 then
                     Score := Score + 1;
                  end if;
               else
                  Prev := M (R, C);
                  Run_Len := 1;
               end if;
            end loop;
         end;
      end loop;

      for R in 0 .. Matrix_Size - 2 loop
         pragma Loop_Invariant (Score <= 12_000 + R * Matrix_Size * 3);
         for C in 0 .. Matrix_Size - 2 loop
            pragma Loop_Invariant (Score <= 12_000 + (R * Matrix_Size + C) * 3);
            if M (R, C) = M (R, C + 1)
              and then M (R, C) = M (R + 1, C)
              and then M (R, C) = M (R + 1, C + 1)
            then
               Score := Score + 3;
            end if;
         end loop;
      end loop;

      for R in Coord loop
         pragma Loop_Invariant (Dark_Count <= R * Matrix_Size);
         for C in Coord loop
            pragma Loop_Invariant (Dark_Count <= R * Matrix_Size + C);
            if M (R, C) then
               Dark_Count := Dark_Count + 1;
            end if;
         end loop;
      end loop;
      declare
         Total : constant Natural := Matrix_Size * Matrix_Size;
         Pct   : constant Natural := (Dark_Count * 100) / Total;
         Dev   : constant Natural := (if Pct >= 50 then Pct - 50 else 50 - Pct);
      begin
         Score := Score + (Dev / 5) * 10;
      end;
      return Score;
   end Penalty_Score;

   procedure Encode
     (Payload : String;
      Matrix  : out Module_Matrix;
      OK      : out Boolean)
   is
      Data      : Data_Buffer;
      Blk_0     : Block_Data_Buffer;
      Blk_1     : Block_Data_Buffer;
      EC_0      : Block_EC_Buffer;
      EC_1      : Block_EC_Buffer;
      All_Bytes : Total_Buffer := [others => 0];
      Base_Mat  : Module_Matrix;
      Is_Fn     : Module_Matrix;
      Best_Mat  : Module_Matrix := Empty_Matrix;
      Best_Pen  : Natural := Natural'Last;
   begin
      if Payload'Length > Max_Payload then
         Matrix := Empty_Matrix;
         OK := False;
         return;
      end if;

      Build_Data_Codewords (Payload, Data);
      for I in Block_Data_Index loop
         Blk_0 (I) := Data (I);
         Blk_1 (I) := Data (Block_Data + I);
      end loop;
      Compute_RS_Block (Blk_0, EC_0);
      Compute_RS_Block (Blk_1, EC_1);

      --  Interleave the 2 data blocks, then the 2 EC blocks.
      for I in Block_Data_Index loop
         pragma Loop_Invariant (True);
         All_Bytes (2 * I)     := Blk_0 (I);
         All_Bytes (2 * I + 1) := Blk_1 (I);
      end loop;
      for I in Block_EC_Index loop
         pragma Loop_Invariant (True);
         All_Bytes (Data_Codewords + 2 * I)     := EC_0 (I);
         All_Bytes (Data_Codewords + 2 * I + 1) := EC_1 (I);
      end loop;

      Place_Function_Patterns (Base_Mat, Is_Fn);
      Place_Codewords (All_Bytes, Is_Fn, Base_Mat);

      for M in Mask_Id loop
         pragma Loop_Invariant (True);
         declare
            Cand : Module_Matrix := Base_Mat;
            Pen  : Natural;
         begin
            for R in Coord loop
               pragma Loop_Invariant (True);
               for C in Coord loop
                  pragma Loop_Invariant (True);
                  if not Is_Fn (R, C) and then Mask_Bit (M, R, C) then
                     Cand (R, C) := not Cand (R, C);
                  end if;
               end loop;
            end loop;
            Write_Format_Info (Cand, M);
            Pen := Penalty_Score (Cand);
            if M = 0 or else Pen < Best_Pen then
               Best_Pen := Pen;
               Best_Mat := Cand;
            end if;
         end;
      end loop;

      Matrix := Best_Mat;
      OK := True;
   end Encode;

end Auth_QR;
