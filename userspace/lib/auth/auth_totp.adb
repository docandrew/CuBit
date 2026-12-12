------------------------------------------------------------------------------
--  CuBit Auth
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK RFC 6238 TOTP / RFC 4226 HOTP implementation (Slice C).
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA256;
with SPARKTLSCrypto.MAC;

package body Auth_TOTP with
   SPARK_Mode => On
is
   subtype Block_64 is Byte_Array (1 .. 64);
   subtype Digest_20 is Byte_Array (1 .. 20);
   subtype Digest_32 is Byte_Array (1 .. 32);

   function Load_BE32 (B : Byte_Array; Offset : Positive) return Unsigned_32 is
     (Shift_Left (Unsigned_32 (B (Offset)), 24)
      or Shift_Left (Unsigned_32 (B (Offset + 1)), 16)
      or Shift_Left (Unsigned_32 (B (Offset + 2)), 8)
      or Unsigned_32 (B (Offset + 3)))
   with
      Pre => B'Last >= 4 and then Offset >= B'First and then Offset <= B'Last - 3;

   procedure Store_BE32 (Val : Unsigned_32; B : in out Byte_Array; Offset : Positive)
   with
      Pre => B'Last >= 4 and then Offset >= B'First and then Offset <= B'Last - 3
   is
   begin
      B (Offset)     := Unsigned_8 (Shift_Right (Val, 24) and 16#FF#);
      B (Offset + 1) := Unsigned_8 (Shift_Right (Val, 16) and 16#FF#);
      B (Offset + 2) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
      B (Offset + 3) := Unsigned_8 (Val and 16#FF#);
   end Store_BE32;

   ---------------------------------------------------------------------------
   --  SHA-1 (RFC 3174) over bounded messages (up to 128 bytes for HMAC)
   ---------------------------------------------------------------------------
   procedure SHA1_Compress
     (H     : in out Unsigned_32;
      H1    : in out Unsigned_32;
      H2    : in out Unsigned_32;
      H3    : in out Unsigned_32;
      H4    : in out Unsigned_32;
      Block : Block_64)
   is
      W          : array (0 .. 79) of Unsigned_32 := [others => 0];
      A, B, C, D, E, F, K, Temp : Unsigned_32;
   begin
      for T in 0 .. 15 loop
         W (T) := Load_BE32 (Block, 1 + T * 4);
      end loop;
      for T in 16 .. 79 loop
         W (T) := Rotate_Left
           (W (T - 3) xor W (T - 8) xor W (T - 14) xor W (T - 16), 1);
      end loop;

      A := H;
      B := H1;
      C := H2;
      D := H3;
      E := H4;

      for T in 0 .. 79 loop
         if T <= 19 then
            F := (B and C) or ((not B) and D);
            K := 16#5A82_7999#;
         elsif T <= 39 then
            F := B xor C xor D;
            K := 16#6ED9_EBA1#;
         elsif T <= 59 then
            F := (B and C) or (B and D) or (C and D);
            K := 16#8F1B_BCDC#;
         else
            F := B xor C xor D;
            K := 16#CA62_C1D6#;
         end if;
         Temp := Rotate_Left (A, 5) + F + E + K + W (T);
         E := D;
         D := C;
         C := Rotate_Left (B, 30);
         B := A;
         A := Temp;
      end loop;

      H  := H  + A;
      H1 := H1 + B;
      H2 := H2 + C;
      H3 := H3 + D;
      H4 := H4 + E;
   end SHA1_Compress;

   procedure SHA1_Hash (Msg : Byte_Array; Digest : out Digest_20)
   with
      Pre => Msg'Length <= 128
   is
      H0 : Unsigned_32 := 16#6745_2301#;
      H1 : Unsigned_32 := 16#EFCD_AB89#;
      H2 : Unsigned_32 := 16#98BA_DCFE#;
      H3 : Unsigned_32 := 16#1032_5476#;
      H4 : Unsigned_32 := 16#C3D2_E1F0#;
      Padded   : Byte_Array (1 .. 192) := [others => 0];
      Len      : constant Natural := Msg'Length;
      Bit_Len  : constant Unsigned_64 := Unsigned_64 (Len) * 8;
      Blocks   : constant Positive :=
        (if Len + 9 <= 64 then 1 elsif Len + 9 <= 128 then 2 else 3);
      End_Byte : constant Positive := Blocks * 64;
   begin
      for I in 0 .. Len - 1 loop
         Padded (1 + I) := Msg (Msg'First + I);
      end loop;
      Padded (Len + 1) := 16#80#;
      for I in 0 .. 7 loop
         Padded (End_Byte - 7 + I) :=
           Unsigned_8 (Shift_Right (Bit_Len, (7 - I) * 8) and 16#FF#);
      end loop;

      for Blk in 0 .. Blocks - 1 loop
         declare
            B : Block_64;
         begin
            for J in 1 .. 64 loop
               B (J) := Padded (Blk * 64 + J);
            end loop;
            SHA1_Compress (H0, H1, H2, H3, H4, B);
         end;
      end loop;

      Digest := [others => 0];
      Store_BE32 (H0, Digest, 1);
      Store_BE32 (H1, Digest, 5);
      Store_BE32 (H2, Digest, 9);
      Store_BE32 (H3, Digest, 13);
      Store_BE32 (H4, Digest, 17);
   end SHA1_Hash;

   ---------------------------------------------------------------------------
   --  SHA-256 (FIPS 180-4) via SPARKTLSCrypto.Hashing.SHA256
   ---------------------------------------------------------------------------
   procedure SHA256_Digest
     (Msg    : Byte_Array;
      Digest : out SHA256_Digest_Bytes)
   is
      Out_Digest : SPARKTLSCrypto.Hashing.SHA256.Digest;
   begin
      if Msg'Length = 0 then
         declare
            Empty : constant SPARKNaCl.Byte_Seq (1 .. 0) := [others => 0];
         begin
            SPARKTLSCrypto.Hashing.SHA256.Hash (Out_Digest, Empty);
         end;
      else
         declare
            Buf : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Msg'Length) - 1) :=
              [others => 0];
         begin
            for I in 0 .. Msg'Length - 1 loop
               Buf (SPARKNaCl.N32 (I)) :=
                 SPARKNaCl.Byte (Msg (Msg'First + I));
            end loop;
            SPARKTLSCrypto.Hashing.SHA256.Hash (Out_Digest, Buf);
         end;
      end if;

      Digest := [others => 0];
      for I in 0 .. 31 loop
         Digest (1 + I) := Unsigned_8 (Out_Digest (SPARKNaCl.N32 (I)));
      end loop;
   end SHA256_Digest;

   ---------------------------------------------------------------------------
   --  RFC 4648 Base32 decoding
   ---------------------------------------------------------------------------
   procedure Decode_Base32
     (Input  : String;
      Output : out Secret_Buffer;
      Length : out Secret_Length;
      Valid  : out Boolean)
   is
      Bits       : Unsigned_32 := 0;
      Bit_Count  : Natural range 0 .. 12 := 0;
      Out_Count  : Secret_Length := 0;
      Seen_Pad   : Boolean := False;
   begin
      Output := [others => 0];
      Length := 0;
      Valid := False;

      for I in Input'Range loop
         pragma Loop_Invariant (Out_Count <= Max_Secret_Bytes);
         pragma Loop_Invariant (Bit_Count <= 7);
         declare
            Ch  : constant Character := Input (I);
            Val : Unsigned_32 := 0;
            Is_Data : Boolean := False;
         begin
            if Ch = ' ' or else Ch = '-' then
               null;
            elsif Ch = '=' then
               Seen_Pad := True;
            elsif Seen_Pad then
               Output := [others => 0];
               return;
            elsif Ch in 'A' .. 'Z' then
               Val := Unsigned_32 (Character'Pos (Ch) - Character'Pos ('A'));
               Is_Data := True;
            elsif Ch in 'a' .. 'z' then
               Val := Unsigned_32 (Character'Pos (Ch) - Character'Pos ('a'));
               Is_Data := True;
            elsif Ch in '2' .. '7' then
               Val := Unsigned_32 (Character'Pos (Ch) - Character'Pos ('2') + 26);
               Is_Data := True;
            else
               Output := [others => 0];
               return;
            end if;

            if Is_Data then
               Bits := Shift_Left (Bits, 5) or Val;
               Bit_Count := Bit_Count + 5;
               if Bit_Count >= 8 then
                  if Out_Count = Max_Secret_Bytes then
                     Output := [others => 0];
                     return;
                  end if;
                  Bit_Count := Bit_Count - 8;
                  Out_Count := Out_Count + 1;
                  Output (Out_Count) := Unsigned_8 (Shift_Right (Bits, Bit_Count) and 16#FF#);
                  Bits := Bits and (Shift_Left (Unsigned_32 (1), Bit_Count) - 1);
               end if;
            end if;
         end;
      end loop;

      if Out_Count = 0 then
         Output := [others => 0];
         return;
      end if;
      Length := Out_Count;
      Valid := True;
   end Decode_Base32;

   ---------------------------------------------------------------------------
   --  RFC 4226 HOTP / RFC 6238 TOTP
   ---------------------------------------------------------------------------
   function Truncate_Code
     (MAC        : Byte_Array;
      Digits_Out : Digit_Count) return TOTP_Code
   with
      Pre  => MAC'First = 1 and then MAC'Last in 20 | 32,
      Post => (if Digits_Out = Six_Digits then Truncate_Code'Result < 1_000_000
               else Truncate_Code'Result < 100_000_000)
   is
      Offset : constant Positive := 1 + Natural (MAC (MAC'Last) and 16#0F#);
      Raw    : constant Unsigned_32 :=
        Shift_Left (Unsigned_32 (MAC (Offset) and 16#7F#), 24)
        or Shift_Left (Unsigned_32 (MAC (Offset + 1)), 16)
        or Shift_Left (Unsigned_32 (MAC (Offset + 2)), 8)
        or Unsigned_32 (MAC (Offset + 3));
      Modulus : constant Unsigned_32 :=
        (if Digits_Out = Six_Digits then 1_000_000 else 100_000_000);
   begin
      return TOTP_Code (Raw mod Modulus);
   end Truncate_Code;

   function Compute_Code
     (Secret     : Byte_Array;
      Counter    : TOTP_Step;
      Algorithm  : Hash_Algorithm := TOTP_SHA1;
      Digits_Out : Digit_Count := Six_Digits) return TOTP_Code
   is
      Ctr_Raw : constant Unsigned_64 := Unsigned_64 (Counter);
   begin
      case Algorithm is
         when TOTP_SHA1 =>
            declare
               K_Block      : Block_64 := [others => 0];
               Inner_Msg    : Byte_Array (1 .. 72) := [others => 0];
               Inner_Digest : Digest_20;
               Outer_Msg    : Byte_Array (1 .. 84) := [others => 0];
               Final_MAC    : Digest_20;
            begin
               for I in 0 .. Secret'Length - 1 loop
                  K_Block (1 + I) := Secret (Secret'First + I);
               end loop;
               for I in 1 .. 64 loop
                  Inner_Msg (I) := K_Block (I) xor 16#36#;
               end loop;
               for I in 0 .. 7 loop
                  Inner_Msg (65 + I) :=
                    Unsigned_8 (Shift_Right (Ctr_Raw, (7 - I) * 8) and 16#FF#);
               end loop;
               SHA1_Hash (Inner_Msg, Inner_Digest);
               for I in 1 .. 64 loop
                  Outer_Msg (I) := K_Block (I) xor 16#5C#;
               end loop;
               for I in 1 .. 20 loop
                  Outer_Msg (64 + I) := Inner_Digest (I);
               end loop;
               SHA1_Hash (Outer_Msg, Final_MAC);
               return Truncate_Code (Final_MAC, Digits_Out);
            end;

         when TOTP_SHA256 =>
            declare
               Ctr_Bytes : SPARKNaCl.Byte_Seq (0 .. 7) := [others => 0];
               Key_Bytes : SPARKNaCl.Byte_Seq
                 (0 .. SPARKNaCl.N32 (Secret'Length) - 1) := [others => 0];
               Out_MAC   : SPARKTLSCrypto.Hashing.SHA256.Digest;
               Final_MAC : Digest_32 := [others => 0];
            begin
               for I in 0 .. 7 loop
                  Ctr_Bytes (SPARKNaCl.N32 (I)) :=
                    SPARKNaCl.Byte
                      (Shift_Right (Ctr_Raw, (7 - I) * 8) and 16#FF#);
               end loop;
               for I in 0 .. Secret'Length - 1 loop
                  Key_Bytes (SPARKNaCl.N32 (I)) :=
                    SPARKNaCl.Byte (Secret (Secret'First + I));
               end loop;
               SPARKTLSCrypto.MAC.HMAC_SHA_256 (Out_MAC, Ctr_Bytes, Key_Bytes);
               for I in 0 .. 31 loop
                  Final_MAC (1 + I) :=
                    Unsigned_8 (Out_MAC (SPARKNaCl.N32 (I)));
               end loop;
               return Truncate_Code (Final_MAC, Digits_Out);
            end;
      end case;
   end Compute_Code;

   procedure Encode_Base32
     (Input  : Byte_Array;
      Output : out Base32_String;
      Length : out Base32_Length)
   is
      Alphabet : constant String (1 .. 32) := "ABCDEFGHIJKLMNOPQRSTUVWXYZ234567";
      Bit_Buf  : Unsigned_32 := 0;
      Bits     : Natural range 0 .. 12 := 0;
      Out_Pos  : Base32_Length := 0;
   begin
      Output := [others => ' '];
      for I in 0 .. Input'Length - 1 loop
         pragma Loop_Invariant (Bits <= 4);
         pragma Loop_Invariant (Out_Pos * 5 + Bits = I * 8);
         Bit_Buf := Shift_Left (Bit_Buf and 16#0F#, 8)
                    or Unsigned_32 (Input (Input'First + I));
         Bits := Bits + 8;
         while Bits >= 5 loop
            pragma Loop_Variant (Decreases => Bits);
            pragma Loop_Invariant (Bits in 5 .. 12);
            pragma Loop_Invariant (Out_Pos * 5 + Bits = (I + 1) * 8);
            Bits := Bits - 5;
            Out_Pos := Out_Pos + 1;
            Output (Out_Pos) :=
              Alphabet (1 + Natural (Shift_Right (Bit_Buf, Bits) and 16#1F#));
         end loop;
      end loop;
      if Bits > 0 and then Out_Pos < Max_Base32_Chars then
         Out_Pos := Out_Pos + 1;
         Output (Out_Pos) :=
           Alphabet (1 + Natural (Shift_Left (Bit_Buf, 5 - Bits) and 16#1F#));
      end if;
      Length := Out_Pos;
   end Encode_Base32;

   procedure Verify_TOTP
     (Secret             : Byte_Array;
      Unix_Seconds       : Unix_Timestamp;
      Candidate_Code     : TOTP_Code;
      Last_Accepted_Step : TOTP_Step;
      Algorithm          : Hash_Algorithm := TOTP_SHA1;
      Digits_Out         : Digit_Count := Six_Digits;
      Period             : Period_Seconds := Default_Period_Seconds;
      Window             : Skew_Window := 1;
      Accepted           : out Boolean;
      Matched_Step       : out TOTP_Step)
   is
      Center    : constant TOTP_Step := Step_Of (Unix_Seconds, Period);
      Low_Step  : constant TOTP_Step :=
        (if Center >= TOTP_Step (Window) then Center - TOTP_Step (Window) else No_Step);
      High_Step : constant TOTP_Step :=
        (if Center <= TOTP_Step'Last - TOTP_Step (Window)
         then Center + TOTP_Step (Window)
         else TOTP_Step'Last);
      Found     : Boolean := False;
      Best_Step : TOTP_Step := Last_Accepted_Step;
   begin
      for Offset in 0 .. 2 * Window loop
         pragma Loop_Invariant
           (if Found then Best_Step > Last_Accepted_Step
            else Best_Step = Last_Accepted_Step);
         if Low_Step <= High_Step - TOTP_Step (Offset) then
            declare
               Step     : constant TOTP_Step := Low_Step + TOTP_Step (Offset);
               Expected : constant TOTP_Code :=
                 Compute_Code (Secret, Step, Algorithm, Digits_Out);
               Hit      : constant Boolean :=
                 Codes_Equal_CT (Candidate_Code, Expected)
                 and then Step > Last_Accepted_Step;
            begin
               if Hit and then not Found then
                  Found := True;
                  Best_Step := Step;
               end if;
            end;
         end if;
      end loop;

      Accepted := Found;
      Matched_Step := Best_Step;
   end Verify_TOTP;

end Auth_TOTP;
