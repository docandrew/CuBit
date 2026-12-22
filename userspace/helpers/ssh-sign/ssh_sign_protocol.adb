------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK RFC 4252 Section 7 SSH userauth To_Sign validator and Ed25519
--  seed parser for ssh-sign.app (SEC-029.8).
------------------------------------------------------------------------------
pragma Ada_2022;

package body SSH_Sign_Protocol with
   SPARK_Mode => On
is
   function Hex_Value (B : Unsigned_8) return Unsigned_8 is
     (if B in Character'Pos ('0') .. Character'Pos ('9') then
         B - Character'Pos ('0')
      elsif B in Character'Pos ('a') .. Character'Pos ('f') then
         10 + (B - Character'Pos ('a'))
      else
         10 + (B - Character'Pos ('A')))
   with Global => null,
        Pre    => Is_Hex_Byte (B),
        Post   => Hex_Value'Result <= 15;

   procedure Parse_Ed25519_Seed_Hex
     (Raw  : in  Byte_Array;
      Len  : in  Natural;
      Seed : out Seed_Bytes;
      OK   : out Boolean)
   is
   begin
      Seed := [others => 0];
      OK   := False;
      if Len /= 64 then
         return;
      end if;

      for I in 0 .. 63 loop
         if not Is_Hex_Byte (Raw (I)) then
            return;
         end if;
         pragma Loop_Invariant
           (for all J in 0 .. I => Is_Hex_Byte (Raw (J)));
      end loop;

      for I in 0 .. 31 loop
         declare
            Hi : constant Unsigned_8 := Hex_Value (Raw (I * 2));
            Lo : constant Unsigned_8 := Hex_Value (Raw (I * 2 + 1));
         begin
            Seed (I) := Shift_Left (Hi, 4) or Lo;
         end;
         pragma Loop_Invariant
           (for all J in 0 .. 63 => Is_Hex_Byte (Raw (J)));
      end loop;

      OK := True;
   end Parse_Ed25519_Seed_Hex;

   procedure Read_U32_BE
     (Buf   : in     Byte_Array;
      Len   : in     Natural;
      Pos   : in out Natural;
      Value : out    Unsigned_32;
      OK    : out    Boolean)
   with Global => null,
        Pre    => Buf'First = 0
                  and then Buf'Last < Natural'Last
                  and then Len <= Buf'Length
                  and then Len <= LHP.SSH_Max_To_Sign_Bytes
                  and then Pos <= Len,
        Post   => Pos <= Len
                  and then (if OK then Pos = Pos'Old + 4 else Pos = Pos'Old)
   is
   begin
      Value := 0;
      OK    := False;
      if Len - Pos < 4 then
         return;
      end if;
      Value :=
        Shift_Left (Unsigned_32 (Buf (Pos)), 24)
        or Shift_Left (Unsigned_32 (Buf (Pos + 1)), 16)
        or Shift_Left (Unsigned_32 (Buf (Pos + 2)), 8)
        or Unsigned_32 (Buf (Pos + 3));
      Pos := Pos + 4;
      OK  := True;
   end Read_U32_BE;

   procedure Expect_SSH_String
     (Buf      : in     Byte_Array;
      Len      : in     Natural;
      Pos      : in out Natural;
      Expected : in     String;
      OK       : out    Boolean)
   with Global => null,
        Pre    => Buf'First = 0
                  and then Buf'Last < Natural'Last
                  and then Len <= Buf'Length
                  and then Len <= LHP.SSH_Max_To_Sign_Bytes
                  and then Pos <= Len
                  and then Expected'Length in 1 .. 64,
        Post   => Pos <= Len
                  and then (if OK then Pos = Pos'Old + 4 + Expected'Length)
   is
      Str_Len : Unsigned_32 := 0;
      U32_OK  : Boolean := False;
   begin
      OK := False;
      Read_U32_BE (Buf, Len, Pos, Str_Len, U32_OK);
      if not U32_OK or else Str_Len /= Unsigned_32 (Expected'Length) then
         return;
      end if;
      if Len - Pos < Expected'Length then
         return;
      end if;
      for I in 0 .. Expected'Length - 1 loop
         if Buf (Pos + I) /= Unsigned_8 (Character'Pos (Expected (Expected'First + I))) then
            return;
         end if;
      end loop;
      Pos := Pos + Expected'Length;
      OK  := True;
   end Expect_SSH_String;

   function Validate_Userauth_To_Sign
     (Buf         : Byte_Array;
      Len         : Natural;
      Expected_PK : PubKey_Bytes) return Boolean
   is
      Pos      : Natural := 0;
      Field_L  : Unsigned_32 := 0;
      Step_OK  : Boolean := False;
   begin
      if Len < 144 or else Len > LHP.SSH_Max_To_Sign_Bytes then
         return False;
      end if;

      --  1. string session_id (32 .. 64 bytes: SHA-256 / SHA-384 / SHA-512)
      Read_U32_BE (Buf, Len, Pos, Field_L, Step_OK);
      if not Step_OK
        or else Field_L < Min_Session_ID_Bytes
        or else Field_L > Max_Session_ID_Bytes
        or else Len - Pos < Natural (Field_L)
      then
         return False;
      end if;
      Pos := Pos + Natural (Field_L);

      --  2. byte SSH_MSG_USERAUTH_REQUEST (50)
      if Len - Pos < 1 or else Buf (Pos) /= SSH_Msg_Userauth_Req then
         return False;
      end if;
      Pos := Pos + 1;

      --  3. string username (1 .. 128 printable ASCII bytes)
      Read_U32_BE (Buf, Len, Pos, Field_L, Step_OK);
      if not Step_OK
        or else Field_L < 1
        or else Field_L > Max_Username_Bytes
        or else Len - Pos < Natural (Field_L)
      then
         return False;
      end if;
      for I in 0 .. Natural (Field_L) - 1 loop
         if not LHP.Is_Printable_ASCII (Buf (Pos + I)) then
            return False;
         end if;
      end loop;
      Pos := Pos + Natural (Field_L);

      --  4. string "ssh-connection"
      Expect_SSH_String (Buf, Len, Pos, "ssh-connection", Step_OK);
      if not Step_OK then
         return False;
      end if;

      --  5. string "publickey"
      Expect_SSH_String (Buf, Len, Pos, "publickey", Step_OK);
      if not Step_OK then
         return False;
      end if;

      --  6. boolean TRUE (1)
      if Len - Pos < 1 or else Buf (Pos) /= 1 then
         return False;
      end if;
      Pos := Pos + 1;

      --  7. string "ssh-ed25519"
      Expect_SSH_String (Buf, Len, Pos, "ssh-ed25519", Step_OK);
      if not Step_OK then
         return False;
      end if;

      --  8. string pub_blob (exact 51 bytes: string "ssh-ed25519" || string Expected_PK)
      Read_U32_BE (Buf, Len, Pos, Field_L, Step_OK);
      if not Step_OK
        or else Field_L /= Expected_PubBlob_Len
        or else Len - Pos /= Expected_PubBlob_Len
      then
         return False;
      end if;

      Expect_SSH_String (Buf, Len, Pos, "ssh-ed25519", Step_OK);
      if not Step_OK then
         return False;
      end if;

      Read_U32_BE (Buf, Len, Pos, Field_L, Step_OK);
      if not Step_OK or else Field_L /= 32 or else Len - Pos /= 32 then
         return False;
      end if;

      for I in 0 .. 31 loop
         if Buf (Pos + I) /= Expected_PK (I) then
            return False;
         end if;
      end loop;
      Pos := Pos + 32;

      --  9. Exact end of buffer (zero trailing bytes)
      return Pos = Len;
   end Validate_Userauth_To_Sign;

end SSH_Sign_Protocol;
