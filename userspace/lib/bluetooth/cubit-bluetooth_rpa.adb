------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKNaCl;
with SPARKNaCl.AES;

package body CuBit.Bluetooth_RPA with
   SPARK_Mode => On
is
   Hex_Digits : constant String (1 .. 16) := "0123456789abcdef";

   procedure Compute_AH
     (IRK_LE : IRK_Bytes;
      Prand  : RPA_Octet3;
      Hash   : out RPA_Octet3)
   is
      Raw_Key    : SPARKNaCl.Bytes_16 := [others => 0];
      Plaintext  : SPARKNaCl.Bytes_16 := [others => 0];
      Ciphertext : SPARKNaCl.Bytes_16 := [others => 0];
      Key_Obj    : SPARKNaCl.AES.AES128_Key;
   begin
      --  Core Spec Vol 3 Part H §2.2.2: AES-128 takes MSB-first key and block;
      --  IRK_LE is little-endian on BLE wire, so byte 16 is MSB -> Raw_Key(0).
      for I in 0 .. 15 loop
         Raw_Key (SPARKNaCl.I32 (I)) := SPARKNaCl.Byte (IRK_LE (IRK_Index (16 - I)));
      end loop;

      --  r' = 104 zero bits || prand (MSB first: Prand(2) .. Prand(0)).
      Plaintext (13) := SPARKNaCl.Byte (Prand (2));
      Plaintext (14) := SPARKNaCl.Byte (Prand (1));
      Plaintext (15) := SPARKNaCl.Byte (Prand (0));

      SPARKNaCl.AES.Construct (Key_Obj, Raw_Key);
      declare
         Round_Keys : SPARKNaCl.AES.AES128_Round_Keys :=
           SPARKNaCl.AES.Key_Expansion (Key_Obj);
      begin
         SPARKNaCl.AES.Cipher (Ciphertext, Plaintext, Round_Keys);
         --  Explicitly sanitize sensitive AES key material & schedule.
         SPARKNaCl.AES.Sanitize (Round_Keys);
      end;
      SPARKNaCl.AES.Sanitize (Key_Obj);

      --  Least significant 24 bits of Ciphertext in BLE wire LE order.
      Hash :=
        [0 => Octet (Ciphertext (15)),
         1 => Octet (Ciphertext (14)),
         2 => Octet (Ciphertext (13))];
   end Compute_AH;

   function Resolve_RPA
     (IRK_LE : IRK_Bytes;
      Addr   : BD_Addr) return Boolean
   is
      Prand : RPA_Octet3;
      Calc  : RPA_Octet3;
      Diff  : Octet;
   begin
      if not Is_RPA (Addr) or else Is_Zero_IRK (IRK_LE) then
         return False;
      end if;
      Prand := [0 => Addr (3), 1 => Addr (4), 2 => Addr (5)];
      Compute_AH (IRK_LE, Prand, Calc);
      --  Constant-time 3-octet comparison.
      Diff := (Calc (0) xor Addr (0))
        or (Calc (1) xor Addr (1))
        or (Calc (2) xor Addr (2));
      return Diff = 0;
   end Resolve_RPA;

   procedure Build_SMP_Pairing_Request (Packet : out SMP_Packet) is
   begin
      Packet := (Length => 7, Data => [others => 0]);
      Packet.Data (1) := SMP_Pairing_Request;
      Packet.Data (2) := 16#03#;  --  NoInputNoOutput (Just Works)
      Packet.Data (3) := 16#00#;  --  OOB not present
      Packet.Data (4) := 16#09#;  --  Bonding (0x01) + Secure Connections (0x08)
      Packet.Data (5) := 16#10#;  --  Max Encryption Key Size = 16
      Packet.Data (6) := 16#03#;  --  Initiator Key Dist: EncKey | IdKey
      Packet.Data (7) := 16#03#;  --  Responder Key Dist: EncKey | IdKey
   end Build_SMP_Pairing_Request;

   procedure Decode_SMP_Identity_Info
     (PDU    : Octet_Array;
      IRK    : out IRK_Bytes;
      Status : out Decode_Status)
   is
   begin
      IRK := Zero_IRK;
      if PDU'Length < 17 then
         Status := Truncated;
         return;
      end if;
      if PDU (PDU'First) /= SMP_Identity_Info then
         Status := Malformed;
         return;
      end if;
      for I in IRK_Index loop
         IRK (I) := PDU (PDU'First + Natural (I));
      end loop;
      Status := OK;
   end Decode_SMP_Identity_Info;

   procedure Decode_SMP_Identity_Addr
     (PDU           : Octet_Array;
      Addr_Type     : out BD_Addr_Type;
      Identity_Addr : out BD_Addr;
      Status        : out Decode_Status)
   is
   begin
      Addr_Type := Public_Address;
      Identity_Addr := Null_BD_Addr;
      if PDU'Length < 8 then
         Status := Truncated;
         return;
      end if;
      if PDU (PDU'First) /= SMP_Identity_Addr_Info then
         Status := Malformed;
         return;
      end if;
      case PDU (PDU'First + 1) is
         when 0 => Addr_Type := Public_Address;
         when 1 => Addr_Type := Random_Address;
         when others =>
            Status := Malformed;
            return;
      end case;
      for I in BD_Addr_Index loop
         Identity_Addr (I) := PDU (PDU'First + 2 + Natural (I));
      end loop;
      Status := OK;
   end Decode_SMP_Identity_Addr;

   function Format_IRK_Secret_Name (Addr : BD_Addr) return IRK_Secret_Name is
      S   : IRK_Secret_Name := "bt/irk/000000000000";
      Pos : Positive := 8;
   begin
      for I in reverse BD_Addr_Index loop
         declare
            B : constant Natural := Natural (Addr (I));
         begin
            S (Pos)     := Hex_Digits (B / 16 + 1);
            S (Pos + 1) := Hex_Digits (B mod 16 + 1);
            if Pos <= 17 then
               Pos := Pos + 2;
            end if;
         end;
      end loop;
      return S;
   end Format_IRK_Secret_Name;

   function Encode_IRK_Hex (Key : IRK_Bytes) return IRK_Hex_String is
      S : IRK_Hex_String := [others => '0'];
   begin
      for I in IRK_Index loop
         declare
            B : constant Natural := Natural (Key (I));
            P : constant Positive := (Natural (I) - 1) * 2 + 1;
         begin
            S (P)     := Hex_Digits (B / 16 + 1);
            S (P + 1) := Hex_Digits (B mod 16 + 1);
         end;
      end loop;
      return S;
   end Encode_IRK_Hex;

   function Hex_Val (C : Character) return Integer is
   begin
      case C is
         when '0' .. '9' => return Character'Pos (C) - Character'Pos ('0');
         when 'a' .. 'f' => return 10 + (Character'Pos (C) - Character'Pos ('a'));
         when 'A' .. 'F' => return 10 + (Character'Pos (C) - Character'Pos ('A'));
         when others     => return -1;
      end case;
   end Hex_Val;

   procedure Decode_IRK_Hex
     (Text   : String;
      Key    : out IRK_Bytes;
      Status : out Decode_Status)
   is
   begin
      Key := Zero_IRK;
      if Text'Length /= 32 then
         Status := Malformed;
         return;
      end if;
      for I in IRK_Index loop
         declare
            Off : constant Natural := (Natural (I) - 1) * 2;
            Hi  : constant Integer := Hex_Val (Text (Text'First + Off));
            Lo  : constant Integer := Hex_Val (Text (Text'First + Off + 1));
         begin
            if Hi < 0 or else Lo < 0 then
               Key := Zero_IRK;
               Status := Malformed;
               return;
            end if;
            Key (I) := Octet (Hi * 16 + Lo);
         end;
      end loop;
      Status := OK;
   end Decode_IRK_Hex;

end CuBit.Bluetooth_RPA;
