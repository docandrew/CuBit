------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  Delegates Ed25519 verification to SPARKTLSCrypto.Ed25519.Open and hex
--  decoding/encoding to CuBit's proved Storehouse.Hex.
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKNaCl.Hashing.SHA384;
with SPARKTLSCrypto.Ed25519;

package body Boot_Signature with SPARK_Mode => On is

   function Hex_Nibble (C : Character) return Unsigned_8
   with Pre => Is_Hex_Char (C)
   is
      Low : constant Character :=
        (if C in 'A' .. 'F' then Character'Val (Character'Pos (C) + 32) else C);
   begin
      return Storehouse.Hex.Value (Low);
   end Hex_Nibble;

   function Matches_Digest_Hex
     (Actual       : Storehouse.Digest;
      Expected_Hex : Storehouse.Hex.Text) return Boolean
   is
      Expected : constant Storehouse.Digest := Storehouse.Hex.Parse (Expected_Hex);
      Diff     : Unsigned_8 := 0;
   begin
      for I in Storehouse.Digest_Index loop
         Diff := Diff or (Actual (I) xor Expected (I));
      end loop;
      return Diff = 0;
   end Matches_Digest_Hex;

   function Trimmed_Length (S : String) return Natural
   with Pre  => S'First = 1 and then S'Length <= 256,
        Post => Trimmed_Length'Result <= S'Length
   is
      L : Natural := S'Length;
   begin
      while L > 0
        and then (S (L) = ' ' or else S (L) = ASCII.HT
                  or else S (L) = ASCII.CR or else S (L) = ASCII.LF)
      loop
         pragma Loop_Variant (Decreases => L);
         pragma Loop_Invariant (L <= S'Length);
         L := L - 1;
      end loop;
      return L;
   end Trimmed_Length;

   procedure Decode_Hex_Key
     (Hex_Text : String;
      Key      : out Public_Key;
      OK       : out Boolean)
   is
      Len    : constant Natural := Trimmed_Length (Hex_Text);
      Hi, Lo : Unsigned_8;
   begin
      Key := [others => 0];
      OK  := False;
      if Len /= Key_Hex_Length then
         return;
      end if;
      for I in 0 .. Key_Bytes_Length - 1 loop
         if not Is_Hex_Char (Hex_Text (1 + 2 * I))
           or else not Is_Hex_Char (Hex_Text (2 + 2 * I))
         then
            Key := [others => 0];
            return;
         end if;
         Hi := Hex_Nibble (Hex_Text (1 + 2 * I));
         Lo := Hex_Nibble (Hex_Text (2 + 2 * I));
         Key (SPARKNaCl.Index_32 (I)) := Shift_Left (Hi, 4) or Lo;
      end loop;
      OK := True;
   end Decode_Hex_Key;

   procedure Decode_Hex_Signature
     (Hex_Text : String;
      Sig      : out Signature;
      OK       : out Boolean)
   is
      Len    : constant Natural := Trimmed_Length (Hex_Text);
      Hi, Lo : Unsigned_8;
   begin
      Sig := [others => 0];
      OK  := False;
      if Len /= Sig_Hex_Length then
         return;
      end if;
      for I in 0 .. Sig_Bytes_Length - 1 loop
         if not Is_Hex_Char (Hex_Text (1 + 2 * I))
           or else not Is_Hex_Char (Hex_Text (2 + 2 * I))
         then
            Sig := [others => 0];
            return;
         end if;
         Hi := Hex_Nibble (Hex_Text (1 + 2 * I));
         Lo := Hex_Nibble (Hex_Text (2 + 2 * I));
         Sig (SPARKNaCl.Index_64 (I)) := Shift_Left (Hi, 4) or Lo;
      end loop;
      OK := True;
   end Decode_Hex_Signature;

   function Compute_Key_ID (Key : Public_Key) return Unsigned_64 is
      Dig : SPARKNaCl.Hashing.SHA384.Digest;
      ID  : Unsigned_64 := 0;
   begin
      SPARKNaCl.Hashing.SHA384.Hash (Dig, Key);
      for I in 0 .. 7 loop
         ID := ID or Shift_Left (Unsigned_64 (Dig (SPARKNaCl.N32 (I))), I * 8);
      end loop;
      return ID;
   end Compute_Key_ID;

   function Verify_Manifest
     (Manifest_Raw : String;
      Sig          : Signature;
      Key          : Public_Key) return Boolean
   is
      Total_Len : constant SPARKNaCl.N32 :=
        SPARKNaCl.N32 (Sig_Bytes_Length + Manifest_Raw'Length);
      SM        : SPARKNaCl.Byte_Seq (0 .. Total_Len - 1) := [others => 0];
      Plain     : SPARKNaCl.Byte_Seq (0 .. Total_Len - 1);
      Valid     : Boolean;
      Msg_Len   : SPARKNaCl.I32;
   begin
      for I in SPARKNaCl.Index_64 loop
         SM (I) := Sig (I);
      end loop;
      for I in 0 .. Manifest_Raw'Length - 1 loop
         SM (SPARKNaCl.N32 (Sig_Bytes_Length + I)) :=
           Unsigned_8 (Character'Pos (Manifest_Raw (1 + I)));
      end loop;

      SPARKTLSCrypto.Ed25519.Open
        (M       => Plain,
         Valid   => Valid,
         Msg_Len => Msg_Len,
         SM      => SM,
         PK      => Key);

      return Valid and then Msg_Len = SPARKNaCl.I32 (Manifest_Raw'Length);
   end Verify_Manifest;

end Boot_Signature;
