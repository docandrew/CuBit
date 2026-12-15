------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK wire codec & encrypted-at-rest-only invariant proofs for
--  secrets.svc live replacement (HOTSWAP-001.5).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Secrets_Handoff_ABI with SPARK_Mode is

   procedure Encode_Vault_Meta
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : Vault_Meta)
   is
   begin
      SHA.Write_LE32 (Buf, Off + 0,  Meta.Flags);
      SHA.Write_LE16 (Buf, Off + 4,  Meta.Cipher_Alg);
      SHA.Write_LE16 (Buf, Off + 6,  Meta.KDF_Alg);
      SHA.Write_LE32 (Buf, Off + 8,  Meta.Entry_Count);
      SHA.Write_LE32 (Buf, Off + 12, Meta.Grant_Count);
      SHA.Write_LE64 (Buf, Off + 16, Meta.Session_Epoch);
      SHA.Write_LE64 (Buf, Off + 24, Meta.Vault_Generation);
      SHA.Write_LE64 (Buf, Off + 32, Meta.Flush_Time_Ms);
      SHA.Write_LE64 (Buf, Off + 40, Meta.Vault_Digest_Lo);
   end Encode_Vault_Meta;

   procedure Decode_Vault_Meta
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : out Vault_Meta;
      OK   : out Boolean)
   is
   begin
      Meta :=
        (Flags            => SHA.Read_LE32 (Buf, Off + 0),
         Cipher_Alg       => SHA.Read_LE16 (Buf, Off + 4),
         KDF_Alg          => SHA.Read_LE16 (Buf, Off + 6),
         Entry_Count      => SHA.Read_LE32 (Buf, Off + 8),
         Grant_Count      => SHA.Read_LE32 (Buf, Off + 12),
         Session_Epoch    => SHA.Read_LE64 (Buf, Off + 16),
         Vault_Generation => SHA.Read_LE64 (Buf, Off + 24),
         Flush_Time_Ms    => SHA.Read_LE64 (Buf, Off + 32),
         Vault_Digest_Lo  => SHA.Read_LE64 (Buf, Off + 40));
      OK := Is_At_Rest_Only (Meta.Flags)
            and then Is_Approved_Cipher (Meta.Cipher_Alg)
            and then Is_Approved_KDF (Meta.KDF_Alg)
            and then Meta.Grant_Count <= Max_Grants;
   end Decode_Vault_Meta;

   procedure Encode_Grant_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Grant_Record)
   is
   begin
      SHA.Write_LE32 (Buf, Off + 0,  Item.Holder_Role);
      SHA.Write_LE32 (Buf, Off + 4,  Item.Flags);
      SHA.Write_LE32 (Buf, Off + 8,  Unsigned_32 (Item.Name_Length));
      SHA.Write_LE32 (Buf, Off + 12, 0);
      for I in 0 .. Max_Secret_Name_Bytes - 1 loop
         if I < Item.Name_Length then
            Buf (Off + 16 + I) := Unsigned_8 (Character'Pos (Item.Name (I + 1)));
         else
            Buf (Off + 16 + I) := 0;
         end if;
      end loop;
   end Encode_Grant_Record;

   procedure Decode_Grant_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Grant_Record;
      OK   : out Boolean)
   is
      N_Len_U32 : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 8);
   begin
      Item := (Holder_Role => SHA.Read_LE32 (Buf, Off + 0),
               Flags       => SHA.Read_LE32 (Buf, Off + 4),
               Name_Length => 0,
               Name        => [others => ' ']);
      if N_Len_U32 = 0 or else N_Len_U32 > Max_Secret_Name_Bytes then
         OK := False;
         return;
      end if;
      Item.Name_Length := Natural (N_Len_U32);
      for I in 0 .. Item.Name_Length - 1 loop
         Item.Name (I + 1) := Character'Val (Buf (Off + 16 + I));
      end loop;
      OK := True;
   end Decode_Grant_Record;

   function Vault_Handoff_Safe
     (Meta   : Vault_Meta;
      Grants : Grant_Array) return Boolean
   is
   begin
      if not Is_At_Rest_Only (Meta.Flags)
        or else not Is_Approved_Cipher (Meta.Cipher_Alg)
        or else not Is_Approved_KDF (Meta.KDF_Alg)
        or else Meta.Grant_Count /= Unsigned_32 (Grants'Length)
      then
         return False;
      end if;

      for I in Grants'Range loop
         pragma Loop_Invariant
           (for all K in Grants'First .. I - 1 =>
              Grants (K).Name_Length in 1 .. Max_Secret_Name_Bytes);
         if Grants (I).Name_Length not in 1 .. Max_Secret_Name_Bytes then
            return False;
         end if;
      end loop;

      return True;
   end Vault_Handoff_Safe;

end Secrets_Handoff_ABI;
