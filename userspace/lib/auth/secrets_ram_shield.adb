------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  In-memory AES-256-GCM RAM shielding implementation (SEC-029.5).
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKNaCl.AES;
with SPARKTLSCrypto.AES_GCM;

package body Secrets_RAM_Shield with
   SPARK_Mode => On
is
   Empty_Name : constant Byte_Seq (0 .. -1) := [others => 0];

   procedure Init_Context
     (Ctx    : out Shield_Context;
      Key    : in  Shield_Key;
      Prefix : in  Nonce_Prefix)
   is
   begin
      Ctx :=
        (Active  => True,
         Key     => Key,
         Prefix  => Prefix,
         Counter => 0);
   end Init_Context;

   procedure Clear_Context (Ctx : out Shield_Context) is
   begin
      Ctx.Active  := False;
      Ctx.Counter := 0;
      Secrets_Vault.Zeroize (Ctx.Key);
      Secrets_Vault.Zeroize (Ctx.Prefix);
   end Clear_Context;

   procedure Clear_Entry (E : out Shielded_Entry) is
   begin
      E.Active    := False;
      E.Plain_Len := 0;
      Secrets_Vault.Zeroize (E.Nonce);
      Secrets_Vault.Zeroize (E.Ciphertext);
      Secrets_Vault.Zeroize (E.Tag);
   end Clear_Entry;

   procedure Clear_Scalar (S : out Shielded_Scalar) is
   begin
      S.Active := False;
      Secrets_Vault.Zeroize (S.Nonce);
      Secrets_Vault.Zeroize (S.Ciphertext);
      Secrets_Vault.Zeroize (S.Tag);
   end Clear_Scalar;

   procedure Next_Nonce
     (Ctx    : in out Shield_Context;
      Nonce  : out    Bytes_12;
      Status : out    Shield_Status)
   is
   begin
      Nonce := [others => 0];
      if not Ctx.Active then
         Status := Shield_Inactive;
         return;
      end if;

      if Ctx.Counter = Unsigned_64'Last then
         Status := Nonce_Exhausted;
         return;
      end if;

      Ctx.Counter := Ctx.Counter + 1;

      Nonce (0)  := Ctx.Prefix (0);
      Nonce (1)  := Ctx.Prefix (1);
      Nonce (2)  := Ctx.Prefix (2);
      Nonce (3)  := Ctx.Prefix (3);
      Nonce (4)  := Byte (Ctx.Counter and 16#FF#);
      Nonce (5)  := Byte (Shift_Right (Ctx.Counter, 8) and 16#FF#);
      Nonce (6)  := Byte (Shift_Right (Ctx.Counter, 16) and 16#FF#);
      Nonce (7)  := Byte (Shift_Right (Ctx.Counter, 24) and 16#FF#);
      Nonce (8)  := Byte (Shift_Right (Ctx.Counter, 32) and 16#FF#);
      Nonce (9)  := Byte (Shift_Right (Ctx.Counter, 40) and 16#FF#);
      Nonce (10) := Byte (Shift_Right (Ctx.Counter, 48) and 16#FF#);
      Nonce (11) := Byte (Shift_Right (Ctx.Counter, 56) and 16#FF#);

      Status := OK;
   end Next_Nonce;

   procedure Build_Entry_AAD
     (Domain_Word : in  Unsigned_64;
      Tier        : in  Secrets_Vault.Vault_Tier;
      Kind        : in  Shield_Kind;
      Slot_Idx    : in  Natural;
      Name        : in  Byte_Seq;
      AAD         : out AAD_Buffer;
      AAD_Len     : out N32)
   is
      Idx_U32 : constant Unsigned_32 := Unsigned_32 (Slot_Idx);
   begin
      AAD := [others => 0];
      AAD (0)  := Character'Pos ('C');
      AAD (1)  := Character'Pos ('B');
      AAD (2)  := Character'Pos ('R');
      AAD (3)  := Character'Pos ('S');
      AAD (4)  := 1;
      AAD (5)  := Kind_Byte (Kind);
      AAD (6)  := Tier_Byte (Tier);
      AAD (7)  := Byte (Name'Length);
      AAD (8)  := Byte (Domain_Word and 16#FF#);
      AAD (9)  := Byte (Shift_Right (Domain_Word, 8) and 16#FF#);
      AAD (10) := Byte (Shift_Right (Domain_Word, 16) and 16#FF#);
      AAD (11) := Byte (Shift_Right (Domain_Word, 24) and 16#FF#);
      AAD (12) := Byte (Shift_Right (Domain_Word, 32) and 16#FF#);
      AAD (13) := Byte (Shift_Right (Domain_Word, 40) and 16#FF#);
      AAD (14) := Byte (Shift_Right (Domain_Word, 48) and 16#FF#);
      AAD (15) := Byte (Shift_Right (Domain_Word, 56) and 16#FF#);
      AAD (16) := Byte (Idx_U32 and 16#FF#);
      AAD (17) := Byte (Shift_Right (Idx_U32, 8) and 16#FF#);
      AAD (18) := Byte (Shift_Right (Idx_U32, 16) and 16#FF#);
      AAD (19) := Byte (Shift_Right (Idx_U32, 24) and 16#FF#);

      if Name'Length > 0 then
         for I in N32 range 0 .. N32 (Name'Length) - 1 loop
            AAD (AAD_Header_Bytes + I) := Name (Name'First + I);
            pragma Loop_Invariant
              (AAD (0) = Character'Pos ('C')
               and then AAD (1) = Character'Pos ('B')
               and then AAD (2) = Character'Pos ('R')
               and then AAD (3) = Character'Pos ('S')
               and then AAD (4) = 1
               and then AAD (5) = Kind_Byte (Kind)
               and then AAD (6) = Tier_Byte (Tier)
               and then AAD (7) = Byte (Name'Length)
               and then AAD (8)  = Byte (Domain_Word and 16#FF#)
               and then AAD (9)  = Byte (Shift_Right (Domain_Word, 8) and 16#FF#)
               and then AAD (10) = Byte (Shift_Right (Domain_Word, 16) and 16#FF#)
               and then AAD (11) = Byte (Shift_Right (Domain_Word, 24) and 16#FF#)
               and then AAD (12) = Byte (Shift_Right (Domain_Word, 32) and 16#FF#)
               and then AAD (13) = Byte (Shift_Right (Domain_Word, 40) and 16#FF#)
               and then AAD (14) = Byte (Shift_Right (Domain_Word, 48) and 16#FF#)
               and then AAD (15) = Byte (Shift_Right (Domain_Word, 56) and 16#FF#)
               and then AAD (16) = Byte (Idx_U32 and 16#FF#)
               and then AAD (17) = Byte (Shift_Right (Idx_U32, 8) and 16#FF#)
               and then AAD (18) = Byte (Shift_Right (Idx_U32, 16) and 16#FF#)
               and then AAD (19) = Byte (Shift_Right (Idx_U32, 24) and 16#FF#)
               and then
               (for all J in N32 range 0 .. I =>
                  AAD (AAD_Header_Bytes + J) = Name (Name'First + J)));
         end loop;
      end if;

      AAD_Len := AAD_Header_Bytes + N32 (Name'Length);
   end Build_Entry_AAD;

   procedure Seal_Entry
     (Ctx         : in out Shield_Context;
      Domain_Word : in     Unsigned_64;
      Tier        : in     Secrets_Vault.Vault_Tier;
      Slot_Idx    : in     Positive;
      Name        : in     Byte_Seq;
      Plain       : in     Byte_Seq;
      Entry_Out   : out    Shielded_Entry;
      Status      : out    Shield_Status)
   is
      Nonce   : Bytes_12;
      N_Stat  : Shield_Status;
      AAD     : AAD_Buffer;
      AAD_Len : N32;
      AES_Key : SPARKNaCl.AES.AES256_Key;
      GCM_Ctx : SPARKTLSCrypto.AES_GCM.Prepared_Key;
      Work    : Secret_Buffer := [others => 0];
      Tag     : Bytes_16 := [others => 0];
      PLen    : constant N32 := N32 (Plain'Length);
   begin
      Clear_Entry (Entry_Out);

      Next_Nonce (Ctx, Nonce, N_Stat);
      if N_Stat /= OK then
         Status := N_Stat;
         return;
      end if;

      Build_Entry_AAD
        (Domain_Word => Domain_Word,
         Tier        => Tier,
         Kind        => Kind_Secret_Value,
         Slot_Idx    => Slot_Idx,
         Name        => Name,
         AAD         => AAD,
         AAD_Len     => AAD_Len);

      for I in N32 range 0 .. PLen - 1 loop
         Work (I) := Plain (Plain'First + I);
         pragma Loop_Invariant
           (for all J in N32 range PLen .. Work'Last => Work (J) = 0);
      end loop;

      SPARKNaCl.AES.Construct (AES_Key, Ctx.Key);
      SPARKTLSCrypto.AES_GCM.Prepare_256 (GCM_Ctx, AES_Key);
      SPARKNaCl.AES.Sanitize (AES_Key);

      SPARKTLSCrypto.AES_GCM.Encrypt_Prepared
        (Buf     => Work (0 .. PLen - 1),
         Tag     => Tag,
         N       => Nonce,
         Context => GCM_Ctx,
         AAD     => AAD (0 .. AAD_Len - 1));
      SPARKTLSCrypto.AES_GCM.Clear (GCM_Ctx);

      Entry_Out :=
        (Active     => True,
         Plain_Len  => Plain'Length,
         Nonce      => Nonce,
         Ciphertext => Work,
         Tag        => Tag);
      Secrets_Vault.Zeroize (Work);
      Secrets_Vault.Zeroize (AAD);
      Status := OK;
   end Seal_Entry;

   procedure Unseal_Entry
     (Ctx         : in  Shield_Context;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Secrets_Vault.Vault_Tier;
      Slot_Idx    : in  Positive;
      Name        : in  Byte_Seq;
      Entry_In    : in  Shielded_Entry;
      Plain       : out Secret_Buffer;
      Plain_Len   : out Natural;
      Status      : out Shield_Status)
   is
      AAD     : AAD_Buffer;
      AAD_Len : N32;
      AES_Key : SPARKNaCl.AES.AES256_Key;
      GCM_Ctx : SPARKTLSCrypto.AES_GCM.Prepared_Key;
      Auth_OK : Boolean;
   begin
      Secrets_Vault.Zeroize (Plain);
      Plain_Len := 0;

      if not Ctx.Active then
         Status := Shield_Inactive;
         return;
      end if;

      if not Entry_In.Active then
         Status := Not_Active;
         return;
      end if;

      if Entry_In.Plain_Len not in 1 .. Max_Secret_Bytes then
         Status := Invalid_Length;
         return;
      end if;

      declare
         PLen : constant N32 := N32 (Entry_In.Plain_Len);
      begin
         Build_Entry_AAD
           (Domain_Word => Domain_Word,
            Tier        => Tier,
            Kind        => Kind_Secret_Value,
            Slot_Idx    => Slot_Idx,
            Name        => Name,
            AAD         => AAD,
            AAD_Len     => AAD_Len);

         for I in N32 range 0 .. PLen - 1 loop
            Plain (I) := Entry_In.Ciphertext (I);
            pragma Loop_Invariant
              (for all J in N32 range PLen .. Plain'Last => Plain (J) = 0);
         end loop;

         SPARKNaCl.AES.Construct (AES_Key, Ctx.Key);
         SPARKTLSCrypto.AES_GCM.Prepare_256 (GCM_Ctx, AES_Key);
         SPARKNaCl.AES.Sanitize (AES_Key);

         SPARKTLSCrypto.AES_GCM.Decrypt_Prepared
           (Buf     => Plain (0 .. PLen - 1),
            Tag     => Entry_In.Tag,
            N       => Entry_In.Nonce,
            Context => GCM_Ctx,
            AAD     => AAD (0 .. AAD_Len - 1),
            Status  => Auth_OK);
         SPARKTLSCrypto.AES_GCM.Clear (GCM_Ctx);
         Secrets_Vault.Zeroize (AAD);

         if not Auth_OK then
            Secrets_Vault.Zeroize (Plain);
            Plain_Len := 0;
            Status := Authentication_Failed;
            return;
         end if;

         Plain_Len := Entry_In.Plain_Len;
         Status := OK;
      end;
   end Unseal_Entry;

   procedure Seal_Scalar
     (Ctx         : in out Shield_Context;
      Domain_Word : in     Unsigned_64;
      Tier        : in     Secrets_Vault.Vault_Tier;
      Plain       : in     Scalar_Buffer;
      Scalar_Out  : out    Shielded_Scalar;
      Status      : out    Shield_Status)
   is
      Nonce   : Bytes_12;
      N_Stat  : Shield_Status;
      AAD     : AAD_Buffer;
      AAD_Len : N32;
      AES_Key : SPARKNaCl.AES.AES256_Key;
      GCM_Ctx : SPARKTLSCrypto.AES_GCM.Prepared_Key;
      Work    : Scalar_Buffer := Plain;
      Tag     : Bytes_16 := [others => 0];
   begin
      Clear_Scalar (Scalar_Out);

      Next_Nonce (Ctx, Nonce, N_Stat);
      if N_Stat /= OK then
         Secrets_Vault.Zeroize (Work);
         Status := N_Stat;
         return;
      end if;

      Build_Entry_AAD
        (Domain_Word => Domain_Word,
         Tier        => Tier,
         Kind        => Kind_Builder_Scalar,
         Slot_Idx    => 0,
         Name        => Empty_Name,
         AAD         => AAD,
         AAD_Len     => AAD_Len);

      SPARKNaCl.AES.Construct (AES_Key, Ctx.Key);
      SPARKTLSCrypto.AES_GCM.Prepare_256 (GCM_Ctx, AES_Key);
      SPARKNaCl.AES.Sanitize (AES_Key);

      SPARKTLSCrypto.AES_GCM.Encrypt_Prepared
        (Buf     => Work,
         Tag     => Tag,
         N       => Nonce,
         Context => GCM_Ctx,
         AAD     => AAD (0 .. AAD_Len - 1));
      SPARKTLSCrypto.AES_GCM.Clear (GCM_Ctx);

      Scalar_Out :=
        (Active     => True,
         Nonce      => Nonce,
         Ciphertext => Work,
         Tag        => Tag);
      Secrets_Vault.Zeroize (Work);
      Secrets_Vault.Zeroize (AAD);
      Status := OK;
   end Seal_Scalar;

   procedure Unseal_Scalar
     (Ctx         : in  Shield_Context;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Secrets_Vault.Vault_Tier;
      Scalar_In   : in  Shielded_Scalar;
      Plain       : out Scalar_Buffer;
      Status      : out Shield_Status)
   is
      AAD     : AAD_Buffer;
      AAD_Len : N32;
      AES_Key : SPARKNaCl.AES.AES256_Key;
      GCM_Ctx : SPARKTLSCrypto.AES_GCM.Prepared_Key;
      Auth_OK : Boolean;
   begin
      Secrets_Vault.Zeroize (Plain);

      if not Ctx.Active then
         Status := Shield_Inactive;
         return;
      end if;

      if not Scalar_In.Active then
         Status := Not_Active;
         return;
      end if;

      Build_Entry_AAD
        (Domain_Word => Domain_Word,
         Tier        => Tier,
         Kind        => Kind_Builder_Scalar,
         Slot_Idx    => 0,
         Name        => Empty_Name,
         AAD         => AAD,
         AAD_Len     => AAD_Len);

      Plain := Scalar_In.Ciphertext;

      SPARKNaCl.AES.Construct (AES_Key, Ctx.Key);
      SPARKTLSCrypto.AES_GCM.Prepare_256 (GCM_Ctx, AES_Key);
      SPARKNaCl.AES.Sanitize (AES_Key);

      SPARKTLSCrypto.AES_GCM.Decrypt_Prepared
        (Buf     => Plain,
         Tag     => Scalar_In.Tag,
         N       => Scalar_In.Nonce,
         Context => GCM_Ctx,
         AAD     => AAD (0 .. AAD_Len - 1),
         Status  => Auth_OK);
      SPARKTLSCrypto.AES_GCM.Clear (GCM_Ctx);
      Secrets_Vault.Zeroize (AAD);

      if not Auth_OK then
         Secrets_Vault.Zeroize (Plain);
         Status := Authentication_Failed;
         return;
      end if;

      Status := OK;
   end Unseal_Scalar;

end Secrets_RAM_Shield;
