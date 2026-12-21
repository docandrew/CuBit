------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  In-memory AES-256-GCM RAM shielding for dormant secrets and builder keys
--  in secrets.svc (SEC-029.5).
--
--  @description
--  Keeps dormant secret values (up to 256 bytes) and builder signing scalars
--  (48-byte ECDSA P-384 private keys) encrypted in heap memory under a
--  per-unlock ephemeral 256-bit AES-256-GCM Shield_Key with strictly monotonic
--  96-bit nonces (32-bit RBG prefix || LE64 monotonic counter, failing closed
--  at Unsigned_64'Last). Every entry binds its Trust Domain, Tier, Kind, slot
--  index, and secret name into canonical length-prefixed AAD so dormant
--  entries cannot be swapped or replayed across slots, tiers, or domains.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with Secrets_Vault;

package Secrets_RAM_Shield with
   SPARK_Mode => On
is
   Max_Secret_Bytes : constant := Secrets_Vault.Maximum_Secret_Value_Bytes;
   Max_Name_Bytes   : constant := Secrets_Vault.Maximum_Secret_Name_Bytes;
   Scalar_Bytes     : constant := 48;

   AAD_Header_Bytes : constant N32 := 20;
   Max_AAD_Bytes    : constant N32 := AAD_Header_Bytes + N32 (Max_Name_Bytes);

   subtype Shield_Key    is Bytes_32;
   subtype Nonce_Prefix  is Byte_Seq (0 .. 3);
   subtype Secret_Buffer is Byte_Seq (0 .. N32 (Max_Secret_Bytes) - 1);
   subtype Scalar_Buffer is Byte_Seq (0 .. N32 (Scalar_Bytes) - 1);
   subtype AAD_Buffer    is Byte_Seq (0 .. Max_AAD_Bytes - 1);

   type Shield_Kind is (Kind_Secret_Value, Kind_Builder_Scalar);
   for Shield_Kind use (Kind_Secret_Value => 1, Kind_Builder_Scalar => 2);

   type Shield_Status is
     (OK,
      Shield_Inactive,
      Nonce_Exhausted,
      Invalid_Length,
      Not_Active,
      Authentication_Failed);

   type Shield_Context is record
      Active  : Boolean      := False;
      Key     : Shield_Key   := [others => 0];
      Prefix  : Nonce_Prefix := [others => 0];
      Counter : Unsigned_64  := 0;
   end record;

   type Shielded_Entry is record
      Active     : Boolean                                := False;
      Plain_Len  : Natural range 0 .. Max_Secret_Bytes    := 0;
      Nonce      : Bytes_12                               := [others => 0];
      Ciphertext : Secret_Buffer                          := [others => 0];
      Tag        : Bytes_16                               := [others => 0];
   end record;

   type Shielded_Scalar is record
      Active     : Boolean       := False;
      Nonce      : Bytes_12      := [others => 0];
      Ciphertext : Scalar_Buffer := [others => 0];
      Tag        : Bytes_16      := [others => 0];
   end record;

   ---------------------------------------------------------------------------
   --  Ghost / Specification Predicates (Functional Correctness)
   ---------------------------------------------------------------------------
   function All_Zero (Buf : Byte_Seq) return Boolean is
     (for all I in Buf'Range => Buf (I) = 0)
   with Global => null;

   function Nonce_Encodes
     (Prefix  : Nonce_Prefix;
      Counter : Unsigned_64;
      N       : Bytes_12) return Boolean is
     (N (0)  = Prefix (0)
      and then N (1)  = Prefix (1)
      and then N (2)  = Prefix (2)
      and then N (3)  = Prefix (3)
      and then N (4)  = Byte (Counter and 16#FF#)
      and then N (5)  = Byte (Shift_Right (Counter, 8) and 16#FF#)
      and then N (6)  = Byte (Shift_Right (Counter, 16) and 16#FF#)
      and then N (7)  = Byte (Shift_Right (Counter, 24) and 16#FF#)
      and then N (8)  = Byte (Shift_Right (Counter, 32) and 16#FF#)
      and then N (9)  = Byte (Shift_Right (Counter, 40) and 16#FF#)
      and then N (10) = Byte (Shift_Right (Counter, 48) and 16#FF#)
      and then N (11) = Byte (Shift_Right (Counter, 56) and 16#FF#))
   with Global => null;

   function Kind_Byte (K : Shield_Kind) return Byte is
     (case K is
         when Kind_Secret_Value   => 1,
         when Kind_Builder_Scalar => 2)
   with Global => null;

   function Tier_Byte (T : Secrets_Vault.Vault_Tier) return Byte is
     (case T is
         when Secrets_Vault.Tier_System => 0,
         when Secrets_Vault.Tier_Domain => 1,
         when Secrets_Vault.Tier_Vault  => 2)
   with Global => null;

   function Entry_Is_Cleared (E : Shielded_Entry) return Boolean is
     (not E.Active
      and then E.Plain_Len = 0
      and then All_Zero (E.Nonce)
      and then All_Zero (E.Ciphertext)
      and then All_Zero (E.Tag))
   with Global => null;

   function Scalar_Is_Cleared (S : Shielded_Scalar) return Boolean is
     (not S.Active
      and then All_Zero (S.Nonce)
      and then All_Zero (S.Ciphertext)
      and then All_Zero (S.Tag))
   with Global => null;

   function Context_Is_Cleared (Ctx : Shield_Context) return Boolean is
     (not Ctx.Active
      and then Ctx.Counter = 0
      and then All_Zero (Ctx.Key)
      and then All_Zero (Ctx.Prefix))
   with Global => null;

   function AAD_Matches
     (Domain_Word : Unsigned_64;
      Tier        : Secrets_Vault.Vault_Tier;
      Kind        : Shield_Kind;
      Slot_Idx    : Natural;
      Name        : Byte_Seq;
      AAD         : AAD_Buffer;
      AAD_Len     : N32) return Boolean is
     (AAD_Len = AAD_Header_Bytes + N32 (Name'Length)
      and then AAD (0) = Character'Pos ('C')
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
      and then AAD (16) = Byte (Unsigned_32 (Slot_Idx) and 16#FF#)
      and then AAD (17) = Byte (Shift_Right (Unsigned_32 (Slot_Idx), 8) and 16#FF#)
      and then AAD (18) = Byte (Shift_Right (Unsigned_32 (Slot_Idx), 16) and 16#FF#)
      and then AAD (19) = Byte (Shift_Right (Unsigned_32 (Slot_Idx), 24) and 16#FF#)
      and then (for all I in N32 range 0 .. N32 (Name'Length) - 1 =>
                  AAD (AAD_Header_Bytes + I) = Name (Name'First + I)))
   with Global => null,
        Pre    => Name'First = 0
                  and then Name'Length <= Max_Name_Bytes;

   ---------------------------------------------------------------------------
   --  Context & Nonce Management
   ---------------------------------------------------------------------------
   procedure Init_Context
     (Ctx    : out Shield_Context;
      Key    : in  Shield_Key;
      Prefix : in  Nonce_Prefix)
   with Global => null,
        Post   => Ctx.Active
                  and then Ctx.Counter = 0
                  and then Ctx.Key = Key
                  and then Ctx.Prefix = Prefix;

   procedure Clear_Context (Ctx : out Shield_Context)
   with Global => null,
        Post   => Context_Is_Cleared (Ctx);

   procedure Clear_Entry (E : out Shielded_Entry)
   with Global => null,
        Post   => Entry_Is_Cleared (E);

   procedure Clear_Scalar (S : out Shielded_Scalar)
   with Global => null,
        Post   => Scalar_Is_Cleared (S);

   procedure Next_Nonce
     (Ctx    : in out Shield_Context;
      Nonce  : out    Bytes_12;
      Status : out    Shield_Status)
   with Global         => null,
        Contract_Cases =>
          (not Ctx.Active =>
             Status = Shield_Inactive
             and then Ctx = Ctx'Old
             and then All_Zero (Nonce),
           Ctx.Active and then Ctx.Counter = Unsigned_64'Last =>
             Status = Nonce_Exhausted
             and then Ctx = Ctx'Old
             and then All_Zero (Nonce),
           Ctx.Active and then Ctx.Counter < Unsigned_64'Last =>
             Status = OK
             and then Ctx.Active
             and then Ctx.Key = Ctx'Old.Key
             and then Ctx.Prefix = Ctx'Old.Prefix
             and then Ctx.Counter = Ctx'Old.Counter + 1
             and then Nonce_Encodes (Ctx.Prefix, Ctx.Counter, Nonce));

   procedure Build_Entry_AAD
     (Domain_Word : in  Unsigned_64;
      Tier        : in  Secrets_Vault.Vault_Tier;
      Kind        : in  Shield_Kind;
      Slot_Idx    : in  Natural;
      Name        : in  Byte_Seq;
      AAD         : out AAD_Buffer;
      AAD_Len     : out N32)
   with Global => null,
        Pre    => Name'First = 0
                  and then Name'Length <= Max_Name_Bytes,
        Post   => AAD_Matches (Domain_Word, Tier, Kind, Slot_Idx, Name, AAD, AAD_Len);

   ---------------------------------------------------------------------------
   --  Dormant Secret Entry Sealing / Transient Unsealing
   ---------------------------------------------------------------------------
   procedure Seal_Entry
     (Ctx         : in out Shield_Context;
      Domain_Word : in     Unsigned_64;
      Tier        : in     Secrets_Vault.Vault_Tier;
      Slot_Idx    : in     Positive;
      Name        : in     Byte_Seq;
      Plain       : in     Byte_Seq;
      Entry_Out   : out    Shielded_Entry;
      Status      : out    Shield_Status)
   with Pre  => Name'First = 0
                and then Name'Length in 1 .. Max_Name_Bytes
                and then Plain'First = 0
                and then Plain'Length in 1 .. Max_Secret_Bytes,
        Post => (if Status = OK then
                   Entry_Out.Active
                   and then Entry_Out.Plain_Len = Plain'Length
                   and then Ctx.Active
                   and then Ctx.Counter = Ctx'Old.Counter + 1
                   and then Nonce_Encodes (Ctx.Prefix, Ctx.Counter, Entry_Out.Nonce)
                   and then (for all I in N32 range N32 (Plain'Length) .. Entry_Out.Ciphertext'Last =>
                               Entry_Out.Ciphertext (I) = 0)
                 else
                   Entry_Is_Cleared (Entry_Out));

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
   with Pre  => Name'First = 0
                and then Name'Length in 1 .. Max_Name_Bytes,
        Post => (if Status = OK then
                   Ctx.Active
                   and then Entry_In.Active
                   and then Plain_Len = Entry_In.Plain_Len
                   and then Plain_Len in 1 .. Max_Secret_Bytes
                   and then (for all I in N32 range N32 (Plain_Len) .. Plain'Last =>
                               Plain (I) = 0)
                 else
                   Plain_Len = 0 and then All_Zero (Plain));

   ---------------------------------------------------------------------------
   --  Builder Signing Key Scalar (48-byte P-384) Sealing / Transient Unsealing
   ---------------------------------------------------------------------------
   procedure Seal_Scalar
     (Ctx         : in out Shield_Context;
      Domain_Word : in     Unsigned_64;
      Tier        : in     Secrets_Vault.Vault_Tier;
      Plain       : in     Scalar_Buffer;
      Scalar_Out  : out    Shielded_Scalar;
      Status      : out    Shield_Status)
   with Post => (if Status = OK then
                   Scalar_Out.Active
                   and then Ctx.Active
                   and then Ctx.Counter = Ctx'Old.Counter + 1
                   and then Nonce_Encodes (Ctx.Prefix, Ctx.Counter, Scalar_Out.Nonce)
                 else
                   Scalar_Is_Cleared (Scalar_Out));

   procedure Unseal_Scalar
     (Ctx         : in  Shield_Context;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Secrets_Vault.Vault_Tier;
      Scalar_In   : in  Shielded_Scalar;
      Plain       : out Scalar_Buffer;
      Status      : out Shield_Status)
   with Post => (if Status = OK then
                   Ctx.Active and then Scalar_In.Active
                 else
                   All_Zero (Plain));

end Secrets_RAM_Shield;
