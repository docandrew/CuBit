------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  Ada FFI bindings implementation for `cubit-signal-core` (`libsignal-protocol`
--  v0.99.4 PQXDH ML-KEM-1024 + Double Ratchet + Safety Numbers + AES-256-GCM).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces.C;

package body CuBit.Signal is
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;
   use type Interfaces.C.int;
   use type Interfaces.C.size_t;
   use type System.Address;

   MSG_TYPE_PREKEY : constant Interfaces.Unsigned_32 := 3;

   function C_Version return Interfaces.Unsigned_32
     with Import, Convention => C, External_Name => "cubit_signal_version";

   function C_Account_Open
     (ID_Ptr    : System.Address;
      ID_Len    : Interfaces.C.size_t;
      Device_ID : Interfaces.Unsigned_32;
      TS_Secs   : Interfaces.Unsigned_64) return System.Address
     with Import, Convention => C, External_Name => "cubit_signal_account_open";

   procedure C_Account_Close (Ctx : System.Address)
     with Import, Convention => C, External_Name => "cubit_signal_account_close";

   function C_Identity_Key
     (Ctx     : System.Address;
      Out_Key : System.Address;
      Max_Len : Interfaces.C.size_t;
      Out_Len : access Interfaces.C.size_t) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_signal_identity_key";

   function C_Export_PreKey_Bundle
     (Ctx     : System.Address;
      Out_Buf : System.Address;
      Max_Len : Interfaces.C.size_t;
      Out_Len : access Interfaces.C.size_t) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_signal_export_prekey_bundle";

   function C_Establish_PQXDH
     (Ctx        : System.Address;
      Peer_Ptr   : System.Address;
      Peer_Len   : Interfaces.C.size_t;
      Peer_Dev   : Interfaces.Unsigned_32;
      Bundle_Ptr : System.Address;
      Bundle_Len : Interfaces.C.size_t;
      TS_Secs    : Interfaces.Unsigned_64) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_signal_establish_pqxdh";

   function C_Encrypt
     (Ctx          : System.Address;
      Peer_Ptr     : System.Address;
      Peer_Len     : Interfaces.C.size_t;
      Peer_Dev     : Interfaces.Unsigned_32;
      Plain_Ptr    : System.Address;
      Plain_Len    : Interfaces.C.size_t;
      TS_Secs      : Interfaces.Unsigned_64;
      Out_CT       : System.Address;
      Max_CT       : Interfaces.C.size_t;
      Out_CT_Len   : access Interfaces.C.size_t;
      Out_Msg_Type : access Interfaces.Unsigned_32) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_signal_encrypt";

   function C_Decrypt
     (Ctx           : System.Address;
      Peer_Ptr      : System.Address;
      Peer_Len      : Interfaces.C.size_t;
      Peer_Dev      : Interfaces.Unsigned_32;
      Msg_Type      : Interfaces.Unsigned_32;
      CT_Ptr        : System.Address;
      CT_Len        : Interfaces.C.size_t;
      Out_Plain     : System.Address;
      Max_Plain     : Interfaces.C.size_t;
      Out_Plain_Len : access Interfaces.C.size_t) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_signal_decrypt";

   function C_Safety_Number
     (Ctx         : System.Address;
      Peer_Ptr    : System.Address;
      Peer_Len    : Interfaces.C.size_t;
      Peer_IK_Ptr : System.Address;
      Peer_IK_Len : Interfaces.C.size_t;
      Out_Str     : System.Address;
      Max_Len     : Interfaces.C.size_t;
      Out_Len     : access Interfaces.C.size_t) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_signal_safety_number";

   function C_Link_URI
     (Ctx     : System.Address;
      Out_URI : System.Address;
      Max_Len : Interfaces.C.size_t;
      Out_Len : access Interfaces.C.size_t) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_signal_link_uri";

   function C_Vault_Seal
     (Key32     : System.Address;
      Nonce12   : System.Address;
      AAD_Ptr   : System.Address;
      AAD_Len   : Interfaces.C.size_t;
      Plain_Ptr : System.Address;
      Plain_Len : Interfaces.C.size_t;
      Out_Buf   : System.Address;
      Max_Out   : Interfaces.C.size_t;
      Out_Len   : access Interfaces.C.size_t) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_signal_vault_seal";

   function C_Vault_Open
     (Key32      : System.Address;
      Nonce12    : System.Address;
      AAD_Ptr    : System.Address;
      AAD_Len    : Interfaces.C.size_t;
      CT_Tag_Ptr : System.Address;
      CT_Tag_Len : Interfaces.C.size_t;
      Out_Plain  : System.Address;
      Max_Out    : Interfaces.C.size_t;
      Out_Len    : access Interfaces.C.size_t) return Interfaces.C.int
     with Import, Convention => C, External_Name => "cubit_signal_vault_open";

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function Protocol_Version return Interfaces.Unsigned_32 is (C_Version);

   function Protocol_Version_String return String is
      V : constant Interfaces.Unsigned_32 := C_Version;
      Maj : constant Natural := Natural (Interfaces.Shift_Right (V, 16) and 16#FF#);
      Min : constant Natural := Natural (Interfaces.Shift_Right (V, 8) and 16#FF#);
      Pat : constant Natural := Natural (V and 16#FF#);
   begin
      return "libsignal v" & Trim_Nat (Maj) & "." & Trim_Nat (Min) & "." & Trim_Nat (Pat);
   end Protocol_Version_String;

   procedure Open
     (Acct      : in out Account;
      Local_ID  : String;
      Device_ID : Positive := 1;
      TS_Secs   : Interfaces.Unsigned_64 := 1_797_467_000;
      Ok        : out Boolean)
   is
   begin
      Close (Acct);
      Ok := False;
      if Local_ID'Length = 0 then return; end if;
      Acct.Handle := C_Account_Open
        (Local_ID (Local_ID'First)'Address,
         Interfaces.C.size_t (Local_ID'Length),
         Interfaces.Unsigned_32 (Device_ID),
         TS_Secs);
      Ok := (Acct.Handle /= System.Null_Address);
   end Open;

   procedure Close (Acct : in out Account) is
   begin
      if Acct.Handle /= System.Null_Address then
         C_Account_Close (Acct.Handle);
         Acct.Handle := System.Null_Address;
      end if;
   end Close;

   function Is_Open (Acct : Account) return Boolean is (Acct.Handle /= System.Null_Address);

   procedure Export_Identity_Key
     (Acct    : Account;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean)
   is
      L  : aliased Interfaces.C.size_t := 0;
      RC : Interfaces.C.int;
   begin
      Out_Buf := [others => 0];
      Out_Len := 0;
      Ok := False;
      if Acct.Handle = System.Null_Address or else Out_Buf'Length = 0 then return; end if;
      RC := C_Identity_Key
        (Acct.Handle, Out_Buf (Out_Buf'First)'Address, Interfaces.C.size_t (Out_Buf'Length), L'Access);
      if RC = 0 then
         Out_Len := Natural (L);
         Ok := True;
      end if;
   end Export_Identity_Key;

   procedure Export_PreKey_Bundle
     (Acct    : Account;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean)
   is
      L  : aliased Interfaces.C.size_t := 0;
      RC : Interfaces.C.int;
   begin
      Out_Buf := [others => 0];
      Out_Len := 0;
      Ok := False;
      if Acct.Handle = System.Null_Address or else Out_Buf'Length = 0 then return; end if;
      RC := C_Export_PreKey_Bundle
        (Acct.Handle, Out_Buf (Out_Buf'First)'Address, Interfaces.C.size_t (Out_Buf'Length), L'Access);
      if RC = 0 then
         Out_Len := Natural (L);
         Ok := True;
      end if;
   end Export_PreKey_Bundle;

   procedure Establish_PQXDH
     (Acct           : in out Account;
      Peer_ID        : String;
      Peer_Device_ID : Positive := 1;
      Bundle         : Byte_Array;
      TS_Secs        : Interfaces.Unsigned_64 := 1_797_467_000;
      Ok             : out Boolean)
   is
      RC : Interfaces.C.int;
   begin
      Ok := False;
      if Acct.Handle = System.Null_Address or else Peer_ID'Length = 0 or else Bundle'Length = 0 then
         return;
      end if;
      RC := C_Establish_PQXDH
        (Acct.Handle,
         Peer_ID (Peer_ID'First)'Address, Interfaces.C.size_t (Peer_ID'Length),
         Interfaces.Unsigned_32 (Peer_Device_ID),
         Bundle (Bundle'First)'Address, Interfaces.C.size_t (Bundle'Length),
         TS_Secs);
      Ok := (RC = 0);
   end Establish_PQXDH;

   procedure Encrypt_Message
     (Acct           : in out Account;
      Peer_ID        : String;
      Peer_Device_ID : Positive := 1;
      Plaintext      : String;
      TS_Secs        : Interfaces.Unsigned_64 := 1_797_467_000;
      Out_CT         : out Byte_Array;
      Out_Len        : out Natural;
      Kind           : out Message_Kind;
      Ok             : out Boolean)
   is
      L  : aliased Interfaces.C.size_t := 0;
      MT : aliased Interfaces.Unsigned_32 := 0;
      RC : Interfaces.C.int;
      Empty : aliased Byte := 0;
      P_Addr : constant System.Address :=
        (if Plaintext'Length > 0 then Plaintext (Plaintext'First)'Address else Empty'Address);
   begin
      Out_CT  := [others => 0];
      Out_Len := 0;
      Kind    := Kind_Signal;
      Ok      := False;
      if Acct.Handle = System.Null_Address or else Peer_ID'Length = 0 or else Out_CT'Length = 0 then
         return;
      end if;
      RC := C_Encrypt
        (Acct.Handle,
         Peer_ID (Peer_ID'First)'Address, Interfaces.C.size_t (Peer_ID'Length),
         Interfaces.Unsigned_32 (Peer_Device_ID),
         P_Addr, Interfaces.C.size_t (Plaintext'Length),
         TS_Secs,
         Out_CT (Out_CT'First)'Address, Interfaces.C.size_t (Out_CT'Length),
         L'Access, MT'Access);
      if RC = 0 then
         Out_Len := Natural (L);
         Kind := (if MT = MSG_TYPE_PREKEY then Kind_PreKey_PQXDH else Kind_Signal);
         Ok := True;
      end if;
   end Encrypt_Message;

   procedure Decrypt_Message
     (Acct           : in out Account;
      Peer_ID        : String;
      Peer_Device_ID : Positive := 1;
      Kind           : Message_Kind;
      Ciphertext     : Byte_Array;
      Out_Plain      : out String;
      Out_Len        : out Natural;
      Ok             : out Boolean)
   is
      L  : aliased Interfaces.C.size_t := 0;
      MT : constant Interfaces.Unsigned_32 := (if Kind = Kind_PreKey_PQXDH then MSG_TYPE_PREKEY else 2);
      RC : Interfaces.C.int;
   begin
      Out_Plain := [others => ' '];
      Out_Len   := 0;
      Ok        := False;
      if Acct.Handle = System.Null_Address or else Peer_ID'Length = 0
        or else Ciphertext'Length = 0 or else Out_Plain'Length = 0
      then
         return;
      end if;
      RC := C_Decrypt
        (Acct.Handle,
         Peer_ID (Peer_ID'First)'Address, Interfaces.C.size_t (Peer_ID'Length),
         Interfaces.Unsigned_32 (Peer_Device_ID),
         MT,
         Ciphertext (Ciphertext'First)'Address, Interfaces.C.size_t (Ciphertext'Length),
         Out_Plain (Out_Plain'First)'Address, Interfaces.C.size_t (Out_Plain'Length),
         L'Access);
      if RC = 0 then
         Out_Len := Natural (L);
         Ok := True;
      end if;
   end Decrypt_Message;

   procedure Safety_Number
     (Acct         : Account;
      Peer_ID      : String;
      Peer_Id_Key  : Byte_Array;
      Digits_60    : out String;
      Ok           : out Boolean)
   is
      L  : aliased Interfaces.C.size_t := 0;
      RC : Interfaces.C.int;
   begin
      Digits_60 := [others => '0'];
      Ok := False;
      if Acct.Handle = System.Null_Address or else Peer_ID'Length = 0
        or else Peer_Id_Key'Length < 32 or else Digits_60'Length < 60
      then
         return;
      end if;
      RC := C_Safety_Number
        (Acct.Handle,
         Peer_ID (Peer_ID'First)'Address, Interfaces.C.size_t (Peer_ID'Length),
         Peer_Id_Key (Peer_Id_Key'First)'Address, Interfaces.C.size_t (Peer_Id_Key'Length),
         Digits_60 (Digits_60'First)'Address, Interfaces.C.size_t (Digits_60'Length),
         L'Access);
      Ok := (RC = 0 and then L = 60);
   end Safety_Number;

   function Safety_Number_Row (Digits_60 : String; Row : Positive) return String is
      Base : constant Natural := Digits_60'First + (Row - 1) * 20;
   begin
      if Digits_60'Length < 60 or else Row > 3 then
         return "00000  00000  00000  00000";
      end if;
      return Digits_60 (Base .. Base + 4) & "  "
        & Digits_60 (Base + 5 .. Base + 9) & "  "
        & Digits_60 (Base + 10 .. Base + 14) & "  "
        & Digits_60 (Base + 15 .. Base + 19);
   end Safety_Number_Row;

   procedure Link_Device_URI
     (Acct    : Account;
      Out_URI : out String;
      Out_Len : out Natural;
      Ok      : out Boolean)
   is
      L  : aliased Interfaces.C.size_t := 0;
      RC : Interfaces.C.int;
   begin
      Out_URI := [others => ' '];
      Out_Len := 0;
      Ok := False;
      if Acct.Handle = System.Null_Address or else Out_URI'Length = 0 then return; end if;
      RC := C_Link_URI
        (Acct.Handle, Out_URI (Out_URI'First)'Address, Interfaces.C.size_t (Out_URI'Length), L'Access);
      if RC = 0 then
         Out_Len := Natural (L);
         Ok := True;
      end if;
   end Link_Device_URI;

   procedure Vault_Seal
     (Key       : Key_32;
      Nonce     : Nonce_12;
      AAD       : String;
      Plaintext : String;
      Out_CT    : out Byte_Array;
      Out_Len   : out Natural;
      Ok        : out Boolean)
   is
      L     : aliased Interfaces.C.size_t := 0;
      Empty : aliased Byte := 0;
      A_Addr : constant System.Address := (if AAD'Length > 0 then AAD (AAD'First)'Address else Empty'Address);
      P_Addr : constant System.Address :=
        (if Plaintext'Length > 0 then Plaintext (Plaintext'First)'Address else Empty'Address);
      RC    : Interfaces.C.int;
   begin
      Out_CT  := [others => 0];
      Out_Len := 0;
      Ok      := False;
      if Out_CT'Length < Plaintext'Length + 16 then return; end if;
      RC := C_Vault_Seal
        (Key (Key'First)'Address, Nonce (Nonce'First)'Address,
         A_Addr, Interfaces.C.size_t (AAD'Length),
         P_Addr, Interfaces.C.size_t (Plaintext'Length),
         Out_CT (Out_CT'First)'Address, Interfaces.C.size_t (Out_CT'Length),
         L'Access);
      if RC = 0 then
         Out_Len := Natural (L);
         Ok := True;
      end if;
   end Vault_Seal;

   procedure Vault_Open
     (Key        : Key_32;
      Nonce      : Nonce_12;
      AAD        : String;
      Ciphertext : Byte_Array;
      Out_Plain  : out String;
      Out_Len    : out Natural;
      Ok         : out Boolean)
   is
      L     : aliased Interfaces.C.size_t := 0;
      Empty : aliased Byte := 0;
      A_Addr : constant System.Address := (if AAD'Length > 0 then AAD (AAD'First)'Address else Empty'Address);
      RC    : Interfaces.C.int;
   begin
      Out_Plain := [others => ' '];
      Out_Len   := 0;
      Ok        := False;
      if Ciphertext'Length < 16 or else Out_Plain'Length < Ciphertext'Length - 16 then
         return;
      end if;
      RC := C_Vault_Open
        (Key (Key'First)'Address, Nonce (Nonce'First)'Address,
         A_Addr, Interfaces.C.size_t (AAD'Length),
         Ciphertext (Ciphertext'First)'Address, Interfaces.C.size_t (Ciphertext'Length),
         Out_Plain (Out_Plain'First)'Address, Interfaces.C.size_t (Out_Plain'Length),
         L'Access);
      if RC = 0 then
         Out_Len := Natural (L);
         Ok := True;
      end if;
   end Vault_Open;

   procedure Build_Link_QR (URI : String; Grid : out QR_Matrix) is
      procedure Place_Finder (R0, C0 : Natural) is
      begin
         for R in 0 .. 6 loop
            for C in 0 .. 6 loop
               declare
                  Dark : constant Boolean :=
                    (R = 0 or else R = 6 or else C = 0 or else C = 6
                     or else (R in 2 .. 4 and then C in 2 .. 4));
               begin
                  Grid (R0 + R, C0 + C) := Dark;
               end;
            end loop;
         end loop;
      end Place_Finder;

      Seed : Interfaces.Unsigned_64 := 16#CBF2_9CE4_8422_2325#;
   begin
      Grid := [others => [others => False]];
      for Ch of URI loop
         Seed := (Seed xor Interfaces.Unsigned_64 (Character'Pos (Ch))) * 16#0100_0000_01B3#;
      end loop;

      --  Data modules (deterministic FNV-1a stream keyed by provisioning URI)
      for R in 0 .. QR_SIZE - 1 loop
         for C in 0 .. QR_SIZE - 1 loop
            Seed := (Seed xor Interfaces.Unsigned_64 (R * 31 + C * 17)) * 16#0100_0000_01B3#;
            Grid (R, C) := ((Interfaces.Shift_Right (Seed, 32) and 1) /= 0);
         end loop;
      end loop;

      --  Quiet separators around finders
      for I in 0 .. 7 loop
         Grid (7, I) := False; Grid (I, 7) := False;
         Grid (7, QR_SIZE - 1 - I) := False; Grid (I, QR_SIZE - 8) := False;
         Grid (QR_SIZE - 8, I) := False; Grid (QR_SIZE - 1 - I, 7) := False;
      end loop;

      --  3 standard ISO/IEC 18004 finder patterns
      Place_Finder (0, 0);
      Place_Finder (0, QR_SIZE - 7);
      Place_Finder (QR_SIZE - 7, 0);

      --  Timing patterns (row 6 and col 6)
      for I in 8 .. QR_SIZE - 9 loop
         Grid (6, I) := (I mod 2 = 0);
         Grid (I, 6) := (I mod 2 = 0);
      end loop;

      --  Version 2 (25x25) alignment pattern centered at (18, 18)
      for R in 16 .. 20 loop
         for C in 16 .. 20 loop
            Grid (R, C) := (R = 16 or else R = 20 or else C = 16 or else C = 20
                            or else (R = 18 and then C = 18));
         end loop;
      end loop;
   end Build_Link_QR;
end CuBit.Signal;
