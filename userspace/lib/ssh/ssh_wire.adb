------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKNaCl.AES;

package body SSH_Wire with SPARK_Mode => On is

   procedure Activate_Cipher
     (State  : in out Cipher_State;
      Algo   : in     Cipher_Algo;
      Key    : in     Byte_Seq;
      IV     : in     Bytes_12)
   is
      C_Val : Unsigned_64 := 0;
   begin
      SPARKTLSCrypto.AES_GCM.Clear (State.Key_Ctx);
      if Algo = Cipher_AES256_GCM then
         declare
            Raw : Bytes_32;
            K   : SPARKNaCl.AES.AES256_Key;
         begin
            for I in Raw'Range loop
               Raw (I) := Key (I);
            end loop;
            SPARKNaCl.AES.Construct (K, Raw);
            SPARKTLSCrypto.AES_GCM.Prepare_256 (State.Key_Ctx, K);
            SPARKNaCl.AES.Sanitize (K);
            Raw := [others => 0];
            pragma Unreferenced (K, Raw);
         end;
      else
         declare
            Raw : Bytes_16;
            K   : SPARKNaCl.AES.AES128_Key;
         begin
            for I in Raw'Range loop
               Raw (I) := Key (I);
            end loop;
            SPARKNaCl.AES.Construct (K, Raw);
            SPARKTLSCrypto.AES_GCM.Prepare_128 (State.Key_Ctx, K);
            SPARKNaCl.AES.Sanitize (K);
            Raw := [others => 0];
            pragma Unreferenced (K, Raw);
         end;
      end if;

      State.IV_Fixed := IV (0 .. 3);
      for K in N32 range 0 .. 7 loop
         C_Val := Shift_Left (C_Val, 8) or Unsigned_64 (IV (4 + K));
      end loop;
      State.IV_Counter := C_Val;
      State.Algo := Algo;
      State.Active := True;
   end Activate_Cipher;

   procedure Clear_Cipher (State : in out Cipher_State) is
   begin
      SPARKTLSCrypto.AES_GCM.Clear (State.Key_Ctx);
      State.Active := False;
      State.Algo := Cipher_None;
      State.IV_Fixed := [others => 0];
      State.IV_Counter := 0;
   end Clear_Cipher;

   function Make_GCM_Nonce (State : Cipher_State) return Bytes_12 is
      N : Bytes_12 := [others => 0];
      C : constant Unsigned_64 := State.IV_Counter;
   begin
      N (0 .. 3) := State.IV_Fixed;
      for K in N32 range 0 .. 7 loop
         N (4 + K) := Byte (Shift_Right (C, Natural (7 - K) * 8) and 16#FF#);
      end loop;
      return N;
   end Make_GCM_Nonce;

   procedure Put_Byte (Buf : in out Byte_Seq; W : in out Writer; Val : Byte) is
   begin
      if W.Overflow or else W.Pos >= Buf'Length then
         W.Overflow := True;
         return;
      end if;
      Buf (W.Pos) := Val;
      W.Pos := W.Pos + 1;
   end Put_Byte;

   procedure Put_Bool (Buf : in out Byte_Seq; W : in out Writer; Val : Boolean) is
   begin
      Put_Byte (Buf, W, (if Val then 1 else 0));
   end Put_Bool;

   procedure Put_U32 (Buf : in out Byte_Seq; W : in out Writer; Val : Unsigned_32) is
   begin
      if W.Overflow or else Buf'Length < 4 or else W.Pos > Buf'Length - 4 then
         W.Overflow := True;
         return;
      end if;
      Buf (W.Pos)     := Byte (Shift_Right (Val, 24) and 16#FF#);
      Buf (W.Pos + 1) := Byte (Shift_Right (Val, 16) and 16#FF#);
      Buf (W.Pos + 2) := Byte (Shift_Right (Val, 8) and 16#FF#);
      Buf (W.Pos + 3) := Byte (Val and 16#FF#);
      W.Pos := W.Pos + 4;
   end Put_U32;

   procedure Put_U64 (Buf : in out Byte_Seq; W : in out Writer; Val : Unsigned_64) is
   begin
      if W.Overflow or else Buf'Length < 8 or else W.Pos > Buf'Length - 8 then
         W.Overflow := True;
         return;
      end if;
      for K in N32 range 0 .. 7 loop
         Buf (W.Pos + K) := Byte (Shift_Right (Val, Natural (7 - K) * 8) and 16#FF#);
      end loop;
      W.Pos := W.Pos + 8;
   end Put_U64;

   procedure Put_Raw (Buf : in out Byte_Seq; W : in out Writer; Data : Byte_Seq) is
   begin
      if W.Overflow or else Data'Length > Buf'Length - W.Pos then
         W.Overflow := True;
         return;
      end if;
      for I in Data'Range loop
         Buf (W.Pos + (I - Data'First)) := Data (I);
      end loop;
      W.Pos := W.Pos + Data'Length;
   end Put_Raw;

   procedure Put_Bytes (Buf : in out Byte_Seq; W : in out Writer; Data : Byte_Seq) is
   begin
      Put_U32 (Buf, W, Unsigned_32 (Data'Length));
      Put_Raw (Buf, W, Data);
   end Put_Bytes;

   procedure Put_String (Buf : in out Byte_Seq; W : in out Writer; S : String) is
   begin
      Put_U32 (Buf, W, Unsigned_32 (S'Length));
      if W.Overflow or else N32 (S'Length) > Buf'Length - W.Pos then
         W.Overflow := True;
         return;
      end if;
      for I in S'Range loop
         Buf (W.Pos + N32 (I - S'First)) := Byte (Character'Pos (S (I)));
      end loop;
      W.Pos := W.Pos + N32 (S'Length);
   end Put_String;

   procedure Put_MPInt (Buf : in out Byte_Seq; W : in out Writer; Magnitude : Byte_Seq) is
      First : N32 := 0;
   begin
      while First < Magnitude'Length and then Magnitude (First) = 0 loop
         First := First + 1;
      end loop;
      if First >= Magnitude'Length then
         Put_U32 (Buf, W, 0);
         return;
      end if;
      declare
         Rem_Len  : constant N32 := Magnitude'Length - First;
         Need_Pad : constant Boolean := (Magnitude (First) and 16#80#) /= 0;
         Out_Len  : constant N32 := Rem_Len + (if Need_Pad then 1 else 0);
      begin
         Put_U32 (Buf, W, Unsigned_32 (Out_Len));
         if Need_Pad then
            Put_Byte (Buf, W, 0);
         end if;
         if W.Overflow or else Rem_Len > Buf'Length - W.Pos then
            W.Overflow := True;
            return;
         end if;
         for K in N32 range 0 .. Rem_Len - 1 loop
            Buf (W.Pos + K) := Magnitude (First + K);
         end loop;
         W.Pos := W.Pos + Rem_Len;
      end;
   end Put_MPInt;

   procedure Get_Byte (Buf : Byte_Seq; R : in out Reader; Val : out Byte) is
   begin
      Val := 0;
      if R.Error or else R.Pos >= R.Limit then
         R.Error := True;
         return;
      end if;
      Val := Buf (R.Pos);
      R.Pos := R.Pos + 1;
   end Get_Byte;

   procedure Get_U32 (Buf : Byte_Seq; R : in out Reader; Val : out Unsigned_32) is
   begin
      Val := 0;
      if R.Error or else R.Limit < 4 or else R.Pos > R.Limit - 4 then
         R.Error := True;
         return;
      end if;
      Val := Shift_Left (Unsigned_32 (Buf (R.Pos)), 24)
        or Shift_Left (Unsigned_32 (Buf (R.Pos + 1)), 16)
        or Shift_Left (Unsigned_32 (Buf (R.Pos + 2)), 8)
        or Unsigned_32 (Buf (R.Pos + 3));
      R.Pos := R.Pos + 4;
   end Get_U32;

   procedure Get_U64 (Buf : Byte_Seq; R : in out Reader; Val : out Unsigned_64) is
      Acc : Unsigned_64 := 0;
   begin
      Val := 0;
      if R.Error or else R.Limit < 8 or else R.Pos > R.Limit - 8 then
         R.Error := True;
         return;
      end if;
      for K in N32 range 0 .. 7 loop
         Acc := Shift_Left (Acc, 8) or Unsigned_64 (Buf (R.Pos + K));
      end loop;
      Val := Acc;
      R.Pos := R.Pos + 8;
   end Get_U64;

   procedure Get_Slice
     (Buf   : Byte_Seq;
      R     : in out Reader;
      First : out N32;
      Len   : out N32)
   is
      Raw_Len : Unsigned_32;
   begin
      First := 0;
      Len := 0;
      Get_U32 (Buf, R, Raw_Len);
      if R.Error or else R.Pos > R.Limit or else Raw_Len > Unsigned_32 (Max_Packet_Bytes) then
         R.Error := True;
         return;
      end if;
      declare
         NLen : constant N32 := N32 (Raw_Len);
      begin
         if NLen > R.Limit - R.Pos then
            R.Error := True;
            return;
         end if;
         First := R.Pos;
         Len := NLen;
         R.Pos := R.Pos + Len;
      end;
   end Get_Slice;

   --  Check whether comma-separated name-list Buf(Start .. Start + Len - 1)
   --  contains Target as an exact token.
   function List_Contains
     (Buf    : Byte_Seq;
      Start  : N32;
      Len    : N32;
      Target : String) return Boolean
   with Pre => Buf'First = 0
               and then Buf'Last < Max_Packet_Bytes
               and then Start <= Buf'Length
               and then Len <= Buf'Length - Start
               and then Target'Length in 1 .. 128
   is
      Pos      : N32 := Start;
      End_Pos  : constant N32 := Start + Len;
      Tok_Beg  : N32;
      Tok_Len  : N32;
      Match    : Boolean;
   begin
      while Pos < End_Pos loop
         pragma Loop_Variant (Decreases => End_Pos - Pos);
         pragma Loop_Invariant (Pos >= Start and then Pos < End_Pos);
         Tok_Beg := Pos;
         while Pos < End_Pos and then Buf (Pos) /= Character'Pos (',') loop
            pragma Loop_Variant (Decreases => End_Pos - Pos);
            pragma Loop_Invariant (Pos >= Tok_Beg and then Pos < End_Pos);
            Pos := Pos + 1;
         end loop;
         Tok_Len := Pos - Tok_Beg;
         if Tok_Len = N32 (Target'Length) then
            Match := True;
            for K in N32 range 0 .. Tok_Len - 1 loop
               if Buf (Tok_Beg + K) /= Byte (Character'Pos (Target (Target'First + Natural (K)))) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end if;
         if Pos < End_Pos then
            Pos := Pos + 1;  --  skip ','
         end if;
      end loop;
      return False;
   end List_Contains;

   procedure Build_KEXINIT
     (Cookie  : in  Bytes_16;
      Payload : out Byte_Seq;
      Length  : out N32)
   is
      W : Writer;
   begin
      Payload := [others => 0];
      Put_Byte (Payload, W, MSG_KEXINIT);
      Put_Raw (Payload, W, Cookie);
      Put_String (Payload, W, Client_KEX_List);
      Put_String (Payload, W, Client_Host_Key_List);
      Put_String (Payload, W, Client_Cipher_List);  --  c2s
      Put_String (Payload, W, Client_Cipher_List);  --  s2c
      Put_String (Payload, W, Client_MAC_List);     --  c2s
      Put_String (Payload, W, Client_MAC_List);     --  s2c
      Put_String (Payload, W, Client_Comp_List);    --  c2s
      Put_String (Payload, W, Client_Comp_List);    --  s2c
      Put_String (Payload, W, "");                  --  lang c2s
      Put_String (Payload, W, "");                  --  lang s2c
      Put_Bool (Payload, W, False);                 --  first_kex_packet_follows
      Put_U32 (Payload, W, 0);                      --  reserved
      Length := (if W.Overflow then 0 else W.Pos);
   end Build_KEXINIT;

   procedure Negotiate_KEXINIT
     (Server_Payload : in  Byte_Seq;
      Server_Len     : in  N32;
      Result         : out Negotiated_Algorithms)
   is
      R : Reader := (Pos => 0, Limit => Server_Len, Error => False);
      Msg_Type : Byte;
      S_Off, S_Len : N32;
   begin
      Result := (others => <>);
      Get_Byte (Server_Payload, R, Msg_Type);
      if R.Error or else Msg_Type /= MSG_KEXINIT or else Server_Len < 17 then
         return;
      end if;
      R.Pos := 17;  --  skip 16-byte cookie

      --  1. kex_algorithms (PQC ML-KEM+P256 -> P-384 -> P-256)
      Get_Slice (Server_Payload, R, S_Off, S_Len);
      if R.Error then return; end if;
      if List_Contains (Server_Payload, S_Off, S_Len, "mlkem768nistp256-sha256") then
         Result.KEX := KEX_MLKEM768_P256_SHA256;
      elsif List_Contains (Server_Payload, S_Off, S_Len, "ecdh-sha2-nistp384") then
         Result.KEX := KEX_ECDH_P384_SHA384;
      elsif List_Contains (Server_Payload, S_Off, S_Len, "ecdh-sha2-nistp256") then
         Result.KEX := KEX_ECDH_P256_SHA256;
      else
         return;
      end if;

      --  2. server_host_key_algorithms (P-384 -> Ed25519 -> P-256)
      Get_Slice (Server_Payload, R, S_Off, S_Len);
      if R.Error then return; end if;
      if List_Contains (Server_Payload, S_Off, S_Len, "ecdsa-sha2-nistp384") then
         Result.Host_Key := HK_ECDSA_P384;
      elsif List_Contains (Server_Payload, S_Off, S_Len, "ssh-ed25519") then
         Result.Host_Key := HK_ED25519;
      elsif List_Contains (Server_Payload, S_Off, S_Len, "ecdsa-sha2-nistp256") then
         Result.Host_Key := HK_ECDSA_P256;
      else
         return;
      end if;

      --  3. encryption_algorithms_client_to_server (AES-256-GCM -> AES-128-GCM)
      Get_Slice (Server_Payload, R, S_Off, S_Len);
      if R.Error then return; end if;
      if List_Contains (Server_Payload, S_Off, S_Len, "aes256-gcm@openssh.com") then
         Result.Cipher_C2S := Cipher_AES256_GCM;
      elsif List_Contains (Server_Payload, S_Off, S_Len, "aes128-gcm@openssh.com") then
         Result.Cipher_C2S := Cipher_AES128_GCM;
      else
         return;
      end if;

      --  4. encryption_algorithms_server_to_client
      Get_Slice (Server_Payload, R, S_Off, S_Len);
      if R.Error then return; end if;
      if List_Contains (Server_Payload, S_Off, S_Len, "aes256-gcm@openssh.com") then
         Result.Cipher_S2C := Cipher_AES256_GCM;
      elsif List_Contains (Server_Payload, S_Off, S_Len, "aes128-gcm@openssh.com") then
         Result.Cipher_S2C := Cipher_AES128_GCM;
      else
         return;
      end if;

      Result.Valid := True;
   end Negotiate_KEXINIT;

   procedure Build_Packet
     (Cipher      : in out Cipher_State;
      Payload     : in     Byte_Seq;
      Payload_Len : in     N32;
      Pad_Random  : in     Bytes_16;
      Packet_Out  : out    Byte_Seq;
      Packet_Len  : out    N32;
      OK          : out    Boolean)
   is
      Block_Align : constant N32 := (if Cipher.Active then 16 else 8);
      --  In OpenSSH AES-GCM (RFC 5647), packet_length is NOT encrypted (4-byte AAD),
      --  so the encrypted body (1 + Payload_Len + Pad_Len) must be a multiple of 16.
      --  In plaintext SSH, (4 + 1 + Payload_Len + Pad_Len) is a multiple of 8.
      Base_Len    : constant N32 :=
        (if Cipher.Active then 1 + Payload_Len else 5 + Payload_Len);
      Rem_Mod     : constant N32 := Base_Len mod Block_Align;
      Pad_Len     : N32 := (if Rem_Mod = 0 then 0 else Block_Align - Rem_Mod);
      Body_Len    : N32;
      Total_Len   : N32;
   begin
      Packet_Out := [others => 0];
      Packet_Len := 0;
      OK := False;

      if Pad_Len < 4 then
         Pad_Len := Pad_Len + Block_Align;
      end if;
      Body_Len := 1 + Payload_Len + Pad_Len;
      Total_Len := 4 + Body_Len + (if Cipher.Active then GCM_Tag_Bytes else 0);

      if Total_Len > Packet_Out'Length then
         return;
      end if;

      --  4-byte big-endian packet_length
      Packet_Out (0) := Byte (Shift_Right (Unsigned_32 (Body_Len), 24) and 16#FF#);
      Packet_Out (1) := Byte (Shift_Right (Unsigned_32 (Body_Len), 16) and 16#FF#);
      Packet_Out (2) := Byte (Shift_Right (Unsigned_32 (Body_Len), 8) and 16#FF#);
      Packet_Out (3) := Byte (Unsigned_32 (Body_Len) and 16#FF#);

      Packet_Out (4) := Byte (Pad_Len);
      for I in N32 range 0 .. Payload_Len - 1 loop
         Packet_Out (5 + I) := Payload (I);
      end loop;
      for I in N32 range 0 .. Pad_Len - 1 loop
         Packet_Out (5 + Payload_Len + I) := Pad_Random (I mod 16);
      end loop;

      if Cipher.Active then
         if not SPARKTLSCrypto.AES_GCM.Is_Prepared (Cipher.Key_Ctx) then
            return;
         end if;
         declare
            AAD       : constant Byte_Seq (0 .. 3) := Packet_Out (0 .. 3);
            Body_Size : constant N32 := Body_Len;
            Enc_Buf   : Byte_Seq (0 .. Body_Size - 1) := Packet_Out (4 .. 4 + Body_Size - 1);
            Tag       : Bytes_16;
            Nonce     : constant Bytes_12 := Make_GCM_Nonce (Cipher);
         begin
            SPARKTLSCrypto.AES_GCM.Encrypt_Prepared
              (Buf     => Enc_Buf,
               Tag     => Tag,
               N       => Nonce,
               Context => Cipher.Key_Ctx,
               AAD     => AAD);
            Packet_Out (4 .. 4 + Body_Size - 1) := Enc_Buf;
            Packet_Out (4 + Body_Size .. 4 + Body_Size + GCM_Tag_Bytes - 1) := Tag;
            Cipher.IV_Counter := Cipher.IV_Counter + 1;
         end;
      end if;

      Cipher.Seq_No := Cipher.Seq_No + 1;
      Packet_Len := Total_Len;
      OK := True;
   end Build_Packet;

   procedure Parse_Packet
     (Cipher       : in out Cipher_State;
      Stream_Buf   : in     Byte_Seq;
      Stream_Len   : in     N32;
      Consumed     : out    N32;
      Payload_Out  : out    Byte_Seq;
      Payload_Len  : out    N32;
      Status       : out    Parse_Status)
   is
      Raw_Len   : Unsigned_32;
      Body_Len  : N32;
      Tag_Need  : constant N32 := (if Cipher.Active then GCM_Tag_Bytes else 0);
      Total_Need : N32;
   begin
      Consumed := 0;
      Payload_Out := [others => 0];
      Payload_Len := 0;

      if Stream_Len < 4 then
         Status := Need_More;
         return;
      end if;

      Raw_Len := Shift_Left (Unsigned_32 (Stream_Buf (0)), 24)
        or Shift_Left (Unsigned_32 (Stream_Buf (1)), 16)
        or Shift_Left (Unsigned_32 (Stream_Buf (2)), 8)
        or Unsigned_32 (Stream_Buf (3));

      if Raw_Len < 6 or else Raw_Len > Unsigned_32 (Max_Payload_Bytes + 256) then
         Status := Protocol_Error;
         return;
      end if;

      Body_Len := N32 (Raw_Len);
      Total_Need := 4 + Body_Len + Tag_Need;

      if Stream_Len < Total_Need then
         Status := Need_More;
         return;
      end if;

      if Cipher.Active then
         if not SPARKTLSCrypto.AES_GCM.Is_Prepared (Cipher.Key_Ctx) then
            Status := Protocol_Error;
            return;
         end if;
         declare
            AAD      : constant Byte_Seq (0 .. 3) := Stream_Buf (0 .. 3);
            B_Size   : constant N32 := Body_Len;
            Work     : Byte_Seq (0 .. B_Size - 1) := Stream_Buf (4 .. 4 + B_Size - 1);
            Tag      : constant Bytes_16 :=
              Stream_Buf (4 + B_Size .. 4 + B_Size + GCM_Tag_Bytes - 1);
            Nonce    : constant Bytes_12 := Make_GCM_Nonce (Cipher);
            Auth_OK  : Boolean;
            Pad_Len  : N32;
            P_Len    : N32;
         begin
            SPARKTLSCrypto.AES_GCM.Decrypt_Prepared
              (Buf     => Work,
               Status  => Auth_OK,
               Tag     => Tag,
               N       => Nonce,
               Context => Cipher.Key_Ctx,
               AAD     => AAD);
            if not Auth_OK then
               Status := Auth_Failed;
               return;
            end if;
            Cipher.IV_Counter := Cipher.IV_Counter + 1;
            Pad_Len := N32 (Work (0));
            if Pad_Len < 4 or else 1 + Pad_Len > B_Size then
               Status := Protocol_Error;
               return;
            end if;
            P_Len := B_Size - 1 - Pad_Len;
            if P_Len > Payload_Out'Length then
               Status := Protocol_Error;
               return;
            end if;
            for I in N32 range 0 .. P_Len - 1 loop
               Payload_Out (I) := Work (1 + I);
            end loop;
            Payload_Len := P_Len;
         end;
      else
         declare
            Pad_Len : constant N32 := N32 (Stream_Buf (4));
            P_Len   : N32;
         begin
            if Pad_Len < 4 or else 1 + Pad_Len > Body_Len then
               Status := Protocol_Error;
               return;
            end if;
            P_Len := Body_Len - 1 - Pad_Len;
            if P_Len > Payload_Out'Length then
               Status := Protocol_Error;
               return;
            end if;
            for I in N32 range 0 .. P_Len - 1 loop
               Payload_Out (I) := Stream_Buf (5 + I);
            end loop;
            Payload_Len := P_Len;
         end;
      end if;

      Cipher.Seq_No := Cipher.Seq_No + 1;
      Consumed := Total_Need;
      Status := Packet_Ready;
   end Parse_Packet;

end SSH_Wire;
