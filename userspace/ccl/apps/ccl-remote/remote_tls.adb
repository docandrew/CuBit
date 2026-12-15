------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CCL_Native_Bindings;
with SPARKNaCl; use SPARKNaCl;
with SPARKTLS; use SPARKTLS;
with SPARKTLS.Server;
with SPARKTLS.Cert_Verify;
with SPARKTLS.RBG;
with X509;
with TLS_Clock;
with Remote_Log;
with Remote_Transport;

package body Remote_TLS is
   package FS renames CuBit.Filesystems;
   package ML renames CuBit.Memory_Loans;
   use type FS.File_Handle;

   TLS_Active   : Boolean := False;
   Session_Open : Boolean := False;

   Server_Id     : aliased SPARKTLS.Identity;
   Trust_Anchors : aliased SPARKTLS.Trust_Store;
   Pool          : access SPARKTLS.Handshake_Pool := null;
   Sess          : SPARKTLS.Server_Session;

   --  Authenticated peer X.509 identity captured inside Peer_Verify_Hook.
   Peer_Name_Buf : String (1 .. Max_Peer_Name) := [others => ' '];
   Peer_Name_Len : Natural range 0 .. Max_Peer_Name := 0;
   Peer_FP       : Auth_TOTP.SHA256_Digest_Bytes := [others => 0];
   Peer_Captured : Boolean := False;

   --  Decrypted plaintext staging buffer so Read_Exact satisfies arbitrary
   --  frame sizes cleanly across TLS record boundaries.
   Plain_Buf : SPARKNaCl.Byte_Seq (0 .. 16_383) := [others => 0];
   Plain_Pos : Natural := 0;
   Plain_Len : Natural := 0;

   --  Encrypted ciphertext staging buffer so Pump_Input never drops trailing
   --  bytes when SPARKTLS.Feed_Ciphertext consumes a partial chunk.
   Cipher_Buf : SPARKNaCl.Byte_Seq (0 .. 4_095) := [others => 0];
   Cipher_Pos : Natural := 0;
   Cipher_Len : Natural := 0;

   function Hex_Nibble (V : Unsigned_8) return Character is
      Hex : constant String (1 .. 16) := "0123456789abcdef";
   begin
      return Hex (Natural (V and 16#0F#) + 1);
   end Hex_Nibble;

   function Capture_Peer_Identity
     (Leaf_DER   : X509.Byte_Seq;
      Leaf       : X509.Certificate;
      Ints       : SPARKTLS.Cert_Pool;
      Int_Count  : Natural;
      Anchor_DER : X509.Byte_Seq;
      Anchor     : X509.Certificate;
      Hostname   : String;
      Purpose    : SPARKTLS.Validation_Purpose) return Boolean
   is
      pragma Unreferenced (Ints, Int_Count, Anchor_DER, Anchor, Hostname, Purpose);
      CN : X509.Span;
   begin
      Peer_Name_Buf := [others => ' '];
      Peer_Name_Len := 0;
      Peer_FP := [others => 0];
      Peer_Captured := False;

      if Leaf_DER'Length = 0 or else Leaf_DER'Length > 4096 then
         return False;
      end if;

      --  Require a non-empty Subject CN identifying the remote agent.
      if not X509.Has_Subject_CN (Leaf) then
         return False;
      end if;
      CN := X509.Subject_CN (Leaf);
      if not CN.Present or else CN.Last < CN.First
        or else CN.First < Leaf_DER'First or else CN.Last > Leaf_DER'Last
      then
         return False;
      end if;

      declare
         Len : constant Natural := Natural'Min (Natural (CN.Last - CN.First + 1), Max_Peer_Name);
      begin
         if Len = 0 then
            return False;
         end if;
         for I in 0 .. Len - 1 loop
            declare
               B : constant Unsigned_8 := Unsigned_8 (Leaf_DER (CN.First + X509.N32 (I)));
            begin
               --  Reject control characters in agent CN.
               if B < 32 or else B > 126 then
                  return False;
               end if;
               Peer_Name_Buf (I + 1) := Character'Val (B);
            end;
         end loop;
         Peer_Name_Len := Len;
      end;

      declare
         Raw : Auth_TOTP.Byte_Array (1 .. Natural (Leaf_DER'Length));
      begin
         for I in Raw'Range loop
            Raw (I) := Unsigned_8 (Leaf_DER (Leaf_DER'First + X509.N32 (I - 1)));
         end loop;
         Auth_TOTP.SHA256_Digest (Raw, Peer_FP);
      end;

      Peer_Captured := True;
      return True;
   end Capture_Peer_Identity;

   --  Read a small DER/key file (up to Buf'Length bytes) from filesystem.svc.
   procedure Read_File_Bytes
     (Path   : String;
      Buf    : out Storage_Array;
      Length : out Natural;
      OK     : out Boolean)
   is
      FS_Ep    : constant CuBit.Handles.Endpoint := CCL_Native_Bindings.Filesystem;
      Path_Buf : ML.Buffer := ML.Empty_Buffer;
      Data_Buf : ML.Buffer := ML.Empty_Buffer;
      Buf_OK   : Boolean;
      Msg      : Message;
      Tag      : MessageTag;
      Handle   : FS.File_Handle := 0;
      Size     : Unsigned_64 := 0;
      Now_Ms   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Deadline : constant Unsigned_64 :=
        (if Now_Ms > Unsigned_64'Last - 3_000 then Unsigned_64'Last else Now_Ms + 3_000);
   begin
      Buf := [others => 0];
      Length := 0;
      OK := False;
      if not CuBit.Handles.Valid (FS_Ep) or else Path'Length = 0 or else Path'Length > 256 then
         return;
      end if;
      ML.Create_Mapped (1, Path_Buf, Buf_OK);
      if not Buf_OK then
         return;
      end if;
      ML.Create_Mapped (2, Data_Buf, Buf_OK);
      if not Buf_OK then
         ML.Close (Path_Buf);
         return;
      end if;

      declare
         P_Bytes : String (1 .. Path'Length) with Import, Address => Path_Buf.Base;
      begin
         P_Bytes := Path;
      end;

      Msg := FS.Open_Request (FS.Nonempty_Path_Byte_Count (Path'Length));
      Tag := ML.Call_Lending (FS_Ep, Msg, Path_Buf, Writable => False, Deadline => Deadline);
      if Tag.label /= FS.REPLY_OK then
         ML.Close (Data_Buf);
         ML.Close (Path_Buf);
         return;
      end if;
      Handle := FS.File_Handle (Msg.words (0));
      Size := Msg.words (1);
      if Handle = 0 or else Size = 0 or else Size > Unsigned_64 (Buf'Length) or else Size > 8192 then
         if Handle /= 0 then
            Msg := FS.Close_Request (Handle);
            declare
               Close_Tag : constant MessageTag := capCall (FS_Ep, Msg, Deadline);
               pragma Unreferenced (Close_Tag);
            begin
               null;
            end;
         end if;
         ML.Close (Data_Buf);
         ML.Close (Path_Buf);
         return;
      end if;

      Msg := FS.Read_At_Request (Handle, count => Size, offset => 0);
      Tag := ML.Call_Lending (FS_Ep, Msg, Data_Buf, Writable => True, Deadline => Deadline);
      if Tag.label = FS.REPLY_OK and then Msg.words (0) = Size then
         declare
            Src : Storage_Array (1 .. Storage_Offset (Size))
              with Import, Address => Data_Buf.Base;
         begin
            Buf (Buf'First .. Buf'First + Storage_Offset (Size) - 1) := Src;
            Length := Natural (Size);
            OK := True;
            Src := [others => 0];
            pragma Inspection_Point (Src);
         end;
      end if;

      Msg := FS.Close_Request (Handle);
      declare
         Close_Tag : constant MessageTag := capCall (FS_Ep, Msg, Deadline);
         pragma Unreferenced (Close_Tag);
      begin
         null;
      end;
      ML.Close (Data_Buf);
      ML.Close (Path_Buf);
   end Read_File_Bytes;

   procedure Read_With_Fallback
     (Primary, Fallback : String;
      Buf    : out Storage_Array;
      Length : out Natural;
      OK     : out Boolean)
   is
   begin
      Read_File_Bytes (Primary, Buf, Length, OK);
      if not OK then
         Read_File_Bytes (Fallback, Buf, Length, OK);
      end if;
   end Read_With_Fallback;

   procedure Initialize (Enabled : out Boolean; Fatal : out Boolean) is
      CA_Buf   : Storage_Array (1 .. 8192);
      Cert_Buf : Storage_Array (1 .. 8192);
      Key_Buf  : Storage_Array (1 .. 256);
      CA_Len, Cert_Len, Key_Len : Natural := 0;
      CA_OK, Cert_OK, Key_OK    : Boolean := False;
      Entropy_OK, Load_OK, Id_OK : Boolean := False;
      Loaded_Roots : Natural := 0;

      procedure Wipe_Key_Buf is
      begin
         Key_Buf := [others => 0];
         pragma Inspection_Point (Key_Buf);
      end Wipe_Key_Buf;
   begin
      TLS_Active := False;
      Enabled := False;
      Fatal := False;

      Read_With_Fallback ("@system/tls/remote-ca.der", "@nvme:0/tls/remote-ca.der",
                          CA_Buf, CA_Len, CA_OK);
      Read_With_Fallback ("@system/tls/remote-server.der", "@nvme:0/tls/remote-server.der",
                          Cert_Buf, Cert_Len, Cert_OK);
      Read_With_Fallback ("@system/tls/remote-server.key", "@nvme:0/tls/remote-server.key",
                          Key_Buf, Key_Len, Key_OK);
      if not CA_OK and then not Cert_OK and then not Key_OK then
         Wipe_Key_Buf;
         Remote_Log.Note ("ccl-remote: mTLS credentials not provisioned; legacy token mode");
         return;
      end if;
      if not (CA_OK and then Cert_OK and then Key_OK) then
         Wipe_Key_Buf;
         Fatal := True;
         Remote_Log.Note ("ccl-remote: partial mTLS credentials on disk; refusing plaintext downgrade");
         return;
      end if;

      SPARKTLS.RBG.Init (Entropy_OK);
      if not Entropy_OK then
         Wipe_Key_Buf;
         Fatal := True;
         Remote_Log.Note ("ccl-remote: mTLS RBG init failed; refusing plaintext downgrade");
         return;
      end if;

      declare
         CA_DER : X509.Byte_Seq (0 .. X509.N32 (CA_Len - 1));
      begin
         for I in 0 .. CA_Len - 1 loop
            CA_DER (X509.N32 (I)) := X509.Byte (CA_Buf (Storage_Offset (I + 1)));
         end loop;
         SPARKTLS.Cert_Verify.Load_Roots (Trust_Anchors, CA_DER, Loaded_Roots, Load_OK);
      end;
      if not Load_OK or else Loaded_Roots = 0 then
         Wipe_Key_Buf;
         Fatal := True;
         Remote_Log.Note ("ccl-remote: mTLS failed to load Agent CA anchors; refusing plaintext downgrade");
         return;
      end if;

      declare
         Cert_DER : X509.Byte_Seq (0 .. X509.N32 (Cert_Len - 1));
         Key_Seq  : SPARKNaCl.Byte_Seq (0 .. N32 (Key_Len - 1));
      begin
         for I in 0 .. Cert_Len - 1 loop
            Cert_DER (X509.N32 (I)) := X509.Byte (Cert_Buf (Storage_Offset (I + 1)));
         end loop;
         for I in 0 .. Key_Len - 1 loop
            Key_Seq (N32 (I)) := SPARKNaCl.Byte (Key_Buf (Storage_Offset (I + 1)));
         end loop;
         SPARKTLS.Cert_Verify.Set_Identity (Server_Id, Cert_DER, Key_Seq, Id_OK);
         SPARKNaCl.Sanitize (Key_Seq);
      end;
      Wipe_Key_Buf;
      if not Id_OK then
         Fatal := True;
         Remote_Log.Note ("ccl-remote: mTLS failed to load server identity; refusing plaintext downgrade");
         return;
      end if;

      if Pool = null then
         Pool := new SPARKTLS.Handshake_Pool (Size => 2);
      end if;
      TLS_Active := True;
      Enabled := True;
      Remote_Log.Note ("ccl-remote: TLS 1.3 mTLS enabled (X.509 client cert required)");
   end Initialize;

   function Is_Enabled return Boolean is (TLS_Active);

   function Peer_Authenticated return Boolean is
     (TLS_Active and then Session_Open and then Peer_Captured and then Peer_Name_Len > 0);

   function Peer_Name return String is
     (if Peer_Name_Len = 0 then "" else Peer_Name_Buf (1 .. Peer_Name_Len));

   function Peer_Fingerprint return Auth_TOTP.SHA256_Digest_Bytes is (Peer_FP);

   function Peer_Fingerprint_Short_Hex return String is
      Out_Hex : String (1 .. 16);
   begin
      for I in 1 .. 8 loop
         Out_Hex (2 * I - 1) := Hex_Nibble (Shift_Right (Peer_FP (I), 4));
         Out_Hex (2 * I)     := Hex_Nibble (Peer_FP (I));
      end loop;
      return Out_Hex;
   end Peer_Fingerprint_Short_Hex;

   use type Domain_Control_ABI.Monotonic_Ms;

   procedure Flush_Output (Deadline : Monotonic_Ms; Success : out Boolean) is
      Wire : SPARKNaCl.Byte_Seq (0 .. 8191);
      Drained : N32 := 0;
   begin
      Success := True;
      loop
         SPARKTLS.Drain_Ciphertext (Sess, Wire, Drained);
         exit when Drained = 0;
         declare
            Chunk : String (1 .. Natural (Drained));
            W_OK  : Boolean;
         begin
            for I in 0 .. Natural (Drained) - 1 loop
               Chunk (I + 1) := Character'Val (Unsigned_8 (Wire (N32 (I))));
            end loop;
            Remote_Transport.Write_All (Chunk, Unsigned_64 (Deadline), W_OK);
            if not W_OK then
               Success := False;
               return;
            end if;
         end;
      end loop;
   end Flush_Output;

   procedure Pump_Input (Deadline : Monotonic_Ms; Success : out Boolean) is
      Raw   : String (1 .. 4096);
      Count : Natural := 0;
      R_OK  : Boolean;
      Fed   : N32 := 0;
   begin
      Success := False;
      if Cipher_Pos >= Cipher_Len then
         Cipher_Pos := 0;
         Cipher_Len := 0;
         Remote_Transport.Read_Some (Raw, Count, Unsigned_64 (Deadline), R_OK);
         if not R_OK or else Count = 0 then
            return;
         end if;
         for I in 0 .. Count - 1 loop
            Cipher_Buf (N32 (I)) := SPARKNaCl.Byte (Character'Pos (Raw (I + 1)));
         end loop;
         Cipher_Len := Count;
      end if;
      SPARKTLS.Feed_Ciphertext
        (Sess, Cipher_Buf (N32 (Cipher_Pos) .. N32 (Cipher_Len - 1)), Fed);
      if Fed > 0 then
         Cipher_Pos := Cipher_Pos + Natural (Fed);
         if Cipher_Pos >= Cipher_Len then
            Cipher_Pos := 0;
            Cipher_Len := 0;
         end if;
         Success := True;
      end if;
   end Pump_Input;

   procedure Accept_Handshake (Deadline : Monotonic_Ms; Success : out Boolean) is
      Cfg : SPARKTLS.Config;
      Act : SPARKTLS.Action;
      IO_OK : Boolean;
   begin
      Plain_Pos := 0;
      Plain_Len := 0;
      Cipher_Pos := 0;
      Cipher_Len := 0;
      Peer_Name_Buf := [others => ' '];
      Peer_Name_Len := 0;
      Peer_FP := [others => 0];
      Peer_Captured := False;

      if not TLS_Active then
         Success := True;
         return;
      end if;

      Success := False;
      Cfg.Local := Server_Id'Access;
      Cfg.Trust := Trust_Anchors'Access;
      Cfg.Get_Time := TLS_Clock.Now'Access;
      Cfg.Versions := SPARKTLS.TLS_1_3_Only;
      Cfg.Verify_Mode := SPARKTLS.Mode_RFC5280;
      Cfg.Request_Client_Cert := True;
      --  Allow zero-install browsers without a client cert to complete TLS 1.3
      --  so Bridge_HTTP can serve ONLY the read-only static UI allowlist and
      --  Consent-Card enrollment; invalid certs are still rejected during TLS
      --  handshake, and every operational API / CBRM frame fails closed unless
      --  Peer_Authenticated (mTLS) or an approved enrolled session holds.
      Cfg.Require_Client_Cert := False;
      Cfg.Verify_Peer := Capture_Peer_Identity'Access;

      Sess := SPARKTLS.Server.Configure (Cfg, Pool.all);
      Session_Open := True;

      loop
         if Monotonic_Ms (CuBit.Monotonic.Milliseconds) >= Deadline then
            Close_Connection;
            return;
         end if;
         SPARKTLS.Server.Advance (Sess, Pool.all, Act);
         case Act is
            when SPARKTLS.Has_Output =>
               Flush_Output (Deadline, IO_OK);
               if not IO_OK then
                  Close_Connection;
                  return;
               end if;
            when SPARKTLS.Need_Input =>
               Flush_Output (Deadline, IO_OK);
               if not IO_OK then
                  Close_Connection;
                  return;
               end if;
               Pump_Input (Deadline, IO_OK);
               if not IO_OK then
                  Close_Connection;
                  return;
               end if;
            when SPARKTLS.Handshake_Done =>
               Flush_Output (Deadline, IO_OK);
               if not IO_OK then
                  Close_Connection;
                  return;
               end if;
               if SPARKTLS.Server.Has_Peer_Certificate (Sess) then
                  if Peer_Captured and then Peer_Name_Len > 0 then
                     Remote_Log.Note ("ccl-remote: mTLS authenticated agent=" & Peer_Name &
                                      " fp=" & Peer_Fingerprint_Short_Hex);
                     Success := True;
                  else
                     Remote_Log.Note ("ccl-remote: mTLS rejected peer (invalid client cert identity)");
                     Close_Connection;
                  end if;
               else
                  --  TLS 1.3 without client cert: static Bridge UI & enrollment only.
                  Success := True;
               end if;
               return;
            when SPARKTLS.Error_Alert | SPARKTLS.Shutdown =>
               Flush_Output (Deadline, IO_OK);
               Remote_Log.Note ("ccl-remote: mTLS handshake failed: " &
                                SPARKTLS.Describe (SPARKTLS.Last_Error (Sess)));
               Close_Connection;
               return;
            when SPARKTLS.OK | SPARKTLS.Plaintext_Ready =>
               null;
         end case;
      end loop;
   end Accept_Handshake;

   procedure Read_Exact (Data : out String; Deadline : Monotonic_Ms; Success : out Boolean) is
      Got : Natural := 0;
      Act : SPARKTLS.Action;
      Read_N : N32 := 0;
      IO_OK : Boolean;
   begin
      if not TLS_Active then
         Remote_Transport.Read_Exact (Data, Unsigned_64 (Deadline), Success);
         return;
      end if;
      Data := [others => Character'Val (0)];
      Success := False;
      if not Session_Open then
         return;
      end if;

      while Got < Data'Length loop
         if Monotonic_Ms (CuBit.Monotonic.Milliseconds) >= Deadline then
            return;
         end if;
         if Plain_Pos < Plain_Len then
            declare
               Take : constant Natural := Natural'Min (Plain_Len - Plain_Pos, Data'Length - Got);
            begin
               for I in 0 .. Take - 1 loop
                  Data (Data'First + Got + I) :=
                    Character'Val (Unsigned_8 (Plain_Buf (N32 (Plain_Pos + I))));
               end loop;
               Plain_Pos := Plain_Pos + Take;
               Got := Got + Take;
            end;
         else
            Plain_Pos := 0;
            Plain_Len := 0;
            SPARKTLS.Read_Plaintext (Sess, Plain_Buf, Read_N);
            if Read_N > 0 then
               Plain_Len := Natural (Read_N);
            else
               SPARKTLS.Server.Advance (Sess, Pool.all, Act);
               case Act is
                  when SPARKTLS.Plaintext_Ready =>
                     null;
                  when SPARKTLS.Has_Output =>
                     Flush_Output (Deadline, IO_OK);
                     if not IO_OK then
                        return;
                     end if;
                  when SPARKTLS.Need_Input =>
                     Pump_Input (Deadline, IO_OK);
                     if not IO_OK then
                        return;
                     end if;
                  when SPARKTLS.Shutdown | SPARKTLS.Error_Alert =>
                     return;
                  when others =>
                     null;
               end case;
            end if;
         end if;
      end loop;
      Success := True;
   end Read_Exact;

   procedure Read_Some
     (Data : out String; Count : out Natural; Deadline : Monotonic_Ms; Success : out Boolean)
   is
      Act    : SPARKTLS.Action;
      Read_N : N32 := 0;
      IO_OK  : Boolean;
   begin
      Count := 0;
      Success := False;
      if not TLS_Active then
         Remote_Transport.Read_Some (Data, Count, Unsigned_64 (Deadline), Success);
         return;
      end if;
      if not Session_Open or else Data'Length = 0 then
         return;
      end if;

      loop
         if Monotonic_Ms (CuBit.Monotonic.Milliseconds) >= Deadline then
            return;
         end if;
         if Plain_Pos < Plain_Len then
            declare
               Take : constant Natural := Natural'Min (Plain_Len - Plain_Pos, Data'Length);
            begin
               for I in 0 .. Take - 1 loop
                  Data (Data'First + I) :=
                    Character'Val (Unsigned_8 (Plain_Buf (N32 (Plain_Pos + I))));
               end loop;
               Plain_Pos := Plain_Pos + Take;
               Count := Take;
               Success := True;
               return;
            end;
         else
            Plain_Pos := 0;
            Plain_Len := 0;
            SPARKTLS.Read_Plaintext (Sess, Plain_Buf, Read_N);
            if Read_N > 0 then
               Plain_Len := Natural (Read_N);
            else
               SPARKTLS.Server.Advance (Sess, Pool.all, Act);
               case Act is
                  when SPARKTLS.Plaintext_Ready =>
                     null;
                  when SPARKTLS.Has_Output =>
                     Flush_Output (Deadline, IO_OK);
                     if not IO_OK then
                        return;
                     end if;
                  when SPARKTLS.Need_Input =>
                     Pump_Input (Deadline, IO_OK);
                     if not IO_OK then
                        return;
                     end if;
                  when SPARKTLS.Shutdown | SPARKTLS.Error_Alert =>
                     return;
                  when others =>
                     null;
               end case;
            end if;
         end if;
      end loop;
   end Read_Some;

   procedure Write_All (Data : String; Deadline : Monotonic_Ms; Success : out Boolean) is
      Offset : Natural := 0;
      Written : N32 := 0;
      IO_OK : Boolean;
   begin
      if not TLS_Active then
         Remote_Transport.Write_All (Data, Unsigned_64 (Deadline), Success);
         return;
      end if;
      Success := False;
      if not Session_Open then
         return;
      end if;
      while Offset < Data'Length loop
         if Monotonic_Ms (CuBit.Monotonic.Milliseconds) >= Deadline then
            return;
         end if;
         declare
            Chunk_Len : constant Natural := Natural'Min (Data'Length - Offset, 4096);
            Seq : SPARKNaCl.Byte_Seq (0 .. N32 (Chunk_Len - 1));
         begin
            for I in 0 .. Chunk_Len - 1 loop
               Seq (N32 (I)) := SPARKNaCl.Byte (Character'Pos (Data (Data'First + Offset + I)));
            end loop;
            SPARKTLS.Write_Plaintext (Sess, Seq, Written);
            if Written = 0 then
               Flush_Output (Deadline, IO_OK);
               if not IO_OK then
                  return;
               end if;
               SPARKTLS.Write_Plaintext (Sess, Seq, Written);
               if Written = 0 then
                  return;
               end if;
            end if;
            Flush_Output (Deadline, IO_OK);
            if not IO_OK then
               return;
            end if;
            Offset := Offset + Natural (Written);
         end;
      end loop;
      Success := True;
   end Write_All;

   procedure Close_Connection is
      IO_OK : Boolean;
      Now_Ms : constant Monotonic_Ms := Monotonic_Ms (CuBit.Monotonic.Milliseconds);
      Close_Deadline : constant Monotonic_Ms :=
        (if Now_Ms > Domain_Control_ABI.Never_Expires - 500
         then Domain_Control_ABI.Never_Expires
         else Now_Ms + 500);
   begin
      if TLS_Active and then Session_Open then
         if SPARKTLS.State (Sess) = SPARKTLS.Connected then
            SPARKTLS.Server.Close_Notify (Sess);
            Flush_Output (Close_Deadline, IO_OK);
         end if;
         SPARKTLS.Drop (Sess, Pool.all);
         Session_Open := False;
      end if;
      Plain_Pos := 0;
      Plain_Len := 0;
      Cipher_Pos := 0;
      Cipher_Len := 0;
      Remote_Transport.Close_Connection;
   end Close_Connection;

end Remote_TLS;
