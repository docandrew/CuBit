------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKTLS.RBG;
with SPARKTLSCrypto.Hashing.SHA256;

package body SSH_Session is

   package SHA256 renames SPARKTLSCrypto.Hashing.SHA256;

   procedure Set_Error (S : in out Session; Msg : String) is
      Take : constant Natural := Natural'Min (Msg'Length, S.Error_Detail'Length);
   begin
      S.Phase := Phase_Error;
      S.Error_Detail (1 .. Take) := Msg (Msg'First .. Msg'First + Take - 1);
      S.Error_Len := Take;
      S.Password := [others => ' '];
      S.Password_Len := 0;
      S.Ed25519_SK := [others => 0];
      S.External_To_Sign := [others => 0];
      S.External_To_Sign_Len := 0;
   end Set_Error;

   procedure Ensure_Buffers (S : in out Session) is
   begin
      if S.RX_Buf = null then
         S.RX_Buf := new Byte_Seq (0 .. IO_Buffer_Bytes - 1);
         S.RX_Buf.all := [others => 0];
      end if;
      if S.TX_Buf = null then
         S.TX_Buf := new Byte_Seq (0 .. IO_Buffer_Bytes - 1);
         S.TX_Buf.all := [others => 0];
      end if;
      if S.Pkt_Buf = null then
         S.Pkt_Buf := new Byte_Seq (0 .. IO_Buffer_Bytes - 1);
         S.Pkt_Buf.all := [others => 0];
      end if;
      if S.Event_Data = null then
         S.Event_Data := new Byte_Seq (0 .. IO_Buffer_Bytes - 1);
         S.Event_Data.all := [others => 0];
      end if;
   end Ensure_Buffers;

   procedure Queue_TX_Raw (S : in out Session; Data : Byte_Seq) is
   begin
      if Data'Length = 0 then return; end if;
      if S.TX_Len + Data'Length > IO_Buffer_Bytes then
         Set_Error (S, "TX buffer overflow");
         return;
      end if;
      for I in Data'Range loop
         S.TX_Buf (S.TX_Len + (I - Data'First)) := Data (I);
      end loop;
      S.TX_Len := S.TX_Len + Data'Length;
   end Queue_TX_Raw;

   procedure Queue_Packet (S : in out Session; Payload : Byte_Seq; Payload_Len : N32) is
      Pad_Rand : Bytes_16;
      Pkt_Out  : Byte_Seq (0 .. Max_Packet_Bytes - 1);
      Pkt_Len  : N32;
      RBG_OK   : Boolean := False;
      OK       : Boolean;
   begin
      SPARKTLS.RBG.Random (Pad_Rand, RBG_OK);
      if not RBG_OK then
         Set_Error (S, "RBG unavailable for SSH packet padding");
         return;
      end if;
      Build_Packet
        (S.C2S_Cipher, Payload (0 .. Max_Packet_Bytes - 1), Payload_Len,
         Pad_Rand, Pkt_Out, Pkt_Len, OK);
      if not OK then
         Set_Error (S, "Failed to frame SSH packet");
         return;
      end if;
      Queue_TX_Raw (S, Pkt_Out (0 .. Pkt_Len - 1));
   end Queue_Packet;

   function Bytes_Equal (A, B : Bytes_32) return Boolean is
   begin
      for I in N32 range 0 .. 31 loop
         if A (I) /= B (I) then
            return False;
         end if;
      end loop;
      return True;
   end Bytes_Equal;

   procedure Set_Host_Name (S : in out Session; Host : String) is
      N : constant Natural := Natural'Min (Host'Length, S.Host_Name'Length);
   begin
      S.Host_Name := [others => ' '];
      if N > 0 then
         S.Host_Name (1 .. N) := Host (Host'First .. Host'First + N - 1);
      end if;
      S.Host_Name_Len := N;
   end Set_Host_Name;

   function Current_Host_Name (S : Session) return String is
     (if S.Host_Name_Len = 0 then ""
      else S.Host_Name (1 .. S.Host_Name_Len));

   procedure Add_Known_Host (S : in out Session; Host : String; FP : Bytes_32) is
      N : constant Natural := Natural'Min (Host'Length, 255);
   begin
      if N = 0 then return; end if;
      for I in 1 .. S.Known_Host_Count loop
         if S.Known_Hosts (I).Host_Len = N
           and then S.Known_Hosts (I).Host (1 .. N) = Host (Host'First .. Host'First + N - 1)
         then
            S.Known_Hosts (I).FP := FP;
            return;
         end if;
      end loop;
      if S.Known_Host_Count < Max_Known_Hosts then
         S.Known_Host_Count := S.Known_Host_Count + 1;
         S.Known_Hosts (S.Known_Host_Count) :=
           (Host => [others => ' '], Host_Len => N, FP => FP);
         S.Known_Hosts (S.Known_Host_Count).Host (1 .. N) :=
           Host (Host'First .. Host'First + N - 1);
      end if;
   end Add_Known_Host;

   procedure Activate_Client_NewKeys (S : in out Session) is
      NK : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
      K_Len : constant N32 :=
        (if S.Negotiated.Cipher_C2S = Cipher_AES256_GCM then 32 else 16);
   begin
      NK (0) := MSG_NEWKEYS;
      Queue_Packet (S, NK, 1);
      Activate_Cipher
        (S.C2S_Cipher, S.Negotiated.Cipher_C2S,
         S.Pending_Keys.Key_C2S (0 .. K_Len - 1),
         S.Pending_Keys.IV_C2S);
      S.Phase := Phase_Wait_NEWKEYS;
   end Activate_Client_NewKeys;

   procedure Complete_Host_Key_Approval (S : in out Session; Approved : Boolean) is
   begin
      if S.Phase /= Phase_Wait_Host_Key then
         return;
      end if;
      if not Approved then
         SSH_KEX.Sanitize (S.Pending_Keys);
         Set_Error (S, "SSH host key was not approved");
         return;
      end if;
      if S.Host_Name_Len = 0 then
         Set_Error (S, "SSH host key verification requires a host name");
         return;
      end if;
      if S.Known_Host_Count >= Max_Known_Hosts then
         Set_Error (S, "SSH known_hosts store is full");
         return;
      end if;
      Add_Known_Host (S, S.Host_Name (1 .. S.Host_Name_Len), S.Host_Key_FP);
      S.Host_Key_Trusted := True;
      Activate_Client_NewKeys (S);
   end Complete_Host_Key_Approval;

   procedure Initialize_Common (S : in out Session; Username : String) is
      UL : constant Natural := Natural'Min (Username'Length, Max_Username_Bytes);
   begin
      Ensure_Buffers (S);
      S.Phase := Phase_Init;
      S.Error_Len := 0;
      S.Server_Ban_Len := 0;
      S.Client_KEX_Len := 0;
      S.Server_KEX_Len := 0;
      S.Session_ID_Len := 0;
      S.Has_Pending_K := False;
      S.Host_Key_Trusted := False;
      S.Host_Key_FP := [others => 0];
      S.RX_Len := 0;
      S.TX_Len := 0;
      Clear_Cipher (S.C2S_Cipher);
      Clear_Cipher (S.S2C_Cipher);
      S.C2S_Cipher.Seq_No := 0;
      S.S2C_Cipher.Seq_No := 0;
      for I in Channel_Slot loop
         S.Channels (I) := (Local_ID => Unsigned_32 (I), others => <>);
      end loop;
      S.Username (1 .. UL) := Username (Username'First .. Username'First + UL - 1);
      S.Username_Len := UL;
      S.Interactive_Auth := False;
      S.Auth_Methods := [others => ' '];
      S.Auth_Meth_Len := 0;
      S.SK_Challenge := [others => 0];
   end Initialize_Common;

   procedure Initialize_Interactive
     (S        : in out Session;
      Username : in     String)
   is
   begin
      Initialize_Common (S, Username);
      S.Auth_Mode := Auth_Interactive;
      S.Interactive_Auth := True;
   end Initialize_Interactive;

   procedure Initialize_Password
     (S        : in out Session;
      Username : in     String;
      Password : in     String)
   is
      PL : constant Natural := Natural'Min (Password'Length, Max_Password_Bytes);
   begin
      Initialize_Common (S, Username);
      S.Auth_Mode := Auth_Password;
      S.Password (1 .. PL) := Password (Password'First .. Password'First + PL - 1);
      S.Password_Len := PL;
   end Initialize_Password;

   procedure Initialize_Ed25519
     (S        : in out Session;
      Username : in     String;
      PK       : in     Bytes_32;
      SK       : in     Bytes_64)
   is
   begin
      Initialize_Common (S, Username);
      S.Auth_Mode := Auth_Ed25519_Key;
      S.Ed25519_PK := PK;
      S.Ed25519_SK := SK;
   end Initialize_Ed25519;

   procedure Initialize_FIDO2_Ed25519
     (S           : in out Session;
      Username    : in     String;
      PK          : in     Bytes_32;
      Application : in     String := "ssh:")
   is
      AL : constant Natural := Natural'Min (Application'Length, S.SK_App'Length);
   begin
      Initialize_Common (S, Username);
      S.Auth_Mode := Auth_FIDO2_Ed25519;
      S.Ed25519_PK := PK;
      S.SK_App := [others => ' '];
      if AL > 0 then
         S.SK_App (1 .. AL) := Application (Application'First .. Application'First + AL - 1);
      end if;
      S.SK_App_Len := AL;
      S.SK_Challenge := [others => 0];
   end Initialize_FIDO2_Ed25519;

   procedure Initialize_External_Ed25519
     (S        : in out Session;
      Username : in     String;
      PK       : in     Bytes_32)
   is
   begin
      Initialize_Common (S, Username);
      S.Auth_Mode := Auth_External_Ed25519;
      S.Ed25519_PK := PK;
      S.External_To_Sign := [others => 0];
      S.External_To_Sign_Len := 0;
   end Initialize_External_Ed25519;

   procedure Start (S : in out Session) is
      Banner_Wire : constant String := Client_Banner & ASCII.CR & ASCII.LF;
      B_Bytes     : Byte_Seq (0 .. N32 (Banner_Wire'Length) - 1);
      Cookie      : Bytes_16;
      RBG_OK      : Boolean := False;
      KEX_Pkt     : Byte_Seq (0 .. Max_Packet_Bytes - 1);
      KEX_Len     : N32;
   begin
      Ensure_Buffers (S);
      for I in Banner_Wire'Range loop
         B_Bytes (N32 (I - Banner_Wire'First)) := Byte (Character'Pos (Banner_Wire (I)));
      end loop;
      Queue_TX_Raw (S, B_Bytes);

      --  Send our KEXINIT immediately (pipelined per RFC 4253).
      SPARKTLS.RBG.Random (Cookie, RBG_OK);
      if not RBG_OK then
         Set_Error (S, "RBG unavailable for KEXINIT cookie");
         return;
      end if;
      Build_KEXINIT (Cookie, KEX_Pkt, KEX_Len);
      if KEX_Len = 0 or else KEX_Len > S.Client_KEXINIT'Length then
         Set_Error (S, "KEXINIT build failed");
         return;
      end if;
      S.Client_KEXINIT (0 .. KEX_Len - 1) := KEX_Pkt (0 .. KEX_Len - 1);
      S.Client_KEX_Len := KEX_Len;
      Queue_Packet (S, KEX_Pkt, KEX_Len);
      S.Phase := Phase_Wait_Banner;
   end Start;

   procedure Feed_RX (S : in out Session; Data : Byte_Seq; Accepted : out N32) is
      Room : constant N32 := IO_Buffer_Bytes - S.RX_Len;
      Take : constant N32 := N32'Min (Data'Length, Room);
   begin
      Accepted := Take;
      if Take = 0 then return; end if;
      for I in N32 range 0 .. Take - 1 loop
         S.RX_Buf (S.RX_Len + I) := Data (Data'First + I);
      end loop;
      S.RX_Len := S.RX_Len + Take;
   end Feed_RX;

   procedure Take_TX (S : in out Session; Out_Buf : out Byte_Seq; Taken : out N32) is
      N : constant N32 := N32'Min (S.TX_Len, Out_Buf'Length);
   begin
      Taken := N;
      if N = 0 then return; end if;
      for I in N32 range 0 .. N - 1 loop
         Out_Buf (Out_Buf'First + I) := S.TX_Buf (I);
      end loop;
      if N < S.TX_Len then
         declare
            Rem_N : constant N32 := S.TX_Len - N;
         begin
            for I in N32 range 0 .. Rem_N - 1 loop
               S.TX_Buf (I) := S.TX_Buf (N + I);
            end loop;
            S.TX_Len := Rem_N;
         end;
      else
         S.TX_Len := 0;
      end if;
   end Take_TX;

   procedure Consume_RX (S : in out Session; Count : N32) is
   begin
      if Count >= S.RX_Len then
         S.RX_Len := 0;
      elsif Count > 0 then
         declare
            Rem_N : constant N32 := S.RX_Len - Count;
         begin
            for I in N32 range 0 .. Rem_N - 1 loop
               S.RX_Buf (I) := S.RX_Buf (Count + I);
            end loop;
            S.RX_Len := Rem_N;
         end;
      end if;
   end Consume_RX;

   procedure Send_Service_Request (S : in out Session; Name : String) is
      Pkt : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
      W   : Writer;
   begin
      Put_Byte (Pkt, W, MSG_SERVICE_REQUEST);
      Put_String (Pkt, W, Name);
      Queue_Packet (S, Pkt, W.Pos);
   end Send_Service_Request;

   procedure Send_Userauth (S : in out Session) is
      Pkt  : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
      W    : Writer;
      User : constant String := S.Username (1 .. S.Username_Len);
   begin
      Put_Byte (Pkt, W, MSG_USERAUTH_REQUEST);
      Put_String (Pkt, W, User);
      Put_String (Pkt, W, "ssh-connection");

      case S.Auth_Mode is
         when Auth_Interactive =>
            Put_String (Pkt, W, "none");
            Queue_Packet (S, Pkt, W.Pos);

         when Auth_Password =>
            Put_String (Pkt, W, "password");
            Put_Bool (Pkt, W, False);
            Put_String (Pkt, W, S.Password (1 .. S.Password_Len));
            Queue_Packet (S, Pkt, W.Pos);

         when Auth_Ed25519_Key =>
            declare
               Pub_Blob  : Byte_Seq (0 .. 127) := [others => 0];
               PW        : Writer;
               To_Sign   : Byte_Seq (0 .. 1023) := [others => 0];
               SW        : Writer;
               Sig_Blob  : Byte_Seq (0 .. 127);
               Sig_Len   : N32;
            begin
               Put_String (Pub_Blob, PW, "ssh-ed25519");
               Put_Bytes (Pub_Blob, PW, S.Ed25519_PK);

               --  RFC 4252 Section 7 signature payload
               Put_Bytes (To_Sign, SW, S.Session_ID (0 .. S.Session_ID_Len - 1));
               Put_Byte (To_Sign, SW, MSG_USERAUTH_REQUEST);
               Put_String (To_Sign, SW, User);
               Put_String (To_Sign, SW, "ssh-connection");
               Put_String (To_Sign, SW, "publickey");
               Put_Bool (To_Sign, SW, True);
               Put_String (To_Sign, SW, "ssh-ed25519");
               Put_Bytes (To_Sign, SW, Pub_Blob (0 .. PW.Pos - 1));

               SSH_KEX.Build_Ed25519_Signature
                 (To_Sign (0 .. SW.Pos - 1), S.Ed25519_SK, Sig_Blob, Sig_Len);

               Put_String (Pkt, W, "publickey");
               Put_Bool (Pkt, W, True);
               Put_String (Pkt, W, "ssh-ed25519");
               Put_Bytes (Pkt, W, Pub_Blob (0 .. PW.Pos - 1));
               Put_Bytes (Pkt, W, Sig_Blob (0 .. Sig_Len - 1));
               Queue_Packet (S, Pkt, W.Pos);
            end;

         when Auth_FIDO2_Ed25519 =>
            --  Build the RFC 4252 Section 7 To_Sign payload for
            --  `sk-ssh-ed25519@openssh.com` and hash it with SHA-256 to form
            --  the 32-byte CTAP2 clientDataHash (OpenSSH PROTOCOL.u2f).
            declare
               App      : constant String := S.SK_App (1 .. S.SK_App_Len);
               Pub_Blob : Byte_Seq (0 .. 255) := [others => 0];
               PW       : Writer;
               To_Sign  : Byte_Seq (0 .. 1023) := [others => 0];
               SW       : Writer;
            begin
               Put_String (Pub_Blob, PW, "sk-ssh-ed25519@openssh.com");
               Put_Bytes (Pub_Blob, PW, S.Ed25519_PK);
               Put_String (Pub_Blob, PW, App);

               Put_Bytes (To_Sign, SW, S.Session_ID (0 .. S.Session_ID_Len - 1));
               Put_Byte (To_Sign, SW, MSG_USERAUTH_REQUEST);
               Put_String (To_Sign, SW, User);
               Put_String (To_Sign, SW, "ssh-connection");
               Put_String (To_Sign, SW, "publickey");
               Put_Bool (To_Sign, SW, True);
               Put_String (To_Sign, SW, "sk-ssh-ed25519@openssh.com");
               Put_Bytes (To_Sign, SW, Pub_Blob (0 .. PW.Pos - 1));

               SHA256.Hash (S.SK_Challenge, To_Sign (0 .. SW.Pos - 1));
            end;

         when Auth_External_Ed25519 =>
            --  Build the exact RFC 4252 Section 7 To_Sign payload for
            --  ssh-ed25519 and pause for external signing by ssh-sign.app.
            declare
               Pub_Blob : Byte_Seq (0 .. 127) := [others => 0];
               PW       : Writer;
               To_Sign  : Byte_Seq (0 .. 1023) := [others => 0];
               SW       : Writer;
            begin
               Put_String (Pub_Blob, PW, "ssh-ed25519");
               Put_Bytes (Pub_Blob, PW, S.Ed25519_PK);

               Put_Bytes (To_Sign, SW, S.Session_ID (0 .. S.Session_ID_Len - 1));
               Put_Byte (To_Sign, SW, MSG_USERAUTH_REQUEST);
               Put_String (To_Sign, SW, User);
               Put_String (To_Sign, SW, "ssh-connection");
               Put_String (To_Sign, SW, "publickey");
               Put_Bool (To_Sign, SW, True);
               Put_String (To_Sign, SW, "ssh-ed25519");
               Put_Bytes (To_Sign, SW, Pub_Blob (0 .. PW.Pos - 1));

               S.External_To_Sign := [others => 0];
               if not SW.Overflow and then SW.Pos <= S.External_To_Sign'Length then
                  S.External_To_Sign (0 .. SW.Pos - 1) := To_Sign (0 .. SW.Pos - 1);
                  S.External_To_Sign_Len := SW.Pos;
               else
                  S.External_To_Sign_Len := 0;
               end if;
            end;
      end case;
   end Send_Userauth;

   procedure Complete_FIDO2_Sign
     (S       : in out Session;
      Sig     : in     Bytes_64;
      Flags   : in     Byte;
      Counter : in     Unsigned_32)
   is
      Pkt      : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
      W        : Writer;
      Pub_Blob : Byte_Seq (0 .. 255) := [others => 0];
      PW       : Writer;
      Sig_Blob : Byte_Seq (0 .. 255) := [others => 0];
      SW       : Writer;
      User     : constant String := S.Username (1 .. S.Username_Len);
      App      : constant String := S.SK_App (1 .. S.SK_App_Len);
   begin
      if S.Phase /= Phase_Wait_SK_Sign or else S.Auth_Mode /= Auth_FIDO2_Ed25519 then
         return;
      end if;

      Put_String (Pub_Blob, PW, "sk-ssh-ed25519@openssh.com");
      Put_Bytes (Pub_Blob, PW, S.Ed25519_PK);
      Put_String (Pub_Blob, PW, App);

      --  OpenSSH PROTOCOL.u2f sk-ssh-ed25519@openssh.com signature format:
      --    string "sk-ssh-ed25519@openssh.com"
      --    string raw_ed25519_sig (64 bytes)
      --    byte   sk_flags
      --    uint32 sk_counter
      Put_String (Sig_Blob, SW, "sk-ssh-ed25519@openssh.com");
      Put_Bytes (Sig_Blob, SW, Sig);
      Put_Byte (Sig_Blob, SW, Flags);
      Put_U32 (Sig_Blob, SW, Counter);

      Put_Byte (Pkt, W, MSG_USERAUTH_REQUEST);
      Put_String (Pkt, W, User);
      Put_String (Pkt, W, "ssh-connection");
      Put_String (Pkt, W, "publickey");
      Put_Bool (Pkt, W, True);
      Put_String (Pkt, W, "sk-ssh-ed25519@openssh.com");
      Put_Bytes (Pkt, W, Pub_Blob (0 .. PW.Pos - 1));
      Put_Bytes (Pkt, W, Sig_Blob (0 .. SW.Pos - 1));

      Queue_Packet (S, Pkt, W.Pos);
      S.SK_Challenge := [others => 0];
      S.Phase := Phase_Wait_Userauth;
   end Complete_FIDO2_Sign;

   procedure Copy_External_To_Sign
     (S       : in  Session;
      Out_Buf : out Byte_Seq;
      Out_Len : out N32)
   is
      N : constant N32 := N32'Min (S.External_To_Sign_Len, Out_Buf'Length);
   begin
      Out_Buf := [others => 0];
      Out_Len := N;
      if N > 0 then
         for I in N32 range 0 .. N - 1 loop
            Out_Buf (Out_Buf'First + I) := S.External_To_Sign (I);
         end loop;
      end if;
   end Copy_External_To_Sign;

   procedure Complete_External_Ed25519_Sign
     (S   : in out Session;
      Sig : in     Bytes_64)
   is
      Pkt      : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
      W        : Writer;
      Pub_Blob : Byte_Seq (0 .. 127) := [others => 0];
      PW       : Writer;
      Sig_Blob : Byte_Seq (0 .. 127) := [others => 0];
      SW       : Writer;
      User     : constant String := S.Username (1 .. S.Username_Len);
   begin
      if S.Phase /= Phase_Wait_External_Sign or else S.Auth_Mode /= Auth_External_Ed25519 then
         return;
      end if;

      Put_String (Pub_Blob, PW, "ssh-ed25519");
      Put_Bytes (Pub_Blob, PW, S.Ed25519_PK);

      Put_String (Sig_Blob, SW, "ssh-ed25519");
      Put_Bytes (Sig_Blob, SW, Sig);

      Put_Byte (Pkt, W, MSG_USERAUTH_REQUEST);
      Put_String (Pkt, W, User);
      Put_String (Pkt, W, "ssh-connection");
      Put_String (Pkt, W, "publickey");
      Put_Bool (Pkt, W, True);
      Put_String (Pkt, W, "ssh-ed25519");
      Put_Bytes (Pkt, W, Pub_Blob (0 .. PW.Pos - 1));
      Put_Bytes (Pkt, W, Sig_Blob (0 .. SW.Pos - 1));

      Queue_Packet (S, Pkt, W.Pos);
      S.External_To_Sign := [others => 0];
      S.External_To_Sign_Len := 0;
      S.Phase := Phase_Wait_Userauth;
   end Complete_External_Ed25519_Sign;

   procedure Submit_Password
     (S        : in out Session;
      Password : in     String)
   is
      PL : constant Natural := Natural'Min (Password'Length, Max_Password_Bytes);
   begin
      if S.Phase /= Phase_Wait_Auth_Choice then
         return;
      end if;
      S.Auth_Mode := Auth_Password;
      S.Password := [others => ' '];
      if PL > 0 then
         S.Password (1 .. PL) := Password (Password'First .. Password'First + PL - 1);
      end if;
      S.Password_Len := PL;
      Send_Userauth (S);
      S.Password := [others => ' '];
      S.Password_Len := 0;
      pragma Inspection_Point (S);
      S.Phase := Phase_Wait_Userauth;
   end Submit_Password;

   procedure Submit_FIDO2_Ed25519
     (S           : in out Session;
      PK          : in     Bytes_32;
      Application : in     String := "ssh:")
   is
      AL : constant Natural := Natural'Min (Application'Length, S.SK_App'Length);
   begin
      if S.Phase /= Phase_Wait_Auth_Choice then
         return;
      end if;
      S.Auth_Mode := Auth_FIDO2_Ed25519;
      S.Ed25519_PK := PK;
      S.SK_App := [others => ' '];
      if AL > 0 then
         S.SK_App (1 .. AL) := Application (Application'First .. Application'First + AL - 1);
      end if;
      S.SK_App_Len := AL;
      S.SK_Challenge := [others => 0];
      Send_Userauth (S);
      S.Phase := Phase_Wait_SK_Sign;
   end Submit_FIDO2_Ed25519;

   procedure Submit_External_Ed25519
     (S        : in out Session;
      PK       : in     Bytes_32)
   is
   begin
      if S.Phase /= Phase_Wait_Auth_Choice then
         return;
      end if;
      S.Auth_Mode := Auth_External_Ed25519;
      S.Ed25519_PK := PK;
      S.External_To_Sign := [others => 0];
      S.External_To_Sign_Len := 0;
      Send_Userauth (S);
      S.Phase := Phase_Wait_External_Sign;
   end Submit_External_Ed25519;

   function Server_Accepts_Method (S : Session; Method : String) return Boolean is
      List : constant String := S.Auth_Methods (1 .. S.Auth_Meth_Len);
      Pos  : Positive := List'First;
   begin
      if Method'Length = 0 or else List'Length = 0 then
         return False;
      end if;
      while Pos <= List'Last loop
         declare
            End_Pos : Natural := Pos;
         begin
            while End_Pos <= List'Last and then List (End_Pos) /= ',' loop
               End_Pos := End_Pos + 1;
            end loop;
            if End_Pos - Pos = Method'Length
              and then List (Pos .. End_Pos - 1) = Method
            then
               return True;
            end if;
            exit when End_Pos > List'Last;
            Pos := End_Pos + 1;
         end;
      end loop;
      return False;
   end Server_Accepts_Method;

   procedure Send_Channel_PTY_Req (S : in out Session; Slot : Channel_Slot) is
      Pkt : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
      W   : Writer;
   begin
      Put_Byte (Pkt, W, MSG_CHANNEL_REQUEST);
      Put_U32 (Pkt, W, S.Channels (Slot).Remote_ID);
      Put_String (Pkt, W, "pty-req");
      Put_Bool (Pkt, W, True);
      Put_String (Pkt, W, "xterm-256color");
      Put_U32 (Pkt, W, Unsigned_32 (S.Channels (Slot).PTY_Cols));
      Put_U32 (Pkt, W, Unsigned_32 (S.Channels (Slot).PTY_Rows));
      Put_U32 (Pkt, W, 0);  --  pixel width
      Put_U32 (Pkt, W, 0);  --  pixel height
      Put_String (Pkt, W, "" & ASCII.NUL);  --  TTY_OP_END
      Queue_Packet (S, Pkt, W.Pos);
      S.Channels (Slot).Phase := Ch_Requesting_PTY;
   end Send_Channel_PTY_Req;

   procedure Send_Channel_Start_Action (S : in out Session; Slot : Channel_Slot) is
      Pkt : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
      W   : Writer;
   begin
      Put_Byte (Pkt, W, MSG_CHANNEL_REQUEST);
      Put_U32 (Pkt, W, S.Channels (Slot).Remote_ID);
      case S.Channels (Slot).Kind is
         when Chan_Shell =>
            Put_String (Pkt, W, "shell");
            Put_Bool (Pkt, W, True);
         when Chan_Exec | Chan_Exec_Raw =>
            Put_String (Pkt, W, "exec");
            Put_Bool (Pkt, W, True);
            Put_String (Pkt, W, S.Channels (Slot).Command (1 .. S.Channels (Slot).Command_Len));
         when Chan_SFTP =>
            Put_String (Pkt, W, "subsystem");
            Put_Bool (Pkt, W, True);
            Put_String (Pkt, W, "sftp");
         when others =>
            return;
      end case;
      Queue_Packet (S, Pkt, W.Pos);
      S.Channels (Slot).Phase := Ch_Starting_Subsys;
   end Send_Channel_Start_Action;

   procedure Poll_Event (S : in out Session; E : out Event) is
   begin
      E := (others => <>);
      if S.Phase in Phase_Init | Phase_Wait_Host_Key | Phase_Closed | Phase_Error then
         return;
      end if;

      --  Stage 1: Parse server SSH-2.0 banner line(s) ending in LF.
      if S.Phase = Phase_Wait_Banner then
         loop
            declare
               LF_Pos : Integer := -1;
            begin
               for I in N32 range 0 .. S.RX_Len - 1 loop
                  if S.RX_Buf (I) = 10 then
                     LF_Pos := Integer (I);
                     exit;
                  end if;
               end loop;
               if LF_Pos < 0 then
                  if S.RX_Len > 1024 then
                     Set_Error (S, "Server SSH banner too long");
                     E.Kind := Evt_Error;
                  end if;
                  return;
               end if;
               declare
                  Line_End : N32 := N32 (LF_Pos);
               begin
                  if Line_End > 0 and then S.RX_Buf (Line_End - 1) = 13 then
                     Line_End := Line_End - 1;
                  end if;
                  if Line_End >= 4
                    and then S.RX_Buf (0) = Character'Pos ('S')
                    and then S.RX_Buf (1) = Character'Pos ('S')
                    and then S.RX_Buf (2) = Character'Pos ('H')
                    and then S.RX_Buf (3) = Character'Pos ('-')
                  then
                     declare
                        Take : constant Natural :=
                          Natural'Min (Natural (Line_End), S.Server_Banner'Length);
                     begin
                        for K in 0 .. Take - 1 loop
                           S.Server_Banner (K + 1) := Character'Val (S.RX_Buf (N32 (K)));
                        end loop;
                        S.Server_Ban_Len := Take;
                     end;
                     Consume_RX (S, N32 (LF_Pos) + 1);
                     S.Phase := Phase_Wait_KEXINIT;
                     exit;
                  else
                     --  Pre-banner informational line (RFC 4253 Section 4.2): skip it.
                     Consume_RX (S, N32 (LF_Pos) + 1);
                  end if;
               end;
            end;
         end loop;
      end if;

      --  Stage 2: Parse next binary SSH-2 packet.
      loop
         if S.RX_Len < 4 then
            return;
         end if;
         declare
            Window_Len : constant N32 := N32'Min (S.RX_Len, Max_Packet_Bytes);
            Consumed   : N32;
            Pkt_Len    : N32;
            P_Status   : Parse_Status;
         begin
            Parse_Packet
              (S.S2C_Cipher,
               S.RX_Buf (0 .. Max_Packet_Bytes - 1),
               Window_Len,
               Consumed,
               S.Pkt_Buf (0 .. Max_Packet_Bytes - 1),
               Pkt_Len,
               P_Status);
            case P_Status is
               when Need_More =>
                  return;
               when Auth_Failed =>
                  Set_Error (S, "AES-GCM packet authentication failed");
                  E.Kind := Evt_Error;
                  return;
               when Protocol_Error =>
                  Set_Error (S, "Malformed SSH-2 packet");
                  E.Kind := Evt_Error;
                  return;
               when Packet_Ready =>
                  Consume_RX (S, Consumed);
            end case;

            if Pkt_Len = 0 then
               Set_Error (S, "Empty SSH-2 payload");
               E.Kind := Evt_Error;
               return;
            end if;

            declare
               Msg_Type : constant Byte := S.Pkt_Buf (0);
               R        : Reader := (Pos => 1, Limit => Pkt_Len, Error => False);
            begin
               --  Ignore transport-level informational messages at any phase.
               if Msg_Type in MSG_IGNORE | MSG_DEBUG | MSG_EXT_INFO | MSG_USERAUTH_BANNER then
                  null;  --  continue loop to process next queued packet
               elsif Msg_Type = MSG_DISCONNECT then
                  Set_Error (S, "Remote server disconnected");
                  E.Kind := Evt_Error;
                  return;
               elsif Msg_Type = MSG_GLOBAL_REQUEST then
                  --  Politely decline unsolicited global requests (e.g. hostkeys-00@openssh.com)
                  declare
                     Name_Off, Name_Len : N32;
                     Want_Reply         : Byte;
                  begin
                     Get_Slice (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Name_Off, Name_Len);
                     Get_Byte (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Want_Reply);
                     if not R.Error and then Want_Reply /= 0 then
                        declare
                           Reply_Pkt : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
                        begin
                           Reply_Pkt (0) := MSG_REQUEST_FAILURE;
                           Queue_Packet (S, Reply_Pkt, 1);
                        end;
                     end if;
                  end;
               else
                  case S.Phase is
                     when Phase_Wait_KEXINIT =>
                        if Msg_Type /= MSG_KEXINIT then
                           Set_Error (S, "Expected SSH_MSG_KEXINIT");
                           E.Kind := Evt_Error;
                           return;
                        end if;
                        if Pkt_Len > S.Server_KEXINIT'Length then
                           Set_Error (S, "Server KEXINIT exceeds buffer");
                           E.Kind := Evt_Error;
                           return;
                        end if;
                        S.Server_KEXINIT (0 .. Pkt_Len - 1) := S.Pkt_Buf (0 .. Pkt_Len - 1);
                        S.Server_KEX_Len := Pkt_Len;
                        Negotiate_KEXINIT
                          (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), Pkt_Len, S.Negotiated);
                        if not S.Negotiated.Valid then
                           Set_Error (S, "No mutually supported FIPS/PQC SSH algorithms");
                           E.Kind := Evt_Error;
                           return;
                        end if;
                        declare
                           Init_Pkt : Byte_Seq (0 .. Max_Packet_Bytes - 1);
                           Init_Len : N32;
                           KEX_OK   : Boolean;
                        begin
                           SSH_KEX.Start_KEX (S.Negotiated.KEX, S.KEX, Init_Pkt, Init_Len, KEX_OK);
                           if not KEX_OK then
                              Set_Error (S, "Failed to initialize ephemeral KEX");
                              E.Kind := Evt_Error;
                              return;
                           end if;
                           Queue_Packet (S, Init_Pkt, Init_Len);
                           S.Phase := Phase_Wait_KEX_Reply;
                        end;

                     when Phase_Wait_KEX_Reply =>
                        if Msg_Type /= MSG_KEX_ECDH_REPLY then
                           Set_Error (S, "Expected SSH_MSG_KEX_ECDH_REPLY");
                           E.Kind := Evt_Error;
                           return;
                        end if;
                        declare
                           KEX_OK : Boolean;
                        begin
                           SSH_KEX.Complete_KEX
                             (State          => S.KEX,
                              Negotiated     => S.Negotiated,
                              Client_Banner  => Client_Banner,
                              Server_Banner  => S.Server_Banner (1 .. S.Server_Ban_Len),
                              Client_KEXINIT => S.Client_KEXINIT (0 .. S.Client_KEX_Len - 1),
                              Server_KEXINIT => S.Server_KEXINIT (0 .. S.Server_KEX_Len - 1),
                              Reply_Payload  => S.Pkt_Buf (0 .. Max_Packet_Bytes - 1),
                              Reply_Len      => Pkt_Len,
                              Session_ID     => S.Session_ID,
                              Session_ID_Len => S.Session_ID_Len,
                              Keys           => S.Pending_Keys,
                              OK             => KEX_OK);
                           if not KEX_OK then
                              Set_Error (S, "SSH key exchange or host key verification failed");
                              E.Kind := Evt_Error;
                              return;
                           end if;
                           if S.Session_ID_Len = 0 then
                              S.Session_ID (0 .. S.Pending_Keys.Hash_Len - 1) :=
                                S.Pending_Keys.Exchange_Hash (0 .. S.Pending_Keys.Hash_Len - 1);
                              S.Session_ID_Len := S.Pending_Keys.Hash_Len;
                           end if;
                           declare
                              Actual_FP : constant Bytes_32 := S.Pending_Keys.Host_Key_SHA256;
                              Pinned    : Boolean := False;
                           begin
                              S.Host_Key_FP := Actual_FP;
                              S.Has_Pending_K := True;
                              S.Host_Key_Trusted := False;
                              if S.Host_Name_Len = 0 then
                                 Set_Error (S, "SSH host key verification requires a host name");
                                 E.Kind := Evt_Error;
                                 return;
                              end if;
                              for I in 1 .. S.Known_Host_Count loop
                                 if S.Known_Hosts (I).Host_Len = S.Host_Name_Len
                                   and then S.Known_Hosts (I).Host (1 .. S.Host_Name_Len) =
                                     S.Host_Name (1 .. S.Host_Name_Len)
                                 then
                                    if not Bytes_Equal (S.Known_Hosts (I).FP, Actual_FP) then
                                       Set_Error (S, "SSH host key mismatch for known host");
                                       E.Kind := Evt_Error;
                                       return;
                                    end if;
                                    Pinned := True;
                                    exit;
                                 end if;
                              end loop;
                              if Pinned then
                                 S.Host_Key_Trusted := True;
                                 Activate_Client_NewKeys (S);
                              else
                                 S.Phase := Phase_Wait_Host_Key;
                                 E.Kind := Evt_Need_Host_Key;
                                 return;
                              end if;
                           end;
                        end;

                     when Phase_Wait_NEWKEYS =>
                        if not S.Host_Key_Trusted or else Msg_Type /= MSG_NEWKEYS
                          or else not S.Has_Pending_K
                        then
                           Set_Error (S, "Expected SSH_MSG_NEWKEYS");
                           E.Kind := Evt_Error;
                           return;
                        end if;
                        declare
                           K_Len : constant N32 :=
                             (if S.Negotiated.Cipher_S2C = Cipher_AES256_GCM then 32 else 16);
                        begin
                           Activate_Cipher
                             (S.S2C_Cipher, S.Negotiated.Cipher_S2C,
                              S.Pending_Keys.Key_S2C (0 .. K_Len - 1),
                              S.Pending_Keys.IV_S2C);
                        end;
                        SSH_KEX.Sanitize (S.Pending_Keys);
                        S.Has_Pending_K := False;
                        Send_Service_Request (S, "ssh-userauth");
                        S.Phase := Phase_Wait_Service_Accept;

                     when Phase_Wait_Service_Accept =>
                        if Msg_Type /= MSG_SERVICE_ACCEPT then
                           Set_Error (S, "Expected SSH_MSG_SERVICE_ACCEPT");
                           E.Kind := Evt_Error;
                           return;
                        end if;
                        Send_Userauth (S);
                        if S.Auth_Mode = Auth_FIDO2_Ed25519 then
                           S.Phase := Phase_Wait_SK_Sign;
                           E.Kind := Evt_Need_SK_Sign;
                           return;
                        elsif S.Auth_Mode = Auth_External_Ed25519 then
                           S.Phase := Phase_Wait_External_Sign;
                           E.Kind := Evt_Need_External_Sign;
                           return;
                        else
                           S.Phase := Phase_Wait_Userauth;
                        end if;

                     when Phase_Wait_Auth_Choice | Phase_Wait_SK_Sign | Phase_Wait_External_Sign =>
                        --  Waiting for caller to submit credentials or finish
                        --  external signing (hwkey.svc FIDO2 or ssh-sign.app).
                        null;

                     when Phase_Wait_Userauth =>
                        if Msg_Type = MSG_USERAUTH_SUCCESS then
                           --  Wipe credentials immediately after authentication!
                           S.Password := [others => ' '];
                           S.Password_Len := 0;
                           S.Ed25519_SK := [others => 0];
      S.External_To_Sign := [others => 0];
      S.External_To_Sign_Len := 0;
                           S.SK_Challenge := [others => 0];
                           S.Phase := Phase_Ready;
                           E.Kind := Evt_Connected;
                           return;
                        elsif Msg_Type = MSG_USERAUTH_FAILURE then
                           declare
                              M_Off, M_Len : N32;
                           begin
                              Get_Slice (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, M_Off, M_Len);
                              S.Auth_Methods := [others => ' '];
                              S.Auth_Meth_Len := 0;
                              if not R.Error and then M_Len > 0 then
                                 declare
                                    Take : constant Natural :=
                                      Natural'Min (Natural (M_Len), S.Auth_Methods'Length);
                                 begin
                                    for K in 0 .. Take - 1 loop
                                       S.Auth_Methods (K + 1) :=
                                         Character'Val (S.Pkt_Buf (M_Off + N32 (K)));
                                    end loop;
                                    S.Auth_Meth_Len := Take;
                                 end;
                              end if;
                           end;
                           if S.Auth_Mode = Auth_Interactive then
                              S.Phase := Phase_Wait_Auth_Choice;
                              E.Kind := Evt_Need_Auth;
                              return;
                           end if;
                           if S.Auth_Meth_Len > 0 then
                              Set_Error
                                (S,
                                 "SSH auth rejected (server accepts: "
                                 & S.Auth_Methods (1 .. S.Auth_Meth_Len) & ")");
                           else
                              Set_Error (S, "SSH authentication rejected");
                           end if;
                           if S.Interactive_Auth then
                              --  Keep session alive so user can retry password/key!
                              S.Phase := Phase_Wait_Auth_Choice;
                           end if;
                           E.Kind := Evt_Auth_Failed;
                           return;
                        end if;

                     when Phase_Ready =>
                        case Msg_Type is
                           when MSG_CHANNEL_OPEN_CONFIRMATION =>
                              declare
                                 Recip, Sender, Init_Win, Max_Pkt : Unsigned_32;
                              begin
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Recip);
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Sender);
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Init_Win);
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Max_Pkt);
                                 if not R.Error and then Recip < Unsigned_32 (Max_Channels) then
                                    declare
                                       Slot : constant Channel_Slot := Channel_Slot (Recip);
                                    begin
                                       S.Channels (Slot).Remote_ID := Sender;
                                       S.Channels (Slot).Remote_Window := Init_Win;
                                       S.Channels (Slot).Remote_Max_Pkt :=
                                         Unsigned_32'Min (Max_Pkt, Max_Channel_Packet);
                                       if S.Channels (Slot).Kind in Chan_Shell | Chan_Exec then
                                          Send_Channel_PTY_Req (S, Slot);
                                       elsif S.Channels (Slot).Kind in Chan_SFTP | Chan_Exec_Raw then
                                          Send_Channel_Start_Action (S, Slot);
                                       else
                                          S.Channels (Slot).Phase := Ch_Open;
                                          E := (Kind => Evt_Channel_Open, Channel => Slot, others => <>);
                                          return;
                                       end if;
                                    end;
                                 end if;
                              end;

                           when MSG_CHANNEL_OPEN_FAILURE =>
                              declare
                                 Recip : Unsigned_32;
                              begin
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Recip);
                                 if not R.Error and then Recip < Unsigned_32 (Max_Channels) then
                                    declare
                                       Slot : constant Channel_Slot := Channel_Slot (Recip);
                                    begin
                                       S.Channels (Slot).Kind := Chan_Free;
                                       S.Channels (Slot).Phase := Ch_Closed;
                                       E := (Kind => Evt_Channel_Close, Channel => Slot, others => <>);
                                       return;
                                    end;
                                 end if;
                              end;

                           when MSG_CHANNEL_SUCCESS =>
                              declare
                                 Recip : Unsigned_32;
                              begin
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Recip);
                                 if not R.Error and then Recip < Unsigned_32 (Max_Channels) then
                                    declare
                                       Slot : constant Channel_Slot := Channel_Slot (Recip);
                                    begin
                                       if S.Channels (Slot).Phase = Ch_Requesting_PTY then
                                          Send_Channel_Start_Action (S, Slot);
                                       elsif S.Channels (Slot).Phase = Ch_Starting_Subsys then
                                          S.Channels (Slot).Phase := Ch_Open;
                                          E := (Kind => Evt_Channel_Open, Channel => Slot, others => <>);
                                          return;
                                       end if;
                                    end;
                                 end if;
                              end;

                           when MSG_CHANNEL_WINDOW_ADJUST =>
                              declare
                                 Recip, Add_Bytes : Unsigned_32;
                              begin
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Recip);
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Add_Bytes);
                                 if not R.Error and then Recip < Unsigned_32 (Max_Channels) then
                                    declare
                                       Slot : constant Channel_Slot := Channel_Slot (Recip);
                                    begin
                                       if Unsigned_32'Last - S.Channels (Slot).Remote_Window >= Add_Bytes then
                                          S.Channels (Slot).Remote_Window :=
                                            S.Channels (Slot).Remote_Window + Add_Bytes;
                                       end if;
                                    end;
                                 end if;
                              end;

                           when MSG_CHANNEL_DATA | MSG_CHANNEL_EXTENDED_DATA =>
                              declare
                                 Recip, Ext_Type : Unsigned_32;
                                 D_Off, D_Len    : N32;
                              begin
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Recip);
                                 if Msg_Type = MSG_CHANNEL_EXTENDED_DATA then
                                    Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Ext_Type);
                                    pragma Unreferenced (Ext_Type);
                                 end if;
                                 Get_Slice (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, D_Off, D_Len);
                                 if not R.Error and then Recip < Unsigned_32 (Max_Channels) then
                                    declare
                                       Slot : constant Channel_Slot := Channel_Slot (Recip);
                                    begin
                                       for I in N32 range 0 .. D_Len - 1 loop
                                          S.Event_Data (I) := S.Pkt_Buf (D_Off + I);
                                       end loop;
                                       --  Replenish local receive window automatically!
                                       if S.Channels (Slot).Local_Window >= Unsigned_32 (D_Len) then
                                          S.Channels (Slot).Local_Window :=
                                            S.Channels (Slot).Local_Window - Unsigned_32 (D_Len);
                                       else
                                          S.Channels (Slot).Local_Window := 0;
                                       end if;
                                       if S.Channels (Slot).Local_Window < Initial_Window / 2 then
                                          declare
                                             Refill : constant Unsigned_32 :=
                                               Initial_Window - S.Channels (Slot).Local_Window;
                                             WPkt   : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
                                             WW     : Writer;
                                          begin
                                             Put_Byte (WPkt, WW, MSG_CHANNEL_WINDOW_ADJUST);
                                             Put_U32 (WPkt, WW, S.Channels (Slot).Remote_ID);
                                             Put_U32 (WPkt, WW, Refill);
                                             Queue_Packet (S, WPkt, WW.Pos);
                                             S.Channels (Slot).Local_Window := Initial_Window;
                                          end;
                                       end if;
                                       E := (Kind     => Evt_Channel_Data,
                                             Channel  => Slot,
                                             Data_Len => D_Len,
                                             others   => <>);
                                       return;
                                    end;
                                 end if;
                              end;

                           when MSG_CHANNEL_EOF =>
                              declare
                                 Recip : Unsigned_32;
                              begin
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Recip);
                                 if not R.Error and then Recip < Unsigned_32 (Max_Channels) then
                                    declare
                                       Slot : constant Channel_Slot := Channel_Slot (Recip);
                                    begin
                                       S.Channels (Slot).EOF_Received := True;
                                       E := (Kind => Evt_Channel_EOF, Channel => Slot, others => <>);
                                       return;
                                    end;
                                 end if;
                              end;

                           when MSG_CHANNEL_CLOSE =>
                              declare
                                 Recip : Unsigned_32;
                              begin
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Recip);
                                 if not R.Error and then Recip < Unsigned_32 (Max_Channels) then
                                    declare
                                       Slot : constant Channel_Slot := Channel_Slot (Recip);
                                       Exit_S : constant Integer := S.Channels (Slot).Exit_Status;
                                    begin
                                       if S.Channels (Slot).Phase /= Ch_Closed then
                                          declare
                                             CPkt : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
                                             CW   : Writer;
                                          begin
                                             Put_Byte (CPkt, CW, MSG_CHANNEL_CLOSE);
                                             Put_U32 (CPkt, CW, S.Channels (Slot).Remote_ID);
                                             Queue_Packet (S, CPkt, CW.Pos);
                                          end;
                                       end if;
                                       S.Channels (Slot).Kind := Chan_Free;
                                       S.Channels (Slot).Phase := Ch_Closed;
                                       E := (Kind => Evt_Channel_Close, Channel => Slot,
                                             Exit_Status => Exit_S, others => <>);
                                       return;
                                    end;
                                 end if;
                              end;

                           when MSG_CHANNEL_REQUEST =>
                              declare
                                 Recip          : Unsigned_32;
                                 Req_Off, R_Len : N32;
                                 Want_Reply     : Byte;
                                 Code           : Unsigned_32;
                              begin
                                 Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Recip);
                                 Get_Slice (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Req_Off, R_Len);
                                 Get_Byte (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Want_Reply);
                                 pragma Unreferenced (Want_Reply);
                                 if not R.Error and then Recip < Unsigned_32 (Max_Channels)
                                   and then R_Len = 11  --  "exit-status"
                                 then
                                    Get_U32 (S.Pkt_Buf (0 .. Max_Packet_Bytes - 1), R, Code);
                                    if not R.Error then
                                       S.Channels (Channel_Slot (Recip)).Exit_Status := Integer (Code);
                                    end if;
                                 end if;
                              end;

                           when others =>
                              null;
                        end case;

                     when others =>
                        return;
                  end case;
               end if;
            end;
         end;
      end loop;
   end Poll_Event;

   function Alloc_Channel (S : in out Session) return Channel_Ref is
   begin
      for I in Channel_Slot loop
         if S.Channels (I).Kind = Chan_Free then
            S.Channels (I) := (Local_ID => Unsigned_32 (I),
                               Local_Window => Initial_Window,
                               others => <>);
            return I;
         end if;
      end loop;
      return No_Channel;
   end Alloc_Channel;

   procedure Send_Session_Open (S : in out Session; Slot : Channel_Slot) is
      Pkt : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
      W   : Writer;
   begin
      Put_Byte (Pkt, W, MSG_CHANNEL_OPEN);
      Put_String (Pkt, W, "session");
      Put_U32 (Pkt, W, Unsigned_32 (Slot));
      Put_U32 (Pkt, W, Initial_Window);
      Put_U32 (Pkt, W, Max_Channel_Packet);
      Queue_Packet (S, Pkt, W.Pos);
      S.Channels (Slot).Phase := Ch_Opening;
   end Send_Session_Open;

   procedure Open_Shell
     (S       : in out Session;
      Cols    : in     Positive;
      Rows    : in     Positive;
      Channel : out    Channel_Ref)
   is
   begin
      Channel := No_Channel;
      if S.Phase /= Phase_Ready then return; end if;
      Channel := Alloc_Channel (S);
      if Channel = No_Channel then return; end if;
      S.Channels (Channel).Kind := Chan_Shell;
      S.Channels (Channel).PTY_Cols := Cols;
      S.Channels (Channel).PTY_Rows := Rows;
      Send_Session_Open (S, Channel);
   end Open_Shell;

   procedure Open_Exec_PTY
     (S       : in out Session;
      Command : in     String;
      Cols    : in     Positive;
      Rows    : in     Positive;
      Channel : out    Channel_Ref)
   is
      CL : constant Natural := Natural'Min (Command'Length, Max_Command_Bytes);
   begin
      Channel := No_Channel;
      if S.Phase /= Phase_Ready then return; end if;
      Channel := Alloc_Channel (S);
      if Channel = No_Channel then return; end if;
      S.Channels (Channel).Kind := Chan_Exec;
      S.Channels (Channel).PTY_Cols := Cols;
      S.Channels (Channel).PTY_Rows := Rows;
      S.Channels (Channel).Command (1 .. CL) := Command (Command'First .. Command'First + CL - 1);
      S.Channels (Channel).Command_Len := CL;
      Send_Session_Open (S, Channel);
   end Open_Exec_PTY;

   procedure Open_Exec_Raw
     (S       : in out Session;
      Command : in     String;
      Channel : out    Channel_Ref)
   is
      N : constant Natural := Natural'Min (Command'Length, Max_Command_Bytes);
   begin
      Channel := No_Channel;
      if S.Phase /= Phase_Ready or else N = 0 then return; end if;
      Channel := Alloc_Channel (S);
      if Channel = No_Channel then return; end if;
      S.Channels (Channel).Kind := Chan_Exec_Raw;
      S.Channels (Channel).Command := [others => ' '];
      S.Channels (Channel).Command (1 .. N) := Command (Command'First .. Command'First + N - 1);
      S.Channels (Channel).Command_Len := N;
      Send_Session_Open (S, Channel_Slot (Channel));
   end Open_Exec_Raw;

   procedure Open_SFTP
     (S       : in out Session;
      Channel : out    Channel_Ref)
   is
   begin
      Channel := No_Channel;
      if S.Phase /= Phase_Ready then return; end if;
      Channel := Alloc_Channel (S);
      if Channel = No_Channel then return; end if;
      S.Channels (Channel).Kind := Chan_SFTP;
      Send_Session_Open (S, Channel);
   end Open_SFTP;

   procedure Open_Direct_TCPIP
     (S           : in out Session;
      Target_Host : in     String;
      Target_Port : in     Unsigned_16;
      Channel     : out    Channel_Ref)
   is
      Pkt : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
      W   : Writer;
   begin
      Channel := No_Channel;
      if S.Phase /= Phase_Ready then return; end if;
      Channel := Alloc_Channel (S);
      if Channel = No_Channel then return; end if;
      S.Channels (Channel).Kind := Chan_Direct_TCPIP;
      Put_Byte (Pkt, W, MSG_CHANNEL_OPEN);
      Put_String (Pkt, W, "direct-tcpip");
      Put_U32 (Pkt, W, Unsigned_32 (Channel));
      Put_U32 (Pkt, W, Initial_Window);
      Put_U32 (Pkt, W, Max_Channel_Packet);
      Put_String (Pkt, W, Target_Host);
      Put_U32 (Pkt, W, Unsigned_32 (Target_Port));
      Put_String (Pkt, W, "127.0.0.1");
      Put_U32 (Pkt, W, 0);
      Queue_Packet (S, Pkt, W.Pos);
      S.Channels (Channel).Phase := Ch_Opening;
   end Open_Direct_TCPIP;

   procedure Send_Channel_Data
     (S       : in out Session;
      Channel : in     Channel_Slot;
      Data    : in     Byte_Seq;
      OK      : out    Boolean)
   is
      Pos : N32 := Data'First;
      Rem_N : N32 := Data'Length;
   begin
      OK := False;
      if S.Phase /= Phase_Ready or else S.Channels (Channel).Phase /= Ch_Open then
         return;
      end if;
      while Rem_N > 0 loop
         declare
            Chunk : constant N32 :=
              N32'Min (Rem_N, N32 (Unsigned_32'Min (S.Channels (Channel).Remote_Max_Pkt, 32_000)));
            Pkt   : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
            W     : Writer;
         begin
            Put_Byte (Pkt, W, MSG_CHANNEL_DATA);
            Put_U32 (Pkt, W, S.Channels (Channel).Remote_ID);
            Put_Bytes (Pkt, W, Data (Pos .. Pos + Chunk - 1));
            Queue_Packet (S, Pkt, W.Pos);
            if S.Channels (Channel).Remote_Window >= Unsigned_32 (Chunk) then
               S.Channels (Channel).Remote_Window :=
                 S.Channels (Channel).Remote_Window - Unsigned_32 (Chunk);
            else
               S.Channels (Channel).Remote_Window := 0;
            end if;
            Pos := Pos + Chunk;
            Rem_N := Rem_N - Chunk;
         end;
      end loop;
      OK := True;
   end Send_Channel_Data;

   procedure Resize_PTY
     (S       : in out Session;
      Channel : in     Channel_Slot;
      Cols    : in     Positive;
      Rows    : in     Positive)
   is
      Pkt : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
      W   : Writer;
   begin
      if S.Phase /= Phase_Ready or else S.Channels (Channel).Phase /= Ch_Open then
         return;
      end if;
      S.Channels (Channel).PTY_Cols := Cols;
      S.Channels (Channel).PTY_Rows := Rows;
      Put_Byte (Pkt, W, MSG_CHANNEL_REQUEST);
      Put_U32 (Pkt, W, S.Channels (Channel).Remote_ID);
      Put_String (Pkt, W, "window-change");
      Put_Bool (Pkt, W, False);
      Put_U32 (Pkt, W, Unsigned_32 (Cols));
      Put_U32 (Pkt, W, Unsigned_32 (Rows));
      Put_U32 (Pkt, W, 0);
      Put_U32 (Pkt, W, 0);
      Queue_Packet (S, Pkt, W.Pos);
   end Resize_PTY;

   procedure Send_Channel_EOF
     (S       : in out Session;
      Channel : in     Channel_Slot)
   is
      Pkt : Byte_Seq (0 .. 31) := [others => 0];
      W   : Writer;
   begin
      if S.Phase /= Phase_Ready or else S.Channels (Channel).Phase /= Ch_Open then
         return;
      end if;
      Put_Byte (Pkt, W, MSG_CHANNEL_EOF);
      Put_U32 (Pkt, W, S.Channels (Channel).Remote_ID);
      Queue_Packet (S, Pkt, W.Pos);
   end Send_Channel_EOF;

   procedure Close_Channel
     (S       : in out Session;
      Channel : in     Channel_Slot)
   is
      Pkt : Byte_Seq (0 .. Max_Packet_Bytes - 1) := [others => 0];
      W   : Writer;
   begin
      if S.Channels (Channel).Kind = Chan_Free then return; end if;
      if S.Phase = Phase_Ready and then S.Channels (Channel).Phase /= Ch_Closed then
         Put_Byte (Pkt, W, MSG_CHANNEL_CLOSE);
         Put_U32 (Pkt, W, S.Channels (Channel).Remote_ID);
         Queue_Packet (S, Pkt, W.Pos);
      end if;
      S.Channels (Channel).Kind := Chan_Free;
      S.Channels (Channel).Phase := Ch_Closed;
   end Close_Channel;

   procedure Shutdown (S : in out Session) is
   begin
      Clear_Cipher (S.C2S_Cipher);
      Clear_Cipher (S.S2C_Cipher);
      SSH_KEX.Sanitize (S.KEX);
      SSH_KEX.Sanitize (S.Pending_Keys);
      S.Password := [others => ' '];
      S.Password_Len := 0;
      S.Ed25519_SK := [others => 0];
      S.External_To_Sign := [others => 0];
      S.External_To_Sign_Len := 0;
      S.Session_ID := [others => 0];
      S.Phase := Phase_Closed;
   end Shutdown;

end SSH_Session;
