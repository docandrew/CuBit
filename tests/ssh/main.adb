------------------------------------------------------------------------------
--  CuBit SSH-2 + SFTP v3 Hosted Unit Tests & Real OpenSSH Interop Harness
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Streams; use type Ada.Streams.Stream_Element_Offset;
with Ada.Text_IO; use Ada.Text_IO;
with GNAT.Sockets;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with SPARKTLS.RBG;
with SSH_Wire; use SSH_Wire;
with SSH_KEX;
with SSH_SFTP;
with SSH_Session; use type SSH_Session.Event_Kind;
with CuSSH_SFTP_Client; use type CuSSH_SFTP_Client.SFTP_Event_Kind;
with CuSSH_Tmux_CC; use type CuSSH_Tmux_CC.CC_Event_Kind;

procedure Main is

   procedure Assert (Cond : Boolean; Msg : String) is
   begin
      if not Cond then
         Put_Line ("FAIL: " & Msg);
         raise Program_Error with Msg;
      end if;
   end Assert;

   function Hex_Val (C : Character) return Byte is
   begin
      if C in '0' .. '9' then
         return Byte (Character'Pos (C) - Character'Pos ('0'));
      elsif C in 'a' .. 'f' then
         return Byte (10 + Character'Pos (C) - Character'Pos ('a'));
      elsif C in 'A' .. 'F' then
         return Byte (10 + Character'Pos (C) - Character'Pos ('A'));
      else
         raise Constraint_Error;
      end if;
   end Hex_Val;

   procedure Parse_Hex (S : String; Out_Bytes : out Byte_Seq) is
   begin
      Assert (S'Length = Natural (Out_Bytes'Length) * 2, "hex length mismatch");
      for I in Out_Bytes'Range loop
         declare
            Idx : constant Positive := S'First + Natural (I - Out_Bytes'First) * 2;
         begin
            Out_Bytes (I) := Shift_Left (Hex_Val (S (Idx)), 4) or Hex_Val (S (Idx + 1));
         end;
      end loop;
   end Parse_Hex;

   procedure Test_KEXINIT_Negotiation is
      Server_Buf : Byte_Seq (0 .. 1023) := [others => 0];
      W          : Writer;
      Cookie     : constant Bytes_16 := [others => 16#42#];
      Neg        : Negotiated_Algorithms;

      procedure Build_Server_KEX
        (KEX, HK, Ciph : String;
         Len : out N32)
      is
      begin
         W := (Pos => 0, Overflow => False);
         Put_Byte (Server_Buf, W, MSG_KEXINIT);
         Put_Raw (Server_Buf, W, Cookie);
         Put_String (Server_Buf, W, KEX);
         Put_String (Server_Buf, W, HK);
         Put_String (Server_Buf, W, Ciph);
         Put_String (Server_Buf, W, Ciph);
         Put_String (Server_Buf, W, "hmac-sha2-256");
         Put_String (Server_Buf, W, "hmac-sha2-256");
         Put_String (Server_Buf, W, "none");
         Put_String (Server_Buf, W, "none");
         Put_String (Server_Buf, W, "");
         Put_String (Server_Buf, W, "");
         Put_Bool (Server_Buf, W, False);
         Put_U32 (Server_Buf, W, 0);
         Assert (not W.Overflow, "server kexinit build");
         Len := W.Pos;
      end Build_Server_KEX;

      SLen : N32;
      Client_Buf : Byte_Seq (0 .. 1023);
      CLen       : N32;
   begin
      Build_KEXINIT (Cookie, Client_Buf, CLen);
      Assert (CLen > 64 and then Client_Buf (0) = MSG_KEXINIT, "Build_KEXINIT");

      --  1) Prefer PQC mlkem768nistp256-sha256 + P-384 host key + AES-256-GCM
      Build_Server_KEX
        ("curve25519-sha256,mlkem768nistp256-sha256,ecdh-sha2-nistp384",
         "rsa-sha2-512,ssh-ed25519,ecdsa-sha2-nistp384",
         "chacha20-poly1305@openssh.com,aes256-gcm@openssh.com,aes128-gcm@openssh.com",
         SLen);
      Negotiate_KEXINIT (Server_Buf, SLen, Neg);
      Assert (Neg.Valid, "PQC neg valid");
      Assert (Neg.KEX = KEX_MLKEM768_P256_SHA256, "PQC ML-KEM selected first");
      Assert (Neg.Host_Key = HK_ECDSA_P384, "P-384 host key preferred over Ed25519");
      Assert (Neg.Cipher_C2S = Cipher_AES256_GCM and then Neg.Cipher_S2C = Cipher_AES256_GCM,
              "AES-256-GCM preferred over ChaCha20");

      --  2) Fallback to P-384 + Ed25519 when server lacks PQC
      Build_Server_KEX
        ("ecdh-sha2-nistp256,ecdh-sha2-nistp384",
         "ssh-ed25519",
         "aes128-gcm@openssh.com",
         SLen);
      Negotiate_KEXINIT (Server_Buf, SLen, Neg);
      Assert (Neg.Valid, "P-384 neg valid");
      Assert (Neg.KEX = KEX_ECDH_P384_SHA384, "P-384 selected over P-256");
      Assert (Neg.Host_Key = HK_ED25519, "Ed25519 selected");
      Assert (Neg.Cipher_C2S = Cipher_AES128_GCM, "AES-128-GCM selected");

      --  3) Reject non-FIPS-only server (only ChaCha20)
      Build_Server_KEX
        ("ecdh-sha2-nistp384",
         "ssh-ed25519",
         "chacha20-poly1305@openssh.com",
         SLen);
      Negotiate_KEXINIT (Server_Buf, SLen, Neg);
      Assert (not Neg.Valid, "Reject non-FIPS ChaCha20-only server");

      Put_Line ("PASS: Test_KEXINIT_Negotiation");
   end Test_KEXINIT_Negotiation;

   procedure Test_Packet_Framing_And_AES_GCM is
      TX_Cipher : Cipher_State;
      RX_Cipher : Cipher_State;
      Key       : constant Bytes_32 := [for I in Bytes_32'Range => Byte (I + 1)];
      IV        : constant Bytes_12 := [for I in Bytes_12'Range => Byte (16#A0# + I)];
      Pad       : constant Bytes_16 := [for I in Bytes_16'Range => Byte (16#55# + I)];

      Payload   : Byte_Seq (0 .. 127) := [others => 0];
      Pkt       : Byte_Seq (0 .. 511) := [others => 0];
      Out_Pay   : Byte_Seq (0 .. 511) := [others => 0];
      Pkt_Len   : N32;
      Consumed  : N32;
      Out_Len   : N32;
      OK        : Boolean;
      Status    : Parse_Status;
   begin
      for I in 0 .. N32 (49) loop
         Payload (I) := Byte ((I * 7 + 13) mod 256);
      end loop;

      --  Plaintext round-trip
      Build_Packet (TX_Cipher, Payload, 50, Pad, Pkt, Pkt_Len, OK);
      Assert (OK and then Pkt_Len > 54, "plaintext Build_Packet");
      Parse_Packet (RX_Cipher, Pkt, Pkt_Len, Consumed, Out_Pay, Out_Len, Status);
      Assert (Status = Packet_Ready and then Consumed = Pkt_Len and then Out_Len = 50,
              "plaintext Parse_Packet");
      for I in 0 .. N32 (49) loop
         Assert (Out_Pay (I) = Payload (I), "plaintext payload match");
      end loop;

      --  AES-256-GCM round-trip across 5 packets (checks IV counter increment)
      Activate_Cipher (TX_Cipher, Cipher_AES256_GCM, Key, IV);
      Activate_Cipher (RX_Cipher, Cipher_AES256_GCM, Key, IV);
      for N in 1 .. 5 loop
         Payload (0) := Byte (N);
         Build_Packet (TX_Cipher, Payload, 50, Pad, Pkt, Pkt_Len, OK);
         Assert (OK, "GCM Build_Packet");
         Parse_Packet (RX_Cipher, Pkt, Pkt_Len, Consumed, Out_Pay, Out_Len, Status);
         Assert (Status = Packet_Ready and then Consumed = Pkt_Len and then Out_Len = 50,
                 "GCM Parse_Packet");
         Assert (Out_Pay (0) = Byte (N) and then Out_Pay (49) = Payload (49), "GCM payload match");
      end loop;

      --  Tamper detection
      Build_Packet (TX_Cipher, Payload, 50, Pad, Pkt, Pkt_Len, OK);
      Assert (OK, "GCM tamper Build_Packet");
      Pkt (Pkt_Len - 1) := Pkt (Pkt_Len - 1) xor 16#01#;
      Parse_Packet (RX_Cipher, Pkt, Pkt_Len, Consumed, Out_Pay, Out_Len, Status);
      Assert (Status = Auth_Failed, "GCM tamper rejected");

      Clear_Cipher (TX_Cipher);
      Clear_Cipher (RX_Cipher);
      Put_Line ("PASS: Test_Packet_Framing_And_AES_GCM");
   end Test_Packet_Framing_And_AES_GCM;

   procedure Test_SFTP_Codec is
      Buf   : Byte_Seq (0 .. 1023) := [others => 0];
      Len   : N32;
      R     : Reader;
      Attrs : SSH_SFTP.File_Attrs;
      W     : Writer;
      PType : Byte;
      PktL  : Unsigned_32;
      Req   : Unsigned_32;
      P1    : N32;
      L1    : N32;
   begin
      SSH_SFTP.Build_Init (Buf, Len);
      Assert (Len = 9, "SFTP INIT length");
      R := (Pos => 0, Limit => Len, Error => False);
      Get_U32 (Buf, R, PktL);
      Get_Byte (Buf, R, PType);
      Get_U32 (Buf, R, Req);
      Assert (PktL = 5 and then PType = SSH_SFTP.FXP_INIT and then Req = 3, "SFTP INIT wire");

      SSH_SFTP.Build_Path_Request (SSH_SFTP.FXP_STAT, 42, "/etc/hosts", Buf, Len);
      R := (Pos => 0, Limit => Len, Error => False);
      Get_U32 (Buf, R, PktL);
      Get_Byte (Buf, R, PType);
      Get_U32 (Buf, R, Req);
      Get_Slice (Buf, R, P1, L1);
      Assert (not R.Error and then PType = SSH_SFTP.FXP_STAT and then Req = 42 and then L1 = 10,
              "SFTP STAT wire");

      --  Build synthetic File_Attrs and parse it back
      W := (Pos => 0, Overflow => False);
      Put_U32 (Buf, W, SSH_SFTP.ATTR_SIZE or SSH_SFTP.ATTR_PERMISSIONS or SSH_SFTP.ATTR_ACMODTIME);
      Put_U64 (Buf, W, 123_456);
      Put_U32 (Buf, W, SSH_SFTP.S_IFREG or 8#644#);
      Put_U32 (Buf, W, 1_700_000_001);
      Put_U32 (Buf, W, 1_700_000_002);
      R := (Pos => 0, Limit => W.Pos, Error => False);
      SSH_SFTP.Parse_Attrs (Buf, R, Attrs);
      Assert (not R.Error, "Parse_Attrs no error");
      Assert (Attrs.Has_Size and then Attrs.Size = 123_456, "Parse_Attrs size");
      Assert (SSH_SFTP.Is_Regular_File (Attrs), "Parse_Attrs S_IFREG");
      Assert (Attrs.Has_Times and then Attrs.Mtime = 1_700_000_002, "Parse_Attrs mtime");

      Put_Line ("PASS: Test_SFTP_Codec");
   end Test_SFTP_Codec;

   procedure Test_Tmux_CC is
      P      : CuSSH_Tmux_CC.Parser;
      Evt    : CuSSH_Tmux_CC.CC_Event;
      Ready  : Boolean;
      Line1  : constant String := "%output %3 hello\033[32mworld\015\012" & ASCII.LF;
      Line2  : constant String := "%window-renamed @2 build-box" & ASCII.LF;
      Got1   : Boolean := False;
      Got2   : Boolean := False;
      Cmd    : Byte_Seq (0 .. 255);
      Cmd_L  : N32;
      Exp    : constant String := "send-keys -H -t %3 1b 5b 41" & ASCII.LF;
   begin
      CuSSH_Tmux_CC.Initialize (P);
      for C of Line1 loop
         CuSSH_Tmux_CC.Feed_Byte (P, Byte (Character'Pos (C)), Evt, Ready);
         if Ready then
            Assert (Evt.Kind = CuSSH_Tmux_CC.CC_Output and then Evt.Pane_ID = 3, "tmux %output pane");
            Assert (Evt.Output_Len = 17, "tmux %output unescaped len");
            Assert (P.Output (5) = 27 and then P.Output (15) = 13 and then P.Output (16) = 10,
                    "tmux octal unescape ESC/CR/LF");
            Got1 := True;
         end if;
      end loop;
      Assert (Got1, "tmux %output parsed");

      for C of Line2 loop
         CuSSH_Tmux_CC.Feed_Byte (P, Byte (Character'Pos (C)), Evt, Ready);
         if Ready then
            Assert (Evt.Kind = CuSSH_Tmux_CC.CC_Window_Renamed and then Evt.Window_ID = 2,
                    "tmux %window-renamed");
            Assert (Evt.Name (1 .. Evt.Name_Len) = "build-box", "tmux window name");
            Got2 := True;
         end if;
      end loop;
      Assert (Got2, "tmux %window-renamed parsed");

      CuSSH_Tmux_CC.Encode_Send_Keys_Hex (3, [0 => 16#1B#, 1 => 16#5B#, 2 => 16#41#], Cmd, Cmd_L);
      Assert (Natural (Cmd_L) = Exp'Length, "send-keys -H length");
      for I in Exp'Range loop
         Assert (Cmd (N32 (I - Exp'First)) = Byte (Character'Pos (Exp (I))), "send-keys -H text");
      end loop;

      CuSSH_Tmux_CC.Shutdown (P);
      Put_Line ("PASS: Test_Tmux_CC");
   end Test_Tmux_CC;

   procedure Run_Live_Interop
     (Host       : String;
      Port       : GNAT.Sockets.Port_Type;
      Username   : String;
      Auth_Kind  : String;
      Secret_Arg : String;
      Work_Dir   : String)
   is
      use GNAT.Sockets;
      Sock    : Socket_Type;
      Addr    : Sock_Addr_Type;
      S       : SSH_Session.Session;
      Evt     : SSH_Session.Event;

      Shell_Ch : SSH_Session.Channel_Ref := SSH_Session.No_Channel;
      SFTP_Ch  : SSH_Session.Channel_Ref := SSH_Session.No_Channel;
      SFTP2_Ch : SSH_Session.Channel_Ref := SSH_Session.No_Channel;
      Client2  : CuSSH_SFTP_Client.Client;
      RT_Stage : Natural := 0;
      RT_Done  : Boolean := False;
      Shell_OK : Boolean := False;
      SFTP_OK  : Boolean := False;
      Shell_Sent : Boolean := False;
      Shell_Got_Marker : Boolean := False;
      SFTP_Stage : Natural := 0;
      SFTP_Buf   : Byte_Seq (0 .. 65_535) := [others => 0];
      SFTP_Len   : N32 := 0;
      Dir_Handle : SSH_SFTP.SFTP_Handle;
      File_Handle : SSH_SFTP.SFTP_Handle;
      SFTP_Done  : Boolean := False;
      Shell_Text : String (1 .. 8192) := [others => ' '];
      Shell_TLen : Natural := 0;

      procedure Flush_TX is
         Out_Buf : Byte_Seq (0 .. 16_383);
         Taken   : N32;
         Stream  : Ada.Streams.Stream_Element_Array (1 .. 16_384);
         Last    : Ada.Streams.Stream_Element_Offset;
      begin
         while SSH_Session.Has_TX (S) loop
            SSH_Session.Take_TX (S, Out_Buf, Taken);
            exit when Taken = 0;
            declare
               Sent : N32 := 0;
            begin
               while Sent < Taken loop
                  declare
                     N : constant N32 := Taken - Sent;
                  begin
                     for I in 0 .. N - 1 loop
                        Stream (Ada.Streams.Stream_Element_Offset (I + 1)) :=
                          Ada.Streams.Stream_Element (Out_Buf (Sent + I));
                     end loop;
                     Send_Socket
                       (Sock,
                        Stream (1 .. Ada.Streams.Stream_Element_Offset (N)),
                        Last);
                     Assert (Last >= 1, "Send_Socket failed");
                     Sent := Sent + N32 (Last);
                  end;
               end loop;
            end;
         end loop;
      end Flush_TX;

      procedure Send_SFTP_Packet (Pkt : Byte_Seq; Len : N32) is
         OK : Boolean;
      begin
         SSH_Session.Send_Channel_Data
           (S, SSH_Session.Channel_Slot (SFTP_Ch), Pkt (0 .. Len - 1), OK);
         Assert (OK, "Send_SFTP_Packet");
      end Send_SFTP_Packet;

      procedure Advance_SFTP is
         Out_Pkt : Byte_Seq (0 .. 4095) := [others => 0];
         Out_Len : N32;
      begin
         loop
            exit when SFTP_Len < 4;
            declare
               R    : Reader := (Pos => 0, Limit => SFTP_Len, Error => False);
               PLen : Unsigned_32;
               Need : N32;
            begin
               Get_U32 (SFTP_Buf, R, PLen);
               exit when PLen = 0 or else PLen > 60_000;
               Need := 4 + N32 (PLen);
               exit when SFTP_Len < Need;

               declare
                  PR    : Reader := (Pos => 4, Limit => Need, Error => False);
                  PType : Byte;
                  Val   : Unsigned_32;
               begin
                  Get_Byte (SFTP_Buf, PR, PType);
                  Get_U32 (SFTP_Buf, PR, Val);
                  if SFTP_Stage = 1 and then PType = SSH_SFTP.FXP_VERSION then
                     Put_Line ("  [SFTP] FXP_VERSION=" & Unsigned_32'Image (Val));
                     SSH_SFTP.Build_Path_Request
                       (SSH_SFTP.FXP_REALPATH, 1, Work_Dir, Out_Pkt, Out_Len);
                     Send_SFTP_Packet (Out_Pkt, Out_Len);
                     SFTP_Stage := 2;
                  elsif SFTP_Stage = 2 and then PType = SSH_SFTP.FXP_NAME then
                     Put_Line ("  [SFTP] REALPATH OK");
                     SSH_SFTP.Build_Path_Request
                       (SSH_SFTP.FXP_OPENDIR, 2, Work_Dir, Out_Pkt, Out_Len);
                     Send_SFTP_Packet (Out_Pkt, Out_Len);
                     SFTP_Stage := 3;
                  elsif SFTP_Stage = 3 and then PType = SSH_SFTP.FXP_HANDLE then
                     declare
                        HF, HL : N32;
                     begin
                        Get_Slice (SFTP_Buf, PR, HF, HL);
                        Assert (not PR.Error and then HL <= SSH_SFTP.Max_Handle_Bytes, "dir handle");
                        Dir_Handle.Len := HL;
                        for I in 0 .. HL - 1 loop
                           Dir_Handle.Bytes (I) := SFTP_Buf (HF + I);
                        end loop;
                        Put_Line ("  [SFTP] OPENDIR handle len=" & N32'Image (HL));
                        SSH_SFTP.Build_Readdir (3, Dir_Handle, Out_Pkt, Out_Len);
                        Send_SFTP_Packet (Out_Pkt, Out_Len);
                        SFTP_Stage := 4;
                     end;
                  elsif SFTP_Stage = 4 and then PType = SSH_SFTP.FXP_NAME then
                     declare
                        Cnt : Unsigned_32;
                     begin
                        Get_U32 (SFTP_Buf, PR, Cnt);
                        Put_Line ("  [SFTP] READDIR entries=" & Unsigned_32'Image (Cnt));
                        SSH_SFTP.Build_Close (4, Dir_Handle, Out_Pkt, Out_Len);
                        Send_SFTP_Packet (Out_Pkt, Out_Len);
                        --  Also open a test file for write
                        SSH_SFTP.Build_Open
                          (5, Work_Dir & "/cussh_test.txt",
                           SSH_SFTP.FXF_WRITE or SSH_SFTP.FXF_CREAT or SSH_SFTP.FXF_TRUNC,
                           Out_Pkt, Out_Len);
                        Send_SFTP_Packet (Out_Pkt, Out_Len);
                        SFTP_Stage := 5;
                     end;
                  elsif SFTP_Stage = 5 and then PType = SSH_SFTP.FXP_HANDLE then
                     declare
                        HF, HL : N32;
                        Msg    : constant String := "Hello from CuBit SPARK SSH+SFTP!";
                        Data   : Byte_Seq (0 .. N32 (Msg'Length) - 1);
                     begin
                        Get_Slice (SFTP_Buf, PR, HF, HL);
                        Assert (not PR.Error and then HL <= SSH_SFTP.Max_Handle_Bytes, "file handle");
                        File_Handle.Len := HL;
                        for I in 0 .. HL - 1 loop
                           File_Handle.Bytes (I) := SFTP_Buf (HF + I);
                        end loop;
                        for I in Msg'Range loop
                           Data (N32 (I - Msg'First)) := Byte (Character'Pos (Msg (I)));
                        end loop;
                        SSH_SFTP.Build_Write (6, File_Handle, 0, Data, Out_Pkt, Out_Len);
                        Send_SFTP_Packet (Out_Pkt, Out_Len);
                        SSH_SFTP.Build_Close (7, File_Handle, Out_Pkt, Out_Len);
                        Send_SFTP_Packet (Out_Pkt, Out_Len);
                        SSH_SFTP.Build_Path_Request
                          (SSH_SFTP.FXP_STAT, 8, Work_Dir & "/cussh_test.txt", Out_Pkt, Out_Len);
                        Send_SFTP_Packet (Out_Pkt, Out_Len);
                        SFTP_Stage := 6;
                     end;
                  elsif SFTP_Stage = 6 and then PType = SSH_SFTP.FXP_ATTRS then
                     declare
                        A : SSH_SFTP.File_Attrs;
                     begin
                        SSH_SFTP.Parse_Attrs (SFTP_Buf, PR, A);
                        Assert (not PR.Error and then A.Has_Size and then A.Size = 32,
                                "SFTP STAT written file size = 32");
                        Assert (SSH_SFTP.Is_Regular_File (A), "SFTP STAT regular file");
                        Put_Line ("  [SFTP] WRITE+CLOSE+STAT verified (32 bytes, S_IFREG)!");
                        SFTP_Done := True;
                     end;
                  end if;
               end;

               declare
                  Rem_N : constant N32 := SFTP_Len - Need;
               begin
                  for I in 0 .. Rem_N - 1 loop
                     SFTP_Buf (I) := SFTP_Buf (Need + I);
                  end loop;
                  SFTP_Len := Rem_N;
               end;
            end;
         end loop;
      end Advance_SFTP;

      R_Set    : Socket_Set_Type;
      W_Set    : Socket_Set_Type;
      Sel_Stat : Selector_Status;
      Selector : Selector_Type;
      In_Raw   : Ada.Streams.Stream_Element_Array (1 .. 16_384);
      In_Last  : Ada.Streams.Stream_Element_Offset;
      In_Bytes : Byte_Seq (0 .. 16_383);
      Acc      : N32;
      Iters    : Natural := 0;
   begin
      Put_Line ("Connecting to " & Host & ":" & Port'Image & " as " & Username & "...");
      if Auth_Kind = "ed25519" then
         declare
            Seed : Bytes_32;
            PK   : Bytes_32;
            SK   : Bytes_64;
         begin
            Parse_Hex (Secret_Arg, Seed);
            SSH_KEX.Ed25519_Keypair_From_Seed (Seed, PK, SK);
            SSH_Session.Initialize_Ed25519 (S, Username, PK, SK);
         end;
      else
         SSH_Session.Initialize_Password (S, Username, Secret_Arg);
      end if;

      Create_Socket (Sock);
      Addr.Addr := Inet_Addr (Host);
      Addr.Port := Port;
      Connect_Socket (Sock, Addr);
      Create_Selector (Selector);

      SSH_Session.Set_Host_Name (S, Host);
      SSH_Session.Start (S);
      Flush_TX;

      while not (Shell_Got_Marker and then SFTP_Done and then RT_Done) and then Iters < 500 loop
         Iters := Iters + 1;
         Empty (R_Set);
         Empty (W_Set);
         Set (R_Set, Sock);
         Check_Selector (Selector, R_Set, W_Set, Sel_Stat, 0.25);

         if Sel_Stat = Completed and then Is_Set (R_Set, Sock) then
            Receive_Socket (Sock, In_Raw, In_Last);
            exit when In_Last = 0;
            for I in 1 .. In_Last loop
               In_Bytes (N32 (I - 1)) := Byte (In_Raw (I));
            end loop;
            SSH_Session.Feed_RX (S, In_Bytes (0 .. N32 (In_Last) - 1), Acc);
         end if;

         loop
            SSH_Session.Poll_Event (S, Evt);
            exit when Evt.Kind = SSH_Session.Evt_None;

            case Evt.Kind is
               when SSH_Session.Evt_Need_Host_Key =>
                  SSH_Session.Complete_Host_Key_Approval (S, True);

               when SSH_Session.Evt_Connected =>
                  Put_Line
                    ("  [SSH] Connected! KEX=" & S.Negotiated.KEX'Image &
                     " HK=" & S.Negotiated.Host_Key'Image &
                     " Cipher=" & S.Negotiated.Cipher_C2S'Image);
                  SSH_Session.Open_Shell (S, 80, 24, Shell_Ch);
                  SSH_Session.Open_SFTP (S, SFTP_Ch);
                  SSH_Session.Open_SFTP (S, SFTP2_Ch);
                  Assert (Shell_Ch /= SSH_Session.No_Channel and then SFTP_Ch /= SSH_Session.No_Channel
                          and then SFTP2_Ch /= SSH_Session.No_Channel,
                          "Open multiplexed Shell + SFTP channels");

               when SSH_Session.Evt_Channel_Open =>
                  if Evt.Channel = Shell_Ch then
                     Put_Line ("  [SSH] Multiplexed PTY Shell channel open!");
                     Shell_OK := True;
                     if not Shell_Sent then
                        declare
                           Cmd : constant String := "echo CUBIT_SSH_MULTIPLEX_OK" & ASCII.LF;
                           B   : Byte_Seq (0 .. N32 (Cmd'Length) - 1);
                           OK  : Boolean;
                        begin
                           for I in Cmd'Range loop
                              B (N32 (I - Cmd'First)) := Byte (Character'Pos (Cmd (I)));
                           end loop;
                           SSH_Session.Send_Channel_Data
                             (S, SSH_Session.Channel_Slot (Shell_Ch), B, OK);
                           Assert (OK, "send shell command");
                           Shell_Sent := True;
                        end;
                     end if;
                  elsif Evt.Channel = SFTP_Ch then
                     Put_Line ("  [SSH] Multiplexed SFTP v3 channel open!");
                     SFTP_OK := True;
                     declare
                        Init_Pkt : Byte_Seq (0 .. 63);
                        Init_Len : N32;
                     begin
                        SSH_SFTP.Build_Init (Init_Pkt, Init_Len);
                        Send_SFTP_Packet (Init_Pkt, Init_Len);
                        SFTP_Stage := 1;
                     end;
                  elsif Evt.Channel = SFTP2_Ch then
                     CuSSH_SFTP_Client.Start (Client2, S, SSH_Session.Channel_Slot (SFTP2_Ch));
                  end if;

               when SSH_Session.Evt_Channel_Data =>
                  if Evt.Channel = Shell_Ch then
                     for I in 0 .. Evt.Data_Len - 1 loop
                        if Shell_TLen < Shell_Text'Last then
                           Shell_TLen := Shell_TLen + 1;
                           Shell_Text (Shell_TLen) :=
                             Character'Val (Natural (S.Event_Data (I)));
                        end if;
                     end loop;
                     --  Check for echoed marker in shell output
                     declare
                        Marker : constant String := "CUBIT_SSH_MULTIPLEX_OK";
                     begin
                        if Shell_TLen >= Marker'Length then
                           for P in 1 .. Shell_TLen - Marker'Length + 1 loop
                              if Shell_Text (P .. P + Marker'Length - 1) = Marker then
                                 --  Wait until we see it twice (echo + command output)
                                 for Q in P + Marker'Length .. Shell_TLen - Marker'Length + 1 loop
                                    if Shell_Text (Q .. Q + Marker'Length - 1) = Marker then
                                       if not Shell_Got_Marker then
                                          Put_Line ("  [SHELL] Received command output marker!");
                                          Shell_Got_Marker := True;
                                       end if;
                                       exit;
                                    end if;
                                 end loop;
                                 exit;
                              end if;
                           end loop;
                        end if;
                     end;
                  elsif Evt.Channel = SFTP_Ch then
                     for I in 0 .. Evt.Data_Len - 1 loop
                        if SFTP_Len < SFTP_Buf'Length then
                           SFTP_Buf (SFTP_Len) := S.Event_Data (I);
                           SFTP_Len := SFTP_Len + 1;
                        end if;
                     end loop;
                     Advance_SFTP;
                  elsif Evt.Channel = SFTP2_Ch then
                     CuSSH_SFTP_Client.Feed_Data (Client2, S.Event_Data (0 .. Evt.Data_Len - 1));
                     loop
                        declare
                           SE : CuSSH_SFTP_Client.SFTP_Event;
                           OK : Boolean;
                        begin
                           CuSSH_SFTP_Client.Poll_Event (Client2, S, SE);
                           exit when SE.Kind = CuSSH_SFTP_Client.SE_None;
                           case SE.Kind is
                              when CuSSH_SFTP_Client.SE_Ready =>
                                 RT_Stage := 1;
                                 CuSSH_SFTP_Client.Request_Download
                                   (Client2, S, Work_Dir & "/hello.txt", True, OK);
                                 Assert (OK, "Client2 download 1");
                              when CuSSH_SFTP_Client.SE_Download_Done =>
                                 Put_Line ("  [Client2] DL stage=" & RT_Stage'Image
                                           & " len=" & SE.Data_Len'Image);
                                 Assert (SE.Data_Len = 14,
                                         "Client2 download len=14, got" & SE.Data_Len'Image);
                                 if RT_Stage = 1 then
                                    RT_Stage := 2;
                                    declare
                                       Copy : Byte_Seq (0 .. SE.Data_Len - 1);
                                    begin
                                       for I in Copy'Range loop
                                          Copy (I) := Client2.Xfer_Buf (I);
                                       end loop;
                                       CuSSH_SFTP_Client.Request_Upload_Atomic
                                         (Client2, S, Work_Dir & "/hello.txt", Copy, OK);
                                    end;
                                    Assert (OK, "Client2 upload 1");
                                 elsif RT_Stage = 3 then
                                    RT_Stage := 4;
                                    declare
                                       Copy : Byte_Seq (0 .. SE.Data_Len - 1);
                                    begin
                                       for I in Copy'Range loop
                                          Copy (I) := Client2.Xfer_Buf (I);
                                       end loop;
                                       CuSSH_SFTP_Client.Request_Upload_Atomic
                                         (Client2, S, Work_Dir & "/hello.txt", Copy, OK);
                                    end;
                                    Assert (OK, "Client2 upload 2");
                                 end if;
                              when CuSSH_SFTP_Client.SE_Upload_Done =>
                                 Put_Line ("  [Client2] UL stage=" & RT_Stage'Image
                                           & " len=" & SE.Data_Len'Image);
                                 if RT_Stage = 2 then
                                    RT_Stage := 3;
                                    CuSSH_SFTP_Client.Request_Download
                                      (Client2, S, Work_Dir & "/hello.txt", True, OK);
                                    Assert (OK, "Client2 download 2");
                                 elsif RT_Stage = 4 then
                                    RT_Done := True;
                                 end if;
                              when CuSSH_SFTP_Client.SE_Error =>
                                 Assert (False, "Client2 error: " & SE.Detail (1 .. SE.Detail_Len));
                              when others =>
                                 null;
                           end case;
                        end;
                     end loop;
                  end if;

               when SSH_Session.Evt_Auth_Failed =>
                  Assert (False, "SSH auth failed");

               when SSH_Session.Evt_Error =>
                  Assert (False, "SSH error: " & SSH_Session.Error_Text (S));

               when others =>
                  null;
            end case;
         end loop;

         Flush_TX;
      end loop;

      Assert (Shell_OK and then SFTP_OK, "Both channels opened");
      Assert (Shell_Got_Marker, "Shell executed command over multiplexed channel");
      Assert (SFTP_Done and then RT_Done, "SFTP + CuSSH_SFTP_Client round-trip succeeded");
      CuSSH_SFTP_Client.Shutdown (Client2);

      SSH_Session.Shutdown (S);
      Close_Selector (Selector);
      Close_Socket (Sock);
      Put_Line ("PASS: Live OpenSSH Interop (Multiplexed PTY Shell + SFTP v3 over single FIPS/PQC connection)");
   end Run_Live_Interop;

   RBG_OK : Boolean;
begin
   SPARKTLS.RBG.Init (RBG_OK);
   Assert (RBG_OK, "SPARKTLS.RBG.Init");

   if Ada.Command_Line.Argument_Count >= 6
     and then Ada.Command_Line.Argument (1) = "--connect"
   then
      Run_Live_Interop
        (Host       => Ada.Command_Line.Argument (2),
         Port       => GNAT.Sockets.Port_Type'Value (Ada.Command_Line.Argument (3)),
         Username   => Ada.Command_Line.Argument (4),
         Auth_Kind  => Ada.Command_Line.Argument (5),
         Secret_Arg => Ada.Command_Line.Argument (6),
         Work_Dir   => (if Ada.Command_Line.Argument_Count >= 7
                        then Ada.Command_Line.Argument (7)
                        else "/tmp"));
   else
      Test_KEXINIT_Negotiation;
      Test_Packet_Framing_And_AES_GCM;
      Test_SFTP_Codec;
      Test_Tmux_CC;
      Put_Line ("ALL SSH UNIT TESTS PASSED");
   end if;
end Main;
