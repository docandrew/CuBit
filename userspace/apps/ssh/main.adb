------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native CuBit FIPS 140-3 & Post-Quantum ML-KEM-768 SSH-2 / SFTP v3 CLI.
--
--  @description
--  Usage:
--    ssh.app <host> <port> <user> <password|ed25519> <secret> exec <command>
--    ssh.app <host> <port> <user> <password|ed25519> <secret> sftp-ls <dir>
--    ssh.app <host> <port> <user> <password|ed25519> <secret> sftp-get <remote> <local>
--    ssh.app <host> <port> <user> <password|ed25519> <secret> sftp-put <local> <remote>
--    ssh.app <host> <port> <user> <password|ed25519> <secret> self-test <remote_dir>
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Handles.Services;
with CuBit.Login_Helper_Client;
with CuBit.Login_Helper_Protocol;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Net_Channel_Layout;
with CuBit.Net_Channels;
with SPARKNaCl; use SPARKNaCl;
with SPARKTLS.RBG;
with SSH_Wire; use SSH_Wire;
with SSH_KEX;
with SSH_SFTP;
with SSH_Session;
with Startup;

procedure Main is
   package NC  renames CuBit.Net_Channels;
   package NCL renames CuBit.Net_Channel_Layout;
   package FS  renames CuBit.Filesystems;
   package LHC renames CuBit.Login_Helper_Client;
   package LHP renames CuBit.Login_Helper_Protocol;
   use type SSH_Session.Event_Kind;
   use type FS.Open_Options;
   use type LHP.Login_Outcome;

   Ring_Size : constant := 32_768;

   procedure Say (Msg : String) is
   begin
      debugPrint ("ssh.app: " & Msg & ASCII.LF);
   end Say;

   function Hex_Nibble (C : Character) return Byte is
   begin
      if C in '0' .. '9' then
         return Byte (Character'Pos (C) - Character'Pos ('0'));
      elsif C in 'a' .. 'f' then
         return Byte (10 + Character'Pos (C) - Character'Pos ('a'));
      elsif C in 'A' .. 'F' then
         return Byte (10 + Character'Pos (C) - Character'Pos ('A'));
      end if;
      return 0;
   end Hex_Nibble;

   procedure Parse_Hex (S : String; Out_B : out Byte_Seq; OK : out Boolean) is
   begin
      Out_B := [others => 0];
      OK := S'Length = Natural (Out_B'Length) * 2;
      if not OK then
         return;
      end if;
      for I in Out_B'Range loop
         declare
            P : constant Positive := S'First + Natural (I - Out_B'First) * 2;
         begin
            Out_B (I) := Shift_Left (Hex_Nibble (S (P)), 4) or Hex_Nibble (S (P + 1));
         end;
      end loop;
   end Parse_Hex;

   function KEX_Name (K : KEX_Algo) return String is
     (case K is
         when KEX_MLKEM768_P256_SHA256 => "mlkem768nistp256-sha256",
         when KEX_ECDH_P384_SHA384     => "ecdh-sha2-nistp384",
         when KEX_ECDH_P256_SHA256     => "ecdh-sha2-nistp256",
         when KEX_None                 => "none");

   function HK_Name (H : Host_Key_Algo) return String is
     (case H is
         when HK_ECDSA_P384 => "ecdsa-sha2-nistp384",
         when HK_ED25519    => "ssh-ed25519",
         when HK_ECDSA_P256 => "ecdsa-sha2-nistp256",
         when HK_None       => "none");

   function Cipher_Name (C : Cipher_Algo) return String is
     (case C is
         when Cipher_AES256_GCM => "aes256-gcm@openssh.com",
         when Cipher_AES128_GCM => "aes128-gcm@openssh.com",
         when Cipher_None       => "none");

   procedure Save_Local_File (Path : String; Data : Byte_Seq; OK : out Boolean) is
      Loan : CuBit.Memory_Loans.Buffer;
      L_OK : Boolean;
      Req  : Message;
      Lbl  : Unsigned_32;
      FD   : FS.File_Handle;
      Ign  : Unsigned_32;
      pragma Unreferenced (Ign);
   begin
      OK := False;
      if not Startup.Filesystem.Present or else Path'Length = 0 or else Data'Length > 262_144 then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (64, Loan, L_OK);
      if not L_OK then return; end if;

      declare
         View : String (1 .. Path'Length) with Import, Address => Loan.Base;
      begin
         View := Path;
      end;
      Req := FS.Open_Request (Path'Length, FS.OPEN_WRITE_ONLY or FS.OPEN_CREATE or FS.OPEN_TRUNCATE);
      Req.tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Filesystem.Value, Req, Loan, Writable => False, Deadline => Wait_Forever);
      if Req.tag.label /= FS.REPLY_OK then
         return;
      end if;
      FD := FS.File_Handle (Req.words (0));

      if Data'Length > 0 then
         declare
            View : Byte_Seq (0 .. Data'Length - 1) with Import, Address => Loan.Base;
         begin
            for I in N32 range 0 .. Data'Length - 1 loop
               View (I) := Data (Data'First + I);
            end loop;
         end;
         Req := FS.Write_Request (FD, Unsigned_64 (Data'Length));
         Req.tag := CuBit.Memory_Loans.Call_Lending
           (Startup.Filesystem.Value, Req, Loan, Writable => False, Deadline => Wait_Forever);
         Lbl := Req.tag.label;
      else
         Lbl := FS.REPLY_OK;
      end if;
      Req := FS.Flush_Request (FD);
      Ign := capCall (Startup.Filesystem.Value, Req, Wait_Forever).label;
      Req := FS.Close_Request (FD);
      Ign := capCall (Startup.Filesystem.Value, Req, Wait_Forever).label;
      OK := Lbl = FS.REPLY_OK;
   end Save_Local_File;

   procedure Load_Local_File
     (Path    : String;
      Out_Buf : out Byte_Seq;
      Out_Len : out N32;
      OK      : out Boolean)
   is
      Loan  : CuBit.Memory_Loans.Buffer;
      L_OK  : Boolean;
      Req   : Message;
      FD    : FS.File_Handle;
      Ign   : Unsigned_32;
      pragma Unreferenced (Ign);
      Max_N : constant N32 := N32'Min (Out_Buf'Length, 262_144);
   begin
      Out_Len := 0;
      OK := False;
      if not Startup.Filesystem.Present or else Path'Length = 0 then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (64, Loan, L_OK);
      if not L_OK then return; end if;

      declare
         View : String (1 .. Path'Length) with Import, Address => Loan.Base;
      begin
         View := Path;
      end;
      Req := FS.Open_Request (Path'Length, FS.OPEN_READ_ONLY);
      Req.tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Filesystem.Value, Req, Loan, Writable => False, Deadline => Wait_Forever);
      if Req.tag.label /= FS.REPLY_OK then return; end if;
      FD := FS.File_Handle (Req.words (0));

      Req := FS.Read_Request (FD, Unsigned_64 (Max_N));
      Req.tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Filesystem.Value, Req, Loan, Writable => True, Deadline => Wait_Forever);
      if Req.tag.label = FS.REPLY_OK then
         declare
            Got : constant N32 := N32'Min (N32 (Req.words (0)), Max_N);
         begin
            if Got > 0 then
               declare
                  View : Byte_Seq (0 .. Got - 1) with Import, Address => Loan.Base;
               begin
                  for I in N32 range 0 .. Got - 1 loop
                     Out_Buf (Out_Buf'First + I) := View (I);
                  end loop;
               end;
            end if;
            Out_Len := Got;
            OK := True;
         end;
      end if;
      Req := FS.Close_Request (FD);
      Ign := capCall (Startup.Filesystem.Value, Req, Wait_Forever).label;
   end Load_Local_File;

   procedure Run_Client
     (Host, Port_Str, User, Auth_Mode, Secret, Op, Arg1, Arg2 : String)
   is
      type Session_Access is access SSH_Session.Session;
      Arena     : NC.Arena;
      Stream    : NC.Stream;
      Net_EP    : constant CuBit.Handles.Endpoint := Startup.Network;
      Arena_OK  : Boolean := False;
      Opened    : Boolean := False;
      S_Ptr     : constant Session_Access := new SSH_Session.Session;
      S         : SSH_Session.Session renames S_Ptr.all;
      Evt       : SSH_Session.Event;

      Exec_Ch   : SSH_Session.Channel_Ref := SSH_Session.No_Channel;
      SFTP_Ch   : SSH_Session.Channel_Ref := SSH_Session.No_Channel;
      Exec_Done : Boolean := (Op /= "exec" and then Op /= "self-test");
      SFTP_Done : Boolean := (Op = "exec");
      SFTP_OK   : Boolean := (Op = "exec");
      SFTP_Stg  : Natural := 0;

      type Big_Buf is new Byte_Seq (0 .. 262_143);
      type Big_Access is access Big_Buf;
      SFTP_RX   : constant Big_Access := new Big_Buf'(others => 0);
      SFTP_Len  : N32 := 0;
      Xfer_Buf  : constant Big_Access := new Big_Buf'(others => 0);
      Xfer_Len  : N32 := 0;
      Xfer_Off  : N32 := 0;
      Dir_H     : SSH_SFTP.SFTP_Handle;
      File_H    : SSH_SFTP.SFTP_Handle;

      Exec_Out  : String (1 .. 8192) := [others => ' '];
      Exec_OLen : Natural := 0;
      Success   : Boolean := False;
      Deadline  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 20_000;

      procedure Flush_TX is
         Chunk : Byte_Seq (0 .. 16_383);
         Taken : N32;
         Put_N : Natural;
      begin
         while SSH_Session.Has_TX (S) loop
            SSH_Session.Take_TX (S, Chunk, Taken);
            exit when Taken = 0;
            declare
               Sent : Natural := 0;
            begin
               while Sent < Natural (Taken) loop
                  NC.Write (Stream, Chunk (N32 (Sent))'Address, Natural (Taken) - Sent, Put_N);
                  if Put_N = 0 then
                     declare
                        Rdy : Boolean;
                     begin
                        NC.Await (Stream, Net_EP, NCL.Want_Writable, CuBit.Monotonic.Milliseconds + 500, Rdy);
                        exit when not Rdy;
                     end;
                  else
                     Sent := Sent + Put_N;
                  end if;
               end loop;
            end;
         end loop;
      end Flush_TX;

      procedure Send_SFTP (Pkt : Byte_Seq; Len : N32) is
         OK : Boolean;
      begin
         SSH_Session.Send_Channel_Data
           (S, SSH_Session.Channel_Slot (SFTP_Ch), Pkt (Pkt'First .. Pkt'First + Len - 1), OK);
         pragma Unreferenced (OK);
      end Send_SFTP;

      procedure Advance_SFTP is
         Out_Pkt : Byte_Seq (0 .. 18_431) := [others => 0];
         Out_Len : N32;
      begin
         loop
            exit when SFTP_Len < 4;
            declare
               HR   : Reader := (Pos => 0, Limit => SFTP_Len, Error => False);
               PLen : Unsigned_32;
               Need : N32;
            begin
               Get_U32 (Byte_Seq (SFTP_RX.all), HR, PLen);
               exit when HR.Error or else PLen = 0 or else PLen > 128_000;
               Need := 4 + N32 (PLen);
               exit when SFTP_Len < Need;

               declare
                  PR    : Reader := (Pos => 4, Limit => Need, Error => False);
                  PType : Byte;
                  Val   : Unsigned_32;
               begin
                  Get_Byte (Byte_Seq (SFTP_RX.all), PR, PType);
                  Get_U32 (Byte_Seq (SFTP_RX.all), PR, Val);

                  if SFTP_Stg = 1 and then PType = SSH_SFTP.FXP_VERSION then
                     if Op = "sftp-ls" or else Op = "self-test" then
                        SSH_SFTP.Build_Path_Request (SSH_SFTP.FXP_OPENDIR, 2, Arg1, Out_Pkt, Out_Len);
                        Send_SFTP (Out_Pkt, Out_Len);
                        SFTP_Stg := 2;
                     elsif Op = "sftp-get" then
                        SSH_SFTP.Build_Open (2, Arg1, SSH_SFTP.FXF_READ, Out_Pkt, Out_Len);
                        Send_SFTP (Out_Pkt, Out_Len);
                        SFTP_Stg := 10;
                     elsif Op = "sftp-put" then
                        declare
                           OK : Boolean;
                        begin
                           Load_Local_File (Arg1, Byte_Seq (Xfer_Buf.all), Xfer_Len, OK);
                           if not OK then
                              Say ("FAIL: could not read local file " & Arg1);
                              SFTP_Done := True;
                           else
                              SSH_SFTP.Build_Open
                                (2, Arg2 & ".cussh-tmp",
                                 SSH_SFTP.FXF_WRITE or SSH_SFTP.FXF_CREAT or SSH_SFTP.FXF_TRUNC,
                                 Out_Pkt, Out_Len);
                              Send_SFTP (Out_Pkt, Out_Len);
                              SFTP_Stg := 20;
                           end if;
                        end;
                     end if;

                  elsif SFTP_Stg = 2 and then PType = SSH_SFTP.FXP_HANDLE then
                     declare
                        HF, HL : N32;
                     begin
                        Get_Slice (Byte_Seq (SFTP_RX.all), PR, HF, HL);
                        Dir_H.Len := N32'Min (HL, SSH_SFTP.Max_Handle_Bytes);
                        for I in N32 range 0 .. Dir_H.Len - 1 loop
                           Dir_H.Bytes (I) := SFTP_RX (HF + I);
                        end loop;
                        SSH_SFTP.Build_Readdir (3, Dir_H, Out_Pkt, Out_Len);
                        Send_SFTP (Out_Pkt, Out_Len);
                        SFTP_Stg := 3;
                     end;

                  elsif SFTP_Stg = 3 and then PType = SSH_SFTP.FXP_NAME then
                     declare
                        Cnt      : Unsigned_32;
                        NF, NL   : N32;
                        LF, LL   : N32;
                        Attrs    : SSH_SFTP.File_Attrs;
                     begin
                        Get_U32 (Byte_Seq (SFTP_RX.all), PR, Cnt);
                        for K in 1 .. Natural'Min (Natural (Cnt), 128) loop
                           pragma Unreferenced (K);
                           Get_Slice (Byte_Seq (SFTP_RX.all), PR, NF, NL);
                           Get_Slice (Byte_Seq (SFTP_RX.all), PR, LF, LL);
                           SSH_SFTP.Parse_Attrs (Byte_Seq (SFTP_RX.all), PR, Attrs);
                           exit when PR.Error;
                           if Op = "sftp-ls" and then NL > 0 then
                              declare
                                 Nm : String (1 .. Natural (NL));
                              begin
                                 for I in 0 .. Natural (NL) - 1 loop
                                    Nm (1 + I) := Character'Val (Natural (SFTP_RX (NF + N32 (I))));
                                 end loop;
                                 debugPrint (Nm & ASCII.LF);
                              end;
                           end if;
                        end loop;
                        SSH_SFTP.Build_Close (4, Dir_H, Out_Pkt, Out_Len);
                        Send_SFTP (Out_Pkt, Out_Len);
                        if Op = "sftp-ls" then
                           Success := True;
                           SFTP_Done := True;
                        else
                           --  self-test: also write + close + stat a file over SFTP!
                           SSH_SFTP.Build_Open
                             (5, Arg1 & "/cubit_kvm_sftp.txt",
                              SSH_SFTP.FXF_WRITE or SSH_SFTP.FXF_CREAT or SSH_SFTP.FXF_TRUNC,
                              Out_Pkt, Out_Len);
                           Send_SFTP (Out_Pkt, Out_Len);
                           SFTP_Stg := 4;
                        end if;
                     end;

                  elsif SFTP_Stg = 4 and then PType = SSH_SFTP.FXP_HANDLE then
                     declare
                        HF, HL : N32;
                        Msg    : constant String := "CuBit KVM PQC SSH+SFTP PASS!";
                        Data   : Byte_Seq (0 .. N32 (Msg'Length) - 1);
                     begin
                        Get_Slice (Byte_Seq (SFTP_RX.all), PR, HF, HL);
                        File_H.Len := N32'Min (HL, SSH_SFTP.Max_Handle_Bytes);
                        for I in N32 range 0 .. File_H.Len - 1 loop
                           File_H.Bytes (I) := SFTP_RX (HF + I);
                        end loop;
                        for I in Msg'Range loop
                           Data (N32 (I - Msg'First)) := Byte (Character'Pos (Msg (I)));
                        end loop;
                        SSH_SFTP.Build_Write (6, File_H, 0, Data, Out_Pkt, Out_Len);
                        Send_SFTP (Out_Pkt, Out_Len);
                        SSH_SFTP.Build_Close (7, File_H, Out_Pkt, Out_Len);
                        Send_SFTP (Out_Pkt, Out_Len);
                        SSH_SFTP.Build_Path_Request
                          (SSH_SFTP.FXP_STAT, 8, Arg1 & "/cubit_kvm_sftp.txt", Out_Pkt, Out_Len);
                        Send_SFTP (Out_Pkt, Out_Len);
                        SFTP_Stg := 5;
                     end;

                  elsif SFTP_Stg = 5 and then PType = SSH_SFTP.FXP_ATTRS then
                     declare
                        A : SSH_SFTP.File_Attrs;
                     begin
                        SSH_SFTP.Parse_Attrs (Byte_Seq (SFTP_RX.all), PR, A);
                        if not PR.Error and then A.Has_Size and then A.Size = 28
                          and then SSH_SFTP.Is_Regular_File (A)
                        then
                           Say ("SFTP OPENDIR+READDIR+WRITE+CLOSE+STAT PASS");
                           SFTP_OK := True;
                           SFTP_Done := True;
                        end if;
                     end;

                  elsif SFTP_Stg = 10 and then PType = SSH_SFTP.FXP_HANDLE then
                     declare
                        HF, HL : N32;
                     begin
                        Get_Slice (Byte_Seq (SFTP_RX.all), PR, HF, HL);
                        File_H.Len := N32'Min (HL, SSH_SFTP.Max_Handle_Bytes);
                        for I in N32 range 0 .. File_H.Len - 1 loop
                           File_H.Bytes (I) := SFTP_RX (HF + I);
                        end loop;
                        Xfer_Len := 0;
                        SSH_SFTP.Build_Read (3, File_H, 0, 16_384, Out_Pkt, Out_Len);
                        Send_SFTP (Out_Pkt, Out_Len);
                        SFTP_Stg := 11;
                     end;

                  elsif SFTP_Stg = 11 and then PType = SSH_SFTP.FXP_DATA then
                     declare
                        DF, DL : N32;
                     begin
                        Get_Slice (Byte_Seq (SFTP_RX.all), PR, DF, DL);
                        for I in N32 range 0 .. DL - 1 loop
                           exit when Xfer_Len >= 262_144;
                           Xfer_Buf (Xfer_Len) := SFTP_RX (DF + I);
                           Xfer_Len := Xfer_Len + 1;
                        end loop;
                        if DL > 0 and then Xfer_Len < 262_144 then
                           SSH_SFTP.Build_Read (4, File_H, Unsigned_64 (Xfer_Len), 16_384, Out_Pkt, Out_Len);
                           Send_SFTP (Out_Pkt, Out_Len);
                        else
                           SSH_SFTP.Build_Close (5, File_H, Out_Pkt, Out_Len);
                           Send_SFTP (Out_Pkt, Out_Len);
                           Save_Local_File (Arg2, Byte_Seq (Xfer_Buf (0 .. Xfer_Len - 1)), Success);
                           SFTP_Done := True;
                        end if;
                     end;

                  elsif SFTP_Stg = 11 and then PType = SSH_SFTP.FXP_STATUS then
                     SSH_SFTP.Build_Close (5, File_H, Out_Pkt, Out_Len);
                     Send_SFTP (Out_Pkt, Out_Len);
                     Save_Local_File (Arg2, Byte_Seq (Xfer_Buf (0 .. Xfer_Len - 1)), Success);
                     SFTP_Done := True;

                  elsif SFTP_Stg = 20 and then PType = SSH_SFTP.FXP_HANDLE then
                     declare
                        HF, HL : N32;
                     begin
                        Get_Slice (Byte_Seq (SFTP_RX.all), PR, HF, HL);
                        File_H.Len := N32'Min (HL, SSH_SFTP.Max_Handle_Bytes);
                        for I in N32 range 0 .. File_H.Len - 1 loop
                           File_H.Bytes (I) := SFTP_RX (HF + I);
                        end loop;
                        Xfer_Off := 0;
                        if Xfer_Len > 0 then
                           declare
                              Chunk : constant N32 := N32'Min (16_384, Xfer_Len);
                           begin
                              SSH_SFTP.Build_Write
                                (3, File_H, 0, Byte_Seq (Xfer_Buf (0 .. Chunk - 1)), Out_Pkt, Out_Len);
                              Send_SFTP (Out_Pkt, Out_Len);
                              Xfer_Off := Chunk;
                              SFTP_Stg := 21;
                           end;
                        else
                           SSH_SFTP.Build_Close (4, File_H, Out_Pkt, Out_Len);
                           Send_SFTP (Out_Pkt, Out_Len);
                           SFTP_Stg := 22;
                        end if;
                     end;

                  elsif SFTP_Stg = 21 and then PType = SSH_SFTP.FXP_STATUS then
                     if Xfer_Off < Xfer_Len then
                        declare
                           Chunk : constant N32 := N32'Min (16_384, Xfer_Len - Xfer_Off);
                           Slice : Byte_Seq (0 .. Chunk - 1);
                        begin
                           for I in N32 range 0 .. Chunk - 1 loop
                              Slice (I) := Xfer_Buf (Xfer_Off + I);
                           end loop;
                           SSH_SFTP.Build_Write
                             (3, File_H, Unsigned_64 (Xfer_Off), Slice, Out_Pkt, Out_Len);
                           Send_SFTP (Out_Pkt, Out_Len);
                           Xfer_Off := Xfer_Off + Chunk;
                        end;
                     else
                        SSH_SFTP.Build_Close (4, File_H, Out_Pkt, Out_Len);
                        Send_SFTP (Out_Pkt, Out_Len);
                        SFTP_Stg := 22;
                     end if;

                  elsif SFTP_Stg = 22 and then PType = SSH_SFTP.FXP_STATUS then
                     SSH_SFTP.Build_Rename (5, Arg2 & ".cussh-tmp", Arg2, Out_Pkt, Out_Len);
                     Send_SFTP (Out_Pkt, Out_Len);
                     SFTP_Stg := 23;

                  elsif SFTP_Stg = 23 and then PType = SSH_SFTP.FXP_STATUS then
                     Success := True;
                     SFTP_Done := True;
                  end if;
               end;

               declare
                  Rem_N : constant N32 := SFTP_Len - Need;
               begin
                  for I in N32 range 0 .. Rem_N - 1 loop
                     SFTP_RX (I) := SFTP_RX (Need + I);
                  end loop;
                  SFTP_Len := Rem_N;
               end;
            end;
         end loop;
      end Advance_SFTP;

      RX_Buf : Byte_Seq (0 .. 16_383);
      Got    : Natural;
      Acc    : N32;
      Ready  : Boolean;
   begin
      if Auth_Mode = "ed25519" then
         declare
            Seed  : Bytes_32;
            PK    : Bytes_32;
            SK    : Bytes_64;
            H_OK  : Boolean;
         begin
            Parse_Hex (Secret, Seed, H_OK);
            if not H_OK then
               Say ("FAIL: invalid 64-hex Ed25519 seed");
               Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
               return;
            end if;
            SSH_KEX.Ed25519_Keypair_From_Seed (Seed, PK, SK);
            SSH_Session.Initialize_Ed25519 (S, User, PK, SK);
         end;
      elsif Auth_Mode = "secret-ed25519" then
         declare
            PK_Raw  : LHC.SSH_Public_Key_Bytes := [others => 0];
            PK      : Bytes_32 := [others => 0];
            Outcome : LHP.Login_Outcome := LHP.Helper_Unavailable;
         begin
            if not Startup.Procmgr.Present then
               Say ("FAIL: procmgr capability unavailable for secret-ed25519");
               Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
               return;
            end if;
            LHC.SSH_Get_Public_Key
              (Procmgr_EP  => CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value),
               Secret_Name => Secret,
               Public_Key  => PK_Raw,
               Outcome     => Outcome);
            if Outcome /= LHP.Authenticated then
               Say ("FAIL: ssh-sign get-public-key failed (" & LHP.Outcome_Name (Outcome) & ")");
               Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
               return;
            end if;
            for I in 0 .. 31 loop
               PK (N32 (I)) := Byte (PK_Raw (I));
            end loop;
            SSH_Session.Initialize_External_Ed25519 (S, User, PK);
         end;
      else
         SSH_Session.Initialize_Password (S, User, Secret);
      end if;
      SSH_Session.Set_Host_Name (S, Host);

      NC.Create_Arena (Arena, Net_EP, Ring_Size, Ring_Size, 1, Arena_OK);
      if not Arena_OK then
         Say ("FAIL: Create_Arena failed");
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
         return;
      end if;
      NC.Prepare (Stream, Arena, 0, 0, Net_EP);
      NC.Open (Stream, Net_EP, "@net:tcp:" & Host & ":" & Port_Str, Deadline, Opened);
      if not Opened then
         Say ("FAIL: TCP connect failed to " & Host & ":" & Port_Str);
         Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
         return;
      end if;

      SSH_Session.Start (S);
      Flush_TX;

      while not (Exec_Done and then SFTP_Done)
        and then CuBit.Monotonic.Milliseconds < Deadline
      loop
         NC.Read (Stream, RX_Buf'Address, RX_Buf'Length, Got);
         if Got > 0 then
            SSH_Session.Feed_RX (S, RX_Buf (0 .. N32 (Got) - 1), Acc);
         else
            exit when NC.Final (Stream);
            NC.Await (Stream, Net_EP, NCL.Want_Readable, CuBit.Monotonic.Milliseconds + 250, Ready);
         end if;

         loop
            SSH_Session.Poll_Event (S, Evt);
            exit when Evt.Kind = SSH_Session.Evt_None;

            case Evt.Kind is
               when SSH_Session.Evt_Need_Host_Key =>
                  Say ("NEW HOST KEY " & Host & " fingerprint accepted on first use");
                  SSH_Session.Complete_Host_Key_Approval (S, True);

               when SSH_Session.Evt_Need_External_Sign =>
                  declare
                     TS_N    : constant N32 := SSH_Session.External_To_Sign_Length (S);
                     TS_B    : Byte_Seq (0 .. 1023) := [others => 0];
                     Got_Len : N32 := 0;
                     Sig_Raw : LHC.SSH_Signature_Bytes := [others => 0];
                     Sig     : Bytes_64 := [others => 0];
                     Outcome : LHP.Login_Outcome := LHP.Helper_Unavailable;
                  begin
                     SSH_Session.Copy_External_To_Sign (S, TS_B, Got_Len);
                     if not Startup.Procmgr.Present
                       or else Got_Len = 0
                       or else Natural (Got_Len) > LHP.SSH_Max_To_Sign_Bytes
                     then
                        Say ("FAIL: ssh-sign unavailable or empty To_Sign (" & N32'Image (TS_N) & ")");
                        Exec_Done := True;
                        SFTP_Done := True;
                     else
                        declare
                           TS_U8 : LHC.SSH_Byte_Array (0 .. Natural (Got_Len) - 1);
                        begin
                           for I in 0 .. Natural (Got_Len) - 1 loop
                              TS_U8 (I) := Unsigned_8 (TS_B (N32 (I)));
                           end loop;
                           LHC.SSH_Sign_Userauth
                             (Procmgr_EP  => CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value),
                              Secret_Name => Secret,
                              To_Sign     => TS_U8,
                              Signature   => Sig_Raw,
                              Outcome     => Outcome);
                        end;
                        if Outcome /= LHP.Authenticated then
                           Say ("FAIL: ssh-sign sign-userauth failed (" & LHP.Outcome_Name (Outcome) & ")");
                           Exec_Done := True;
                           SFTP_Done := True;
                        else
                           for I in 0 .. 63 loop
                              Sig (N32 (I)) := Byte (Sig_Raw (I));
                           end loop;
                           SSH_Session.Complete_External_Ed25519_Sign (S, Sig);
                        end if;
                     end if;
                  end;

               when SSH_Session.Evt_Connected =>
                  Say ("CONNECTED kex=" & KEX_Name (S.Negotiated.KEX)
                       & " hk=" & HK_Name (S.Negotiated.Host_Key)
                       & " cipher=" & Cipher_Name (S.Negotiated.Cipher_C2S));
                  if Op = "exec" then
                     SSH_Session.Open_Exec_Raw (S, Arg1, Exec_Ch);
                  elsif Op = "self-test" then
                     SSH_Session.Open_Exec_Raw (S, "echo CUBIT_KVM_SSH_EXEC_PASS", Exec_Ch);
                     SSH_Session.Open_SFTP (S, SFTP_Ch);
                  else
                     SSH_Session.Open_SFTP (S, SFTP_Ch);
                  end if;

               when SSH_Session.Evt_Channel_Open =>
                  if Evt.Channel = SFTP_Ch then
                     declare
                        Init_Pkt : Byte_Seq (0 .. 63);
                        Init_Len : N32;
                     begin
                        SSH_SFTP.Build_Init (Init_Pkt, Init_Len);
                        Send_SFTP (Init_Pkt, Init_Len);
                        SFTP_Stg := 1;
                     end;
                  end if;

               when SSH_Session.Evt_Channel_Data =>
                  if Evt.Channel = Exec_Ch then
                     declare
                        Txt : String (1 .. Natural (Evt.Data_Len));
                     begin
                        for I in 0 .. Natural (Evt.Data_Len) - 1 loop
                           Txt (1 + I) := Character'Val (Natural (S.Event_Data (N32 (I))));
                           if Exec_OLen < Exec_Out'Last then
                              Exec_OLen := Exec_OLen + 1;
                              Exec_Out (Exec_OLen) := Txt (1 + I);
                           end if;
                        end loop;
                        if Op = "exec" then
                           debugPrint (Txt);
                        end if;
                     end;
                  elsif Evt.Channel = SFTP_Ch then
                     for I in N32 range 0 .. Evt.Data_Len - 1 loop
                        if SFTP_Len < 262_144 then
                           SFTP_RX (SFTP_Len) := S.Event_Data (I);
                           SFTP_Len := SFTP_Len + 1;
                        end if;
                     end loop;
                     Advance_SFTP;
                  end if;

               when SSH_Session.Evt_Channel_Close =>
                  if Evt.Channel = Exec_Ch then
                     if Op = "exec" then
                        Success := Evt.Exit_Status = 0;
                     elsif Op = "self-test" then
                        declare
                           Mark : constant String := "CUBIT_KVM_SSH_EXEC_PASS";
                        begin
                           for P in 1 .. (if Exec_OLen >= Mark'Length then Exec_OLen - Mark'Length + 1 else 0) loop
                              if Exec_Out (P .. P + Mark'Length - 1) = Mark then
                                 Say ("EXEC PASS");
                                 Success := True;
                                 exit;
                              end if;
                           end loop;
                        end;
                     end if;
                     Exec_Done := True;
                  end if;

               when SSH_Session.Evt_Auth_Failed =>
                  Say ("FAIL: SSH authentication rejected");
                  Exec_Done := True;
                  SFTP_Done := True;

               when SSH_Session.Evt_Error =>
                  Say ("FAIL: " & SSH_Session.Error_Text (S));
                  Exec_Done := True;
                  SFTP_Done := True;

               when others =>
                  null;
            end case;
         end loop;

         Flush_TX;
      end loop;

      SSH_Session.Shutdown (S);
      NC.Close (Stream, Net_EP);
      NC.Release_Arena (Arena, Net_EP, Arena_OK);

      if Op = "self-test" then
         if Success and then SFTP_OK and then Exec_Done and then SFTP_Done then
            Say ("SELF-TEST PASS");
            Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Success);
         else
            Say ("SELF-TEST FAIL");
            Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
         end if;
      else
         Ada.Command_Line.Set_Exit_Status
           (if Success then Ada.Command_Line.Success else Ada.Command_Line.Failure);
      end if;
   end Run_Client;

   RBG_OK : Boolean := False;
   Arg_N  : constant Natural := Ada.Command_Line.Argument_Count;
begin
   if Startup.Logstore.Present then
      CuBit.Console_Route.Route_Named ("logstore");
   end if;

   SPARKTLS.RBG.Init (RBG_OK);
   if not RBG_OK then
      Say ("FAIL: FIPS 140-3 DRBG/integrity self-test failed");
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
      return;
   end if;

   if Arg_N >= 7 then
      Run_Client
        (Host      => Ada.Command_Line.Argument (1),
         Port_Str  => Ada.Command_Line.Argument (2),
         User      => Ada.Command_Line.Argument (3),
         Auth_Mode => Ada.Command_Line.Argument (4),
         Secret    => Ada.Command_Line.Argument (5),
         Op        => Ada.Command_Line.Argument (6),
         Arg1      => Ada.Command_Line.Argument (7),
         Arg2      => (if Arg_N >= 8 then Ada.Command_Line.Argument (8) else ""));
      return;
   end if;

   --  Fallback for headless/automated tests: read newline-delimited arguments
   --  from @nvme:0/Documents/ssh-test.cfg when launched with no CLI args.
   declare
      Cfg_Buf : Byte_Seq (0 .. 4095) := [others => 0];
      Cfg_Len : N32 := 0;
      Cfg_OK  : Boolean := False;
      Lines   : array (1 .. 8) of String (1 .. 256) := [others => [others => ' ']];
      LLens   : array (1 .. 8) of Natural := [others => 0];
      L_Idx   : Natural := 1;
   begin
      Load_Local_File ("@nvme:0/Documents/ssh-test.cfg", Cfg_Buf, Cfg_Len, Cfg_OK);
      if Cfg_OK and then Cfg_Len > 0 then
         for I in N32 range 0 .. Cfg_Len - 1 loop
            declare
               Ch : constant Character := Character'Val (Natural (Cfg_Buf (I)));
            begin
               if Ch = ASCII.LF then
                  if L_Idx < 8 then
                     L_Idx := L_Idx + 1;
                  end if;
               elsif Ch /= ASCII.CR then
                  if LLens (L_Idx) < 256 then
                     LLens (L_Idx) := LLens (L_Idx) + 1;
                     Lines (L_Idx) (LLens (L_Idx)) := Ch;
                  end if;
               end if;
            end;
         end loop;
         if LLens (1) > 0 and then LLens (7) > 0 then
            Run_Client
              (Host      => Lines (1) (1 .. LLens (1)),
               Port_Str  => Lines (2) (1 .. LLens (2)),
               User      => Lines (3) (1 .. LLens (3)),
               Auth_Mode => Lines (4) (1 .. LLens (4)),
               Secret    => Lines (5) (1 .. LLens (5)),
               Op        => Lines (6) (1 .. LLens (6)),
               Arg1      => Lines (7) (1 .. LLens (7)),
               Arg2      => Lines (8) (1 .. LLens (8)));
            return;
         end if;
      end if;
   end;

   Say ("usage: ssh.app <host> <port> <user> <password|ed25519|secret-ed25519> <secret> <exec|sftp-ls|sftp-get|sftp-put|self-test> <arg> [arg2]");
   Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
end Main;
