------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit SSH Ed25519 Signing Login Helper (ssh-sign.app, SEC-029.8).
--
--  @description
--  Single-protocol first-class CCL Login_Helper (com.cubit-os.login-helper.ssh@1):
--    - ZERO filesystem, ZERO desktop/UI, ZERO tls.svc, ZERO network, ZERO may_launch
--    - ZERO IMAP/SMTP/HTTP protocol code in this binary
--    - Per_Caller activation: procmgr attests Bound_Owner_PID to secrets.svc
--    - Validates RFC 4252 Section 7 To_Sign in SPARK against the derived
--      Ed25519 public key before computing any signature
--    - Compiled with -fstrub=all and -fzero-call-used-regs=used + CuBit.Secure_Zero
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Foundation;
with CuBit.Foundation.Service;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Services;
with CuBit.Interface_Client;
with CuBit.Log;
with CuBit.Logging;
with CuBit.Login_Helper_Protocol;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Secrets_Protocol;
with CuBit.Secrets.Client;
with CuBit.Foundation.Contracts.Secrets;
with CuBit.Secure_Zero;
with SPARKNaCl;
with SPARKTLSCrypto.Ed25519;
with SSH_Sign_Protocol;
with Startup;

procedure Main is
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package LHP  renames CuBit.Login_Helper_Protocol;
   package SP   renames CuBit.Secrets_Protocol;
   package SC   renames CuBit.Secrets.Client;
   package FCS  renames CuBit.Foundation.Contracts.Secrets;
   package SSP  renames SSH_Sign_Protocol;
   use type LHP.Login_Outcome;

   Procmgr_EP : constant H.Endpoint :=
     CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr);
   Secrets_EP : constant H.Endpoint := Startup.Secrets;

   Sec_Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;

   procedure Drain_Offered (Caller : Process_ID) is
      Got : constant HIPC.Received_Handles := HIPC.Take_Offered (Caller, 4);
      Ign : HIPC.Close_Result;
      pragma Unreferenced (Ign);
   begin
      for K in 1 .. Got.Count loop
         Ign := HIPC.Close (HIPC.Carried_At (Got, K));
      end loop;
   end Drain_Offered;

   procedure Reply_Outcome (Caller : Process_ID; Outcome : LHP.Login_Outcome) is
      Ans : Message := NULL_MESSAGE;
      Ign : Unsigned_64;
      pragma Unreferenced (Ign);
   begin
      Ans.tag :=
        (label    => (if Outcome = LHP.Authenticated then LHP.Reply_OK else LHP.Reply_Error),
         length   => 1,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Ans.words (0) := Unsigned_64 (LHP.Login_Outcome'Enum_Rep (Outcome));
      Ign := reply (Caller, Ans);
   end Reply_Outcome;

   procedure Fetch_And_Derive_Keypair
     (Name_Bytes : in  SSP.Byte_Array;
      Name_Len   : in  Positive;
      PK         : out SPARKNaCl.Bytes_32;
      SK         : out SPARKNaCl.Bytes_64;
      Outcome    : out LHP.Login_Outcome)
   is
      Secret_Raw : SSP.Byte_Array (0 .. LHP.Maximum_Secret_Bytes - 1) := [others => 0];
      Secret_Len : Natural := 0;
      Seed_Raw   : SSP.Seed_Bytes := [others => 0];
      Seed_N     : SPARKNaCl.Bytes_32 := [others => 0];
      Parse_OK   : Boolean := False;
   begin
      PK      := [others => 0];
      SK      := [others => 0];
      Outcome := LHP.Secret_Denied;

      declare
         Buf : SSP.Byte_Array (0 .. 4_095) with Import, Address => Sec_Loan.Base;
      begin
         Buf := [others => 0];
         for I in 0 .. Name_Len - 1 loop
            Buf (I) := Name_Bytes (I);
         end loop;
      end;

      declare
         use type SC.Outcome_Kind;
         Sec_Out : SC.Call_Outcome;
         Sec_Rep : MessageWords;
      begin
         SC.Call_Contract
           (Target      => Secrets_EP,
            Op          => FCS.Op_Fetch_Secret_For_SSH_Sign,
            Words       => [SP.Tier_Default, Unsigned_64 (Name_Len), 0, 0],
            Word_Count  => 4,
            Loan        => Sec_Loan,
            Reply_Words => Sec_Rep,
            Outcome     => Sec_Out,
            Deadline_Ms => 5_000,
            Wipe_After  => False);
         if Sec_Out.Kind = SC.Timed_Out then
            CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
            Outcome := LHP.Timed_Out;
            return;
         elsif not SC.Succeeded (Sec_Out) then
            CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
            Outcome := LHP.Secret_Denied;
            return;
         end if;
      end;

      declare
         Buf : constant SSP.Byte_Array (0 .. LHP.Fetch_Reply_Off_Secret + LHP.Maximum_Secret_Bytes - 1)
           with Import, Address => Sec_Loan.Base;
      begin
         Secret_Len := Natural (Buf (LHP.Fetch_Reply_Off_Len))
           + Natural (Buf (LHP.Fetch_Reply_Off_Len + 1)) * 256;
         if Secret_Len in 1 .. LHP.Maximum_Secret_Bytes then
            for I in 0 .. Secret_Len - 1 loop
               Secret_Raw (I) := Buf (LHP.Fetch_Reply_Off_Secret + I);
            end loop;
         else
            Secret_Len := 0;
         end if;
      end;
      CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);

      SSP.Parse_Ed25519_Seed_Hex (Secret_Raw, Secret_Len, Seed_Raw, Parse_OK);
      CuBit.Secure_Zero.Wipe_Span (Secret_Raw'Address, Secret_Raw'Length);
      if not Parse_OK then
         CuBit.Secure_Zero.Wipe_Span (Seed_Raw'Address, Seed_Raw'Length);
         Outcome := LHP.Protocol_Error;
         return;
      end if;

      for I in 0 .. 31 loop
         Seed_N (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Seed_Raw (I));
      end loop;
      CuBit.Secure_Zero.Wipe_Span (Seed_Raw'Address, Seed_Raw'Length);

      SPARKTLSCrypto.Ed25519.Keypair (Seed_N, PK, SK);
      SPARKNaCl.Sanitize (Seed_N);
      Outcome := LHP.Authenticated;
   end Fetch_And_Derive_Keypair;

   procedure Handle_Get_Public_Key (Caller : Process_ID; Req : Message) is
      Name_Len_W : constant Unsigned_64 := Req.words (0);
      Loan       : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      Addr       : System.Address := System.Null_Address;
      Mapped     : Unsigned_64 := 0;
      Got        : Boolean := False;
      Name_Raw   : SSP.Byte_Array (0 .. LHP.Maximum_Secret_Name_Bytes - 1) := [others => 0];
      PK         : SPARKNaCl.Bytes_32 := [others => 0];
      SK         : SPARKNaCl.Bytes_64 := [others => 0];
      Outcome    : LHP.Login_Outcome := LHP.Protocol_Error;
   begin
      if Name_Len_W not in 1 .. Unsigned_64 (LHP.Maximum_Secret_Name_Bytes) then
         Drain_Offered (Caller);
         Reply_Outcome (Caller, LHP.Protocol_Error);
         return;
      end if;

      CuBit.Memory_Loans.Map_Offered
        (Caller, 4_096, Writable => True, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => Got);
      if not Got then
         Reply_Outcome (Caller, LHP.Protocol_Error);
         return;
      end if;

      declare
         Src : constant SSP.Byte_Array (0 .. LHP.Maximum_Secret_Name_Bytes - 1)
           with Import, Address => Addr;
      begin
         Name_Raw := Src;
      end;
      CuBit.Secure_Zero.Wipe_Span (Addr, 4_096);

      Fetch_And_Derive_Keypair (Name_Raw, Positive (Name_Len_W), PK, SK, Outcome);
      SPARKNaCl.Sanitize (SK);
      CuBit.Secure_Zero.Wipe_Span (SK'Address, SK'Length);
      CuBit.Secure_Zero.Wipe_Span (Name_Raw'Address, Name_Raw'Length);

      if Outcome = LHP.Authenticated then
         declare
            Dst : SSP.Byte_Array (0 .. LHP.SSH_Public_Key_Bytes - 1)
              with Import, Address => Addr;
         begin
            for I in 0 .. LHP.SSH_Public_Key_Bytes - 1 loop
               Dst (I) := Unsigned_8 (PK (SPARKNaCl.N32 (I)));
            end loop;
         end;
      end if;

      SPARKNaCl.Sanitize (PK);
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Reply_Outcome (Caller, Outcome);
   end Handle_Get_Public_Key;

   procedure Handle_Sign_Userauth (Caller : Process_ID; Req : Message) is
      Name_Len_W : constant Unsigned_64 := Req.words (0);
      Sign_Len_W : constant Unsigned_64 := Req.words (1);
      Loan       : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      Addr       : System.Address := System.Null_Address;
      Mapped     : Unsigned_64 := 0;
      Got        : Boolean := False;
      Name_Raw   : SSP.Byte_Array (0 .. LHP.Maximum_Secret_Name_Bytes - 1) := [others => 0];
      To_Sign    : SSP.Byte_Array (0 .. LHP.SSH_Max_To_Sign_Bytes - 1) := [others => 0];
      PK         : SPARKNaCl.Bytes_32 := [others => 0];
      SK         : SPARKNaCl.Bytes_64 := [others => 0];
      Exp_PK     : SSP.PubKey_Bytes := [others => 0];
      Outcome    : LHP.Login_Outcome := LHP.Protocol_Error;
   begin
      if Name_Len_W not in 1 .. Unsigned_64 (LHP.Maximum_Secret_Name_Bytes)
        or else Sign_Len_W not in 1 .. Unsigned_64 (LHP.SSH_Max_To_Sign_Bytes)
      then
         Drain_Offered (Caller);
         Reply_Outcome (Caller, LHP.Protocol_Error);
         return;
      end if;

      CuBit.Memory_Loans.Map_Offered
        (Caller, 4_096, Writable => True, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => Got);
      if not Got then
         Reply_Outcome (Caller, LHP.Protocol_Error);
         return;
      end if;

      declare
         Src : constant SSP.Byte_Array (0 .. LHP.SSH_Off_To_Sign + LHP.SSH_Max_To_Sign_Bytes - 1)
           with Import, Address => Addr;
      begin
         for I in 0 .. Natural (Name_Len_W) - 1 loop
            Name_Raw (I) := Src (LHP.SSH_Off_Secret_Name + I);
         end loop;
         for I in 0 .. Natural (Sign_Len_W) - 1 loop
            To_Sign (I) := Src (LHP.SSH_Off_To_Sign + I);
         end loop;
      end;
      CuBit.Secure_Zero.Wipe_Span (Addr, 4_096);

      Fetch_And_Derive_Keypair (Name_Raw, Positive (Name_Len_W), PK, SK, Outcome);
      CuBit.Secure_Zero.Wipe_Span (Name_Raw'Address, Name_Raw'Length);

      if Outcome = LHP.Authenticated then
         for I in 0 .. 31 loop
            Exp_PK (I) := Unsigned_8 (PK (SPARKNaCl.N32 (I)));
         end loop;
         if not SSP.Validate_Userauth_To_Sign (To_Sign, Natural (Sign_Len_W), Exp_PK) then
            Outcome := LHP.Protocol_Error;
         else
            declare
               SLen : constant SPARKNaCl.N32 := SPARKNaCl.N32 (Sign_Len_W);
               Msg_B : SPARKNaCl.Byte_Seq (0 .. SLen - 1);
               SM    : SPARKNaCl.Byte_Seq (0 .. 64 + SLen - 1);
               Dst   : SSP.Byte_Array (0 .. LHP.SSH_Signature_Bytes - 1)
                 with Import, Address => Addr;
            begin
               for I in 0 .. Natural (Sign_Len_W) - 1 loop
                  Msg_B (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (To_Sign (I));
               end loop;
               SPARKTLSCrypto.Ed25519.Sign (SM, Msg_B, SK);
               for I in 0 .. LHP.SSH_Signature_Bytes - 1 loop
                  Dst (I) := Unsigned_8 (SM (SPARKNaCl.N32 (I)));
               end loop;
               CuBit.Secure_Zero.Wipe_Span (SM'Address, SM'Length);
               CuBit.Secure_Zero.Wipe_Span (Msg_B'Address, Msg_B'Length);
            end;
         end if;
      end if;

      SPARKNaCl.Sanitize (SK);
      SPARKNaCl.Sanitize (PK);
      CuBit.Secure_Zero.Wipe_Span (SK'Address, SK'Length);
      CuBit.Secure_Zero.Wipe_Span (To_Sign'Address, To_Sign'Length);
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Reply_Outcome (Caller, Outcome);
   end Handle_Sign_Userauth;

   procedure Init_Helper (OK : out Boolean) is
      Announced : Boolean := False;
      Strip_Net : Boolean := False;
      Ready_OK  : Boolean := False;
      Buf_OK    : Boolean := False;
   begin
      OK := False;
      if Startup.Logstore.Present then
         CuBit.Logging.Announce ("ssh-sign: started", Announced, Startup.Logstore.Value);
      end if;

      CuBit.Memory_Loans.Create_Mapped (1, Sec_Loan, Buf_OK);
      if not Buf_OK then
         CuBit.Log.Warning ("ssh-sign: failed to allocate loan buffer; exiting");
         return;
      end if;

      CuBit.Interface_Client.Notify_Ready
        (Procmgr_EP, As_GUI => False, Strip_Network => Strip_Net, OK => Ready_OK);
      if not Ready_OK or else Strip_Net then
         CuBit.Log.Warning ("ssh-sign: Notify_Ready failed; exiting");
         return;
      end if;

      OK := True;
   end Init_Helper;

   procedure Handle_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
   begin
      if Request.tag.label = LHP.SSH_Get_Public_Key_Operation then
         Handle_Get_Public_Key (From, Request);
      elsif Request.tag.label = LHP.SSH_Sign_Userauth_Operation then
         Handle_Sign_Userauth (From, Request);
      else
         Drain_Offered (From);
         Reply_Outcome (From, LHP.Protocol_Error);
      end if;
      --  Per_Caller ephemeral helper: exit cleanly after one request so
      --  kernel reclaims the address space and procmgr frees the slot.
      Done := True;
   end Handle_Request;

   procedure Quiesce_Helper is
   begin
      if CuBit.Memory_Loans.Ready (Sec_Loan) then
         CuBit.Secure_Zero.Wipe_Span (Sec_Loan.Base, 4_096);
         CuBit.Memory_Loans.Close (Sec_Loan);
         Sec_Loan := CuBit.Memory_Loans.Empty_Buffer;
      end if;
   end Quiesce_Helper;

   package Helper_Service is new CuBit.Foundation.Service
     (Service_Role              => CuBit.Foundation.No_Role,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Init                      => Init_Helper,
      Handle_Request            => Handle_Request,
      Quiesce                   => Quiesce_Helper);
begin
   Helper_Service.Run;
end Main;
