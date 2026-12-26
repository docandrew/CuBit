------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for tls.svc (FOUND-001 / Wave 0B).
--
--  @description
--  Replaces raw Call_Lending and capCall sequences in Login_Helper_Session,
--  wget, ccl-remote, http-auth, imap-login, smtp-login, agent, and weather.
--  Reads Loan_Access and Wipe_Loan from CuBit.Foundation.Contracts.TLS,
--  enforces Revoke_Peers + Secure_Zero buffer hygiene, and preserves every
--  CuBit.TLS_Protocol.Failure without collapsing errors.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.TLS;
with CuBit.Handles;
with CuBit.Login_Helper_Protocol;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.TLS_Protocol;

package CuBit.TLS.Client is

   package F   renames CuBit.Foundation;
   package CT  renames CuBit.Foundation.Contracts.TLS;
   package H   renames CuBit.Handles;
   package LHP renames CuBit.Login_Helper_Protocol;
   package TP  renames CuBit.TLS_Protocol;

   Default_Deadline_Ms : constant F.Milliseconds := 4_000;

   type Channel_ID is new LHP.Connection_ID;
   No_Channel : constant Channel_ID := 0;

   type Outcome_Kind is
     (Done,
      End_Of_Stream,
      Service_Unavailable,
      Timed_Out,
      Loan_Failed,
      Call_Ended,
      Call_Revoked,
      Protocol_Refused);

   type Call_Outcome is record
      Kind    : Outcome_Kind := Service_Unavailable;
      Failure : TP.Failure   := TP.Malformed_Request;
   end record;

   function Succeeded (O : Call_Outcome) return Boolean is
     (O.Kind = Done);

   function Is_EOF (O : Call_Outcome) return Boolean is
     (O.Kind = End_Of_Stream);

   function Decode_Failure (Raw : Unsigned_64) return TP.Failure;
   function Describe (O : Call_Outcome) return String;

   type Connection_Info is record
      TLS_Version_Code : Unsigned_64 := 0;
      Cipher_Suite     : Unsigned_64 := 0;
   end record;

   type Borrow_Info is record
      Owner_PID   : Unsigned_64   := 0;
      Peer_Length : Natural       := 0;
      Port        : LHP.Peer_Port := 0;
   end record;

   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CT.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Words : out CuBit.Messages.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms;
      Length_Tag  : Unsigned_8     := 0;
      Wipe_After  : Boolean        := True);

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CT.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out CuBit.Messages.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Open
     (Target      : H.Endpoint;
      Host_Port   : String;
      Loan        : CuBit.Memory_Loans.Buffer;
      Channel     : out Channel_ID;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Write
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Offset      : Unsigned_64;
      Length      : Unsigned_64;
      Written     : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Read
     (Target        : H.Endpoint;
      Channel       : Channel_ID;
      Offset        : Unsigned_64;
      Max_Bytes     : Unsigned_64;
      Bytes_Read    : out Unsigned_64;
      Outcome       : out Call_Outcome;
      Read_Deadline : Unsigned_64    := CuBit.Messages.Wait_Forever;
      Deadline_Ms   : F.Milliseconds := Default_Deadline_Ms);

   procedure Shut
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Outcome     : out Call_Outcome;
      Loan        : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Info
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Details     : out Connection_Info;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Lend_To_Login_Helper
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Helper_PID  : CuBit.Messages.Process_ID;
      Token       : out LHP.Loan_Token;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Borrow_For_Login
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Token       : LHP.Loan_Token;
      Helper_Buf  : CuBit.Memory_Loans.Buffer;
      Owner_PID   : Unsigned_64;
      Info_Out    : out Borrow_Info;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Return_After_Login
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Disposition : LHP.Return_Disposition;
      Helper_Buf  : CuBit.Memory_Loans.Buffer;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

end CuBit.TLS.Client;
