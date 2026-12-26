------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for netmgr.svc (FOUND-001 / Wave 0B).
--
--  @description
--  Wraps CuBit.Foundation.Contracts.Netmgr (Watch, Apply, Set_DNS),
--  enforces Loan_Access contracts and Revoke_Peers + Secure_Zero wipe
--  after Apply, and preserves CuBit.Net_Manager_Control.Refusal codes.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Netmgr;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Net_Management;
with CuBit.Net_Manager_Control;
with CuBit.Net_Manager_Report;

package CuBit.Netmgr.Client is

   package F   renames CuBit.Foundation;
   package CN  renames CuBit.Foundation.Contracts.Netmgr;
   package H   renames CuBit.Handles;
   package NM  renames CuBit.Net_Management;
   package NMC renames CuBit.Net_Manager_Control;
   package NMR renames CuBit.Net_Manager_Report;

   Default_Deadline_Ms : constant F.Milliseconds := 4_000;

   type Outcome_Kind is
     (Done,
      Malformed_Reply,
      Service_Unavailable,
      Timed_Out,
      Loan_Failed,
      Call_Ended,
      Call_Revoked,
      Protocol_Refused);

   type Call_Outcome is record
      Kind    : Outcome_Kind := Service_Unavailable;
      Refusal : NMC.Refusal  := NMC.Malformed;
   end record;

   function Succeeded (O : Call_Outcome) return Boolean is
     (O.Kind = Done);

   function Decode_Refusal (Raw : Unsigned_64; R : out NMC.Refusal) return Boolean;
   function Describe (O : Call_Outcome) return String;

   procedure Call_Contract
     (Target       : H.Endpoint;
      Op           : CN.Op_Kind;
      Words        : CuBit.Messages.MessageWords;
      Word_Count   : Unsigned_8;
      Loan         : CuBit.Memory_Loans.Buffer;
      Reply_Words  : out CuBit.Messages.MessageWords;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := False);

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CN.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out CuBit.Messages.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Watch_Report
     (Target       : H.Endpoint;
      Seen_Gen     : Unsigned_32;
      Loan         : CuBit.Memory_Loans.Buffer;
      Report_Out   : out NMR.Report;
      New_Gen      : out Unsigned_32;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := True);

   procedure Apply_Interface_Setting
     (Target         : H.Endpoint;
      Interface_Name : String;
      Source_CCL     : String;
      Loan           : CuBit.Memory_Loans.Buffer;
      Outcome        : out Call_Outcome;
      Deadline_Ms    : F.Milliseconds := Default_Deadline_Ms);

   procedure Set_DNS
     (Target      : H.Endpoint;
      Primary     : NM.IPv4_Word;
      Secondary   : NM.IPv4_Word;
      Choice      : NMC.DNS_Choice;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

end CuBit.Netmgr.Client;
