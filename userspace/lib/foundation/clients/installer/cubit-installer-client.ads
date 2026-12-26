------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for installer.svc (FOUND-001 / Wave 0B).
--
--  @description
--  Replaces raw Call_Lending / capCall sequences against installer.svc.
--  Reads Loan_Access and Min_Loan_Bytes from CuBit.Foundation.Contracts.Installer,
--  enforces Revoke_Peers and buffer hygiene, and preserves distinct protocol
--  outcomes (OK, No_Device, Busy, Rejected, Error).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Installer;
with CuBit.Handles;
with CuBit.Installer_Protocol;
with CuBit.Memory_Loans;
with CuBit.Messages;

package CuBit.Installer.Client is

   package F  renames CuBit.Foundation;
   package CI renames CuBit.Foundation.Contracts.Installer;
   package H  renames CuBit.Handles;
   package IP renames CuBit.Installer_Protocol;

   Default_Deadline_Ms : constant F.Milliseconds := 5_000;

   type Outcome_Kind is
     (Done,
      No_Device,
      Busy,
      Malformed_Reply,
      Service_Unavailable,
      Timed_Out,
      Loan_Failed,
      Call_Ended,
      Call_Revoked,
      Protocol_Refused);

   type Call_Outcome is record
      Kind : Outcome_Kind := Service_Unavailable;
   end record;

   function Succeeded (O : Call_Outcome) return Boolean is
     (O.Kind = Done);

   function Describe (O : Call_Outcome) return String;

   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CI.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Words : out CuBit.Messages.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms;
      Wipe_After  : Boolean        := True);

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CI.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out CuBit.Messages.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Query_Disk_Info
     (Target      : H.Endpoint;
      Disk        : IP.Disk_Ordinal;
      Loan        : CuBit.Memory_Loans.Buffer;
      Info        : out IP.Disk_Record;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Start_Install
     (Target      : H.Endpoint;
      Request     : IP.Install_Request;
      Loan        : CuBit.Memory_Loans.Buffer;
      Result      : out IP.Start_Result;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Get_Status
     (Target      : H.Endpoint;
      Progress    : out IP.Install_Progress;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Stage_Vault_Seed
     (Target      : H.Endpoint;
      Kind        : Unsigned_64;
      Sealed_Blob : IP.Byte_Array;
      Loan        : CuBit.Memory_Loans.Buffer;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Clear_Vault_Seed
     (Target      : H.Endpoint;
      Kind        : Unsigned_64;
      Loan        : CuBit.Memory_Loans.Buffer;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

end CuBit.Installer.Client;
