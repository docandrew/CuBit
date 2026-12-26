------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for hwkey.svc (FOUND-001 / Wave 0B).
--
--  @description
--  Enforces CuBit.Foundation.Contracts.HWKey Loan_Access and Wipe_Loan
--  contracts, wipes sensitive PIN/HMAC/ECDH buffers on completion or failure,
--  validates FIPS 140-3 ECDH curve selectors (P-256 / P-384), and preserves
--  every HWKey_Protocol error code.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.HWKey;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages;
with HWKey_Protocol;

package CuBit.HWKey.Client is

   package F  renames CuBit.Foundation;
   package CH renames CuBit.Foundation.Contracts.HWKey;
   package HP renames HWKey_Protocol;
   package H  renames CuBit.Handles;

   Default_Deadline_Ms : constant F.Milliseconds := 10_000;

   type Outcome_Kind is
     (Done,
      Service_Unavailable,
      Timed_Out,
      Loan_Failed,
      Unauthorized,
      No_Key,
      Bad_Request,
      Denied,
      Transport_Error,
      Procmgr_Error,
      Protocol_Error);

   type Call_Outcome is record
      Kind     : Outcome_Kind := Service_Unavailable;
      Raw_Code : Unsigned_64  := 0;
   end record;

   function Succeeded (O : Call_Outcome) return Boolean is (O.Kind = Done);
   function Describe (O : Call_Outcome) return String;

   type ECDH_Curve is (Curve_P256, Curve_P384);

   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CH.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Words : out CuBit.Messages.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms;
      Wipe_After  : Boolean        := True);

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CH.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out CuBit.Messages.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Get_Status
     (Target      : H.Endpoint;
      Flags       : out Unsigned_64;
      Generation  : out Unsigned_64;
      Auth_Info   : out Unsigned_64;
      Removals    : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := 1_000);

   procedure Derive_PIV_ECDH
     (Target          : H.Endpoint;
      PIN             : String;
      Curve           : ECDH_Curve;
      Peer_Public     : HP.Byte_97;
      Peer_Len        : Positive;
      Allow_Provision : Boolean;
      Loan            : CuBit.Memory_Loans.Buffer;
      Shared_Secret   : out HP.Byte_48;
      Shared_Len      : out Natural;
      FIDO_Or_Unlock  : out Unsigned_64;
      Outcome         : out Call_Outcome;
      Deadline_Ms     : F.Milliseconds := Default_Deadline_Ms);

   procedure Derive_FIDO2_HMAC_Secret
     (Target      : H.Endpoint;
      Is_Make     : Boolean;
      PIN         : String;
      Salt        : HP.Byte_32;
      Cred_ID_In  : HP.Byte_256;
      Cred_Len_In : Natural;
      Loan        : CuBit.Memory_Loans.Buffer;
      Cred_ID_Out : out HP.Byte_256;
      Cred_Len    : out Natural;
      HMAC_Out    : out HP.Byte_32;
      FIDO_Status : out Unsigned_64;
      Retries     : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

end CuBit.HWKey.Client;
