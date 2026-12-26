------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for secrets.svc (FOUND-001.4).
--
--  @description
--  Replaces duplicate hand-rolled secrets IPC clients across wifi.svc,
--  bluetooth.svc, secrets.app, cussh.app, and login helpers. Reads
--  Operation_Contract (Op).Loan and .Wipe_Loan directly from
--  CuBit.Foundation.Contracts.Secrets so Writable mismatches are compile-time
--  impossible, handles Secure_Zero + Revoke_Peers automatically on every call,
--  manages optional late-introduction binding, and preserves every distinct
--  transport and protocol refusal without collapsing errors.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Secrets_Protocol;
with CuBit.Foundation.Contracts.Secrets;

package CuBit.Secrets.Client is

   package H  renames CuBit.Handles;
   package SP renames CuBit.Secrets_Protocol;
   package CS renames CuBit.Foundation.Contracts.Secrets;

   Default_Deadline_Ms : constant CuBit.Foundation.Milliseconds := 2_000;

   type Outcome_Kind is
     (Done,
      Service_Unavailable,
      Timed_Out,
      Loan_Failed,
      Protocol_Refused);

   type Call_Outcome is record
      Kind    : Outcome_Kind := Service_Unavailable;
      Refusal : SP.Refusal   := SP.Malformed_Request;
   end record;

   function Succeeded (O : Call_Outcome) return Boolean is
     (O.Kind = Done);

   function Not_Found (O : Call_Outcome) return Boolean is
     (O.Kind = Protocol_Refused and then SP."=" (O.Refusal, SP.Not_Stored));

   function Describe (O : Call_Outcome) return String;

   --  Reusable client session holding a secrets.svc endpoint and 1-page loan.
   type Session is limited private;

   --  Bind an initial endpoint (if Present) or start late-introduction lookup.
   --  Late_Name = "" disables background late introduction.
   procedure Bind
     (S         : in out Session;
      Present   : Boolean;
      Endpoint  : H.Endpoint;
      Late_Name : String := "secrets");

   --  Replace the endpoint directly (e.g. from a caller-managed handle).
   procedure Set_Endpoint
     (S        : in out Session;
      Endpoint : H.Endpoint);

   function Available (S : in out Session) return Boolean;
   function Consume_Just_Arrived (S : in out Session) return Boolean;
   function Endpoint_Of (S : in out Session) return H.Endpoint;

   procedure Close (S : in out Session);

   ---------------------------------------------------------------------------
   --  High-level typed secret operations (contract-driven Loan_Access + wipe)
   ---------------------------------------------------------------------------
   procedure Store
     (S           : in out Session;
      Name        : String;
      Value       : String;
      Outcome     : out Call_Outcome;
      Tier        : Unsigned_64 := SP.Tier_Default;
      Deadline_Ms : CuBit.Foundation.Milliseconds := Default_Deadline_Ms);

   procedure Read_Value
     (S           : in out Session;
      Name        : String;
      Buffer      : out String;
      Length      : out Natural;
      Outcome     : out Call_Outcome;
      Tier        : Unsigned_64 := SP.Tier_Default;
      Deadline_Ms : CuBit.Foundation.Milliseconds := Default_Deadline_Ms);

   procedure Has_Secret
     (S           : in out Session;
      Name        : String;
      Present     : out Boolean;
      Outcome     : out Call_Outcome;
      Tier        : Unsigned_64 := SP.Tier_Default;
      Deadline_Ms : CuBit.Foundation.Milliseconds := Default_Deadline_Ms);

   procedure Forget
     (S           : in out Session;
      Name        : String;
      Outcome     : out Call_Outcome;
      Tier        : Unsigned_64 := SP.Tier_Default;
      Deadline_Ms : CuBit.Foundation.Milliseconds := Default_Deadline_Ms);

   ---------------------------------------------------------------------------
   --  Low-level contract-driven Call_Lending for advanced vault/admin ops
   --  (secrets.app, cussh.app, login helpers). Reads CS.Contract (Op).Loan
   --  and CS.Contract (Op).Wipe_Loan directly — never accepts a raw Writable.
   ---------------------------------------------------------------------------
   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CS.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Words : out CuBit.Messages.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : CuBit.Foundation.Milliseconds := Default_Deadline_Ms;
      Wipe_After  : Boolean := True);

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CS.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out CuBit.Messages.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : CuBit.Foundation.Milliseconds := Default_Deadline_Ms);

   function Decode_Refusal (Raw : Unsigned_64) return SP.Refusal;

private
   type Session is limited record
      EP            : H.Endpoint := H.No_Endpoint;
      Loan          : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_Tried    : Boolean := False;
      Uses_Late     : Boolean := False;
      Just_Arrived  : Boolean := False;
   end record;

end CuBit.Secrets.Client;
