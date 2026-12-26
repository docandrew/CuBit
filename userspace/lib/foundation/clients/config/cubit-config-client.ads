------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for config.svc (FOUND-001 / Wave 0B).
--
--  @description
--  Replaces raw Call_Lending in settings, secrets, install, models, and
--  observatory. Enforces CuBit.Foundation.Contracts.Config Loan_Access
--  (Read_Write for Get_Value/List_Keys/Inspect_*, Read_Only for
--  Set_Value/Delete_Value/Set_ACL) and preserves every distinct config.svc
--  refusal (Denied, Missing, Secret, Too_Large, Invalid_Request, Unavailable).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Config_Inspection;
with CuBit.Config_Protocol;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Config;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages;

package CuBit.Config.Client is

   package F  renames CuBit.Foundation;
   package CC renames CuBit.Foundation.Contracts.Config;
   package CP renames CuBit.Config_Protocol;
   package CI renames CuBit.Config_Inspection;
   package H  renames CuBit.Handles;

   Default_Deadline_Ms : constant F.Milliseconds := 2_000;

   type Outcome_Kind is
     (Done,
      Service_Unavailable,
      Timed_Out,
      Loan_Failed,
      Access_Denied,
      Missing,
      Too_Large,
      Secret_Key,
      Invalid_Request);

   function Succeeded (O : Outcome_Kind) return Boolean is (O = Done);
   function Describe (O : Outcome_Kind) return String;

   type Session is limited private;

   procedure Bind
     (S         : in out Session;
      Present   : Boolean;
      Endpoint  : H.Endpoint;
      Late_Name : String := "config");

   procedure Set_Endpoint
     (S        : in out Session;
      Endpoint : H.Endpoint);

   function Available (S : in out Session) return Boolean;
   function Consume_Just_Arrived (S : in out Session) return Boolean;
   procedure Close (S : in out Session);

   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CC.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Msg   : out CuBit.Messages.Message;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CC.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Msg   : out CuBit.Messages.Message;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Get_Value
     (S           : in out Session;
      Key         : String;
      Buffer      : out String;
      Length      : out Natural;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Set_Value
     (S           : in out Session;
      Key         : String;
      Value       : String;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Delete_Value
     (S           : in out Session;
      Key         : String;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Inspect_Read_Value
     (S           : in out Session;
      Key         : String;
      Buffer      : out String;
      Length      : out Natural;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Inspect_Probe
     (S           : in out Session;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

private
   type Session is limited record
      EP           : H.Endpoint := H.No_Endpoint;
      Loan         : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_Tried   : Boolean := False;
      Uses_Late    : Boolean := False;
      Just_Arrived : Boolean := False;
   end record;

end CuBit.Config.Client;
