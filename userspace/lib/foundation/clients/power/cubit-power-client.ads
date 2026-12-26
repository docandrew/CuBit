------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for power.svc (FOUND-001 / Wave 0B).
--
--  @description
--  Wraps CuBit.Foundation.Contracts.Power for shutdown requests/status,
--  power source summary/page inspection, and CPU performance profile
--  management, preserving every Power_Requests, Power_Sources, and CPU_Power
--  refusal status.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.CPU_Power;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Power;
with CuBit.Handles;
with CuBit.Messages;
with CuBit.Power_Requests;
with CuBit.Power_Sources;

package CuBit.Power.Client is

   package F  renames CuBit.Foundation;
   package CP renames CuBit.Foundation.Contracts.Power;
   package CU renames CuBit.CPU_Power;
   package H  renames CuBit.Handles;
   package PR renames CuBit.Power_Requests;
   package PS renames CuBit.Power_Sources;

   Default_Deadline_Ms : constant F.Milliseconds := 2_000;

   type Outcome_Kind is
     (Done,
      Denied,
      Busy,
      Not_Ready,
      Stale_Generation,
      No_Such_Source,
      Superseded,
      No_Room,
      Unavailable,
      Malformed_Reply,
      Service_Unavailable,
      Timed_Out,
      Call_Ended,
      Call_Revoked,
      Protocol_Refused);

   type Call_Outcome is record
      Kind           : Outcome_Kind    := Service_Unavailable;
      Request_Answer : PR.Answer       := PR.Malformed;
      Source_Refusal : PS.Refusal      := PS.Malformed;
      CPU_Status     : CU.Reply_Status := CU.Malformed;
   end record;

   function Succeeded (O : Call_Outcome) return Boolean is
     (O.Kind = Done);

   function Describe (O : Call_Outcome) return String;

   procedure Call_Contract_No_Loan
     (Target         : H.Endpoint;
      Op             : CP.Op_Kind;
      Words          : CuBit.Messages.MessageWords;
      Word_Count     : Unsigned_8;
      Reply_Words    : out CuBit.Messages.MessageWords;
      Reply_Label    : out Unsigned_32;
      Reply_Len      : out Unsigned_8;
      Outcome        : out Call_Outcome;
      Deadline_Ms    : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever   : Boolean        := False);

   procedure Request_Shutdown
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Action      : PR.Action;
      Answer_Out  : out PR.Answer;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (PR.Answer_Budget_Milliseconds));

   procedure Get_Shutdown_Status
     (Target      : H.Endpoint;
      Stage       : out PR.Stop_Stage;
      Action      : out PR.Action;
      Elapsed_Ms  : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (PR.Status_Budget_Milliseconds));

   procedure Get_Sources_Summary
     (Target       : H.Endpoint;
      Request_ID   : Unsigned_64;
      Seen_Gen     : PS.Generation;
      Mode         : PS.Summary_Mode;
      Generation   : out PS.Generation;
      Summary      : out PS.Summary;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := F.Milliseconds (PS.Answer_Budget_Milliseconds);
      Wait_Forever : Boolean        := False);

   procedure Read_Source_Page
     (Target       : H.Endpoint;
      Request_ID   : Unsigned_64;
      Expected_Gen : PS.Generation;
      Index        : PS.Source_Index;
      Page         : PS.Page;
      Data         : out PS.Payload;
      Generation   : out PS.Generation;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := F.Milliseconds (PS.Answer_Budget_Milliseconds));

   procedure Set_CPU_Profile
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Profile     : CU.CPU_Profile;
      Status      : out CU.Reply_Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (CU.Call_Budget_Milliseconds));

   procedure Get_CPU_Performance
     (Target      : H.Endpoint;
      Info        : out CU.CPU_Performance_Info;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (CU.Call_Budget_Milliseconds));

   procedure Reload_CPU_Policy
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Status      : out CU.Reply_Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (CU.Call_Budget_Milliseconds));

end CuBit.Power.Client;
