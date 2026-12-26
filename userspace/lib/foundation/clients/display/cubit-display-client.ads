------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for display.svc (FOUND-001 / Wave 0B).
--
--  @description
--  Wraps CuBit.Foundation.Contracts.Display for scanout, presentation pool,
--  output discovery/mode setting, and hardware plane ops, enforcing exact
--  Loan_Access contracts and preserving Desktop_Protocol.Status_Code refusals.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Desktop_Protocol;
with CuBit.Display_Pool_Protocol;
with CuBit.Display_Protocol;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Display;
with CuBit.Handles;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with CuBit.Messages;

package CuBit.Display.Client is

   package F   renames CuBit.Foundation;
   package CD  renames CuBit.Foundation.Contracts.Display;
   package DP  renames CuBit.Desktop_Protocol;
   package DPP renames CuBit.Display_Pool_Protocol;
   package DSP renames CuBit.Display_Protocol;
   package H   renames CuBit.Handles;
   package MO  renames CuBit.Handles.Memory_Objects;

   Default_Deadline_Ms : constant F.Milliseconds := 4_000;

   type Outcome_Kind is
     (Done,
      Denied,
      Bad_Object,
      Bad_State,
      Invalid_Request,
      Unsupported,
      Resources_Exhausted,
      Malformed_Reply,
      Service_Unavailable,
      Timed_Out,
      Loan_Failed,
      Call_Ended,
      Call_Revoked);

   type Call_Outcome is record
      Kind   : Outcome_Kind   := Service_Unavailable;
      Status : DP.Status_Code := DP.Success;
   end record;

   function Succeeded (O : Call_Outcome) return Boolean is
     (O.Kind = Done);

   function Decode_Status (Raw : Unsigned_64; Status : out DP.Status_Code) return Boolean;
   function Describe (O : Call_Outcome) return String;

   procedure Call_Contract
     (Target       : H.Endpoint;
      Op           : CD.Op_Kind;
      Words        : CuBit.Messages.MessageWords;
      Word_Count   : Unsigned_8;
      Loan         : CuBit.Memory_Loans.Buffer;
      Reply_Words  : out CuBit.Messages.MessageWords;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds   := Default_Deadline_Ms;
      Flags        : DP.Protocol_Flags := 0;
      Reserved     : Unsigned_16       := 0;
      Check_Status : Boolean           := True;
      Revoke_After : Boolean           := False;
      Reply_Wire   : out DSP.Wire_Message);

   procedure Call_Contract_No_Loan
     (Target       : H.Endpoint;
      Op           : CD.Op_Kind;
      Words        : CuBit.Messages.MessageWords;
      Word_Count   : Unsigned_8;
      Reply_Words  : out CuBit.Messages.MessageWords;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds   := Default_Deadline_Ms;
      Flags        : DP.Protocol_Flags := 0;
      Reserved     : Unsigned_16       := 0;
      Check_Status : Boolean           := True;
      Reply_Wire   : out DSP.Wire_Message);

   procedure Call_Wire
     (Target       : H.Endpoint;
      Op           : CD.Op_Kind;
      Request      : DSP.Wire_Message;
      Reply        : out DSP.Wire_Message;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Check_Status : Boolean        := False);

   procedure Call_Wire_With_Loan
     (Target       : H.Endpoint;
      Op           : CD.Op_Kind;
      Request      : DSP.Wire_Message;
      Loan         : CuBit.Memory_Loans.Buffer;
      Reply        : out DSP.Wire_Message;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Check_Status : Boolean        := True;
      Revoke_After : Boolean        := False);

   procedure Acquire_Display
     (Target      : H.Endpoint;
      Output      : DSP.Output_Number := 0;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms);

   procedure Release_Display
     (Target      : H.Endpoint;
      Output      : DSP.Output_Number := 0;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms);

   procedure Attach_Buffer
     (Target      : H.Endpoint;
      Attachment  : DSP.Attachment_Request;
      Loan        : CuBit.Memory_Loans.Buffer;
      Output      : DSP.Output_Number := 0;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms);

   procedure Pool_Attach_Buffer
     (Target      : H.Endpoint;
      Attachment  : DPP.Attachment;
      Loan        : CuBit.Memory_Loans.Buffer;
      Output      : DSP.Output_Number := 0;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms);

   procedure Pool_Lend_Buffer
     (Target      : H.Endpoint;
      Attachment  : DPP.Attachment;
      Damage_Loan : CuBit.Memory_Loans.Buffer;
      Scanout_Mem : out MO.Memory;
      Loan_Info   : out DPP.Loan;
      Output      : DSP.Output_Number := 0;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms);

   procedure Pool_Open_Session
     (Target      : H.Endpoint;
      Output      : DSP.Output_Number := 0;
      Session_ID  : out DSP.Live_ID;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms);

   procedure Pool_Submit_Frame
     (Target      : H.Endpoint;
      Frame       : DPP.Frame;
      Output      : DSP.Output_Number := 0;
      Completion  : out DPP.Completion;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds    := Default_Deadline_Ms);

end CuBit.Display.Client;
