------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for desktop.svc (FOUND-001 / Wave 0B).
--
--  @description
--  Wraps CuBit.Foundation.Contracts.Desktop for Desktop_Protocol,
--  Publication, Clipboard, Input_Batch, and Display_Capture operations,
--  enforcing Loan_Access rights, wiping sensitive clipboard loans, and
--  preserving Desktop_Protocol.Status_Code and Display_Capture.Status.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Compositor_Clipboard_Protocol;
with CuBit.Desktop_Protocol;
with CuBit.Desktop_Protocol.Publication;
with CuBit.Display_Capture;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Desktop;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages;

package CuBit.Desktop.Client is

   package F   renames CuBit.Foundation;
   package CD  renames CuBit.Foundation.Contracts.Desktop;
   package CCP renames Compositor_Clipboard_Protocol;
   package DP  renames CuBit.Desktop_Protocol;
   package Pub renames CuBit.Desktop_Protocol.Publication;
   package DC  renames CuBit.Display_Capture;
   package H   renames CuBit.Handles;

   Default_Deadline_Ms : constant F.Milliseconds := 4_000;

   type Byte_Array is array (Positive range <>) of Unsigned_8;

   type Outcome_Kind is
     (Done,
      Denied,
      Bad_Object,
      Bad_State,
      Invalid_Request,
      Unsupported,
      Resources_Exhausted,
      Capture_Refused,
      Malformed_Reply,
      Service_Unavailable,
      Timed_Out,
      Loan_Failed,
      Call_Ended,
      Call_Revoked);

   type Call_Outcome is record
      Kind           : Outcome_Kind   := Service_Unavailable;
      Status         : DP.Status_Code := DP.Success;
      Capture_Status : DC.Status      := DC.Invalid_Request;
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
      Revoke_After : Boolean           := True;
      Wipe_After   : Boolean           := True;
      Reply_Wire   : out DP.Wire_Message);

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
      Reply_Wire   : out DP.Wire_Message);

   procedure Call_Wire
     (Target       : H.Endpoint;
      Op           : CD.Op_Kind;
      Request      : DP.Wire_Message;
      Reply        : out DP.Wire_Message;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Check_Status : Boolean        := False);

   procedure Call_Wire_With_Loan
     (Target       : H.Endpoint;
      Op           : CD.Op_Kind;
      Request      : DP.Wire_Message;
      Loan         : CuBit.Memory_Loans.Buffer;
      Reply        : out DP.Wire_Message;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Check_Status : Boolean        := False;
      Revoke_After : Boolean        := True;
      Wipe_After   : Boolean        := True);

   procedure Hello
     (Target      : H.Endpoint;
      Result      : out DP.Hello_Result;
      Outcome     : out Call_Outcome;
      Revision    : DP.Protocol_Revision := DP.Current_Revision;
      Deadline_Ms : F.Milliseconds       := Default_Deadline_Ms);

   procedure Goodbye
     (Target      : H.Endpoint;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Get_Information
     (Target      : H.Endpoint;
      Info        : out DP.Information_Result;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Stage_Buffer
     (Target      : H.Endpoint;
      Request     : Pub.Stage_Request;
      Loan        : CuBit.Memory_Loans.Buffer;
      Receipt     : out Pub.Receipt;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Publish_Buffer
     (Target      : H.Endpoint;
      Request     : Pub.Publish_Request;
      Receipt     : out Pub.Receipt;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Clipboard_Offer
     (Target       : H.Endpoint;
      Request      : CCP.Offer_Request;
      Payload      : Byte_Array;
      Loan         : CuBit.Memory_Loans.Buffer;
      Receipt      : out CCP.Offer_Receipt;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms);

   procedure Clipboard_Paste
     (Target      : H.Endpoint;
      Request     : CCP.Paste_Request;
      Loan        : CuBit.Memory_Loans.Buffer;
      Output      : out Byte_Array;
      Copied_Len  : out Natural;
      Receipt     : out CCP.Paste_Receipt;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Capture_Announce
     (Target      : H.Endpoint;
      State       : DC.Session_State;
      Peer_Text   : String;
      Allowed_Now : out Boolean;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   type Capture_Info is record
      Width   : DC.Coordinate := 0;
      Height  : DC.Coordinate := 0;
      Bytes   : Unsigned_64   := 0;
      Serial  : Unsigned_64   := 0;
   end record;

   procedure Capture_Frame
     (Target      : H.Endpoint;
      Output_Idx  : Unsigned_64;
      Area        : DC.Area;
      Loan        : CuBit.Memory_Loans.Buffer;
      Info        : out Capture_Info;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

end CuBit.Desktop.Client;
