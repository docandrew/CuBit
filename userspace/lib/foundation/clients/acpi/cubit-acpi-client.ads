------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for acpi.svc (FOUND-001 / Wave 0B).
--
--  @description
--  Wraps CuBit.Foundation.Contracts.ACPI for Power_Event_Exchange,
--  ACPI_Power_Watch_Protocol, CuBit.ACPI_Devices, and explicit
--  Read_Metrics_Label (0) observation queries. Enforces Loan_Access contracts
--  (4 KiB GPIO/HID, 16 KiB Host_Bridge) and preserves all protocol statuses.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with ACPI_Power_Observation_Protocol;
with ACPI_Power_Watch_Protocol;
with CuBit.ACPI_Devices;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.ACPI;
with CuBit.Handles;
with CuBit.Handles.Notifications;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Power_Event_Exchange;

package CuBit.ACPI.Client is

   package F   renames CuBit.Foundation;
   package CA  renames CuBit.Foundation.Contracts.ACPI;
   package APO renames ACPI_Power_Observation_Protocol;
   package PW  renames ACPI_Power_Watch_Protocol;
   package DV  renames CuBit.ACPI_Devices;
   package PE  renames CuBit.Power_Event_Exchange;
   package H   renames CuBit.Handles;

   Default_Deadline_Ms : constant F.Milliseconds := 2_000;

   type Byte_Array is array (Positive range <>) of Unsigned_8;

   type Outcome_Kind is
     (Done,
      Denied,
      Not_Ready,
      Unsupported,
      Method_Failed,
      No_Sleep_Package,
      No_Power_Button,
      Superseded,
      Stopping,
      Watch_Unavailable,
      Stale_Generation,
      Index_Out_Of_Range,
      Copy_Failed,
      Malformed_Reply,
      Service_Unavailable,
      Timed_Out,
      Loan_Failed,
      Call_Ended,
      Call_Revoked,
      Protocol_Refused);

   type Call_Outcome is record
      Kind          : Outcome_Kind      := Service_Unavailable;
      Watch_Code    : PE.Watch_Status   := PE.Malformed;
      Prepare_Code  : PE.Prepare_Status := PE.Malformed;
      Enter_Code    : PE.Enter_Status   := PE.Enter_Malformed;
      Power_Watch   : PW.Status         := PW.Malformed;
      Device_Status : DV.Status         := DV.Malformed;
   end record;

   function Succeeded (O : Call_Outcome) return Boolean is
     (O.Kind = Done);

   function Describe (O : Call_Outcome) return String;

   procedure Call_Contract
     (Target       : H.Endpoint;
      Op           : CA.Op_Kind;
      Words        : CuBit.Messages.MessageWords;
      Word_Count   : Unsigned_8;
      Loan         : CuBit.Memory_Loans.Buffer;
      Reply_Words  : out CuBit.Messages.MessageWords;
      Reply_Label  : out Unsigned_32;
      Reply_Len    : out Unsigned_8;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := False);

   procedure Call_Contract_No_Loan
     (Target       : H.Endpoint;
      Op           : CA.Op_Kind;
      Words        : CuBit.Messages.MessageWords;
      Word_Count   : Unsigned_8;
      Reply_Words  : out CuBit.Messages.MessageWords;
      Reply_Label  : out Unsigned_32;
      Reply_Len    : out Unsigned_8;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := False);

   procedure Watch_Power_Button
     (Target       : H.Endpoint;
      Request_ID   : Unsigned_64;
      Seen_Count   : Unsigned_64;
      Status_Out   : out PE.Watch_Status;
      Press_Count  : out Unsigned_64;
      Source       : out PE.Press_Source;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := True);

   procedure Prepare_To_Sleep
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      State       : PE.Sleep_State;
      Status_Out  : out PE.Prepare_Status;
      Detail      : out Unsigned_64;
      Sleep_Types : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (PE.Prepare_Budget_Milliseconds));

   procedure Enter_Sleep_State
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      State       : PE.Sleep_State;
      Status_Out  : out PE.Enter_Status;
      Detail      : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := F.Milliseconds (PE.Enter_Budget_Milliseconds));

   procedure Watch_Power_Sources
     (Target       : H.Endpoint;
      Request_ID   : Unsigned_64;
      Seen_Gen     : Unsigned_64;
      Status_Out   : out PW.Status;
      New_Gen      : out Unsigned_64;
      Schema       : out Unsigned_64;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := True);

   procedure Devices_Subscribe
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Waker       : H.Notifications.Waker;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   type Devices_Setup_Info is record
      Phase_Now   : DV.Phase      := DV.Starting;
      GPIO        : DV.GPIO_State := DV.None;
      HID_Offers  : Natural       := 0;
      Host_Roots  : Natural       := 0;
      Generation  : Unsigned_64   := 0;
   end record;

   procedure Devices_Setup_Status
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Info        : out Devices_Setup_Info;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Devices_Read_GPIO
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Loan        : CuBit.Memory_Loans.Buffer;
      Payload_Len : out Natural;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Devices_Release_GPIO
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Answer      : DV.GPIO_Answer;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Devices_Read_HID_Offer
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Offer_Index : Positive;
      Loan        : CuBit.Memory_Loans.Buffer;
      Payload_Len : out Natural;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Devices_Read_Host_Bridge
     (Target      : H.Endpoint;
      Request_ID  : Unsigned_64;
      Root_Index  : Positive;
      Loan        : CuBit.Memory_Loans.Buffer;
      Payload_Len : out Natural;
      Status_Out  : out DV.Status;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   --  Explicit wrapper for ACPI_Power_Observation_Protocol.Read_Metrics_Label (0).
   procedure Read_Metrics_Page
     (Target        : H.Endpoint;
      Page          : Unsigned_64;
      Max_Age_Us    : Unsigned_64;
      Subpage       : Unsigned_64;
      Expected_Gen  : Unsigned_64;
      Reply_Words   : out CuBit.Messages.MessageWords;
      Outcome       : out Call_Outcome;
      Deadline_Ms   : F.Milliseconds := Default_Deadline_Ms);

end CuBit.ACPI.Client;
