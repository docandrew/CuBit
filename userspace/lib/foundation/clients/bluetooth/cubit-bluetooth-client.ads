------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for bluetooth.svc (FOUND-001.4).
--
--  @description
--  Reads opcodes and Loan_Access directly from CuBit.Bluetooth_Protocol.Contract,
--  owns late-introduction binding and reusable device-name loan management,
--  and preserves every distinct transport and protocol refusal for UI/CLI layers.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Protocol;
with CuBit.Bluetooth_Types;
with CuBit.Foundation;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages;

package CuBit.Bluetooth.Client is

   package BP renames CuBit.Bluetooth_Protocol;
   package BT renames CuBit.Bluetooth_Types;
   package F  renames CuBit.Foundation;
   package H  renames CuBit.Handles;

   Default_Deadline_Ms : constant F.Milliseconds := 200;

   type Outcome_Kind is
     (Done,
      Service_Unavailable,
      Timed_Out,
      Loan_Failed,
      Unauthorized,
      No_Adapter,
      Invalid_Arg,
      Not_Found,
      Busy,
      HCI_Failed,
      Protocol_Error);

   function Succeeded (O : Outcome_Kind) return Boolean is (O = Done);
   function Describe (O : Outcome_Kind) return String;
   function Decode_Error (Raw : Unsigned_64) return Outcome_Kind;

   type Session is limited private;

   procedure Bind
     (S         : in out Session;
      Present   : Boolean;
      Endpoint  : H.Endpoint;
      Late_Name : String := "bluetooth");

   function Available (S : in out Session) return Boolean;
   function Consume_Just_Arrived (S : in out Session) return Boolean;
   --  Refresh the endpoint via procmgr after a live bluetooth.svc hot-swap.
   procedure Refresh
     (S          : in out Session;
      Refreshed  : out Boolean;
      Timeout_Ms : F.Milliseconds := 150);
   procedure Close (S : in out Session);

   procedure Call_Op
     (S           : in out Session;
      Op          : BP.Op_Kind;
      Words       : CuBit.Messages.MessageWords := [others => 0];
      Word_Count  : Unsigned_8 := 0;
      Reply_Words : out CuBit.Messages.MessageWords;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Get_Device_With_Name
     (S           : in out Session;
      Index       : BP.Device_Index;
      Reply_Words : out CuBit.Messages.MessageWords;
      Name        : out String;
      Name_Len    : out Natural;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Set_Powered
     (S           : in out Session;
      Enabled     : Boolean;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Start_Scan
     (S           : in out Session;
      Mode        : Unsigned_64 := BP.Scan_Mode_Dual;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Stop_Scan
     (S           : in out Session;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Select_Audio_Sink
     (S           : in out Session;
      Addr_Packed : Unsigned_64;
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

end CuBit.Bluetooth.Client;
