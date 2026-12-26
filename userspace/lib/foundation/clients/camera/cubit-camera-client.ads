------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for camera.svc (FOUND-001.4).
--
--  @description
--  Reads opcodes directly from CuBit.Camera_Protocol.Contract, owns late-
--  introduction binding, and returns distinct typed outcomes separating
--  transport failures from every camera.svc refusal.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Camera_Protocol;
with CuBit.Foundation;
with CuBit.Handles;
with CuBit.Messages;

package CuBit.Camera.Client is

   package CP renames CuBit.Camera_Protocol;
   package F  renames CuBit.Foundation;
   package H  renames CuBit.Handles;

   Default_Deadline_Ms : constant F.Milliseconds := 100;

   type Outcome_Kind is
     (Done,
      Service_Unavailable,
      Timed_Out,
      No_Camera,
      Bad_Buffer,
      Too_Many_Sessions,
      Bad_Session,
      Hardware_Failed,
      Unsupported,
      Unauthorized,
      Protocol_Error);

   function Succeeded (O : Outcome_Kind) return Boolean is (O = Done);
   function Describe (O : Outcome_Kind) return String;
   function Decode_Error (Raw : Unsigned_64) return Outcome_Kind;

   type Privacy_Snapshot is record
      Camera_Present : Boolean     := False;
      Streaming      : Boolean     := False;
      Privacy_LED_On : Boolean     := False;
      Active_Count   : Natural     := 0;
      Total_Frames   : Unsigned_64 := 0;
      Generation     : Unsigned_64 := 0;
   end record;

   type Session is limited private;

   procedure Bind
     (S         : in out Session;
      Present   : Boolean;
      Endpoint  : H.Endpoint;
      Late_Name : String := "camera");

   function Available (S : in out Session) return Boolean;
   function Consume_Just_Arrived (S : in out Session) return Boolean;

   procedure Get_Privacy_Status
     (S           : in out Session;
      Snapshot    : out Privacy_Snapshot;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Call_Op
     (S           : in out Session;
      Op          : CP.Op_Kind;
      Words       : CuBit.Messages.MessageWords := [others => 0];
      Word_Count  : Unsigned_8 := 0;
      Reply_Words : out CuBit.Messages.MessageWords;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

private
   type Session is limited record
      EP           : H.Endpoint := H.No_Endpoint;
      Uses_Late    : Boolean := False;
      Just_Arrived : Boolean := False;
   end record;

end CuBit.Camera.Client;
