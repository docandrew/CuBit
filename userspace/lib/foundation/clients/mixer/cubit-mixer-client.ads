------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical typed client for mixer.svc (FOUND-001 / Wave 0B).
--
--  @description
--  Wraps CuBit.Foundation.Contracts.Mixer for master audio control
--  (Get_State, Set_State, Set_Output), client stream open/close/volume/pan/
--  playback/wake, and Bluetooth A2DP sink attach/detach, using HIPC handle
--  transfer for shared audio rings and preserving protocol refusals.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Audio_Control;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Mixer;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Messages;

package CuBit.Mixer.Client is

   package F    renames CuBit.Foundation;
   package CM   renames CuBit.Foundation.Contracts.Mixer;
   package AC   renames CuBit.Audio_Control;
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package MO   renames CuBit.Handles.Memory_Objects;

   Default_Deadline_Ms : constant F.Milliseconds := 4_000;

   type Stream_ID is new Natural;

   type Stream_Direction is (Direction_Playback, Direction_Capture);
   for Stream_Direction use (Direction_Playback => 0, Direction_Capture => 1);

   type Outcome_Kind is
     (Done,
      Malformed_Reply,
      Service_Unavailable,
      Timed_Out,
      Handle_Failed,
      Call_Ended,
      Call_Revoked,
      Protocol_Refused);

   type Call_Outcome is record
      Kind : Outcome_Kind := Service_Unavailable;
   end record;

   function Succeeded (O : Call_Outcome) return Boolean is
     (O.Kind = Done);

   function Describe (O : Call_Outcome) return String;

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CM.Op_Kind;
      Words       : CuBit.Messages.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out CuBit.Messages.MessageWords;
      Reply_Len   : out Unsigned_8;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Read_Master_State
     (Target      : H.Endpoint;
      State       : out AC.State;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Set_Master_State
     (Target      : H.Endpoint;
      Level       : AC.Percent;
      Muted       : Boolean;
      State       : out AC.State;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Select_Output
     (Target      : H.Endpoint;
      Device      : AC.Output_Device;
      State       : out AC.State;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   type Open_Stream_Result is record
      Stream      : Stream_ID   := 0;
      Ring_Mem    : MO.Memory   := MO.No_Memory;
      Header_Size : Unsigned_64 := 0;
      Data_Size   : Unsigned_64 := 0;
   end record;

   procedure Open_Stream
     (Target      : H.Endpoint;
      Sample_Rate : Unsigned_32;
      Channels    : Unsigned_16;
      Format      : Unsigned_16;
      Direction   : Stream_Direction := Direction_Playback;
      Result      : out Open_Stream_Result;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Close_Stream
     (Target      : H.Endpoint;
      Stream      : Stream_ID;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Set_Stream_Volume
     (Target      : H.Endpoint;
      Stream      : Stream_ID;
      Volume_16   : Unsigned_32;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Get_Stream_Volume
     (Target      : H.Endpoint;
      Stream      : Stream_ID;
      Volume_16   : out Unsigned_32;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Set_Stream_Pan
     (Target      : H.Endpoint;
      Stream      : Stream_ID;
      Pan_16      : Unsigned_32;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Wake_Mixer
     (Target      : H.Endpoint;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   type Playback_Stats is record
      Buffered_Frames : Unsigned_64 := 0;
      Device_Frames   : Unsigned_64 := 0;
      Device_Total    : Unsigned_64 := 0;
   end record;

   procedure Get_Playback_Stats
     (Target      : H.Endpoint;
      Stream      : Stream_ID;
      Stats       : out Playback_Stats;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

   procedure Attach_BT_Sink
     (Target      : H.Endpoint;
      Ring_Mem    : HIPC.Sent_Handle;
      Exclusive   : Boolean;
      Outcome     : out Call_Outcome;
      Has_Waker   : Boolean               := False;
      Waker       : H.Notifications.Waker := H.Notifications.No_Waker;
      Deadline_Ms : F.Milliseconds        := Default_Deadline_Ms);

   procedure Detach_BT_Sink
     (Target      : H.Endpoint;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms);

end CuBit.Mixer.Client;
