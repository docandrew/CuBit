------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The boot medium's read-only Block.Device.V1 endpoint: one deferred
--  read at a time, through private USB DMA (Storage_Requests routes its
--  requests here).
------------------------------------------------------------------------------
with Interfaces;
with CuBit.Messages;

package Optical_Service is
   --  Initializes the Block_Endpoint state.
   procedure Start;
   --  Answers finished commands, cancels late ones, and polls active rings.
   procedure Complete (Progressed : out Boolean);
   --  A read is in flight.
   function Busy return Boolean;
   --  True when any active ring has unconsumed submissions.
   function Any_Ring_Work_Pending return Boolean;
   --  Arms active rings before sleeping (Dekker-ordered).
   procedure Arm_Rings (Work_Pending : out Boolean);
   --  Disarms active rings after waking.
   procedure Disarm_Rings;
   --  Closes all active optical rings (e.g., on fault or driver quiesce).
   procedure Close_All_Rings;
   --  Takes one request from the filesystem (already received).
   procedure Serve (Sender : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message)
     with Pre => not Busy;
   function Expired_Commands return Interfaces.Unsigned_64;
   function Refused_Writes return Interfaces.Unsigned_64;
end Optical_Service;
