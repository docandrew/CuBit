------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The controller's USB disks as Block.Device.V1, on the block driver
--  contract (CuBit.Block_Driver, DEV-002): READ/WRITE(10) or (16) and
--  SYNCHRONIZE CACHE through XHCI's bulk-only transport, one command at a
--  time across the controller (BOT has no queueing; the bulk buffers are
--  shared).
--
--  @description
--  Each disk is reached only through its unit badge
--  (CuBit.Block_Unit_Badges): devmgr hands the filesystem a copy of
--  xhci.drv's endpoint badged with the unit, which is that disk's write
--  grant (never the boot medium's: it has no unit). A medium that is
--  write protected (MODE SENSE WP, or DATA PROTECT on a write) is read
--  only. When a disk goes away, Describe answers that there is no device,
--  every request through its badge fails at once, and a command in flight
--  is answered as failed: nothing waits on a missing disk.
------------------------------------------------------------------------------
with Interfaces;
with CuBit.Messages;
with CuBit.Block_Unit_Badges;

package USB_Disk_Service is
   --  Initializes the Block_Endpoint state.
   procedure Start;
   --  Answers finished commands, cancels late ones, and polls active rings.
   procedure Complete (Progressed : out Boolean);
   --  A command is in flight.
   function Busy return Boolean;
   --  True when any active ring has unconsumed submissions.
   function Any_Ring_Work_Pending return Boolean;
   --  Arms active rings before sleeping (Dekker-ordered).
   procedure Arm_Rings (Work_Pending : out Boolean);
   --  Disarms active rings after waking.
   procedure Disarm_Rings;
   --  Closes any persistent rings bound to Unit (e.g., on disk detach).
   procedure Close_Rings_For_Unit (Unit : CuBit.Block_Unit_Badges.Unit);
   --  Closes all persistent rings across all units (e.g., on driver quiesce).
   procedure Close_All_Rings;
   --  Takes one request (already received) for Unit's disk.
   procedure Serve
     (Sender : CuBit.Messages.Process_ID; Request : CuBit.Messages.Message;
      Unit : CuBit.Block_Unit_Badges.Unit)
     with Pre => not Busy;
   function Expired_Commands return Interfaces.Unsigned_64;
   function Refused_Writes return Interfaces.Unsigned_64;
end USB_Disk_Service;
