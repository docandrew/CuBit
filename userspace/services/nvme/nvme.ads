------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  NVMe controller register definitions and queue entry types.
--
--  Reference: NVM Express Base Specification, Revision 2.0
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System;
with CuBit.Device_Identities;
with CuBit.Device_Interrupts;
with CuBit.Handles;
with NVMe_Layout;
with NVMe_Queue_Cursors;

package NVMe is

   ---------------------------------------------------------------------------
   --  Controller Register Offsets (within BAR0 MMIO)
   ---------------------------------------------------------------------------
   REG_CAP   : constant := 16#00#;  --  Controller Capabilities (8 bytes)
   REG_VS    : constant := 16#08#;  --  Version (4 bytes)
   REG_CC    : constant := 16#14#;  --  Controller Configuration (4 bytes)
   REG_CSTS  : constant := 16#1C#;  --  Controller Status (4 bytes)
   REG_AQA   : constant := 16#24#;  --  Admin Queue Attributes (4 bytes)
   REG_ASQ   : constant := 16#28#;  --  Admin SQ Base Address (8 bytes)
   REG_ACQ   : constant := 16#30#;  --  Admin CQ Base Address (8 bytes)

   --  Doorbells start at offset 0x1000; stride from CAP.DSTRD
   DOORBELL_BASE : constant := 16#1000#;

   ---------------------------------------------------------------------------
   --  Controller Configuration (CC) bits
   ---------------------------------------------------------------------------
   CC_EN     : constant Unsigned_32 := 16#0000_0001#;  --  Enable
   --  I/O SQ entry size = 6 (64 bytes = 2^6)
   CC_IOSQES : constant Unsigned_32 := Shift_Left (6, 16);
   --  I/O CQ entry size = 4 (16 bytes = 2^4)
   CC_IOCQES : constant Unsigned_32 := Shift_Left (4, 20);

   ---------------------------------------------------------------------------
   --  Controller Status (CSTS) bits
   ---------------------------------------------------------------------------
   CSTS_RDY  : constant Unsigned_32 := 16#0000_0001#;

   ---------------------------------------------------------------------------
   --  Admin Command Opcodes
   ---------------------------------------------------------------------------
   ADMIN_IDENTIFY      : constant Unsigned_8 := 16#06#;
   ADMIN_CREATE_IO_CQ  : constant Unsigned_8 := 16#05#;
   ADMIN_CREATE_IO_SQ  : constant Unsigned_8 := 16#01#;

   ---------------------------------------------------------------------------
   --  I/O Command Opcodes
   ---------------------------------------------------------------------------
   IO_READ  : constant Unsigned_8 := 16#02#;
   IO_WRITE : constant Unsigned_8 := 16#01#;
   IO_FLUSH : constant Unsigned_8 := 16#00#;

   --  Read/Write CDW12 Force Unit Access: the write is durable at completion.
   CDW12_FUA : constant Unsigned_32 := Shift_Left (1, 30);

   --  Identify Controller: Serial Number (SN, bytes 4..23), Model Number
   --  (MN, bytes 24..63), and Volatile Write Cache byte (byte 525).
   IDENTIFY_SERIAL_OFFSET : constant := 4;
   IDENTIFY_SERIAL_BYTES  : constant := 20;
   IDENTIFY_MODEL_OFFSET  : constant := 24;
   IDENTIFY_MODEL_BYTES   : constant := 40;
   IDENTIFY_VWC_OFFSET    : constant := 525;
   VWC_PRESENT : constant Unsigned_8 := 16#01#;

   ---------------------------------------------------------------------------
   --  Identify CNS values
   ---------------------------------------------------------------------------
   CNS_NAMESPACE  : constant Unsigned_32 := 0;
   CNS_CONTROLLER : constant Unsigned_32 := 1;

   ---------------------------------------------------------------------------
   --  Queue Depth (NVMe_Queue_Cursors)
   ---------------------------------------------------------------------------
   QUEUE_DEPTH : constant := NVMe_Queue_Cursors.Queue_Depth;

   ---------------------------------------------------------------------------
   --  Submission Queue Entry (64 bytes)
   ---------------------------------------------------------------------------
   type SubmissionEntry is record
      cdw0  : Unsigned_32;  --  opcode(7:0), fuse(9:8), psdt(15:14), cid(31:16)
      nsid  : Unsigned_32;  --  Namespace ID
      cdw2  : Unsigned_32;  --  Reserved
      cdw3  : Unsigned_32;  --  Reserved
      mptr  : Unsigned_64;  --  Metadata Pointer
      prp1  : Unsigned_64;  --  PRP Entry 1
      prp2  : Unsigned_64;  --  PRP Entry 2
      cdw10 : Unsigned_32;
      cdw11 : Unsigned_32;
      cdw12 : Unsigned_32;
      cdw13 : Unsigned_32;
      cdw14 : Unsigned_32;
      cdw15 : Unsigned_32;
   end record with Convention => C, Size => 512;

   for SubmissionEntry use record
      cdw0  at  0 range 0 .. 31;
      nsid  at  4 range 0 .. 31;
      cdw2  at  8 range 0 .. 31;
      cdw3  at 12 range 0 .. 31;
      mptr  at 16 range 0 .. 63;
      prp1  at 24 range 0 .. 63;
      prp2  at 32 range 0 .. 63;
      cdw10 at 40 range 0 .. 31;
      cdw11 at 44 range 0 .. 31;
      cdw12 at 48 range 0 .. 31;
      cdw13 at 52 range 0 .. 31;
      cdw14 at 56 range 0 .. 31;
      cdw15 at 60 range 0 .. 31;
   end record;

   NULL_SUBMISSION : constant SubmissionEntry :=
     (cdw0 => 0, nsid => 0, cdw2 => 0, cdw3 => 0,
      mptr => 0, prp1 => 0, prp2 => 0,
      cdw10 => 0, cdw11 => 0, cdw12 => 0,
      cdw13 => 0, cdw14 => 0, cdw15 => 0);

   ---------------------------------------------------------------------------
   --  Completion Queue Entry (16 bytes)
   ---------------------------------------------------------------------------
   type CompletionEntry is record
      dw0    : Unsigned_32;  --  Command-specific
      dw1    : Unsigned_32;  --  Reserved
      sqHead : Unsigned_16;  --  SQ Head Pointer
      sqId   : Unsigned_16;  --  SQ Identifier
      cid    : Unsigned_16;  --  Command Identifier
      status : Unsigned_16;  --  Status Field (phase bit = bit 0)
   end record with Convention => C, Size => 128;

   for CompletionEntry use record
      dw0    at  0 range 0 .. 31;
      dw1    at  4 range 0 .. 31;
      sqHead at  8 range 0 .. 15;
      sqId   at 10 range 0 .. 15;
      cid    at 12 range 0 .. 15;
      status at 14 range 0 .. 15;
   end record;

   ---------------------------------------------------------------------------
   --  Queue Arrays
   ---------------------------------------------------------------------------
   type SQArray is array (Natural range 0 .. QUEUE_DEPTH - 1) of SubmissionEntry
     with Convention => C, Volatile_Components;

   type CQArray is array (Natural range 0 .. QUEUE_DEPTH - 1) of CompletionEntry
     with Convention => C, Volatile_Components;

   ---------------------------------------------------------------------------
   --  DMA layout (NVMe_Layout)
   ---------------------------------------------------------------------------
   DMA_VIRT_BASE     : constant := NVMe_Layout.DMA_Virtual_Base;
   PAGE_SIZE         : constant := NVMe_Layout.Page_Bytes;

   ADMIN_SQ_OFFSET   : constant := NVMe_Layout.Admin_SQ_Offset;
   ADMIN_CQ_OFFSET   : constant := NVMe_Layout.Admin_CQ_Offset;
   IO_SQ_OFFSET      : constant := NVMe_Layout.IO_SQ_Offset;
   IO_CQ_OFFSET      : constant := NVMe_Layout.IO_CQ_Offset;
   IDENTIFY_OFFSET   : constant := NVMe_Layout.Identify_Offset;
   DATA_BUF_PAGES    : constant := NVMe_Layout.Data_Pages;

   ---------------------------------------------------------------------------
   --  BAR0 mapping virtual address
   ---------------------------------------------------------------------------
   BAR_VIRT_BASE     : constant := 16#0000_6000_0000_0000#;
   BAR_MAP_PAGES     : constant := 4;  --  16KB

   ---------------------------------------------------------------------------
   --  Controller state
   ---------------------------------------------------------------------------

   --  Initialize the NVMe controller.
   --  registers = the device-memory handle covering BAR0 (its manifest's
   --  "registers" binding); barPhys = BAR0's physical address;
   --  dmaPhys = DMA region physical address (for queue base addresses)
   procedure initController
     (registers : CuBit.Handles.Device_Memory; barPhys : Unsigned_64; dmaPhys : Unsigned_64);

   --  Identify Controller (admin opcode 0x06, CNS=1)
   procedure identifyController;

   --  Identify Namespace 1 (admin opcode 0x06, CNS=0)
   --  Sets nsBlockCount and nsSectorSize.
   procedure identifyNamespace;

   --  Create I/O submission and completion queues. With interrupts, the
   --  completion queue signals MSI-X entry CuBit.NVMe_Control
   --  .Completion_Message, which devmgr has programmed; otherwise
   --  completions are polled.
   procedure setInterruptReceiver (R : CuBit.Device_Interrupts.Receiver);

   procedure createIOQueues (interrupts : Boolean; ok : out Boolean);

   --  Whether completions interrupt (createIOQueues succeeded with MSI-X).
   interruptsEnabled : Boolean := False;

   --  Print how completion waits ended (interrupts, expired slices).
   procedure reportWaits;

   --  Read sectors from namespace 1 via I/O queue.
   --  lba    = starting logical block address
   --  count  = number of sectors (each nsSectorSize bytes)
   --  buf    = destination address in driver's address space
   --  Returns number of bytes read, or 0 on error.
   function readBlocks
     (lba   : Unsigned_64;
      count : Unsigned_32;
      buf   : System.Address) return Unsigned_64;

   --  Write sectors to namespace 1 via I/O queue.
   --  lba    = starting logical block address
   --  count  = number of sectors (each nsSectorSize bytes)
   --  buf    = source address in driver's address space
   --  Returns number of bytes written, or 0 on error.
   function writeBlocks
     (lba   : Unsigned_64;
      count : Unsigned_32;
      buf   : System.Address;
      fua   : Boolean := False) return Unsigned_64;

   --  Commit namespace 1's completed writes to nonvolatile media.
   function flush return Boolean;

   --  Asynchronous multi-slot I/O (up to Flight_Slots concurrent single-chunk
   --  commands up to min(Chunk_Bytes, maxTransferBytes)).
   subtype Async_Slot is NVMe_Layout.Flight_Slot;

   procedure Post_Async_Transfer
     (Slot     : Async_Slot;
      Is_Write : Boolean;
      LBA      : Unsigned_64;
      Count    : Unsigned_32;
      Buf      : System.Address;
      FUA      : Boolean;
      Posted   : out Boolean);

   procedure Post_Async_Flush
     (Slot   : Async_Slot;
      Posted : out Boolean);

   --  Drain posted hardware CQEs into per-slot completion records.
   procedure Poll_Completions;

   function Async_Done (Slot : Async_Slot) return Boolean;

   function All_Hardware_Free return Boolean;

   procedure Collect_Async
     (Slot   : Async_Slot;
      Moved  : out Unsigned_64;
      Passed : out Boolean);

   procedure Cancel_Async (Slot : Async_Slot);

   --  Every command ends: completed, failed by the controller, or (after
   --  NVMe_Recovery's abort / reset / re-issue) failed as timed out or
   --  offline. A late or foreign completion is consumed and discarded by
   --  identifier (NVMe_Command_Ids), never taken for another command, and
   --  no recovery latches: a reset that succeeds restores service.

   --  Namespace info (populated after identifyNamespace)
   nsBlockCount : Unsigned_64 := 0;
   nsSectorSize : Unsigned_32 := 512;

   --  Max transfer size in bytes (set from MDTS or clamped to buffer)
   maxTransferBytes : Unsigned_64 := 0;

   --  Identify Controller VWC: completed writes may sit in a volatile cache
   --  until a Flush. Assumed present until Identify says otherwise.
   volatileWriteCache : Boolean := True;

   --  Controller hardware identity (Model and Serial from Identify Controller
   --  CNS=1, bytes 24..63 and 4..23), exposed via OP_IDENTIFY_DEVICE for the
   --  installer's confirmation check (SYS-001).
   controllerIdentity : CuBit.Device_Identities.Identity :=
     CuBit.Device_Identities.No_Identity;

end NVMe;
