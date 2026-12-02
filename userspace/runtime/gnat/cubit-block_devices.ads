with CuBit.Handles;
------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Typed protocol shared by block-device drivers and filesystem services.
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System;
with CuBit.Memory_Loans;
with CuBit.Messages;

package CuBit.Block_Devices is
   PROTOCOL_VERSION : constant Unsigned_16 := 1;

   type Block_Operation is
     (Read_Blocks, Write_Blocks, Describe_Device, Flush_Device);
   for Block_Operation use
     (Read_Blocks     => 16#0210#,
      Write_Blocks    => 16#0211#,
      Describe_Device => 16#0212#,
      Flush_Device    => 16#0213#);

   --  Wire labels remain named constants because Ada case choices require
   --  static expressions.  This is the only numeric definition site.
   OP_READ_BLOCKS     : constant Unsigned_32 := 16#0210#;
   OP_WRITE_BLOCKS    : constant Unsigned_32 := 16#0211#;
   OP_DESCRIBE_DEVICE : constant Unsigned_32 := 16#0212#;
   OP_FLUSH_DEVICE    : constant Unsigned_32 := 16#0213#;
   --  The device's model and serial (CuBit.Device_Identities) into the
   --  first block of the caller's grant. Words as OP_READ_BLOCKS with
   --  block 0 and a count of 1. Optional: drivers that offer it decode it
   --  with CuBit.Block_Requests.Decode_Identify; others reject it.
   OP_IDENTIFY_DEVICE : constant Unsigned_32 := 16#0214#;
   --  Persistent zero-copy block ring control plane (CuBit.Request_Channels /
   --  CuBit.Block_Ring_Layout, producer-owned two-region layout):
   --  OP_OPEN_RING carries [Client_Region (Client_Ring_Pages + Data_Pages, RO),
   --  Client_Waker] with words [0 => Data_Pages, 1 .. 3 => 0], and replies
   --  REPLY_OK carrying [Server_Region (Server_Ring_Pages + Data_Pages, RO),
   --  Driver_Waker] with word 0 = Arena_Bytes.
   --  OP_CLOSE_RING tears down the caller's persistent ring (0 words).
   OP_OPEN_RING       : constant Unsigned_32 := 16#0215#;
   OP_CLOSE_RING      : constant Unsigned_32 := 16#0216#;

   REPLY_OK    : constant Unsigned_32 := 16#F000#;
   REPLY_ERROR : constant Unsigned_32 := 16#F001#;
   --  Describe only: this provider offers no device. Canonical reply has one
   --  zero word, zero flags/reserved. Not for I/O or identification faults.
   REPLY_NO_DEVICE : constant Unsigned_32 := 16#F002#;

   type Media_Kind is
     (Fixed_Media, Removable_Media, Optical_Media, Memory_Media);
   for Media_Kind use
     (Fixed_Media     => 0,
      Removable_Media => 1,
      Optical_Media   => 2,
      Memory_Media    => 3);

   type Device_Features is mod 2 ** 64;
   FEATURE_READ_ONLY : constant Device_Features := 2#0001#;
   FEATURE_REMOVABLE : constant Device_Features := 2#0010#;
   FEATURE_FLUSH     : constant Device_Features := 2#0100#;
   FEATURE_SCATTER_GATHER : constant Device_Features := 2#1000#;
   --  Contents have no persistence obligation and disappear with the driver.
   --  Completed writes remain visible to subsequent reads. Not a flush claim.
   FEATURE_VOLATILE : constant Device_Features := 2#1_0000#;

   --  Durability contract (non-volatile media):
   --  * A completed OP_WRITE_BLOCKS is visible to later reads. Without
   --    FEATURE_VOLATILE_CACHE it is also durable at completion.
   --  * FEATURE_VOLATILE_CACHE: the device may hold completed writes in a
   --    volatile cache, in any order. They become durable, all together, when
   --    a later OP_FLUSH_DEVICE completes. Order between two writes that must
   --    reach the media in sequence therefore needs a flush between them.
   --  * FEATURE_FLUSH: OP_FLUSH_DEVICE is accepted. Its completion means every
   --    write completed before it was submitted is durable. A device without
   --    a volatile cache may complete it at once.
   --  * FEATURE_FUA: OP_WRITE_BLOCKS accepts WRITE_FLAG_FUA; that write is
   --    durable at its completion, whatever the cache state. It says nothing
   --    about other writes.
   --  FEATURE_VOLATILE media (RAM) promise no persistence at all; they offer
   --  neither a flush nor FUA. A driver must not advertise a feature it cannot
   --  honour, and must reject request flags it does not advertise.
   FEATURE_VOLATILE_CACHE : constant Device_Features := 2#10_0000#;
   FEATURE_FUA            : constant Device_Features := 2#100_0000#;

   --  OP_WRITE_BLOCKS protocol flags (the tag's protocol nibble).
   WRITE_FLAG_FUA : constant CuBit.Messages.Protocol_Flags := 2#0001#;

   --  The endpoint badge that grants writes on a device whose driver
   --  requires one (HW-001 step 4: UFS). A driver offering this grant
   --  answers every request that arrives without it as if the device were
   --  read only (Describe reports FEATURE_READ_ONLY, writes are refused).
   --  Only the device's launcher can badge an endpoint with it: the
   --  kernel lets a badge be set only on an untagged endpoint held with
   --  Grant, and never replaced. ASCII "BLKWRITE".
   Write_Authority_Tag : constant Unsigned_64 := 16#424C_4B57_5249_5445#;

   subtype Logical_Block_Size is Unsigned_32 range 512 .. 65_536;

   type Device_Description is record
      blockCount        : Unsigned_64 := 0;
      logicalBlockSize  : Logical_Block_Size := 512;
      physicalBlockSize : Logical_Block_Size := 512;
      maxTransferBlocks : Unsigned_32 := 0;
      features          : Device_Features := 0;
      media             : Media_Kind := Fixed_Media;
   end record;

   --  OP_DESCRIBE_DEVICE reply words:
   --    0 = logical block count
   --    1 = logical size (low 32), physical size (high 32)
   --    2 = maximum blocks per transfer
   --    3 = features (low 32), media kind (bits 39:32), version (bits 63:48)
   function Pack_Sizes
     (logicalSize, physicalSize : Logical_Block_Size) return Unsigned_64;
   function Pack_Properties
     (features : Device_Features;
      media    : Media_Kind) return Unsigned_64;
   function Valid_Block_Size (value : Unsigned_64) return Boolean;
   function Decode_Description
     (word0, word1, word2, word3 : Unsigned_64;
      description : out Device_Description) return Boolean;

   function Is_Read_Only (description : Device_Description) return Boolean;
   function Is_Volatile (description : Device_Description) return Boolean;

   --  A completed write may still be lost to power failure until a flush.
   function Has_Volatile_Cache
     (description : Device_Description) return Boolean is
     ((description.features and FEATURE_VOLATILE_CACHE) /= 0);
   --  The device can make completed writes durable: they already are (no
   --  volatile cache), or OP_FLUSH_DEVICE commits them.
   function Can_Persist (description : Device_Description) return Boolean is
     (not Is_Volatile (description) and then
      (not Has_Volatile_Cache (description) or else
       (description.features and FEATURE_FLUSH) /= 0));
   function Supports_FUA
     (description : Device_Description) return Boolean is
     ((description.features and FEATURE_FUA) /= 0);

   --  OP_READ_BLOCKS and OP_WRITE_BLOCKS request words:
   --    0 = starting logical block address
   --    1 = shared-memory grant slot
   --    2 = logical block count
   --    3 = shared-memory grant generation
   --  Drivers must resolve the complete reference through the kernel before
   --  touching the mapped buffer.  A device read requires Write_Access; a
   --  device write requires Read_Access.

   --  A local binding to one already-authorized endpoint.  The endpoint slot
   --  is transport identity, not device identity.  When Ring_Slot /= 0,
   --  transfers and flushes flow through the persistent zero-copy ring owned
   --  by CuBit.Block_Ring_Client instead of per-request CAP_MEMORY loans.
   type Device_Session is record
      endpoint     : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      --  The volume the session's endpoint serves (0: the device's own).
      volumeKey    : Unsigned_64 := 0;
      loan         : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      grantBuffer  : System.Address := System.Null_Address;
      Read_Buffer  : System.Address := System.Null_Address;
      grantBytes   : Unsigned_32 := 0;
      --  The volume's window on the device: its first block (a GPT
      --  partition's start; 0 for a whole device). description.blockCount
      --  is then the window's length.
      firstBlock   : Unsigned_64 := 0;
      description  : Device_Description;
      Ring_Slot    : Unsigned_32 := 0;
   end record;
end CuBit.Block_Devices;
