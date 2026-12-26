--  Hosted regression tests for the shared Block.Device.V1 front end in the
--  configurations its drivers use: NVMe (flush, FUA, volatile cache, 4 KiB
--  blocks), USB optical (read only, 2 KiB, 16 blocks), ATA, an absent
--  device and a faulted one. The kernel grant API is the ram-block fixture.
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Memory_Grants; use CuBit.Memory_Grants;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Block_Requests; use CuBit.Block_Requests;
with CuBit.Disk_Install;
with CuBit.Authority_Policy;
with CuBit.Device_Identities;
with Proof_Device; use Proof_Device;
with Block_Script;

procedure Main is
   Owner   : constant Process_ID := From_Word (42);
   Foreign : constant Process_ID := From_Word (43);
   Checks : Natural := 0;

   NVMe : constant Device_State :=
     (Presence => Available, Blocks => 64, Logical_Size => 4096,
      Physical_Size => 4096, Max_Transfer => 32,
      Features => FEATURE_FLUSH or FEATURE_FUA or FEATURE_VOLATILE_CACHE,
      Media => Fixed_Media);
   Optical : constant Device_State :=
     (Presence => Available, Blocks => 100, Logical_Size => 2048,
      Physical_Size => 2048, Max_Transfer => 16,
      Features => FEATURE_READ_ONLY or FEATURE_REMOVABLE,
      Media => Optical_Media);
   ATA : constant Device_State :=
     (Presence => Available, Blocks => 16#1000_0000#, Logical_Size => 512,
      Physical_Size => 512, Max_Transfer => 255,
      Features => FEATURE_FLUSH, Media => Fixed_Media);

   function Request
     (Label : Unsigned_32; LBA, Count : Unsigned_64;
      Flags : Protocol_Flags := 0) return Message is
     ((tag => (label => Label, length => 4, protocol => Flags, ipc => <>,
               reserved => 0),
       authorityTag => 0, words => [LBA, 0, Count, 0], senderDomain => <>));

   function Bare (Label : Unsigned_32) return Message is
     ((tag => (label => Label, length => 0, protocol => 0, ipc => <>,
               reserved => 0),
       authorityTag => 0, words => [others => 0], senderDomain => <>));

   Response : Message;

   --  One request to a device in State, through the production driver endpoint.
   procedure Handle
     (State : Device_State; Sender : Process_ID; Item : Message;
      Answer : out Message) is
   begin
      Current := State;
      Server.Start (State, CuBit.Device_Identities.No_Identity);
      Block_Script.Push (Item, Sender);
      Block_Script.Taken := Block_Script.Queued;
      Server.Serve (Sender, Item);
      Answer := Block_Script.Last.Response;
   end Handle;

   procedure Expect_Reject (State : Device_State; Item : Message) is
      Before_Transfers : constant Natural := Transfers;
      Before_Flushes : constant Natural := Flush_Calls;
      Before_Acquires : constant Natural := Acquires;
   begin
      Handle (State, Owner, Item, Response);
      pragma Assert (Response.tag.label = REPLY_ERROR and
                     Response.tag.length = 1 and Response.words (0) = 0);
      pragma Assert (Transfers = Before_Transfers and
                     Flush_Calls = Before_Flushes and Acquires = Before_Acquires);
      pragma Assert (Decode (Item, State).Kind = Rejected or
                     Item.tag.label = OP_FLUSH_DEVICE);
      Checks := Checks + 1;
   end Expect_Reject;

   procedure Expect_Transfer
     (State : Device_State; Item : Message; Direction : Transfer_Direction;
      FUA : Boolean := False)
   is
      Before : constant Natural := Transfers;
   begin
      Handle (State, Owner, Item, Response);
      pragma Assert (Transfers = Before + 1 and Active = 0);
      pragma Assert (Last_Item.Direction = Direction and
                     Last_Item.Force_Unit_Access = FUA and
                     Last_Item.First_Block = Item.words (0) and
                     Last_Item.Count = Item.words (2));
      pragma Assert (Response.tag.label = REPLY_OK and
                     Response.tag.length = 1 and
                     Response.words (0) = Bytes (Last_Item));
      Checks := Checks + 1;
   end Expect_Transfer;

   Description : Device_Description;
   OK : Boolean;
begin
   --  Describe: each presence answers as the protocol says.
   Handle (NVMe, Owner, Bare (OP_DESCRIBE_DEVICE), Response);
   pragma Assert (Response.tag.label = REPLY_OK and Response.tag.length = 4);
   OK := Decode_Description
     (Response.words (0), Response.words (1), Response.words (2),
      Response.words (3), Description);
   pragma Assert (OK and Description.blockCount = 64 and
                  Description.logicalBlockSize = 4096 and
                  Description.maxTransferBlocks = 32 and
                  Has_Volatile_Cache (Description) and
                  Supports_FUA (Description) and Can_Persist (Description));
   Handle (Optical, Owner, Bare (OP_DESCRIBE_DEVICE), Response);
   OK := Decode_Description
     (Response.words (0), Response.words (1), Response.words (2),
      Response.words (3), Description);
   pragma Assert (OK and Is_Read_Only (Description) and
                  Description.media = Optical_Media);
   Handle ((Presence => No_Device), Owner, Bare (OP_DESCRIBE_DEVICE),
                  Response);
   pragma Assert (Response.tag.label = REPLY_NO_DEVICE and
                  Response.tag.length = 1 and Response.words (0) = 0);
   Handle ((Presence => Faulted), Owner, Bare (OP_DESCRIBE_DEVICE),
                  Response);
   pragma Assert (Response.tag.label = REPLY_ERROR);
   pragma Assert (Acquires = 0 and Transfers = 0);

   --  Malformed describes and unknown operations.
   declare
      Item : Message := Bare (OP_DESCRIBE_DEVICE);
   begin
      Item.tag.length := 1; Expect_Reject (NVMe, Item);
      Item.tag.length := 0; Item.tag.protocol := 1; Expect_Reject (NVMe, Item);
      Item.tag.protocol := 0; Item.tag.reserved := 1; Expect_Reject (NVMe, Item);
      Expect_Reject (NVMe, Bare (OP_IDENTIFY_DEVICE));
   end;

   --  Every driver answers a well-formed identify itself (DEV-002): the
   --  device sees no transfer and the grant goes back.
   declare
      Before : constant Natural := Transfers;
   begin
      Handle (NVMe, Owner, Request (OP_IDENTIFY_DEVICE, 0, 1), Response);
      pragma Assert (Response.tag.label = REPLY_OK and Response.words (0) = 4096
                     and Transfers = Before and Active = 0);
      Checks := Checks + 1;
   end;

   --  NVMe: reads, writes, FUA only on writes, short transfers.
   Expect_Transfer (NVMe, Request (OP_READ_BLOCKS, 63, 1), Device_Read);
   Expect_Transfer (NVMe, Request (OP_WRITE_BLOCKS, 0, 1), Device_Write);
   Expect_Transfer
     (NVMe, Request (OP_WRITE_BLOCKS, 5, 1, WRITE_FLAG_FUA), Device_Write,
      FUA => True);
   Expect_Reject (NVMe, Request (OP_READ_BLOCKS, 5, 1, WRITE_FLAG_FUA));
   Expect_Reject (NVMe, Request (OP_WRITE_BLOCKS, 5, 1, 2));
   Expect_Reject (NVMe, Request (OP_READ_BLOCKS, 64, 1));
   Expect_Reject (NVMe, Request (OP_READ_BLOCKS, 63, 2));
   Expect_Reject (NVMe, Request (OP_READ_BLOCKS, 0, 33));
   Expect_Reject (NVMe, Request (OP_READ_BLOCKS, 0, 0));
   Expect_Reject (NVMe, Request (OP_READ_BLOCKS, Unsigned_64'Last, 2));
   Expect_Reject (NVMe, Request (OP_READ_BLOCKS, 1, Unsigned_64'Last));
   declare
      Item : Message := Request (OP_READ_BLOCKS, 0, 1);
   begin
      Item.words (1) := 1; Expect_Reject (NVMe, Item);
      Item.words (1) := 0; Item.words (3) := 7; Expect_Reject (NVMe, Item);
      Item.words (3) := 0; Item.tag.length := 3; Expect_Reject (NVMe, Item);
      Item.tag.length := 4; Item.tag.reserved := 1; Expect_Reject (NVMe, Item);
   end;

   --  A short transfer is an error that keeps the completed prefix.
   Short_By := 512;
   Handle (NVMe, Owner, Request (OP_READ_BLOCKS, 0, 1), Response);
   pragma Assert (Response.tag.label = REPLY_ERROR and
                  Response.words (0) = 4096 - 512 and Active = 0);
   Short_By := 0;
   --  A grant the kernel refuses (here: larger than the loan) moves nothing.
   declare
      Before : constant Natural := Transfers;
   begin
      Handle (NVMe, Owner, Request (OP_READ_BLOCKS, 0, 2), Response);
      pragma Assert (Response.tag.label = REPLY_ERROR and
                     Response.words (0) = 0 and Transfers = Before);
      Handle (NVMe, Foreign, Request (OP_READ_BLOCKS, 0, 1), Response);
      pragma Assert (Response.tag.label = REPLY_ERROR and Transfers = Before);
   end;
   --  A failed grant return makes the outcome uncertain: zero bytes.
   Allow_Return := False;
   Handle (NVMe, Owner, Request (OP_WRITE_BLOCKS, 0, 1), Response);
   pragma Assert (Response.tag.label = REPLY_ERROR and Response.words (0) = 0);
   Allow_Return := True;

   --  Flush goes to the driver only when advertised, and reports its result.
   Handle (NVMe, Owner, Bare (OP_FLUSH_DEVICE), Response);
   pragma Assert (Response.tag.label = REPLY_OK and Flush_Calls = 1);
   Flush_Result := False;
   Handle (NVMe, Owner, Bare (OP_FLUSH_DEVICE), Response);
   pragma Assert (Response.tag.label = REPLY_ERROR and Flush_Calls = 2);
   Flush_Result := True;
   declare
      Item : Message := Bare (OP_FLUSH_DEVICE);
   begin
      Item.tag.length := 1; Expect_Reject (NVMe, Item);
   end;
   Expect_Reject (Optical, Bare (OP_FLUSH_DEVICE));
   pragma Assert (Flush_Calls = 2);

   --  Optical: read only, 16-block transfers.
   Expect_Transfer (Optical, Request (OP_READ_BLOCKS, 99, 1), Device_Read);
   Expect_Transfer (Optical, Request (OP_READ_BLOCKS, 0, 2), Device_Read);
   Expect_Reject (Optical, Request (OP_WRITE_BLOCKS, 0, 1));
   Expect_Reject (Optical, Request (OP_WRITE_BLOCKS, 0, 1, WRITE_FLAG_FUA));
   Expect_Reject (Optical, Request (OP_READ_BLOCKS, 0, 17));
   Expect_Reject (Optical, Request (OP_READ_BLOCKS, 99, 2));

   --  ATA: 255-block limit, no FUA.
   Expect_Transfer (ATA, Request (OP_READ_BLOCKS, 16#0FFF_FFF0#, 8), Device_Read);
   Expect_Reject (ATA, Request (OP_READ_BLOCKS, 0, 256));
   Expect_Reject (ATA, Request (OP_WRITE_BLOCKS, 0, 1, WRITE_FLAG_FUA));

   --  The write grant (HW-001 step 4, UFS): a request without
   --  Write_Authority_Tag sees the device read only; with it, as offered.
   declare
      UFS : constant Device_State :=
        (Presence => Available, Blocks => 16384, Logical_Size => 4096,
         Physical_Size => 4096, Max_Transfer => 16,
         Features => FEATURE_FLUSH or FEATURE_FUA or FEATURE_VOLATILE_CACHE,
         Media => Fixed_Media);
      Unbadged : constant Device_State :=
        Granted_View (UFS, Authority_Of (0));
      Badged : constant Device_State :=
        Granted_View (UFS, Authority_Of (Write_Authority_Tag));
      Write : Message := Request (OP_WRITE_BLOCKS, 0, 1);
   begin
      pragma Assert (Authority_Of (0) = Read_Only_Access);
      pragma Assert (Authority_Of (Write_Authority_Tag + 1) = Read_Only_Access);
      pragma Assert (Authority_Of (Write_Authority_Tag) = Writes_Granted);
      pragma Assert (Offers (Unbadged, FEATURE_READ_ONLY));
      pragma Assert (Badged = UFS);
      Expect_Reject (Unbadged, Write);
      Expect_Reject (Unbadged, Request (OP_WRITE_BLOCKS, 0, 1, WRITE_FLAG_FUA));
      Expect_Transfer (Unbadged, Request (OP_READ_BLOCKS, 0, 1), Device_Read);
      Write.authorityTag := Write_Authority_Tag;
      Expect_Transfer (Granted_View (UFS, Authority_Of (Write.authorityTag)),
                       Write, Device_Write);
      Handle (Unbadged, Owner, Bare (OP_DESCRIBE_DEVICE), Response);
      OK := Decode_Description
        (Response.words (0), Response.words (1), Response.words (2),
         Response.words (3), Description);
      pragma Assert (OK and Is_Read_Only (Description));
      --  Absent and faulted devices stay as they are.
      pragma Assert (Granted_View ((Presence => Faulted), Read_Only_Access) =
                     (Presence => Faulted));
   end;

   --  The installer's Open_Disk request (CuBit.Disk_Install): round trip,
   --  and every out-of-range word refused.
   declare
      package DI renames CuBit.Disk_Install;
      use type DI.Disk_Ordinal, DI.Disk_Access;
      Item : DI.Open_Request;
      Valid : Boolean;
   begin
      for Mode in DI.Disk_Access loop
         DI.Decode (DI.Encode ((Disk => DI.Disk_Ordinal'Last, Mode => Mode)),
                    Item, Valid);
         pragma Assert (Valid and Item.Disk = DI.Disk_Ordinal'Last and
                        Item.Mode = Mode);
      end loop;
      DI.Decode ([Unsigned_64 (DI.Disk_Ordinal'Last) + 1, 1], Item, Valid);
      pragma Assert (not Valid);
      DI.Decode ([0, 0], Item, Valid);
      pragma Assert (not Valid);
      DI.Decode ([0, 3], Item, Valid);
      pragma Assert (not Valid);
      --  procmgr mints disk-install only from the trusted startup plan.
      pragma Assert (not CuBit.Authority_Policy.Bootstrap_Approves
                       (CuBit.Authority_Policy.Disk_Installation, False));
      pragma Assert (CuBit.Authority_Policy.Bootstrap_Approves
                       (CuBit.Authority_Policy.Disk_Installation, True));
      Checks := Checks + 1;
   end;

   --  OP_IDENTIFY_DEVICE: decoded only by Decode_Identify, as a one-block
   --  read of block 0; the identity record round-trips.
   declare
      package DId renames CuBit.Device_Identities;
      Item : Message := Request (OP_IDENTIFY_DEVICE, 0, 1);
      Got : DId.Identity;
      Valid : Boolean;
      Image : DId.Record_Image;
      Sample : constant DId.Identity :=
        (Model => DId.To_Text ("UUHMGKH128DBB"), Serial => DId.To_Text ("cubitufs"));
   begin
      pragma Assert (Decode (Item, NVMe).Kind = Rejected);
      pragma Assert (Decode_Identify (Item, NVMe).Valid);
      pragma Assert (Decode_Identify (Item, Optical).Valid);
      pragma Assert (not Decode_Identify (Item, (Presence => Faulted)).Valid);
      Item.words (0) := 1;
      pragma Assert (not Decode_Identify (Item, NVMe).Valid);
      Item.words (0) := 0; Item.words (2) := 2;
      pragma Assert (not Decode_Identify (Item, NVMe).Valid);
      pragma Assert (not Decode_Identify (Request (OP_READ_BLOCKS, 0, 1), NVMe).Valid);
      DId.Decode (DId.Encode (Sample), Got, Valid);
      pragma Assert (Valid and then DId.Same (Got.Model, Sample.Model)
                     and then DId.Same (Got.Serial, Sample.Serial));
      Image := DId.Encode (Sample);
      Image (1) := DId.Maximum_Text + 1;
      DId.Decode (Image, Got, Valid);
      pragma Assert (not Valid);
      Image := DId.Encode (Sample);
      Image (3) := 7;   --  a control character in the model
      DId.Decode (Image, Got, Valid);
      pragma Assert (not Valid);
      pragma Assert (DId.To_Text ("ab" & ASCII.NUL & "cd").Length = 2);
      Checks := Checks + 1;
   end;

   --  Nothing is served without an available device.
   Expect_Reject ((Presence => No_Device), Request (OP_READ_BLOCKS, 0, 1));
   Expect_Reject ((Presence => Faulted), Request (OP_WRITE_BLOCKS, 0, 1));
   Expect_Reject ((Presence => Faulted), Bare (OP_FLUSH_DEVICE));
   pragma Assert (Active = 0);

   Put_Line ("BLOCK-REQUESTS-CHECK: PASS (" & Natural'Image (Checks) &
             " request checks)");
end Main;
