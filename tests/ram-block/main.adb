with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with System;
with Ram_Device;
with Ring_Harness;
with Block_Script;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Memory_Grants; use CuBit.Memory_Grants;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Block_Work; use CuBit.Block_Work;
with CuBit.Foundation.Block_Endpoint;

procedure Main is
   Owner   : constant Process_ID := From_Word (42);
   Foreign : constant Process_ID := From_Word (43);
   Disk : String (1 .. 8192) := [others => 'D'];
   Before : String (Disk'Range);
   Request, Response : Message := NULL_MESSAGE;
   Description : Device_Description;
   OK : Boolean;
   Failures : Natural := 0;

   package Server is new CuBit.Foundation.Block_Endpoint
     (Slot                  => Ram_Device.Slot,
      Writes                => Any_Client_Writes,
      Deadline_Microseconds => 1_000_000,
      Post                  => Ram_Device.Post,
      Finished              => Ram_Device.Finished,
      Collect               => Ram_Device.Collect,
      Cancel                => Ram_Device.Cancel,
      Note                  => Ram_Device.Note);

   --  One request through the production CuBit.Foundation.Block_Endpoint dispatcher.
   procedure Handle
     (Client    : Process_ID;
      Item      : Message;
      Answer    : out Message;
      Loan_Slot : Natural := 1) is
   begin
      Server.Start (Ram_Device.State, Ram_Device.Identity);
      Block_Script.Push (Item, Client, Loan_Slot => Loan_Slot);
      Block_Script.Taken := Block_Script.Queued;
      Server.Serve (Client, Item);
      Answer := Block_Script.Last.Response;
   end Handle;

   procedure Transfer (Op : Unsigned_32; LBA, Count : Unsigned_64) is
   begin
      Request := (tag => (label => Op, length => 4,
                          protocol => 0, ipc => <>, reserved => 0), authorityTag => 0,
                  words => [LBA, 0, Count, 0], senderDomain => <>);
   end Transfer;

   procedure Reject (Client : Process_ID := Owner; Loan_Slot : Natural := 1) is
      Prior_Buffer : constant String := Buffer;
   begin
      Before := Disk;
      Handle (Client, Request, Response, Loan_Slot => Loan_Slot);
      pragma Assert (Response.tag.label = REPLY_ERROR and Response.words (0) = 0);
      pragma Assert (Disk = Before and Buffer = Prior_Buffer and Active = 0);
      Failures := Failures + 1;
   end Reject;
begin
   Transfer (OP_READ_BLOCKS, 0, 1);
   Reject; -- no initialized medium
   Ram_Device.Initialize (System.Null_Address, Disk'Length, OK);
   pragma Assert (not OK);
   Ram_Device.Initialize (Disk'Address, 0, OK);
   pragma Assert (not OK);
   Ram_Device.Initialize (Disk'Address, 513, OK);
   pragma Assert (not OK);
   Ram_Device.Initialize (Disk'Address, Unsigned_64'Last - 511, OK);
   pragma Assert (not OK);
   Ram_Device.Initialize (Disk'Address, Disk'Length, OK);
   pragma Assert (OK);
   Ram_Device.Initialize (Buffer'Address, Buffer'Length, OK);
   pragma Assert (not OK); -- never rebind a live device session

   Request := NULL_MESSAGE;
   Request.tag.label := OP_DESCRIBE_DEVICE;
   Handle (Owner, Request, Response);
   pragma Assert (Response.tag.label = REPLY_OK and Response.tag.length = 4);
   OK := Decode_Description
     (Response.words (0), Response.words (1), Response.words (2),
      Response.words (3), Description);
   pragma Assert (OK and Description.blockCount = 16 and
                  Description.media = Memory_Media and Is_Volatile (Description));
   pragma Assert ((Description.features and FEATURE_FLUSH) = 0 and Acquires = 0);
   OK := Decode_Description
     (Response.words (0), Response.words (1), Response.words (2),
      Pack_Properties (FEATURE_VOLATILE or FEATURE_FLUSH, Memory_Media),
      Description);
   pragma Assert (not OK);
   Request.tag.length := 1;
   Reject;
   Request := NULL_MESSAGE;
   Request.tag.label := OP_FLUSH_DEVICE;
   Reject;

   for Op of MessageWords'[Unsigned_64 (OP_READ_BLOCKS), Unsigned_64 (OP_WRITE_BLOCKS), 0, 0] loop
      if Op /= 0 then
         Transfer (Unsigned_32 (Op), 16, 1); Reject;
         Transfer (Unsigned_32 (Op), 15, 2); Reject;
         Transfer (Unsigned_32 (Op), Unsigned_64'Last, 1); Reject;
         Transfer (Unsigned_32 (Op), 0, 0); Reject;
         Transfer (Unsigned_32 (Op), 0, Unsigned_64'Last); Reject;
         Transfer (Unsigned_32 (Op), 0, 1025); Reject;
         Transfer (Unsigned_32 (Op), 0, 1);
         Request.words (1) := 1; Reject;
         Transfer (Unsigned_32 (Op), 0, 1);
         Request.words (3) := 7; Reject;
         Request.words (3) := 0; Reject (Client => Foreign);
         Reject (Loan_Slot => 2); -- foreign grant
         Transfer (Unsigned_32 (Op), 0, 1);
         Request.tag.length := 3; Reject;
         Request.tag.length := 4; Request.tag.protocol := 1; Reject;
         Request.tag.protocol := 0; Request.tag.reserved := 1; Reject;
      end if;
   end loop;
   Transfer (OP_READ_BLOCKS, 0, 1);
   Allow_Write := False; Reject; Allow_Write := True;
   Transfer (OP_WRITE_BLOCKS, 0, 1);
   Allow_Read := False; Reject; Allow_Read := True;

   Buffer := [others => 'W'];
   Transfer (OP_WRITE_BLOCKS, 15, 1);
   Allow_Write := False; -- writes only need to READ the caller's grant
   Handle (Owner, Request, Response);
   pragma Assert (Response.tag.label = REPLY_OK and Response.words (0) = 512);
   pragma Assert (Disk (1 .. 7680) = [1 .. 7680 => 'D']);
   pragma Assert (Disk (7681 .. 8192) = [7681 .. 8192 => 'W'] and Active = 0);
   Allow_Write := True; Allow_Read := False;
   Buffer := [others => '?'];
   Transfer (OP_READ_BLOCKS, 15, 1);
   Handle (Owner, Request, Response);
   pragma Assert (Response.tag.label = REPLY_OK and Response.words (0) = 512);
   pragma Assert (Buffer (1 .. 512) = [1 .. 512 => 'W']);
   pragma Assert (Buffer (513 .. 4096) = [513 .. 4096 => '?'] and Active = 0);
   Allow_Read := True;
   Transfer (OP_READ_BLOCKS, 0, 9); Reject; -- grant smaller than transfer
   Transfer (OP_WRITE_BLOCKS, 0, 8);
   Buffer := [others => 'M'];
   Handle (Owner, Request, Response);
   pragma Assert (Response.tag.label = REPLY_OK and Response.words (0) = 4096);
   pragma Assert (Disk (1 .. 4096) = [1 .. 4096 => 'M']);

   Allow_Return := False;
   Transfer (OP_WRITE_BLOCKS, 0, 1);
   Buffer := [others => 'X'];
   Handle (Owner, Request, Response);
   pragma Assert (Response.tag.label = REPLY_ERROR and Response.words (0) = 0);
   pragma Assert (Disk (1 .. 512) = [1 .. 512 => 'X'] and Active = 0);
   --  A failed return reports uncertainty, never a falsely successful write.

   --  RAM rejects FUA: it advertises no persistence, so no request flag.
   Transfer (OP_WRITE_BLOCKS, 0, 1);
   Request.tag.protocol := WRITE_FLAG_FUA;
   Allow_Return := True;
   Reject;

   --  Durability contract: every combination of the four persistence
   --  features, as a description decodes and as a filesystem reads it.
   for Bits in Unsigned_64 range 0 .. 15 loop
      declare
         Features : constant Device_Features :=
           (if (Bits and 1) /= 0 then FEATURE_VOLATILE else 0) or
           (if (Bits and 2) /= 0 then FEATURE_FLUSH else 0) or
           (if (Bits and 4) /= 0 then FEATURE_VOLATILE_CACHE else 0) or
           (if (Bits and 8) /= 0 then FEATURE_FUA else 0);
         Volatile : constant Boolean := (Bits and 1) /= 0;
         Flushes : constant Boolean := (Bits and 2) /= 0;
         Caches : constant Boolean := (Bits and 4) /= 0;
         Promises : constant Boolean := (Bits and 14) /= 0;
      begin
         OK := Decode_Description
           (16, Pack_Sizes (512, 512), 8,
            Pack_Properties (Features, (if Volatile then Memory_Media else Fixed_Media)),
            Description);
         --  RAM promises nothing; a volatile cache needs a flush command.
         pragma Assert (OK = (not (Volatile and Promises) and not (Caches and not Flushes)));
         if OK then
            pragma Assert (Has_Volatile_Cache (Description) = Caches);
            pragma Assert (Supports_FUA (Description) = ((Bits and 8) /= 0));
            pragma Assert (Can_Persist (Description) = not Volatile);
         end if;
      end;
   end loop;
   Put_Line ("DURABILITY-CONTRACT-CHECK: PASS 16 feature combinations");
   Put_Line ("RAM-BLOCK-CHECK: PASS (" & Natural'Image (Failures) & " rejected requests)");
   Ring_Harness.Run_Tests (Disk);
end Main;
