--  Regression tests for CuBit.Foundation.Block_Endpoint and
--  CuBit.Foundation.Block_Driver: the shared Block.Device.V1 contract,
--  driven through a fake four-slot device.
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Memory_Grants; use CuBit.Memory_Grants;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Block_Requests; use CuBit.Block_Requests;
with CuBit.Block_Ring_Layout;
with CuBit.Block_Ring_Channel;
with CuBit.Block_Work; use CuBit.Block_Work;
with CuBit.Device_Identities;
with CuBit.Handles.Block_Fixture;
with Block_Script; use Block_Script;
with Test_Device; use Test_Device;

procedure Main is
   package BF      renames CuBit.Handles.Block_Fixture;
   package BRL     renames CuBit.Block_Ring_Layout;
   package Ring_Ch renames CuBit.Block_Ring_Channel;
   use System.Storage_Elements;
   use type System.Address;
   use type Ring_Ch.Token;

   Owner   : constant Process_ID := From_Word (42);
   Foreign : constant Process_ID := From_Word (43);
   Checks : Natural := 0;
   Progressed : Boolean;

   procedure Check (Condition : Boolean; What : String) is
   begin
      if not Condition then
         Put_Line ("FAIL: " & What);
         raise Program_Error;
      end if;
      Checks := Checks + 1;
   end Check;

   function Transfer
     (Op : Unsigned_32; LBA, Count : Unsigned_64;
      Writer : Boolean := True) return Message is
     ((tag => (label => Op, length => 4, protocol => 0, ipc => <>, reserved => 0),
       authorityTag => (if Writer then Write_Authority_Tag else 0),
       words => [LBA, 0, Count, 0], senderDomain => <>));

   procedure Push_Transfer
     (Op        : Unsigned_32;
      LBA       : Unsigned_64;
      Count     : Unsigned_64;
      Loan_Slot : Grant_Index;
      Writer    : Boolean := True;
      Sender    : Process_ID := From_Word (42)) is
   begin
      Push (Transfer (Op, LBA, Count, Writer), Sender => Sender, Loan_Slot => Natural (Loan_Slot));
   end Push_Transfer;

   function Simple (Op : Unsigned_32; Writer : Boolean := True) return Message is
     ((tag => (label => Op, length => 0, protocol => 0, ipc => <>, reserved => 0),
       authorityTag => (if Writer then Write_Authority_Tag else 0),
       words => [others => 0], senderDomain => <>));

   procedure Poll is
   begin
      Test_Device.Poll (Progressed);
   end Poll;

   function OK (Item : Answer; Moved : Unsigned_64) return Boolean is
     (Item.Response.tag.label = REPLY_OK and then Item.Response.words (0) = Moved);
   function Error (Item : Answer) return Boolean is
     (Item.Response.tag.label = REPLY_ERROR and then Item.Response.words (0) = 0);

   Description : Device_Description;
   Before : Natural;
begin
   --  1. Unstarted: the device is faulted and every transfer is refused.
   Push_Transfer (OP_READ_BLOCKS, 0, 1, 1);
   Poll;
   Check (Answered = 1 and then Error (Last) and then not Last.Saved,
          "unstarted transfer refused at once");
   Check (Posts = 0 and then Active = 0, "nothing posted or held");

   Driver.Start
     ((Presence => Available, Blocks => Disk_Blocks,
       Logical_Size => Block_Bytes, Physical_Size => Block_Bytes,
       Max_Transfer => 8, Features => FEATURE_FLUSH or FEATURE_VOLATILE_CACHE,
       Media => Fixed_Media),
      (Model => CuBit.Device_Identities.To_Text ("Fake Disk"),
       Serial => CuBit.Device_Identities.To_Text ("SN-1")));

   --  2. Describe: the writer's view, and read only for everyone else.
   Push (Simple (OP_DESCRIBE_DEVICE));
   Push (Simple (OP_DESCRIBE_DEVICE, Writer => False));
   Poll;
   Check (Answered = 3, "two describes answered in one poll");
   Check (Decode_Description
            (Answers (2).Response.words (0), Answers (2).Response.words (1),
             Answers (2).Response.words (2), Answers (2).Response.words (3),
             Description)
          and then Description.blockCount = Disk_Blocks
          and then not Is_Read_Only (Description), "writer sees writable device");
   Check (Decode_Description
            (Answers (3).Response.words (0), Answers (3).Response.words (1),
             Answers (3).Response.words (2), Answers (3).Response.words (3),
             Description)
          and then Is_Read_Only (Description), "reader sees read-only device");

   --  3. Writes without the write grant are refused and counted (first,
   --  then doublings).
   for I in 1 .. 4 loop
      Push_Transfer (OP_WRITE_BLOCKS, 0, 1, 1, Writer => False);
   end loop;
   Poll;
   Check (Answered = 7 and then Error (Last), "unauthorised writes refused");
   Check (Driver.Refused_Writes = 4 and then Notes (Write_Refused) = 3
          and then Last_Count (Write_Refused) = 4, "refusals noted 1, 2, 4");
   Check (Posts = 0 and then Active = 0, "refused writes post nothing");

   --  4. An asynchronous write then read: no reply until the slot finishes.
   Buffers (1) := [others => 16#A5#];
   Push_Transfer (OP_WRITE_BLOCKS, 3, 2, 1);
   Poll;
   Check (Answered = 7 and then Posts = 1 and then Driver.Outstanding,
          "write posted, not answered");
   Check (Held (1), "write grant held while in flight");
   Done (Slot'First) := True;
   Poll;
   Check (Answered = 8 and then Last.Saved and then OK (Last, 1024),
          "write answered through kept reply with bytes moved");
   Check (not Held (1) and then not Driver.Outstanding, "grant returned");
   Check (Disk (3 * Block_Bytes + 1) = 16#A5# and then Disk (5 * Block_Bytes) = 16#A5#
          and then Disk (5 * Block_Bytes + 1) = 0, "write reached exactly its blocks");

   Buffers (2) := [others => 0];
   Push_Transfer (OP_READ_BLOCKS, 3, 2, 2);
   Poll;
   Done (Slot'First) := True;
   Poll;
   Check (OK (Last, 1024) and then Buffers (2) (1) = 16#A5#
          and then Buffers (2) (1024) = 16#A5# and then Buffers (2) (1025) = 0,
          "read returns written data, nothing past it");

   --  5. Four requests fill the four slots; a fifth waits for a free slot.
   Before := Answered;
   for G in 1 .. 5 loop
      Push_Transfer (OP_READ_BLOCKS, Unsigned_64 (G), 1, G);
   end loop;
   Poll;
   Check (Answered = Before and then Waiting = 1 and then Active = 4,
          "four in flight, fifth still queued");
   Done (2) := True;
   Poll;
   Check (Answered = Before + 1 and then Last.Reply_Word = Unsigned_64 (Taken - 2)
          and then Waiting = 0 and then Active = 4,
          "slot 2 answered its own request, fifth took the slot");
   Done := [others => True];
   Poll;
   Check (Answered = Before + 5 and then Active = 0 and then not Driver.Outstanding,
          "all five answered, all grants returned");

   --  6. A short or failed transfer reports nothing moved.
   Push_Transfer (OP_READ_BLOCKS, 0, 2, 1);
   Poll;
   Short (Slot'First) := True;
   Done (Slot'First) := True;
   Poll;
   Check (Error (Last), "short read reports zero bytes");
   Push_Transfer (OP_WRITE_BLOCKS, 0, 2, 1);
   Poll;
   Done (Slot'First) := True;
   Poll;
   Check (Last.Response.tag.label = REPLY_ERROR
          and then Last.Response.words (0) = Block_Bytes and then Active = 0,
          "short write is an error reporting its completed prefix");
   Short (Slot'First) := False;
   Push_Transfer (OP_WRITE_BLOCKS, 0, 1, 1);
   Poll;
   Fail (Slot'First) := True;
   Done (Slot'First) := True;
   Poll;
   Check (Error (Last) and then Active = 0,
          "failed write claiming every byte reports zero bytes");
   Fail (Slot'First) := False;

   --  7. A command past its deadline is cancelled and answered as failed.
   Done := [others => False];
   Push_Transfer (OP_READ_BLOCKS, 0, 1, 1);
   Poll;
   Before := Answered;
   Clock := Clock + Deadline - 1;
   Poll;
   Check (Answered = Before and then not Cancelled (Slot'First), "not yet expired");
   Clock := Clock + 1;
   Poll;
   Check (Answered = Before + 1 and then Error (Last) and then Cancelled (Slot'First)
          and then Active = 0, "expired command cancelled and refused");
   Check (Driver.Expired_Commands = 1 and then Notes (Command_Expired) = 1,
          "expiry noted");

   --  8. If the reply cannot be kept, the posted command is cancelled, the
   --  request fails at once and its grant goes back.
   Refuse_Keep := True;
   Before := Posts;
   Push_Transfer (OP_READ_BLOCKS, 0, 1, 1);
   Poll;
   Check (Error (Last) and then not Last.Saved and then Posts = Before + 1
          and then Cancelled (Slot'First)
          and then Active = 0 and then not Driver.Outstanding,
          "unkept reply: command cancelled, request refused, grant returned");
   Refuse_Keep := False;
   Before := Posts;

   --  9. A grant the sender cannot lend is refused before any slot is used.
   Allow_Write := False;
   Push_Transfer (OP_READ_BLOCKS, 0, 1, 1);
   Poll;
   Check (Error (Last) and then Posts = Before and then Active = 0,
          "unadmitted grant refused");
   Allow_Write := True;
   Push_Transfer (OP_READ_BLOCKS, 0, 1, 1, Writer => True, Sender => Owner);
   Push_Transfer (OP_READ_BLOCKS, 0, 1, 1, Writer => True, Sender => Foreign);
   Poll;
   Check (Error (Last) and then Active = 1, "foreign sender's grant refused");
   Done (Slot'First) := True;
   Poll;
   Check (OK (Last, 512) and then Active = 0, "owner's read completes");

   --  10. Flush: posted as a cache flush, its outcome is the reply.
   Push (Simple (OP_FLUSH_DEVICE));
   Poll;
   Check (Work_Of (Slot'First).Kind = Cache_Flush and then Driver.Outstanding,
          "flush posted");
   Done (Slot'First) := True;
   Poll;
   Check (Last.Saved and then Last.Response.tag.label = REPLY_OK, "flush passed");
   Push (Simple (OP_FLUSH_DEVICE));
   Poll;
   Fail (Slot'First) := True;
   Done (Slot'First) := True;
   Poll;
   Check (Last.Response.tag.label = REPLY_ERROR, "failed flush reported");
   Fail (Slot'First) := False;

   --  11. Identify: the identity record, the rest of the block zero, at once.
   Buffers (3) := [others => 16#FF#];
   Before := Posts;
   Push ((tag => (label => OP_IDENTIFY_DEVICE, length => 4, protocol => 0,
                  ipc => <>, reserved => 0),
          authorityTag => 0, words => [0, 0, 1, 0], senderDomain => <>),
         Loan_Slot => 3);
   Poll;
   declare
      Image : CuBit.Device_Identities.Record_Image;
      Item : CuBit.Device_Identities.Identity;
      Valid : Boolean;
   begin
      for I in Image'Range loop
         Image (I) := Buffers (3) (I);
      end loop;
      CuBit.Device_Identities.Decode (Image, Item, Valid);
      Check (OK (Last, Block_Bytes) and then Posts = Before and then Active = 0,
             "identify answered at once");
      Check (Valid and then CuBit.Device_Identities.Same
               (Item.Model, CuBit.Device_Identities.To_Text ("Fake Disk")),
             "identity record decodes");
      Check (Buffers (3) (Block_Bytes) = 0 and then Buffers (3) (Block_Bytes + 1) = 16#FF#,
             "rest of block zeroed, nothing past it");
   end;

   --  12. A synchronous device: answered at once, no reply kept, and
   --  CuBit.Foundation.Block_Driver.Run drains and quiesces on Stop.
   Instant := True;
   Before := Kept_Replies;
   Buffers (4) := [others => 0];
   Push_Transfer (OP_READ_BLOCKS, 3, 1, 4);
   Stop_When_Idle := True;
   Loop_Driver.Run;
   Stop_When_Idle := False;
   Check (OK (Last, Block_Bytes) and then not Last.Saved
          and then Kept_Replies = Before and then Active = 0
          and then Quiesced_Calls = 1 and then Buffers (4) (1) = 16#A5#,
          "synchronous read answered directly by Block_Driver.Run + Quiesce");
   Push (Simple (OP_FLUSH_DEVICE));
   Push_Transfer (OP_WRITE_BLOCKS, 9, 1, 4);
   Poll;
   Check (not Answers (Answered - 1).Saved and then not Last.Saved
          and then Last.Response.tag.label = REPLY_OK
          and then Kept_Replies = Before and then not Driver.Outstanding,
          "synchronous flush and write answered in one poll");
   --  13. Any_Client_Writes: a write without the badge is served, and the
   --  device is described writable to everyone.
   Open_Driver.Start
     ((Presence => Available, Blocks => Disk_Blocks,
       Logical_Size => Block_Bytes, Physical_Size => Block_Bytes,
       Max_Transfer => 8, Features => FEATURE_VOLATILE, Media => Memory_Media),
      (Model => CuBit.Device_Identities.To_Text ("RAM"),
       Serial => CuBit.Device_Identities.To_Text ("")));
   Buffers (5) := [others => 16#5A#];
   Push_Transfer (OP_WRITE_BLOCKS, 20, 1, 5, Writer => False);
   Push (Simple (OP_DESCRIBE_DEVICE, Writer => False));
   Open_Poll (Progressed);
   Check (OK (Answers (Answered - 1), Block_Bytes) and then Disk (20 * Block_Bytes + 1) = 16#5A#
          and then Open_Driver.Refused_Writes = 0, "open device takes badge-less write");
   Check (Decode_Description
            (Last.Response.words (0), Last.Response.words (1),
             Last.Response.words (2), Last.Response.words (3), Description)
          and then not Is_Read_Only (Description), "open device described writable");
   Push (Simple (OP_FLUSH_DEVICE, Writer => False));
   Open_Poll (Progressed);
   Check (Error (Last), "flush refused without FEATURE_FLUSH");
   Instant := False;

   --  14. A driver that routes requests itself (xhci: the boot medium and
   --  a USB disk on one endpoint): Collect_Finished takes no new request,
   --  Serve takes one already received; when the device goes away a
   --  command in flight fails, Describe says no device and new transfers
   --  are refused at once.
   Driver.Start
     ((Presence => Available, Blocks => Disk_Blocks,
       Logical_Size => Block_Bytes, Physical_Size => Block_Bytes,
       Max_Transfer => 8, Features => FEATURE_FLUSH or FEATURE_VOLATILE_CACHE,
       Media => Removable_Media),
      (Model => CuBit.Device_Identities.To_Text ("Fake Stick"),
       Serial => CuBit.Device_Identities.To_Text ("")));
   Push (Simple (OP_DESCRIBE_DEVICE));
   Before := Answered;
   Driver.Collect_Finished (Progressed);
   Check (Answered = Before and then Waiting = 1 and then not Progressed,
          "Collect_Finished takes no request");
   Taken := Taken + 1;   --  the router received it
   Check (Driver.Slot_Free, "a slot is free");
   Driver.Serve (Owner, Queue (Taken).Request);
   Check (Answered = Before + 1 and then Last.Response.tag.label = REPLY_OK,
          "Serve answers a routed describe");
   Buffers (6) := [others => 16#3C#];
   Push_Transfer (OP_WRITE_BLOCKS, 30, 1, 6);
   Taken := Taken + 1;
   Before := Answered;
   Driver.Serve (Owner, Queue (Taken).Request);
   Check (Answered = Before and then Driver.Outstanding, "routed write in flight");
   --  The stick is pulled: the driver learns it, then the command fails.
   Driver.Start ((Presence => No_Device), CuBit.Device_Identities.No_Identity);
   for S in Slot loop
      if Posted (S) and then not Done (S) then
         Done (S) := True;
         Fail (S) := True;
      end if;
   end loop;
   Driver.Collect_Finished (Progressed);
   Check (Progressed and then Answered = Before + 1 and then Last.Saved and then Error (Last)
          and then not Driver.Outstanding and then not Held (6),
          "the command in flight fails and its grant returns");
   Push (Simple (OP_DESCRIBE_DEVICE));
   Push_Transfer (OP_READ_BLOCKS, 0, 1, 6);
   Before := Posts;
   Poll;
   Check (Answers (Answered - 1).Response.tag.label = REPLY_NO_DEVICE and then Error (Last)
          and then not Last.Saved and then Posts = Before,
          "a gone device: describe says no device, a read is refused at once");

   --  15. Block_Endpoint persistent ring channels: OP_OPEN_RING validation,
   --  multi-badge routing from the SAME Sender PID, read/write/flush over ring,
   --  write-authority refusal CQE, OP_CLOSE_RING, Close_Rings_For_Badge,
   --  Close_All_Rings, ring command expiry, and Enable_Ring => False.
   declare
      Unit_State : constant Device_State :=
        (Presence      => Available,
         Blocks        => Disk_Blocks,
         Logical_Size  => Block_Bytes,
         Physical_Size => Block_Bytes,
         Max_Transfer  => 8,
         Features      => FEATURE_FLUSH or FEATURE_VOLATILE_CACHE or FEATURE_REMOVABLE,
         Media         => Removable_Media);
      Unit_Ident : constant CuBit.Device_Identities.Identity :=
        (Model  => CuBit.Device_Identities.To_Text ("USB Stick"),
         Serial => CuBit.Device_Identities.To_Text ("USB-1"));

      function Open_Ring_Msg
        (Data_Pages : Unsigned_64 := 1;
         Offered    : Boolean := True;
         Badge      : Unsigned_64 := 0) return Message is
        ((tag =>
            (label    => OP_OPEN_RING,
             length   => 4,
             protocol => 0,
             ipc      => (Capability_Offered => Offered,
                          Accepts_Capability => True,
                          others             => False),
             reserved => 0),
          authorityTag => Badge,
          words        => [0 => Data_Pages, 1 .. 3 => 0],
          senderDomain => <>));

      function Close_Ring_Msg (Badge : Unsigned_64 := 0) return Message is
        ((tag =>
            (label    => OP_CLOSE_RING,
             length   => 0,
             protocol => 0,
             ipc      => No_IPC_Flags,
             reserved => 0),
          authorityTag => Badge,
          words        => [others => 0],
          senderDomain => <>));

      procedure Write_Arena (Base : System.Address; Offset : Unsigned_64; Val : Unsigned_8) is
         Arena : Bytes_View (1 .. Block_Bytes)
           with Import, Address => Base + BRL.Client_Arena_Offset + Storage_Offset (Offset);
      begin
         Arena := [others => Val];
      end Write_Arena;

      function Read_Arena_Byte (Base : System.Address; Offset : Unsigned_64; Idx : Positive)
        return Unsigned_8
      is
         Arena : Bytes_View (1 .. Block_Bytes)
           with Import, Address => Base + BRL.Server_Arena_Offset + Storage_Offset (Offset);
      begin
         return Arena (Idx);
      end Read_Arena_Byte;

      Client_1, Client_2, Client_3, Single_Client : Ring_Ch.Client;
      C_Base_1, S_Base_1 : System.Address := System.Null_Address;
      C_Base_2, S_Base_2 : System.Address := System.Null_Address;
      C_Base_3, S_Base_3 : System.Address := System.Null_Address;
      C_Base_S, S_Base_S : System.Address := System.Null_Address;
      Slot_1, Slot_2, Slot_3 : Natural := 0;
      Submitted, Ring_Peer, Got : Boolean := False;
      Comp : Ring_Ch.Queues.Completion;
      Wakes_Before, Closes_Before, Posts_Before : Natural;
   begin
      Unit_Driver.Start ((Presence => No_Device), CuBit.Device_Identities.No_Identity);
      No_Ring_Driver.Start ((Presence => No_Device), CuBit.Device_Identities.No_Identity);

      --  15a. Validation: missing Capability_Offered, zero pages, Enable_Ring => False.
      Before := Answered;
      Unit_Driver.Serve_As
        (Owner, Open_Ring_Msg (Data_Pages => 1, Offered => False, Badge => Unit_Badge_1),
         Unit_State, Unit_Ident, Writes_Granted, Authority_Badge => Unit_Badge_1);
      Check (Answered = Before + 1 and then Error (Last),
             "OP_OPEN_RING without Capability_Offered refused");

      Unit_Driver.Serve_As
        (Owner, Open_Ring_Msg (Data_Pages => 0, Offered => True, Badge => Unit_Badge_1),
         Unit_State, Unit_Ident, Writes_Granted, Authority_Badge => Unit_Badge_1);
      Check (Answered = Before + 2 and then Error (Last),
             "OP_OPEN_RING with zero data pages refused");

      No_Ring_Driver.Serve_As
        (Owner, Open_Ring_Msg (Data_Pages => 1, Offered => True, Badge => Unit_Badge_1),
         Unit_State, Unit_Ident, Writes_Granted, Authority_Badge => Unit_Badge_1);
      Check (Answered = Before + 3 and then Error (Last),
             "OP_OPEN_RING refused when Enable_Ring => False");

      --  15b. Open TWO distinct rings from the SAME Owner PID under two unit badges!
      Unit_Driver.Serve_As
        (Owner, Open_Ring_Msg (Data_Pages => 1, Offered => True, Badge => Unit_Badge_1),
         Unit_State, Unit_Ident, Writes_Granted, Authority_Badge => Unit_Badge_1);
      Check (Answered = Before + 4 and then OK (Last, 4096),
             "OP_OPEN_RING unit 1 succeeds");
      Slot_1 := Natural (Last.Response.words (1));
      C_Base_1 := To_Address (Integer_Address (Last.Response.words (2)));
      S_Base_1 := To_Address (Integer_Address (Last.Response.words (3)));
      Ring_Ch.Attach_Client (Client_1, Own_Region => C_Base_1, Server_Region => S_Base_1);

      Unit_Driver.Serve_As
        (Owner, Open_Ring_Msg (Data_Pages => 1, Offered => True, Badge => Unit_Badge_2),
         Unit_State, Unit_Ident, Writes_Granted, Authority_Badge => Unit_Badge_2);
      Check (Answered = Before + 5 and then OK (Last, 4096),
             "OP_OPEN_RING unit 2 from same PID succeeds");
      Slot_2 := Natural (Last.Response.words (1));
      C_Base_2 := To_Address (Integer_Address (Last.Response.words (2)));
      S_Base_2 := To_Address (Integer_Address (Last.Response.words (3)));
      Check (Slot_2 /= Slot_1 and then C_Base_2 /= C_Base_1,
             "multi-badge rings from same PID get distinct ring channels");
      Ring_Ch.Attach_Client (Client_2, Own_Region => C_Base_2, Server_Region => S_Base_2);

      --  16. Write, read, flush across both unit rings + Select_Ring_Unit + single-slot BOT.
      Write_Arena (C_Base_1, 0, 16#B1#);
      Write_Arena (C_Base_2, 0, 16#C2#);
      Ring_Ch.Submit
        (Client_1, 101,
         (First_Block => 2, Block_Count => 1, Arena_Offset => 0,
          Opcode => BRL.Op_Write, Flags => BRL.Flag_None, Reserved => 0),
         Submitted, Ring_Peer);
      Check (Submitted, "unit 1 write SQE submitted");
      Ring_Ch.Submit
        (Client_2, 201,
         (First_Block => 2, Block_Count => 1, Arena_Offset => 0,
          Opcode => BRL.Op_Write, Flags => BRL.Flag_None, Reserved => 0),
         Submitted, Ring_Peer);
      Check (Submitted, "unit 2 write SQE submitted");
      Check (Unit_Driver.Any_Ring_Work_Pending, "ring work pending before Poll_Rings");

      --  First Poll_Rings submits only 1 SQE (single BOT slot) for unit 1.
      Posts_Before := Unit_Posts;
      Unit_Driver.Poll_Rings (Progressed);
      Check (Progressed and then Unit_Posts = Posts_Before + 1
             and then not Unit_Driver.Slot_Free and then Unit_Driver.Outstanding
             and then Selected_Unit_Badge = Unit_Badge_1,
             "Poll_Rings selects unit 1 badge and posts 1 SQE to Only_Slot");

      --  Calling Poll_Rings while slot busy does not overwrite Only_Slot.
      Unit_Driver.Poll_Rings (Progressed);
      Check (not Progressed and then Unit_Posts = Posts_Before + 1,
             "Poll_Rings respects single-slot BOT busy constraint");

      --  Complete unit 1 write with client armed for completion wake.
      Check (Ring_Ch.Arm_For_Completions (Client_1), "arm client 1 for wake");
      Wakes_Before := BF.Total_Ring_Wakes;
      Unit_Done := True;
      Unit_Driver.Collect_Finished (Progressed);
      Ring_Ch.Disarm_For_Completions (Client_1);
      Check (Progressed and then not Unit_Driver.Outstanding and then Unit_Driver.Slot_Free
             and then BF.Total_Ring_Wakes = Wakes_Before + 1,
             "Collect_Finished completes ring write and wakes peer");
      Ring_Ch.Reap (Client_1, Comp, Got);
      Check (Got and then Comp.Tag = 101
             and then Comp.Answer.Status = BRL.Status_OK
             and then Comp.Answer.Moved = Block_Bytes
             and then Unit_Disk_1 (2 * Block_Bytes + 1) = 16#B1#
             and then Unit_Disk_2 (2 * Block_Bytes + 1) = 0,
             "unit 1 write CQE and disk isolation verified");

      --  Second Poll_Rings picks up unit 2 SQE and selects unit 2 badge.
      Unit_Driver.Poll_Rings (Progressed);
      Check (Progressed and then Unit_Posts = Posts_Before + 2
             and then Selected_Unit_Badge = Unit_Badge_2,
             "Poll_Rings round-robins to unit 2 and selects unit 2 badge");
      Unit_Done := True;
      Unit_Driver.Collect_Finished (Progressed);
      Ring_Ch.Reap (Client_2, Comp, Got);
      Check (Got and then Comp.Tag = 201
             and then Comp.Answer.Status = BRL.Status_OK
             and then Comp.Answer.Moved = Block_Bytes
             and then Unit_Disk_2 (2 * Block_Bytes + 1) = 16#C2#
             and then not Unit_Driver.Any_Ring_Work_Pending,
             "unit 2 write CQE and disk isolation verified");

      --  Read back over both rings.
      Ring_Ch.Submit
        (Client_1, 102,
         (First_Block => 2, Block_Count => 1, Arena_Offset => 0,
          Opcode => BRL.Op_Read, Flags => BRL.Flag_None, Reserved => 0),
         Submitted, Ring_Peer);
      Check (Submitted, "unit 1 read SQE submitted");
      Unit_Driver.Poll_Rings (Progressed);
      Check (Progressed and then Selected_Unit_Badge = Unit_Badge_1, "unit 1 read posted");
      Unit_Done := True;
      Unit_Driver.Collect_Finished (Progressed);
      Ring_Ch.Reap (Client_1, Comp, Got);
      Check (Got and then Comp.Tag = 102 and then Comp.Answer.Status = BRL.Status_OK
             and then Comp.Answer.Moved = Block_Bytes
             and then Read_Arena_Byte (S_Base_1, 0, 1) = 16#B1#
             and then Read_Arena_Byte (S_Base_1, 0, Block_Bytes) = 16#B1#,
             "unit 1 ring read returns unit 1 data");

      Ring_Ch.Submit
        (Client_2, 202,
         (First_Block => 2, Block_Count => 1, Arena_Offset => 0,
          Opcode => BRL.Op_Read, Flags => BRL.Flag_None, Reserved => 0),
         Submitted, Ring_Peer);
      Check (Submitted, "unit 2 read SQE submitted");
      Unit_Driver.Poll_Rings (Progressed);
      Check (Progressed and then Selected_Unit_Badge = Unit_Badge_2, "unit 2 read posted");
      Unit_Done := True;
      Unit_Driver.Collect_Finished (Progressed);
      Ring_Ch.Reap (Client_2, Comp, Got);
      Check (Got and then Comp.Tag = 202 and then Comp.Answer.Status = BRL.Status_OK
             and then Comp.Answer.Moved = Block_Bytes
             and then Read_Arena_Byte (S_Base_2, 0, 1) = 16#C2#,
             "unit 2 ring read returns unit 2 data");

      --  Flush over ring (pass and fail).
      Ring_Ch.Submit
        (Client_1, 103,
         (First_Block => 0, Block_Count => 0, Arena_Offset => 0,
          Opcode => BRL.Op_Flush, Flags => BRL.Flag_None, Reserved => 0),
         Submitted, Ring_Peer);
      Check (Submitted, "unit 1 flush SQE submitted");
      Unit_Driver.Poll_Rings (Progressed);
      Check (Progressed, "unit 1 flush posted");
      Unit_Done := True;
      Unit_Driver.Collect_Finished (Progressed);
      Check (Progressed, "unit 1 flush collected");
      Ring_Ch.Reap (Client_1, Comp, Got);
      Check (Got and then Comp.Tag = 103 and then Comp.Answer.Status = BRL.Status_OK,
             "ring flush pass CQE");

      Unit_Fail := True;
      Ring_Ch.Submit
        (Client_1, 104,
         (First_Block => 0, Block_Count => 0, Arena_Offset => 0,
          Opcode => BRL.Op_Flush, Flags => BRL.Flag_None, Reserved => 0),
         Submitted, Ring_Peer);
      Check (Submitted, "unit 1 failing flush SQE submitted");
      Unit_Driver.Poll_Rings (Progressed);
      Check (Progressed, "unit 1 failing flush posted");
      Unit_Done := True;
      Unit_Driver.Collect_Finished (Progressed);
      Check (Progressed, "unit 1 failing flush collected");
      Unit_Fail := False;
      Ring_Ch.Reap (Client_1, Comp, Got);
      Check (Got and then Comp.Tag = 104 and then Comp.Answer.Status = BRL.Status_Error,
             "ring flush fail CQE");

      --  17. Read-only client: OP_OPEN_RING succeeds, Op_Write refused via CQE,
      --  while Op_Read and Op_Flush work.
      Before := Answered;
      Unit_Driver.Serve_As
        (Owner, Open_Ring_Msg (Data_Pages => 1, Offered => True, Badge => Unit_Badge_3),
         Unit_State, Unit_Ident, Read_Only_Access, Authority_Badge => Unit_Badge_3);
      Check (Answered = Before + 1 and then OK (Last, 4096),
             "OP_OPEN_RING succeeds for Read_Only_Access client");
      Slot_3 := Natural (Last.Response.words (1));
      C_Base_3 := To_Address (Integer_Address (Last.Response.words (2)));
      S_Base_3 := To_Address (Integer_Address (Last.Response.words (3)));
      Ring_Ch.Attach_Client (Client_3, Own_Region => C_Base_3, Server_Region => S_Base_3);

      Write_Arena (C_Base_3, 0, 16#77#);
      Ring_Ch.Submit
        (Client_3, 301,
         (First_Block => 1, Block_Count => 1, Arena_Offset => 0,
          Opcode => BRL.Op_Write, Flags => BRL.Flag_None, Reserved => 0),
         Submitted, Ring_Peer);
      Check (Submitted, "read-only client write SQE submitted");
      Posts_Before := Unit_Posts;
      declare
         Refused_Before : constant Unsigned_64 := Unit_Driver.Refused_Writes;
      begin
         Unit_Driver.Poll_Rings (Progressed);
         Check (Progressed and then Unit_Posts = Posts_Before
                and then Unit_Driver.Refused_Writes = Refused_Before + 1,
                "ungranted ring write refused without posting to device");
      end;
      Ring_Ch.Reap (Client_3, Comp, Got);
      Check (Got and then Comp.Tag = 301
             and then Comp.Answer.Status = BRL.Status_Read_Only
             and then Comp.Answer.Moved = 0
             and then Unit_Disk_3 (Block_Bytes + 1) = 0,
             "ungranted ring write gets Status_Read_Only CQE and touches no blocks");

      --  Read and flush still work on the read-only ring.
      Unit_Disk_3 (1 .. Block_Bytes) := [others => 16#D3#];
      Ring_Ch.Submit
        (Client_3, 302,
         (First_Block => 0, Block_Count => 1, Arena_Offset => 0,
          Opcode => BRL.Op_Read, Flags => BRL.Flag_None, Reserved => 0),
         Submitted, Ring_Peer);
      Check (Submitted, "read-only client read SQE submitted");
      Unit_Driver.Poll_Rings (Progressed);
      Check (Progressed and then not Unit_Driver.Slot_Free, "read-only client read in flight");

      --  18. Read-only read/flush completion + OP_CLOSE_RING on idle ring +
      --  Close_Rings_For_Badge tearing down matching badge (cancelling in-flight I/O)
      --  without disturbing other badges.
      Unit_Done := True;
      Unit_Driver.Collect_Finished (Progressed);
      Check (Progressed, "read-only client read collected");
      Ring_Ch.Reap (Client_3, Comp, Got);
      Check (Got and then Comp.Tag = 302 and then Comp.Answer.Status = BRL.Status_OK
             and then Read_Arena_Byte (S_Base_3, 0, 1) = 16#D3#,
             "read-only client read completes cleanly");

      Ring_Ch.Submit
        (Client_3, 303,
         (First_Block => 0, Block_Count => 0, Arena_Offset => 0,
          Opcode => BRL.Op_Flush, Flags => BRL.Flag_None, Reserved => 0),
         Submitted, Ring_Peer);
      Check (Submitted, "read-only client flush SQE submitted");
      Unit_Driver.Poll_Rings (Progressed);
      Check (Progressed, "read-only client flush posted");
      Unit_Done := True;
      Unit_Driver.Collect_Finished (Progressed);
      Check (Progressed, "read-only client flush collected");
      Ring_Ch.Reap (Client_3, Comp, Got);
      Check (Got and then Comp.Tag = 303 and then Comp.Answer.Status = BRL.Status_OK,
             "read-only client flush succeeds");

      Before := Answered;
      Closes_Before := BF.Total_Ring_Closes;
      Unit_Driver.Serve_As
        (Owner, Close_Ring_Msg (Badge => Unit_Badge_3),
         Unit_State, Unit_Ident, Read_Only_Access, Authority_Badge => Unit_Badge_3);
      Check (Answered = Before + 1 and then Last.Response.tag.label = REPLY_OK
             and then not BF.Ring_In_Use (Slot_3)
             and then BF.Total_Ring_Closes = Closes_Before + 1,
             "OP_CLOSE_RING closes idle ring");
      Ring_Ch.Detach_Client (Client_3);

      Unit_Driver.Serve_As
        (Owner, Close_Ring_Msg (Badge => Unit_Badge_3),
         Unit_State, Unit_Ident, Read_Only_Access, Authority_Badge => Unit_Badge_3);
      Check (Answered = Before + 2 and then Error (Last),
             "second OP_CLOSE_RING on closed ring fails");

      --  Close_Rings_For_Badge cancels in-flight I/O on Badge_1 and preserves Badge_2.
      Ring_Ch.Submit
        (Client_1, 105,
         (First_Block => 0, Block_Count => 1, Arena_Offset => 0,
          Opcode => BRL.Op_Read, Flags => BRL.Flag_None, Reserved => 0),
         Submitted, Ring_Peer);
      Check (Submitted, "unit 1 read before hot-unplug submitted");
      Unit_Driver.Poll_Rings (Progressed);
      Check (Progressed and then Unit_Driver.Outstanding, "unit 1 read in flight");
      declare
         Cancels_Before : constant Natural := Unit_Cancels;
      begin
         Closes_Before := BF.Total_Ring_Closes;
         Unit_Driver.Close_Rings_For_Badge (Unit_Badge_1);
         Check (Unit_Cancels = Cancels_Before + 1
                and then not Unit_Driver.Outstanding
                and then Unit_Driver.Slot_Free
                and then not BF.Ring_In_Use (Slot_1)
                and then BF.Ring_In_Use (Slot_2)
                and then BF.Total_Ring_Closes = Closes_Before + 1,
                "Close_Rings_For_Badge cancels in-flight unit 1 I/O and keeps unit 2 alive");
      end;
      Ring_Ch.Reap (Client_1, Comp, Got);
      Check (Got and then Comp.Tag = 105 and then Comp.Answer.Status = BRL.Status_Error,
             "cancelled ring I/O gets Status_Error CQE");
      Ring_Ch.Detach_Client (Client_1);

      --  Unit 2 still processes requests normally. Also verify Arm_Rings / Disarm_Rings.
      declare
         Work_Pending : Boolean := True;
      begin
         Unit_Driver.Arm_Rings (Work_Pending);
         Check (not Work_Pending, "Arm_Rings returns False and arms when rings are empty");
         Unit_Driver.Disarm_Rings;

         Unit_Driver.Arm_Rings (Work_Pending);
         Check (not Work_Pending, "Arm_Rings arms unit 2 ring");
         Ring_Ch.Submit
           (Client_2, 203,
            (First_Block => 2, Block_Count => 1, Arena_Offset => 0,
             Opcode => BRL.Op_Read, Flags => BRL.Flag_None, Reserved => 0),
            Submitted, Ring_Peer);
         Check (Submitted and then Ring_Peer,
                "client submit while armed observes Ring_Peer wake request");
         Unit_Driver.Disarm_Rings;

         --  Arm_Rings with pending SQE returns Work_Pending => True and disarms.
         Unit_Driver.Arm_Rings (Work_Pending);
         Check (Work_Pending, "Arm_Rings detects pending SQE on unit 2");
      end;
      Unit_Driver.Poll_Rings (Progressed);
      Check (Progressed, "unit 2 read posted after Close_Rings_For_Badge");
      Unit_Done := True;
      Unit_Driver.Collect_Finished (Progressed);
      Check (Progressed, "unit 2 read collected after Close_Rings_For_Badge");
      Ring_Ch.Reap (Client_2, Comp, Got);
      Check (Got and then Comp.Tag = 203 and then Comp.Answer.Status = BRL.Status_OK,
             "unit 2 completes normally after Close_Rings_For_Badge (Badge_1)");

      --  Verify Disarm_Rings clears Server_Waiting so subsequent Submit does not set Ring_Peer.
      declare
         Work_Pending : Boolean := True;
      begin
         Unit_Driver.Arm_Rings (Work_Pending);
         Check (not Work_Pending, "Arm_Rings re-arms empty unit 2 ring");
         Unit_Driver.Disarm_Rings;
         Ring_Ch.Submit
           (Client_2, 204,
            (First_Block => 2, Block_Count => 1, Arena_Offset => 0,
             Opcode => BRL.Op_Read, Flags => BRL.Flag_None, Reserved => 0),
            Submitted, Ring_Peer);
         Check (Submitted and then not Ring_Peer,
                "Disarm_Rings clears Server_Waiting");
      end;
      Unit_Driver.Poll_Rings (Progressed);
      Check (Progressed, "unit 2 read 204 posted");
      Unit_Done := True;
      Unit_Driver.Collect_Finished (Progressed);
      Check (Progressed, "unit 2 read 204 collected");
      Ring_Ch.Reap (Client_2, Comp, Got);
      Check (Got and then Comp.Tag = 204 and then Comp.Answer.Status = BRL.Status_OK,
             "unit 2 read 204 completes");

      Closes_Before := BF.Total_Ring_Closes;
      Unit_Driver.Close_All_Rings;
      Check (not BF.Ring_In_Use (Slot_2) and then BF.Total_Ring_Closes = Closes_Before + 1,
             "Close_All_Rings closes remaining active ring");
      Ring_Ch.Detach_Client (Client_2);

      --  19. Standard Driver.Serve OP_OPEN_RING + OP_CLOSE_RING refused while
      --  I/O owed + deadline expiry over ring + OP_CLOSE_RING once idle.
      Driver.Start (Unit_State, Unit_Ident);
      Done := [others => False];
      Cancelled := [others => False];
      Before := Answered;
      Driver.Serve (Owner, Open_Ring_Msg (Data_Pages => 1, Offered => True, Badge => Write_Authority_Tag));
      Check (Answered = Before + 1 and then OK (Last, 4096),
             "standard Driver.Serve OP_OPEN_RING succeeds");
      declare
         Slot_S : constant Natural := Natural (Last.Response.words (1));
      begin
         C_Base_S := To_Address (Integer_Address (Last.Response.words (2)));
         S_Base_S := To_Address (Integer_Address (Last.Response.words (3)));
         Ring_Ch.Attach_Client (Single_Client, Own_Region => C_Base_S, Server_Region => S_Base_S);

         Ring_Ch.Submit
           (Single_Client, 901,
            (First_Block => 0, Block_Count => 1, Arena_Offset => 0,
             Opcode => BRL.Op_Read, Flags => BRL.Flag_None, Reserved => 0),
            Submitted, Ring_Peer);
         Check (Submitted, "standard ring read submitted");
         Driver.Poll_Rings (Progressed);
         Check (Progressed and then Driver.Outstanding and then Driver.Slot_Free,
                "standard ring read in flight on slot 0 with other slots free");

         Driver.Serve (Owner, Close_Ring_Msg (Badge => Write_Authority_Tag));
         Check (Answered = Before + 2 and then Error (Last) and then BF.Ring_In_Use (Slot_S),
                "OP_CLOSE_RING refused while ring request is in flight");

         Clock := Clock + Deadline;
         declare
            Expired_Before : constant Unsigned_64 := Driver.Expired_Commands;
         begin
            Driver.Collect_Finished (Progressed);
            Check (Progressed and then not Driver.Outstanding
                   and then Cancelled (Slot'First)
                   and then Driver.Expired_Commands = Expired_Before + 1,
                   "expired ring command cancelled and counted");
         end;
         Ring_Ch.Reap (Single_Client, Comp, Got);
         Check (Got and then Comp.Tag = 901
                and then Comp.Answer.Status = BRL.Status_Error
                and then Comp.Answer.Moved = 0,
                "expired ring command delivers Status_Error CQE");

         Closes_Before := BF.Total_Ring_Closes;
         Driver.Serve (Owner, Close_Ring_Msg (Badge => Write_Authority_Tag));
         Check (Answered = Before + 3 and then Last.Response.tag.label = REPLY_OK
                and then not BF.Ring_In_Use (Slot_S)
                and then BF.Total_Ring_Closes = Closes_Before + 1,
                "OP_CLOSE_RING succeeds after ring request expires");
         Ring_Ch.Detach_Client (Single_Client);
      end;
   end;

   Put_Line ("block-driver: PASS" & Natural'Image (Checks) & " checks");
end Main;
