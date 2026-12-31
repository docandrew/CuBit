------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Userspace NVMe block device driver.
--
--  Maps the NVMe controller BAR0 MMIO (CuBit.Handles.Devices.Map_Device),
--  initializes the controller and I/O queues, then offers the shared
--  Block.Device.V1 protocol (including zero-copy CuBit.Block_Ring_Channel)
--  via CuBit.Foundation.Block_Driver.
--
--  DMA region is pre-mapped by the kernel at 0x7000_0000_0000 (1 MiB).
--  BAR0 is mapped at 0x6000_0000_0000 (16KB) at startup.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Console_Route;
with CuBit.Barriers;
with Interfaces; use Interfaces;
with System; use System;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Launch_Configurations;
with Launch_Configuration;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Block_Requests; use CuBit.Block_Requests;
with CuBit.Block_Work; use CuBit.Block_Work;
with CuBit.Device_Identities;
with CuBit.NVMe_Control;
with CuBit.Device_Interrupts;
with CuBit.Foundation;
with CuBit.Foundation.Block_Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Monotonic;
with Domain_Identities;
with Memory_Object_ABI;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA384;
with Service_Handoff_ABI;
with FS_Handoff_ABI;
with Startup;
with NVMe;

procedure main is
   use ASCII;

   ---------------------------------------------------------------------------
   --  sendReply - send a reply message
   ---------------------------------------------------------------------------
   procedure sendReply
     (dest   : Process_ID;
      label  : Unsigned_32;
      word0  : Unsigned_64)
   is
      replyMsg : Message;
      ignore   : Unsigned_64;
   begin
      replyMsg.tag := (label  => label,
                       length => 1,
                       protocol  => 0, ipc => <>,
                       reserved  => 0);
      replyMsg.words := [0 => word0, others => 0];
      ignore := reply (dest, replyMsg);
   end sendReply;

#if nvme_io_profile = "on" then
   --  Diagnostic: how completion waits end, every so many flushes.
   flushes : Unsigned_64 := 0;
   WAIT_REPORT_FLUSHES : constant := 256;
#end if;

   ---------------------------------------------------------------------------
   --  Block.Device.V1 through CuBit.Foundation.Block_Driver (7 async slots)
   ---------------------------------------------------------------------------
   type NVMe_Slot is new NVMe.Async_Slot;
   Fallback_Mode    : array (NVMe_Slot) of Boolean := [others => False];
   Fallback_Outcome : array (NVMe_Slot) of Work_Outcome :=
     [others => (Passed => False, Moved => 0)];

   function deviceState return Device_State is
      maxBlocks : Unsigned_64;
   begin
      if NVMe.nsBlockCount = 0 or else
        NVMe.nsSectorSize not in Logical_Block_Size
      then
         return (Presence => Faulted);
      end if;
      maxBlocks := Unsigned_64'Min
        (NVMe.maxTransferBytes / Unsigned_64 (NVMe.nsSectorSize),
         Transfer_Limit'Last);
      if maxBlocks = 0 then
         return (Presence => Faulted);
      end if;
      return (Presence      => Available,
              Blocks        => NVMe.nsBlockCount,
              Logical_Size  => NVMe.nsSectorSize,
              Physical_Size => NVMe.nsSectorSize,
              Max_Transfer  => maxBlocks,
              Features      =>
                FEATURE_FLUSH or FEATURE_FUA or
                (if NVMe.volatileWriteCache then FEATURE_VOLATILE_CACHE
                 else 0),
              Media         => Fixed_Media);
   end deviceState;

   --  Count is at most Max_Transfer, which fits 32 bits.
   procedure transfer
     (item   : Transfer_Request;
      buffer : System.Address;
      moved  : out Unsigned_64)
   is
   begin
      if item.Direction = Device_Read then
         moved := NVMe.readBlocks
           (item.First_Block, Unsigned_32 (item.Count), buffer);
      else
         moved := NVMe.writeBlocks
           (item.First_Block, Unsigned_32 (item.Count), buffer,
            fua => item.Force_Unit_Access);
      end if;
   end transfer;

   --  Without a volatile write cache every completed write is already
   --  durable: the barrier needs no controller command.
   procedure flush (durable : out Boolean) is
   begin
#if nvme_io_profile = "on" then
      flushes := flushes + 1;
      if flushes mod WAIT_REPORT_FLUSHES = 0 then
         NVMe.reportWaits;
      end if;
#end if;
      durable := not NVMe.volatileWriteCache or else NVMe.flush;
   end flush;

   procedure Drain_All_Async is
   begin
      while not NVMe.All_Hardware_Free loop
         NVMe.Poll_Completions;
         CuBit.Barriers.Pause;
      end loop;
   end Drain_All_Async;

   procedure Post_Work (Item : NVMe_Slot; Work : Work_Order) is
      Slot    : constant NVMe.Async_Slot := NVMe.Async_Slot (Item);
      Posted  : Boolean := False;
      Durable : Boolean;
      Moved   : Unsigned_64;
   begin
      Fallback_Mode (Item) := False;
      case Work.Kind is
         when Cache_Flush =>
            if not NVMe.volatileWriteCache then
               Fallback_Mode (Item) := True;
               Fallback_Outcome (Item) := (Passed => True, Moved => 0);
               return;
            end if;
            NVMe.Post_Async_Flush (Slot, Posted);
            if not Posted then
               Drain_All_Async;
               flush (Durable);
               Fallback_Mode (Item) := True;
               Fallback_Outcome (Item) := (Passed => Durable, Moved => 0);
            end if;
         when Block_Transfer =>
            NVMe.Post_Async_Transfer
              (Slot     => Slot,
               Is_Write => Work.Granted.Item.Direction = Device_Write,
               LBA      => Work.Granted.Item.First_Block,
               Count    => Unsigned_32 (Work.Granted.Item.Count),
               Buf      => Work.Granted.Buffer,
               FUA      => Work.Granted.Item.Force_Unit_Access,
               Posted   => Posted);
            if not Posted then
               Drain_All_Async;
               transfer (Work.Granted.Item, Work.Granted.Buffer, Moved);
               Fallback_Mode (Item) := True;
               Fallback_Outcome (Item) :=
                 (Passed => Moved = Bytes (Work.Granted.Item),
                  Moved  => Moved);
            end if;
      end case;
   end Post_Work;

   function Finished_Work (Item : NVMe_Slot) return Boolean is
   begin
      if Fallback_Mode (Item) then
         return True;
      end if;
      NVMe.Poll_Completions;
      return NVMe.Async_Done (NVMe.Async_Slot (Item));
   end Finished_Work;

   procedure Collect_Work
     (Item    : NVMe_Slot;
      Work    : Work_Order;
      Outcome : out Work_Outcome)
   is
      pragma Unreferenced (Work);
      Moved  : Unsigned_64;
      Passed : Boolean;
   begin
      if Fallback_Mode (Item) then
         Fallback_Mode (Item) := False;
         Outcome := Fallback_Outcome (Item);
      else
         NVMe.Collect_Async (NVMe.Async_Slot (Item), Moved, Passed);
         Outcome := (Passed => Passed, Moved => Moved);
      end if;
   end Collect_Work;

   procedure Cancel_Work (Item : NVMe_Slot) is
   begin
      if not Fallback_Mode (Item) then
         NVMe.Cancel_Async (NVMe.Async_Slot (Item));
      end if;
   end Cancel_Work;

   procedure Note_Work (Event : Driver_Event; Count : Unsigned_64) is null;

   --  Bring-up variables
   bar0Phys          : Unsigned_64 := 0;
   dmaPhys           : Unsigned_64 := 0;
   ctrlLoc           : Unsigned_64 := 0;
   Config_Valid      : Boolean := False;
   Use_Interrupts    : Boolean := False;
   NVMe_IRQ_Receiver : CuBit.Device_Interrupts.Receiver :=
     CuBit.Device_Interrupts.No_Receiver;

   procedure Configure_NVMe
     (Has_Config            : Boolean;
      From                  : Process_ID;
      Request               : Message;
      Config_OK             : out Boolean;
      IRQ                   : out CuBit.Handles.Interrupt;
      IRQ_Count             : out Positive;
      Bind_IRQ_To_Thread    : out Boolean;
      Send_Reply            : out Boolean;
      Reply_Label           : out CuBit.Foundation.Operation_Label;
      Bind_IRQ_Before_Reply : out Boolean)
   is
      use CuBit.NVMe_Control;
      Queues_OK : Boolean := False;
   begin
      debugPrint ("NVMe Driver: Starting..." & LF);

      --  0. The first message is devmgr's interrupt configuration, bound to
      --  the registered devmgr's kernel-supplied identity.
      Config_Valid := Has_Config and then From /= No_Process
        and then From = Registered_Driver (DRIVER_DEVMGR);
      if Config_Valid and then
        Request.tag.label = Operation'Enum_Rep (Configure_Interrupts)
      then
         --  The vectors are the capability in the manifest's completion
         --  slot; devmgr programmed the table entries for them.
         Config_Valid := Request.tag.length = 0 and then
           Startup.Completion.Present and then
           CuBit.Device_Interrupts.Block_Of (Startup.Completion.Value).Valid;
         Use_Interrupts := Config_Valid;
      elsif Config_Valid then
         Config_Valid :=
           Request.tag.label = Operation'Enum_Rep (Configure_Polled) and then
           Request.tag.length = 0;
         Use_Interrupts := False;
      else
         Use_Interrupts := False;
      end if;

      --  1. BAR0 and the DMA region from devmgr's launch configuration
      declare
         Configuration : Launch_Configuration.Controller_Configuration;
         Configured    : Boolean;
      begin
         CuBit.Launch_Configurations.Get
           (Launch_Configuration.NVMe_Controller, Configuration, Configured);
         bar0Phys := (if Configured then Configuration.Registers else 0);
         dmaPhys  := (if Configured then Configuration.DMA else 0);
         ctrlLoc  := (if Configured then Unsigned_64 (Configuration.Location) else 0);
         if Configured then
            --  devmgr starts one driver per controller: this one's.
            debugPrint ("NVMe Driver: controller " &
                        Launch_Configuration.Location_Image (Configuration.Location) & LF);
         end if;
      end;

      IRQ := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;
      Bind_IRQ_To_Thread := False;
      Bind_IRQ_Before_Reply := True;
      Send_Reply := Has_Config and then From /= No_Process;

      if bar0Phys = 0 then
         debugPrint ("NVMe Driver: No BAR0 configured, exiting." & LF);
         Config_OK := False;
         Reply_Label := CuBit.Foundation.Operation_Label (REPLY_ERROR);
         return;
      end if;

      debugPrint ("NVMe Driver: Initializing controller..." & LF);

      --  2. Initialize controller (maps BAR0, resets, sets up admin queues)
      NVMe.initController (Startup.Registers, bar0Phys, dmaPhys);

      --  3. Identify controller and namespace
      NVMe.identifyController;
      NVMe.identifyNamespace;

      --  4. Bind the completion notification, create I/O queues (interrupting
      --  through MSI-X if configured) BEFORE replying to devmgr, which unmasks
      --  the function on REPLY_OK.
      if Use_Interrupts then
         NVMe_IRQ_Receiver := CuBit.Device_Interrupts.Open
           (Startup.Completion.Value, Bind_To_Thread => False);
         if CuBit.Device_Interrupts.Is_Open (NVMe_IRQ_Receiver) then
            NVMe.setInterruptReceiver (NVMe_IRQ_Receiver);
         else
            Use_Interrupts := False;
         end if;
      end if;
      NVMe.createIOQueues (Use_Interrupts, Queues_OK);
      if not Queues_OK and then Use_Interrupts then
         Use_Interrupts := False;
         NVMe.createIOQueues (False, Queues_OK);
      end if;

      Config_OK := True;
      Reply_Label := CuBit.Foundation.Operation_Label
        (if Config_Valid and then NVMe.interruptsEnabled
         then REPLY_OK else REPLY_ERROR);
      debugPrint ((if NVMe.interruptsEnabled
                   then "NVMe Driver: completion interrupts (MSI-X)" & LF
                   else "NVMe Driver: completions polled" & LF));
   end Configure_NVMe;

   procedure Probe_NVMe
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive;
      State     : out Device_State;
      Identity  : out CuBit.Device_Identities.Identity)
   is
   begin
      Present := bar0Phys /= 0;
      IRQ := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;
      State := deviceState;
      Identity := NVMe.controllerIdentity;
      if Present then
         debugPrint ("NVMe Driver: Ready, entering message loop." & LF);
      end if;
   end Probe_NVMe;

   ---------------------------------------------------------------------------
   --  HOTSWAP-001.3: Stateful NVMe Driver Hot-Swap Handoff (SHA-384 sealed)
   ---------------------------------------------------------------------------
   package SHA renames Service_Handoff_ABI;
   package FHA renames FS_Handoff_ABI;
   package MO  renames CuBit.Handles.Memory_Objects;
   package IPC renames CuBit.Handles.IPC;

   use type SHA.Handoff_Phase, SHA.Decode_Status, Memory_Object_ABI.Outcome, IPC.Reply_Outcome;

   Handoff_Phase   : SHA.Handoff_Phase := SHA.Phase_Running;
   Standby_Capsule : MO.Memory := MO.No_Memory;

   function Is_Handoff_Admin (Sender : Process_ID; Req : Message) return Boolean is
     (Sender /= No_Process
      and then (Sender = Registered_Driver (DRIVER_PROCMGR)
                or else Sender = Registered_Driver (DRIVER_DEVMGR))
      and then Req.senderDomain = Domain_Identities.System_Domain);

   function Live_NVMe_Record (Generation : Unsigned_64) return FHA.NVMe_State_Record is
      Rec   : FHA.NVMe_State_Record;
      Flags : Unsigned_8 := FHA.NVMe_Flag_IOMMU_Bound;
   begin
      if NVMe.volatileWriteCache then
         Flags := Flags or FHA.NVMe_Flag_Volatile_Cache;
      end if;
      if NVMe.interruptsEnabled then
         Flags := Flags or FHA.NVMe_Flag_Use_Interrupts;
      end if;
      Rec.BAR0_Phys             := bar0Phys;
      Rec.DMA_Phys              := dmaPhys;
      Rec.NS_Block_Count        := NVMe.nsBlockCount;
      Rec.NS_Sector_Size        := NVMe.nsSectorSize;
      Rec.Max_Transfer_Bytes    := Unsigned_32 (Unsigned_64'Min (NVMe.maxTransferBytes, Unsigned_64 (Unsigned_32'Last)));
      Rec.Flags                 := Flags;
      Rec.PCI_Bus               := Unsigned_8 (Shift_Right (ctrlLoc, 8) and 16#FF#);
      Rec.PCI_Device            := Unsigned_8 (Shift_Right (ctrlLoc, 3) and 16#1F#);
      Rec.PCI_Function          := Unsigned_8 (ctrlLoc and 16#07#);
      Rec.Controller_Generation := Generation;
      return Rec;
   end Live_NVMe_Record;

   procedure Compute_NVMe_Digest
     (Base        : System.Address;
      Total_Bytes : Natural;
      Digest      : out SHA.Digest_Bytes)
   is
      Raw     : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Base;
      Copy    : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_Bytes - 1));
      Out_Dig : SPARKTLSCrypto.Hashing.SHA384.Digest;
   begin
      for I in 0 .. Total_Bytes - 1 loop
         if I in SHA.Digest_Field_Offset .. SHA.Digest_Field_End then
            Copy (SPARKNaCl.N32 (I)) := 0;
         else
            Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Raw (I));
         end if;
      end loop;
      SPARKTLSCrypto.Hashing.SHA384.Hash (Out_Dig, Copy);
      for I in SHA.Digest_Index loop
         Digest (I) := Unsigned_8 (Out_Dig (SPARKNaCl.N32 (I)));
      end loop;
   end Compute_NVMe_Digest;

   procedure Close_NVMe_Standby (Revoke_Object : Boolean := True) is
      Ignore_Rev : Memory_Object_ABI.Outcome;
      Ignore_Cls : Boolean;
   begin
      if MO.Valid (Standby_Capsule) then
         if Revoke_Object then
            Ignore_Rev := MO.Revoke (Standby_Capsule);
         end if;
         Ignore_Cls := MO.Close (Standby_Capsule);
         Standby_Capsule := MO.No_Memory;
      end if;
   end Close_NVMe_Standby;

   procedure Handle_Handoff
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean;
      Handled : out Boolean);

   procedure Quiesce_NVMe is
   begin
      Close_NVMe_Standby (Revoke_Object => (Handoff_Phase /= SHA.Phase_Committed));
      if CuBit.Device_Interrupts.Is_Open (NVMe_IRQ_Receiver) then
         NVMe.setInterruptReceiver (CuBit.Device_Interrupts.No_Receiver);
         CuBit.Device_Interrupts.Close (NVMe_IRQ_Receiver);
      end if;
   end Quiesce_NVMe;

   --  Writes stay open to every client that reaches the driver until devmgr
   --  mints NVMe write badges (DEV-002).
   --  devmgr grants the NVMe registration handle to the first controller only.
   package Block_Server is new CuBit.Foundation.Block_Driver
     (Slot                      => NVMe_Slot,
      Writes                    => Any_Client_Writes,
      Deadline_Microseconds     => 1_000_000,
      Service_Role              =>
        (if Startup.Registration.Present
         then CuBit.Foundation.Role_ID (DRIVER_NVME)
         else CuBit.Foundation.No_Role),
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Readiness                 => CuBit.Foundation.Lifecycle.Immediate_Zero_Word,
      Missing_Policy            => CuBit.Foundation.Lifecycle.Exit_On_Missing,
      Configure_Mode            => CuBit.Foundation.Lifecycle.Wait_Configure_IPC,
      Configure_And_Bind        => Configure_NVMe,
      Probe_And_Init            => Probe_NVMe,
      Post                      => Post_Work,
      Finished                  => Finished_Work,
      Collect                   => Collect_Work,
      Cancel                    => Cancel_Work,
      Note                      => Note_Work,
      Handle_Other_Request      => Handle_Handoff,
      Quiesce                   => Quiesce_NVMe);

   procedure Handle_Handoff
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean;
      Handled : out Boolean)
   is
      OK : Boolean;
   begin
      Handled := False;
      case Request.tag.label is
         when SHA.Op_Handoff_Export =>
            Handled := True;
            if not Is_Handoff_Admin (From, Request) then
               sendReply (From, REPLY_ERROR, 0);
               return;
            end if;
            SHA.Enter_Quiesced_Standby (Handoff_Phase, OK);
            if not OK then
               sendReply (From, REPLY_ERROR, 0);
               return;
            end if;
            Block_Server.Set_Quiesced (True);
            --  Drain volatile write cache before exporting controller state.
            declare
               Durable : Boolean := True;
            begin
               flush (Durable);
               if not Durable then
                  Block_Server.Set_Quiesced (False);
                  SHA.Resume_From_Standby (Handoff_Phase, OK);
                  sendReply (From, REPLY_ERROR, 0);
                  return;
               end if;
            end;
            declare
               Sec_Off      : constant Natural := SHA.Header_Bytes + SHA.Section_Entry_Bytes;
               Total_Bytes  : constant Natural := Sec_Off + FHA.NVMe_Record_Bytes;
               Map_Addr     : System.Address := System.Null_Address;
               MO_Status    : Memory_Object_ABI.Outcome;
               Ignore_Unmap : Memory_Object_ABI.Outcome;
            begin
               Close_NVMe_Standby;
               MO_Status := MO.Create
                 (Self => MO.Own_Process, Pages => 1, Writable => True,
                  Item => Standby_Capsule, Grant => True);
               if MO_Status /= Memory_Object_ABI.Done then
                  Block_Server.Set_Quiesced (False);
                  SHA.Resume_From_Standby (Handoff_Phase, OK);
                  sendReply (From, REPLY_ERROR, 0);
                  return;
               end if;
               MO_Status := MO.Map (Standby_Capsule, Writable => True, Address => Map_Addr);
               if MO_Status /= Memory_Object_ABI.Done or else Map_Addr = System.Null_Address then
                  Close_NVMe_Standby;
                  Block_Server.Set_Quiesced (False);
                  SHA.Resume_From_Standby (Handoff_Phase, OK);
                  sendReply (From, REPLY_ERROR, 0);
                  return;
               end if;
               declare
                  Buf : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Map_Addr;
                  Hdr : SHA.Capsule_Header :=
                    (Magic         => SHA.Capsule_Magic,
                     ABI_Major_Ver => SHA.ABI_Major,
                     ABI_Minor_Ver => SHA.ABI_Minor,
                     Service_Kind  => SHA.Service_NVMe,
                     Digest_Alg    => SHA.Digest_Alg_SHA384,
                     Flags         => 0,
                     Generation    => Request.words (0),
                     Total_Bytes   => Unsigned_64 (Total_Bytes),
                     Section_Count => 1,
                     Dir_Offset    => SHA.Header_Bytes,
                     Source_PID    => To_Word (Registered_Driver (DRIVER_NVME)),
                     Timestamp_Ms  => CuBit.Monotonic.Milliseconds,
                     Digest        => SHA.Zero_Digest);
               begin
                  Buf := [others => 0];
                  SHA.Encode_Header (Buf, Hdr);
                  SHA.Encode_Section_Entry
                    (Buf, 0,
                     (Kind => FHA.Sec_NVMe_Controller, Version => FHA.Section_Version_V1,
                      Flags => SHA.Section_Flag_Mandatory,
                      Offset => Unsigned_64 (Sec_Off), Length => Unsigned_64 (FHA.NVMe_Record_Bytes)));
                  FHA.Encode_NVMe_State (Buf, Sec_Off, Live_NVMe_Record (Request.words (0)));
                  Compute_NVMe_Digest (Map_Addr, Total_Bytes, Hdr.Digest);
                  SHA.Encode_Header (Buf, Hdr);
               end;
               Ignore_Unmap := MO.Unmap (Standby_Capsule);
               declare
                  Reply_Msg : Message := NULL_MESSAGE;
                  Cap_Copy  : constant IPC.Sent_Handles (1 .. 1) :=
                    [1 => IPC.Copied (MO.Copy (Standby_Capsule, (Read => True, Grant => True, others => False)))];
                  Res : IPC.Reply_Result;
               begin
                  Reply_Msg.tag := (label => REPLY_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
                  Reply_Msg.words (0) := Unsigned_64 (Total_Bytes);
                  Reply_Msg.words (1) := 0;
                  Res := IPC.Reply_With (From, Reply_Msg, Cap_Copy);
                  if Res.Outcome /= IPC.Transferred then
                     Close_NVMe_Standby;
                     Block_Server.Set_Quiesced (False);
                     SHA.Resume_From_Standby (Handoff_Phase, OK);
                     sendReply (From, REPLY_ERROR, 0);
                     return;
                  end if;
               end;
               debugPrint ("NVMe Handoff: exported sealed SHA-384 controller capsule; Quiesced_Standby" & LF);
               CuBit.Console_Route.Flush;
            end;

         when SHA.Op_Handoff_Adopt =>
            Handled := True;
            if not Is_Handoff_Admin (From, Request) or else not IPC.Offers (Request) then
               sendReply (From, REPLY_ERROR, 0);
               return;
            end if;
            declare
               Offered      : constant IPC.Received_Handles := IPC.Take_Offered (From, 1);
               Acc_Mem      : IPC.Accepted_Memory;
               Cap          : MO.Memory := MO.No_Memory;
               Map_Addr     : System.Address := System.Null_Address;
               MO_Status    : Memory_Object_ABI.Outcome;
               Ignore_Unmap : Memory_Object_ABI.Outcome;
               Ignore_Close : Boolean;
               Total_Bytes  : Natural;
               Admitted     : Boolean := False;
            begin
               if Offered.Count = 1 and then Request.words (0) in SHA.Header_Bytes .. 4096 then
                  Total_Bytes := Natural (Request.words (0));
                  Acc_Mem := IPC.Accept_Memory (IPC.Carried_At (Offered, 1));
                  if Acc_Mem.OK then
                     Cap := Acc_Mem.Value;
                     MO_Status := MO.Map (Cap, Writable => False, Address => Map_Addr);
                     if MO_Status = Memory_Object_ABI.Done and then Map_Addr /= System.Null_Address then
                        declare
                           Buf    : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Map_Addr;
                           Hdr    : SHA.Capsule_Header;
                           Dir    : SHA.Section_Directory;
                           Status : SHA.Decode_Status;
                           Calc   : SHA.Digest_Bytes;
                           Saved  : FHA.NVMe_State_Record;
                           Rec_OK : Boolean := False;
                        begin
                           SHA.Decode_Header (Buf, Hdr, Status);
                           if Status = SHA.Status_OK
                             and then Hdr.Service_Kind = SHA.Service_NVMe
                             and then Hdr.Total_Bytes = Unsigned_64 (Total_Bytes)
                           then
                              Compute_NVMe_Digest (Map_Addr, Total_Bytes, Calc);
                              if SHA.Digests_Equal (Calc, Hdr.Digest) then
                                 SHA.Decode_And_Validate_Directory (Buf, Hdr, Dir, Status);
                                 if Status = SHA.Status_OK
                                   and then Hdr.Section_Count = 1
                                   and then Dir (0).Kind = FHA.Sec_NVMe_Controller
                                   and then Dir (0).Length >= FHA.NVMe_Record_Bytes
                                 then
                                    FHA.Decode_NVMe_State (Buf, Natural (Dir (0).Offset), Saved, Rec_OK);
                                    if Rec_OK and then FHA.NVMe_Identity_Matches (Saved, Live_NVMe_Record (Hdr.Generation)) then
                                       Admitted := True;
                                    end if;
                                 end if;
                              end if;
                           end if;
                        end;
                        Ignore_Unmap := MO.Unmap (Cap);
                     end if;
                     Ignore_Close := MO.Close (Cap);
                  end if;
               end if;
               if Admitted then
                  debugPrint ("NVMe Handoff: adopted SHA-384 controller capsule (identity verified)" & LF);
                  CuBit.Console_Route.Flush;
                  sendReply (From, REPLY_OK, NVMe.nsBlockCount);
               else
                  debugPrint ("NVMe Handoff: capsule verification/identity mismatch; refused" & LF);
                  sendReply (From, REPLY_ERROR, 0);
               end if;
            end;

         when SHA.Op_Handoff_Resume =>
            Handled := True;
            if not Is_Handoff_Admin (From, Request) then
               sendReply (From, REPLY_ERROR, 0);
               return;
            end if;
            SHA.Resume_From_Standby (Handoff_Phase, OK);
            if OK then
               Close_NVMe_Standby;
               Block_Server.Set_Quiesced (False);
               debugPrint ("NVMe Handoff: rolled back to Running" & LF);
               CuBit.Console_Route.Flush;
               sendReply (From, REPLY_OK, 0);
            else
               sendReply (From, REPLY_ERROR, 0);
            end if;

         when SHA.Op_Handoff_Commit =>
            Handled := True;
            if not Is_Handoff_Admin (From, Request) then
               sendReply (From, REPLY_ERROR, 0);
               return;
            end if;
            SHA.Commit_Cutover (Handoff_Phase, OK);
            if OK then
               --  Do NOT revoke Standby_Capsule on commit: devmgr has adopted it
               --  to hand over to the successor nvme.drv after we exit!
               Close_NVMe_Standby (Revoke_Object => False);
               Done := True;
               debugPrint ("NVMe Handoff: committed; predecessor exiting cleanly" & LF);
               CuBit.Console_Route.Flush;
               sendReply (From, REPLY_OK, 0);
            else
               sendReply (From, REPLY_ERROR, 0);
            end if;

         when others =>
            null;
      end case;
   end Handle_Handoff;

begin
   Block_Server.Run
     (Devmgr       => Startup.Ready,
      Registration =>
        (if Startup.Registration.Present then Startup.Registration.Value
         else CuBit.Handles.No_Notification));
end main;
