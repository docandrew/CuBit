------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Userspace filesystem server: the IPC adapter.
--
--  Serves files of the bootstrap archive, the optical disc and ext2/ext3
--  volumes. This procedure starts the service and runs its loop: request
--  queues first, then messages, each label handed to its handler in
--  Fs_Server (state and handlers, by concern, in its children).
------------------------------------------------------------------------------
with Interfaces; use Interfaces;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles.IPC;
with CuBit.Launch_Configurations;
with Launch_Configuration;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Filesystem_Queues;
with CuBit.Channel_Protocol;
with CuBit.Control_Events;
with CuBit.System_Stops;
with CuBit.Busy_Poll;
with Fs_Server;
with Fs_Attachments;
with Startup;
with CuBit.Console_Route;
with CuBit.Monotonic;
with Domain_Control_ABI;
with Service_Handoff_ABI;

procedure main is
   use ASCII;

   sender : Process_ID;
   msg    : Message;
   rdAddr : Unsigned_64;
   rdSize : Unsigned_64;
   nextCommit : Unsigned_64 := 0;
   received   : Boolean := False;
   volumesOk  : Boolean;
begin
   --  A request may bring handles (IPC revision 2, S2): they arrive at
   --  the meeting, within what the receive takes (Take_Offered names them).
   CuBit.Handles.IPC.Accept_Handles (4);
   --  ABI-002: debug text into its logstore ring, never the kernel console;
   --  queued until devmgr introduces logstore.
   CuBit.Console_Route.Route_Named ("logstore");
   --  Stop (devmgr's, after procmgr's storage stage): commit anything that
   --  stage left, then end (CuBit.Messages.On_Stop).
   On_Stop (Fs_Server.Commit_On_Stop'Access);
   debugPrint ("FS Server: Starting..." & LF);

   --  The boot image devmgr mapped for us, from its launch configuration.
   declare
      Configuration : Launch_Configuration.Boot_Image_Configuration;
      Configured : Boolean;
   begin
      CuBit.Launch_Configurations.Get (Configuration, Configured);
      rdSize := (if Configured then Configuration.Boot_Image else 0);
      rdAddr := (if rdSize = 0 then 0 else Launch_Configuration.Boot_Image_Address);
   end;
   Fs_Server.Mount_Boot_Image (rdAddr, rdSize);

   --  Bootstrap bindings only. File operations never test these driver roles.
   Fs_Server.Register_Volumes (volumesOk);
   if not volumesOk then
      return;
   end if;

   --  Register as DRIVER_FS so other services can discover us
   declare
      ignore : Unsigned_64;
   begin
      ignore := registerDriver (DRIVER_FS, Startup.Registration);
   end;

   --  Signal devmgr that we are ready
   declare
      OP_READY       : constant Unsigned_32 := 16#FF00#;
      ignore : MessageTag;
   begin
      ignore := capSend (Startup.Ready,
         (tag      => (label => OP_READY, length => 0,
                       protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words    => [others => 0], senderDomain => <>), CuBit.Messages.Wait_Forever);
   end;

   CuBit.Busy_Poll.Calibrate;   --  queue polling windows are timed by the TSC
   debugPrint ("FS Server: Entering message loop." & LF);

   --  Main IPC message loop.
   --  Uses blocking receive for lowest latency.  Future async work
   --  can switch to Poll_Service_Request + Poll_Completion when capSubmit-based
   --  driver I/O is implemented.
   nextCommit := CuBit.Monotonic.Milliseconds + Fs_Server.Commit_Interval_Ms;
   loop
      exit when Fs_Server.Should_Exit_After_Commit;
      --  Queued requests first (paused while quiesced for hot-swap handoff);
      --  block only when none wait, and at most until the next journal commit.
      if not Fs_Server.Is_Quiesced then
         Fs_Server.Service_Client_Queues;
         Fs_Server.Settle_Watches;
         Fs_Server.Run_Copies;
         Fs_Server.Expire_Lock_Waits;
      end if;
      if Fs_Server.Is_Quiesced or else not Fs_Server.Arm_Client_Queues then
      --  Copies in progress: look for messages without waiting; lock waits:
      --  wake for the earliest deadline.
      receiveUntil ((if Fs_Server.Copies_Active then 0
                     else Unsigned_64'Min (nextCommit, Fs_Server.Next_Lock_Deadline)),
                    sender, msg, received);
      if received then
         Fs_Server.Note_Sender_Domain (sender, msg.senderDomain);
         if Fs_Server.Is_Quiesced
           and then msg.tag.label not in
             Service_Handoff_ABI.Op_Handoff_Export
             | Service_Handoff_ABI.Op_Handoff_Export_Endpoints
             | Service_Handoff_ABI.Op_Handoff_Adopt_Endpoints
             | Service_Handoff_ABI.Op_Handoff_Adopt
             | Service_Handoff_ABI.Op_Handoff_Resume
             | Service_Handoff_ABI.Op_Handoff_Commit
             | CuBit.System_Stops.Storage_Operation
         then
            declare
               Busy_Reply : Message := NULL_MESSAGE;
               Ignore     : Unsigned_64;
            begin
               Busy_Reply.tag :=
                 (label => REPLY_BUSY, length => 0, protocol => 0, ipc => <>, reserved => 0);
               Ignore := reply (sender, Busy_Reply);
            end;
         else
      case msg.tag.label is
         when CuBit.Channel_Protocol.OP_OPEN_PRODUCING
            | CuBit.Channel_Protocol.OP_OPEN_CONSUMING =>   --  consuming: the event ring
            Fs_Server.Open_Channel (sender, msg);
         when CuBit.Channel_Protocol.OP_KICK =>
            null;   --  one-way: the queue is serviced at the loop's top
         when CuBit.Channel_Protocol.OP_CLOSE =>
            --  One-way: a client let go of its queue.
            Fs_Server.Close_Client_Queue (sender);
         when CuBit.Control_Events.Grant_Revoked_Label
            | CuBit.Control_Events.Grant_Returned_Label =>
            --  Only the kernel posts these (it refuses them from a process).
            if sender = No_Process then
               Fs_Server.Grant_Event (msg.tag.label, msg);
            end if;
         when CuBit.Filesystem_Queues.OP_FS_WAKE =>
            Fs_Server.Wake (sender);
         when OP_OPEN =>
            Fs_Server.Open_File (sender, msg);
         when OP_READ =>
            Fs_Server.Read_File (sender, msg);
         when OP_WRITE =>
            Fs_Server.Write_File (sender, msg);
         when OP_READ_AT | OP_WRITE_AT =>
            Fs_Server.Positioned_Transfer (sender, msg);
         when OP_SEEK =>
            Fs_Server.Seek_File (sender, msg);
         when OP_CLOSE =>
            Fs_Server.Close_File (sender, msg);
         when OP_FLUSH_FILE =>
            Fs_Server.Flush_File (sender, msg);
         when OP_RESIZE_FILE =>
            Fs_Server.Resize_File (sender, msg);
         when OP_OPEN_DIRECTORY =>
            Fs_Server.Open_Directory (sender, msg);
         when OP_READ_DIRECTORY_PAGE =>
            Fs_Server.Read_Directory_Page (sender, msg);
         when OP_CLOSE_DIRECTORY =>
            Fs_Server.Close_Directory (sender, msg);
         when OP_OPEN_CHILD_DIRECTORY =>
            Fs_Server.Open_Child_Directory (sender, msg);
         when OP_REWIND_DIRECTORY =>
            Fs_Server.Rewind_Directory (sender, msg);
         when OP_SET_ACL =>
            Fs_Server.Set_Access_Profile (sender, msg);
         when OP_REVOKE_ACL =>
            Fs_Server.Revoke_Access_Profile (sender, msg);
         when Fs_Attachments.Attach_Label =>
            Fs_Server.Attach_Storage (sender, msg);
         when Fs_Attachments.Detach_Label =>
            Fs_Server.Detach_Storage (sender, msg);
         when Fs_Attachments.Rebind_Label =>
            Fs_Server.Rebind_Storage (sender, msg);
         when Fs_Attachments.Flush_Label =>
            Fs_Server.Flush_Storage (sender, msg);
         when Service_Handoff_ABI.Op_Handoff_Export =>
            Fs_Server.Handoff_Export (sender, msg);
         when Service_Handoff_ABI.Op_Handoff_Export_Endpoints =>
            Fs_Server.Handoff_Export_Endpoints (sender, msg);
         when Service_Handoff_ABI.Op_Handoff_Adopt_Endpoints =>
            Fs_Server.Handoff_Adopt_Endpoints (sender, msg);
         when Service_Handoff_ABI.Op_Handoff_Adopt =>
            Fs_Server.Handoff_Adopt (sender, msg);
         when Service_Handoff_ABI.Op_Handoff_Resume =>
            Fs_Server.Handoff_Resume (sender, msg);
         when Service_Handoff_ABI.Op_Handoff_Commit =>
            Fs_Server.Handoff_Commit (sender, msg);
         when CuBit.System_Stops.Storage_Operation =>
            Fs_Server.Stop_Storage (sender, msg);
         when OP_RELEASE_OWNER =>
            Fs_Server.Release_Owner (sender, msg);
         when OP_RENAME =>
            Fs_Server.Rename (sender, msg);
         when OP_UNLINK =>
            Fs_Server.Unlink (sender, msg);
         when OP_MKDIR =>
            Fs_Server.Make_Directory (sender, msg);
         when OP_RMDIR =>
            Fs_Server.Remove_Directory (sender, msg);
         when Domain_Control_ABI.Op_Set_Domain_Ceiling =>
            Fs_Server.Set_Domain_Ceiling (sender, msg);
         when Domain_Control_ABI.Op_Freeze_Domain =>
            Fs_Server.Freeze_Domain (sender, msg);
         when Domain_Control_ABI.Op_Unfreeze_Domain =>
            Fs_Server.Unfreeze_Domain (sender, msg);
         when Domain_Control_ABI.Op_Revoke_Domain =>
            Fs_Server.Revoke_Domain (sender, msg);
         when others =>
            Fs_Server.Refuse (sender);
      end case;
         end if;
      end if;
      end if;
      if not Fs_Server.Is_Quiesced and then CuBit.Monotonic.Milliseconds >= nextCommit then
         Fs_Server.Commit_Tick;
         nextCommit := CuBit.Monotonic.Milliseconds + Fs_Server.Commit_Interval_Ms;
      end if;
   end loop;
end main;
