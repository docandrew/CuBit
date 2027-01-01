------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Userspace filesystem server: the IPC adapter.
--
--  Serves files of the bootstrap archive, the optical disc and ext2/ext3/FAT32
--  volumes. Runs on CuBit.Foundation.Service: request queues and watches first
--  in FS_Tick, Dekker doorbell arming in FS_Before_Sleep, blocking
--  Receive_Request_Until when idle, and label dispatch into Fs_Server (state
--  and handlers, by concern, in its children).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

with CuBit.Foundation;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Launch_Configurations;
with Launch_Configuration;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Filesystem_Queues;
with CuBit.Channel_Protocol;
with CuBit.Control_Events;
with CuBit.Process_IDs;
with CuBit.System_Stops;
with CuBit.Busy_Poll;
with Fs_Server;
with Fs_Attachments;
with Startup;
with Domain_Control_ABI;
with Service_Handoff_ABI;

procedure main is
   package F  renames CuBit.Foundation;
   package RT renames CuBit.Foundation.Runtime;

   use type F.Milliseconds;
   use type CuBit.Control_Events.Event_Kind;

   Next_Commit : F.Milliseconds := 0;

   procedure Init_FS (OK : out Boolean) is
      Configuration : Launch_Configuration.Boot_Image_Configuration;
      Configured    : Boolean;
      RD_Addr       : Unsigned_64;
      RD_Size       : Unsigned_64;
      Volumes_OK    : Boolean;
   begin
      debugPrint ("FS Server: Starting..." & ASCII.LF);

      --  Connect isolated volume backends present at startup (extfs, fat32, bcachefs)
      --  before mounting mem:0 or admitting disks.
      Fs_Server.Register_Backends;

      --  The boot image devmgr mapped for us, from its launch configuration.
      CuBit.Launch_Configurations.Get (Configuration, Configured);
      RD_Size := (if Configured then Configuration.Boot_Image else 0);
      RD_Addr := (if RD_Size = 0 then 0 else Launch_Configuration.Boot_Image_Address);
      Fs_Server.Mount_Boot_Image (RD_Addr, RD_Size);

      --  Bootstrap bindings only. File operations never test these driver roles.
      Fs_Server.Register_Volumes (Volumes_OK);
      OK := Volumes_OK;
   end Init_FS;

   procedure On_FS_Registered is
   begin
      --  Signal devmgr that we are ready BEFORE calibrating Busy_Poll so
      --  devmgr is not stalled if Published_Clock frequency is unset.
      RT.Report_Driver_Ready (Startup.Ready, Ready => True);
      CuBit.Busy_Poll.Calibrate;   --  queue polling windows are timed by the TSC
      Next_Commit := RT.Now_Ms + F.Milliseconds (Fs_Server.Commit_Interval_Ms);
      debugPrint ("FS Server: Entering message loop." & ASCII.LF);
   end On_FS_Registered;

   procedure On_FS_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
      Label   : Unsigned_32;
      Evt_Msg : Message := NULL_MESSAGE;
   begin
      --  Client channel grant lifecycle events arrive via Process_Events;
      --  forward them so dead/revoked client queues are reclaimed promptly.
      if Item.Kind in CuBit.Control_Events.Grant_Revoked | CuBit.Control_Events.Grant_Returned then
         Label :=
           (if Item.Kind = CuBit.Control_Events.Grant_Revoked
            then CuBit.Control_Events.Grant_Revoked_Label
            else CuBit.Control_Events.Grant_Returned_Label);
         Evt_Msg.tag :=
           (label    => Label,
            length   => CuBit.Control_Events.Grant_Event_Words,
            protocol => 0,
            ipc      => <>,
            reserved => 0);
         Evt_Msg.words (0) := Item.Slot;
         Evt_Msg.words (1) := Item.Generation;
         Evt_Msg.words (2) := CuBit.Process_IDs.To_Word (Item.Peer);
         Fs_Server.Grant_Event (Label, Evt_Msg);
      end if;
   end On_FS_Event;

   procedure FS_Tick
     (Now  : F.Milliseconds;
      Done : in out Boolean)
   is
   begin
      if Fs_Server.Should_Exit_After_Commit then
         Done := True;
         return;
      end if;

      --  Queued requests first (paused while quiesced for hot-swap handoff).
      if not Fs_Server.Is_Quiesced then
         Fs_Server.Service_Client_Queues;
         Fs_Server.Settle_Watches;
         Fs_Server.Run_Copies;
         Fs_Server.Expire_Lock_Waits;
         if Now >= Next_Commit then
            Fs_Server.Commit_Tick;
            Next_Commit := RT.Now_Ms + F.Milliseconds (Fs_Server.Commit_Interval_Ms);
         end if;
      end if;
   end FS_Tick;

   --  Dekker sleep-arming: arm every client queue's wake word (Full_Barrier +
   --  recheck) before blocking. If a queue has pending work or server-side
   --  copies are active, skip blocking sleep so progress continues immediately
   --  on the next tick.
   procedure FS_Before_Sleep
     (Skip_Sleep  : out Boolean;
      From        : out Process_ID;
      Request     : out Message;
      Got_Request : out Boolean;
      Done        : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Skip_Sleep  := False;
      From        := No_Process;
      Request     := NULL_MESSAGE;
      Got_Request := False;

      if not Fs_Server.Is_Quiesced then
         if Fs_Server.Arm_Client_Queues then
            Skip_Sleep := True;
            return;
         end if;
         if Fs_Server.Copies_Active then
            --  Copies in progress: poll for an IPC message without blocking so
            --  the next slice runs immediately on the next loop turn.
            RT.Poll_Request (From, Request, Got_Request);
            if Got_Request and then From = No_Process then
               Got_Request := False;
            end if;
            if not Got_Request then
               Skip_Sleep := True;
            end if;
         end if;
      end if;
   end FS_Before_Sleep;

   function FS_Next_Deadline (Now : F.Milliseconds) return F.Milliseconds is
      Lock_Deadline : F.Milliseconds;
   begin
      if Fs_Server.Is_Quiesced then
         return RT.Wait_Forever_Ms;
      end if;
      if Fs_Server.Copies_Active then
         return Now;
      end if;
      Lock_Deadline := F.Milliseconds (Fs_Server.Next_Lock_Deadline);
      return F.Milliseconds'Min (Next_Commit, Lock_Deadline);
   end FS_Next_Deadline;

   procedure Handle_FS_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
   begin
      Fs_Server.Note_Sender_Domain (From, Request.senderDomain);
      if Fs_Server.Is_Quiesced
        and then Request.tag.label not in
          Service_Handoff_ABI.Op_Handoff_Export
          | Service_Handoff_ABI.Op_Handoff_Export_Endpoints
          | Service_Handoff_ABI.Op_Handoff_Adopt_Endpoints
          | Service_Handoff_ABI.Op_Handoff_Adopt
          | Service_Handoff_ABI.Op_Handoff_Resume
          | Service_Handoff_ABI.Op_Handoff_Commit
          | CuBit.System_Stops.Storage_Operation
      then
         RT.Reply_Message
           (To    => From,
            Label => F.Operation_Label (REPLY_BUSY));
      else
         case Request.tag.label is
            when CuBit.Channel_Protocol.OP_OPEN_PRODUCING
               | CuBit.Channel_Protocol.OP_OPEN_CONSUMING =>   --  consuming: the event ring
               Fs_Server.Open_Channel (From, Request);
            when CuBit.Channel_Protocol.OP_KICK =>
               null;   --  one-way: the queue is serviced at the loop's top
            when CuBit.Channel_Protocol.OP_CLOSE =>
               --  One-way: a client let go of its queue.
               Fs_Server.Close_Client_Queue (From);
            when CuBit.Control_Events.Grant_Revoked_Label
               | CuBit.Control_Events.Grant_Returned_Label =>
               --  Only the kernel posts these (it refuses them from a process).
               if From = No_Process then
                  Fs_Server.Grant_Event (Request.tag.label, Request);
               end if;
            when CuBit.Filesystem_Queues.OP_FS_WAKE =>
               Fs_Server.Wake (From);
            when OP_OPEN =>
               Fs_Server.Open_File (From, Request);
            when OP_READ =>
               Fs_Server.Read_File (From, Request);
            when OP_WRITE =>
               Fs_Server.Write_File (From, Request);
            when OP_READ_AT | OP_WRITE_AT =>
               Fs_Server.Positioned_Transfer (From, Request);
            when OP_SEEK =>
               Fs_Server.Seek_File (From, Request);
            when OP_CLOSE =>
               Fs_Server.Close_File (From, Request);
            when OP_FLUSH_FILE =>
               Fs_Server.Flush_File (From, Request);
            when OP_RESIZE_FILE =>
               Fs_Server.Resize_File (From, Request);
            when OP_OPEN_DIRECTORY =>
               Fs_Server.Open_Directory (From, Request);
            when OP_READ_DIRECTORY_PAGE =>
               Fs_Server.Read_Directory_Page (From, Request);
            when OP_CLOSE_DIRECTORY =>
               Fs_Server.Close_Directory (From, Request);
            when OP_OPEN_CHILD_DIRECTORY =>
               Fs_Server.Open_Child_Directory (From, Request);
            when OP_REWIND_DIRECTORY =>
               Fs_Server.Rewind_Directory (From, Request);
            when OP_SET_ACL =>
               Fs_Server.Set_Access_Profile (From, Request);
            when OP_REVOKE_ACL =>
               Fs_Server.Revoke_Access_Profile (From, Request);
            when Fs_Attachments.Attach_Label =>
               Fs_Server.Attach_Storage (From, Request);
            when Fs_Attachments.Detach_Label =>
               Fs_Server.Detach_Storage (From, Request);
            when Fs_Attachments.Rebind_Label =>
               Fs_Server.Rebind_Storage (From, Request);
            when Fs_Attachments.Flush_Label =>
               Fs_Server.Flush_Storage (From, Request);
            when Fs_Attachments.Attach_Backend_Label =>
               Fs_Server.Attach_Backend (From, Request);
            when Service_Handoff_ABI.Op_Handoff_Export =>
               Fs_Server.Handoff_Export (From, Request);
            when Service_Handoff_ABI.Op_Handoff_Export_Endpoints =>
               Fs_Server.Handoff_Export_Endpoints (From, Request);
            when Service_Handoff_ABI.Op_Handoff_Adopt_Endpoints =>
               Fs_Server.Handoff_Adopt_Endpoints (From, Request);
            when Service_Handoff_ABI.Op_Handoff_Adopt =>
               Fs_Server.Handoff_Adopt (From, Request);
            when Service_Handoff_ABI.Op_Handoff_Resume =>
               Fs_Server.Handoff_Resume (From, Request);
            when Service_Handoff_ABI.Op_Handoff_Commit =>
               Fs_Server.Handoff_Commit (From, Request);
            when CuBit.System_Stops.Storage_Operation =>
               Fs_Server.Stop_Storage (From, Request);
            when OP_RELEASE_OWNER =>
               Fs_Server.Release_Owner (From, Request);
            when OP_RENAME =>
               Fs_Server.Rename (From, Request);
            when OP_UNLINK =>
               Fs_Server.Unlink (From, Request);
            when OP_MKDIR =>
               Fs_Server.Make_Directory (From, Request);
            when OP_RMDIR =>
               Fs_Server.Remove_Directory (From, Request);
            when Domain_Control_ABI.Op_Set_Domain_Ceiling =>
               Fs_Server.Set_Domain_Ceiling (From, Request);
            when Domain_Control_ABI.Op_Freeze_Domain =>
               Fs_Server.Freeze_Domain (From, Request);
            when Domain_Control_ABI.Op_Unfreeze_Domain =>
               Fs_Server.Unfreeze_Domain (From, Request);
            when Domain_Control_ABI.Op_Revoke_Domain =>
               Fs_Server.Revoke_Domain (From, Request);
            when others =>
               Fs_Server.Refuse (From);
         end case;
      end if;

      if Fs_Server.Should_Exit_After_Commit then
         Done := True;
      end if;
   end Handle_FS_Request;

   procedure Quiesce_FS is
   begin
      --  After a live hot-swap cutover (Op_Handoff_Commit), the successor
      --  already owns every volume and block-driver endpoint; do not flush or
      --  detach volumes from the predecessor on exit.
      if not Fs_Server.Should_Exit_After_Commit then
         Fs_Server.Commit_On_Stop;
      end if;
   end Quiesce_FS;

   --  Low-latency blocking-receive service loop: Use_Before_Request_Tick
   --  drains client queues and watches in FS_Tick, then FS_Before_Sleep arms
   --  shared-memory queue doorbells (Dekker Full_Barrier + recheck in
   --  Arm_Client_Queues) before blocking in Receive_Request_Until at 0% idle
   --  CPU.
   package Service is new CuBit.Foundation.Service
     (Service_Role               => F.Role_ID (DRIVER_FS),
      Max_Carried_Handles        => 4,
      Route_Console_To_Logstore  => True,
      Deliver_Control_Events     => True,
      Init                       => Init_FS,
      On_Registered              => On_FS_Registered,
      Handle_Request             => Handle_FS_Request,
      Tick                       => FS_Tick,
      On_Event                   => On_FS_Event,
      Next_Deadline              => FS_Next_Deadline,
      Quiesce                    => Quiesce_FS,
      Use_Before_Request_Tick    => True,
      Poll_While_Busy_Window_Us  => 0,
      Direct_Receive_On_Sleep    => True,
      Before_Sleep               => FS_Before_Sleep);

begin
   Service.Run (Startup.Registration);
end main;
