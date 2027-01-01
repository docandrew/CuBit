with CuBit.Control_Events;
with Fs_Server.Access_Control;
with Fs_Server.Client_Queues;
with Fs_Server.Copies;
with Fs_Server.Locks;
with Fs_Server.Directory_Requests;
with Fs_Server.File_Requests;
with Fs_Server.Handoff;
with Fs_Server.Namespace_Requests;
with Fs_Server.Replies;
with Fs_Server.Storage;
with Fs_Server.Watches;

package body Fs_Server is

   procedure Register_Backends renames Storage.registerBackends;
   procedure Mount_Boot_Image (Address, Size : Unsigned_64)
     renames Storage.mountBootImage;
   procedure Register_Volumes (OK : out Boolean) renames Storage.registerVolumes;
   procedure Attach_Backend (Sender : Process_ID; Msg : Message)
     renames Storage.handleAttachBackend;
   procedure Attach_Storage (Sender : Process_ID; Msg : Message) renames Storage.handleAttach;
   procedure Detach_Storage (Sender : Process_ID; Msg : Message) renames Storage.handleDetach;
   procedure Stop_Storage (Sender : Process_ID; Msg : Message) renames Storage.handleStorageStop;
   function Is_Quiesced return Boolean renames Handoff.isQuiesced;
   function Should_Exit_After_Commit return Boolean renames Handoff.shouldExitAfterCommit;
   procedure Handoff_Export (Sender : Process_ID; Msg : Message) renames Handoff.handleHandoffExport;
   procedure Handoff_Export_Endpoints (Sender : Process_ID; Msg : Message)
     renames Handoff.handleHandoffExportEndpoints;
   procedure Handoff_Adopt_Endpoints (Sender : Process_ID; Msg : Message)
     renames Handoff.handleHandoffAdoptEndpoints;
   procedure Handoff_Adopt (Sender : Process_ID; Msg : Message) renames Handoff.handleHandoffAdopt;
   procedure Handoff_Resume (Sender : Process_ID; Msg : Message) renames Handoff.handleHandoffResume;
   procedure Handoff_Commit (Sender : Process_ID; Msg : Message) renames Handoff.handleHandoffCommit;
   procedure Rebind_Storage (Sender : Process_ID; Msg : Message) renames Handoff.handleRebindStorage;
   procedure Flush_Storage (Sender : Process_ID; Msg : Message) renames Handoff.handleFlushStorage;
   procedure Commit_On_Stop renames Storage.commitOnStop;
   procedure Service_Client_Queues renames Client_Queues.serviceClientQueues;
   procedure Settle_Watches renames Watches.settleWatches;
   procedure Run_Copies renames Copies.runCopies;
   function Arm_Client_Queues return Boolean renames Client_Queues.armClientQueues;
   function Queues_Backpressured return Boolean renames Client_Queues.queuesBackpressured;
   function Copies_Active return Boolean renames Copies.copiesActive;
   procedure Expire_Lock_Waits renames Locks.expireLockWaits;
   function Next_Lock_Deadline return Unsigned_64 renames Locks.nextLockDeadline;
   procedure Commit_Tick renames Storage.commitTick;

   procedure Open_Channel (Sender : Process_ID; Msg : Message)
     renames Client_Queues.handleChannelOpen;
   procedure Close_Client_Queue (Sender : Process_ID)
     renames Client_Queues.releaseClientQueue;

   procedure Grant_Event (Label : Unsigned_32; Msg : Message) is
   begin
      Client_Queues.clientChannelEnded
        (CuBit.Control_Events.Decode
           (Label, Msg.tag.length, Msg.words (0), Msg.words (1), Msg.words (2)));
   end Grant_Event;

   procedure Wake (Sender : Process_ID) renames Client_Queues.handleWake;
   procedure Open_File (Sender : Process_ID; Msg : Message)
     renames File_Requests.handleOpen;

   procedure Read_File (Sender : Process_ID; Msg : Message) is
   begin
      File_Requests.handleRead (Sender, Msg);
   end Read_File;

   procedure Write_File (Sender : Process_ID; Msg : Message) is
   begin
      File_Requests.handleWrite (Sender, Msg);
   end Write_File;

   procedure Positioned_Transfer (Sender : Process_ID; Msg : Message)
     renames File_Requests.handlePositioned;
   procedure Seek_File (Sender : Process_ID; Msg : Message)
     renames File_Requests.handleSeek;
   procedure Close_File (Sender : Process_ID; Msg : Message)
     renames File_Requests.handleClose;
   procedure Flush_File (Sender : Process_ID; Msg : Message)
     renames File_Requests.handleFlush;
   procedure Resize_File (Sender : Process_ID; Msg : Message)
     renames File_Requests.handleResize;
   procedure Open_Directory (Sender : Process_ID; Msg : Message)
     renames Directory_Requests.handleOpenDirectory;
   procedure Read_Directory_Page (Sender : Process_ID; Msg : Message)
     renames Directory_Requests.handleReadDirectoryPage;
   procedure Close_Directory (Sender : Process_ID; Msg : Message)
     renames Directory_Requests.handleCloseDirectory;
   procedure Open_Child_Directory (Sender : Process_ID; Msg : Message)
     renames Directory_Requests.handleOpenChildDirectory;
   procedure Rewind_Directory (Sender : Process_ID; Msg : Message)
     renames Directory_Requests.handleRewindDirectory;
   procedure Set_Access_Profile (Sender : Process_ID; Msg : Message)
     renames Access_Control.handleSetACL;
   procedure Revoke_Access_Profile (Sender : Process_ID; Msg : Message)
     renames Access_Control.handleRevokeACL;
   procedure Release_Owner (Sender : Process_ID; Msg : Message)
     renames Access_Control.handleReleaseOwner;
   procedure Note_Sender_Domain
     (Sender : Process_ID;
      Domain : Domain_Identities.Domain_Identity)
     renames Access_Control.noteSenderDomain;
   procedure Set_Domain_Ceiling (Sender : Process_ID; Msg : Message)
     renames Access_Control.handleSetDomainCeiling;
   procedure Freeze_Domain (Sender : Process_ID; Msg : Message)
     renames Access_Control.handleFreezeDomain;
   procedure Unfreeze_Domain (Sender : Process_ID; Msg : Message)
     renames Access_Control.handleUnfreezeDomain;
   procedure Revoke_Domain (Sender : Process_ID; Msg : Message)
     renames Access_Control.handleRevokeDomain;
   procedure Rename (Sender : Process_ID; Msg : Message)
     renames Namespace_Requests.handleRename;
   procedure Unlink (Sender : Process_ID; Msg : Message)
     renames Namespace_Requests.handleUnlink;
   procedure Make_Directory (Sender : Process_ID; Msg : Message)
     renames Namespace_Requests.handleMkdir;
   procedure Remove_Directory (Sender : Process_ID; Msg : Message)
     renames Namespace_Requests.handleRmdir;

   procedure Refuse (Sender : Process_ID) is
   begin
      Replies.sendReply (Sender, CuBit.Filesystems.REPLY_ERR, 0);
   end Refuse;

end Fs_Server;
