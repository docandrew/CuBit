with CuBit.Barriers;
with CuBit.Busy_Poll;
with CuBit.Channel_Contracts;
with CuBit.Channel_Protocol;
with CuBit.Protocols;
with Fs_Server.Copies; use Fs_Server.Copies;
with Fs_Server.Directory_Requests; use Fs_Server.Directory_Requests;
with Fs_Server.File_Requests; use Fs_Server.File_Requests;
with Fs_Server.Handles; use Fs_Server.Handles;
with Fs_Server.Locks; use Fs_Server.Locks;
with Fs_Server.Namespace_Requests; use Fs_Server.Namespace_Requests;
with Fs_Server.Replies; use Fs_Server.Replies;
with Fs_Server.Storage; use Fs_Server.Storage;
with Fs_Server.Watches; use Fs_Server.Watches;
with Fs_Server.Delegations; use Fs_Server.Delegations;
with Fs_Server.Access_Control; use Fs_Server.Access_Control;

with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with Domain_Identities;
with Memory_Object_ABI;
package body Fs_Server.Client_Queues is

   use ASCII;
   use type Domain_Identities.Domain_Identity;
   use type Memory_Object_ABI.Outcome;

   --  Arenas a client lent before its queue pair: taken in when it opens.
   type Pending_Arenas is record
      owner : Process_ID := No_Process;
      transferLink, dirtyLink : CuBit.Channels.Channel;
   end record;
   --  A transfer arena of the queue's layout, of any size up to the
   --  largest (a client that lists directories lends a small one).
   function transferArena (offered : CuBit.Channel_Contracts.Contract) return Boolean is
     (CuBit.Protocols."=" (offered.Element.Identity, FQ.TRANSFER_CONTRACT.Element.Identity)
      and then CuBit.Protocols."=" (offered.Element.Version, FQ.TRANSFER_CONTRACT.Element.Version)
      and then CuBit.Channel_Contracts."=" (offered.Kind, FQ.TRANSFER_CONTRACT.Kind)
      and then offered.Pages = FQ.TRANSFER_CONTRACT.Pages
      and then offered.Buffers <= FQ.Transfer_Pages);
   pendingArenas : array (Client_Queue_Index) of Pending_Arenas;
   clientQueueEpoch : Unsigned_32 := 0;
   --  When a queue last had requests (TSC): the service polls its queues
   --  for a short window after that before it blocks, so back-to-back
   --  requests need no KICK (CuBit.Busy_Poll, as netstack).
   lastQueueActivity : Unsigned_64 := 0;


   ---------------------------------------------------------------------------
   --  handleOpen: a client opens its queue's channels (FQ, docs/data-plane.md):
   --  the transfer arena and the optional dirty arena first, then the queue
   --  pair, which takes them in. One queue per process.
   ---------------------------------------------------------------------------
   --  A channel's number here: its queue (or pending entry) and connector.
   CONNECTORS_PER_QUEUE : constant := 8;   --  more than FQ's connectors
   function channelNumber (index : Client_Queue_Index; connector : Unsigned_16) return Unsigned_64 is
     (Unsigned_64 (index) * CONNECTORS_PER_QUEUE + Unsigned_64 (connector));

   --  Exact page count of a valid dirty-arena memory object (1 control page
   --  plus Dirty_Arena_Pages). Verified before MO.Adopt so a client cannot
   --  charge an arbitrarily large object to filesystem.svc's memory account.
   Expected_Dirty_Pages : constant Unsigned_64 := Unsigned_64 (1 + FQ.Dirty_Arena_Pages);

   function Dirty_Arena_Exact_And_Live (Link : CuBit.Channels.Channel) return Boolean is
      package MO renames CuBit.Handles.Memory_Objects;
      package MA renames Memory_Object_ABI;
      Desc  : MO.Description;
      Pages : Unsigned_64;
   begin
      if not Link.Active or else not MO.Valid (Link.Peer_Mem) then
         return False;
      end if;
      if MO.Describe (Link.Peer_Mem, MA.Handle_View, Desc) /= MA.Done then
         return False;
      end if;
      Pages := Desc.Value and (2 ** MA.Half_Bits - 1);
      return Pages = Expected_Dirty_Pages
        and then (Desc.Flags and MA.Describe_Current) /= 0
        and then (Desc.Flags and MA.Describe_Creator_Live) /= 0;
   end Dirty_Arena_Exact_And_Live;

   --  Sweep pending arenas whose opener has already exited or revoked its
   --  channel, and release any active queue whose client revoked its adopted
   --  dirty arena or closed its queue/transfer channel.
   procedure Reap_Dead_Channels is
   begin
      for P of pendingArenas loop
         if P.owner /= No_Process
           and then ((P.transferLink.Active and then CuBit.Channels.Peer_Gone (P.transferLink))
                     or else (P.dirtyLink.Active and then CuBit.Channels.Peer_Gone (P.dirtyLink)))
         then
            CuBit.Channels.Close (P.transferLink);
            CuBit.Channels.Close (P.dirtyLink);
            P := (others => <>);
         end if;
      end loop;
      for Q in clientQueues'Range loop
         if clientQueues (Q).owner /= No_Process then
            if CuBit.Channels.Peer_Gone (clientQueues (Q).queueLink)
              or else CuBit.Channels.Peer_Gone (clientQueues (Q).transferLink)
            then
               --  Recall and harvest from the adopted dirtyLink before closing.
               releaseClientQueue (clientQueues (Q).owner);
            elsif clientQueues (Q).dirtyLink.Active
              and then CuBit.Channels.Peer_Gone (clientQueues (Q).dirtyLink)
            then
               --  Live client revoked its dirty arena: drop its write
               --  delegations and close dirtyLink so the adoption charge is
               --  refunded immediately.
               recallOwner (Q);
               CuBit.Channels.Close (clientQueues (Q).dirtyLink);
               clientQueues (Q).dirty := System.Null_Address;
            end if;
         end if;
      end loop;
   end Reap_Dead_Channels;

   procedure handleChannelOpen (sender : Process_ID; msg : Message) is
      use type CuBit.Channel_Contracts.Contract;
      isOpen, valid : Boolean;
      offered : CuBit.Channel_Contracts.Contract;
      openerSide : CuBit.Channels.Side;
      connector : Unsigned_16;
      answer : Message;
      ignore : Unsigned_64;
      pending : Client_Queue_Count := No_Client_Queue;
      free : Client_Queue_Count := No_Client_Queue;

      procedure refuse (why : CuBit.Channel_Protocol.Open_Refusal) is
         held : Natural := 0;
      begin
         for q in clientQueues'Range loop
            if clientQueues (q).owner /= No_Process then held := held + 1; end if;
         end loop;
         debugPrint ("FS: channel open refused " &
                     CuBit.Channel_Protocol.Open_Refusal'Image (why) &
                     " connector" & connector'Image &
                     " queues held" & held'Image & LF);
         ignore := reply (sender, CuBit.Channels.Refusal_Reply (why));
      end refuse;
   begin
      if Domain_Identities."=" (msg.senderDomain, Domain_Identities.No_Domain) then
         refuse (CuBit.Channel_Protocol.Unsupported);
         return;
      end if;
      noteSenderDomain (sender, msg.senderDomain);
      CuBit.Channels.Decode_Open (msg, isOpen, valid, offered, openerSide, connector);
      for q in clientQueues'Range loop
         if clientQueues (q).owner = sender then
            --  The event ring, once, after the queue pair; the service
            --  produces into it.
            if valid and then connector = FQ.Event_Connector and then offered = FQ.EVENT_CONTRACT
              and then CuBit.Channels."=" (openerSide, CuBit.Channels.Consuming)
              and then not clientQueues (q).eventLink.Active
            then
               CuBit.Channels.Accept_Open
                 (sender, msg, channelNumber (q, connector), clientQueues (q).eventLink, answer);
               ignore := CuBit.Channels.Reply_Open (sender, answer);
            else
               refuse (CuBit.Channel_Protocol.No_Room);     --  one queue per process
            end if;
            return;
         end if;
      end loop;
      for q in pendingArenas'Range loop
         if pendingArenas (q).owner = sender then
            pending := q;
         elsif free = No_Client_Queue and then pendingArenas (q).owner = No_Process
           and then clientQueues (q).owner = No_Process
         then
            --  A pending slot becomes the client queue of the same index,
            --  so both must be free.
            free := q;
         end if;
      end loop;
      if pending = No_Client_Queue then
         pending := free;
      end if;
      if valid and then pending = No_Client_Queue then
         Reap_Dead_Channels;
         for q in pendingArenas'Range loop
            if pendingArenas (q).owner = No_Process
              and then clientQueues (q).owner = No_Process
            then
               pending := q;
               exit;
            end if;
         end loop;
      end if;
      if not valid or else pending = No_Client_Queue then
         refuse ((if valid then CuBit.Channel_Protocol.No_Room
                  else CuBit.Channel_Protocol.Unsupported));
         return;
      elsif not CuBit.Channels."=" (openerSide, CuBit.Channels.Producing) then
         --  Only the event ring is opened consuming, after the queue pair.
         refuse (CuBit.Channel_Protocol.Unknown_Type);
         return;
      end if;
      declare
         p : Pending_Arenas renames pendingArenas (pending);
      begin
         if connector = FQ.Transfer_Connector and then transferArena (offered)
           and then not p.transferLink.Active
         then
            CuBit.Channels.Accept_Open
              (sender, msg, channelNumber (pending, connector), p.transferLink, answer);
            if p.transferLink.Active then
               p.owner := sender;
            end if;
            ignore := CuBit.Channels.Reply_Open (sender, answer);
         elsif connector = FQ.Dirty_Connector and then offered = FQ.DIRTY_CONTRACT
           and then not p.dirtyLink.Active
         then
            CuBit.Channels.Accept_Open
              (sender, msg, channelNumber (pending, connector), p.dirtyLink, answer);
            if p.dirtyLink.Active then
               --  Verify exact size and liveness now; defer MO.Adopt until
               --  Queue_Connector opens so a client that never completes
               --  opening a queue holds no adoption charge.
               if Dirty_Arena_Exact_And_Live (p.dirtyLink) then
                  p.owner := sender;
               else
                  CuBit.Channels.Close (p.dirtyLink);
                  answer := CuBit.Channels.Refusal_Reply (CuBit.Channel_Protocol.Bad_Grant);
               end if;
            end if;
            ignore := CuBit.Channels.Reply_Open (sender, answer);
         elsif connector = FQ.Queue_Connector and then offered = FQ.QUEUE_CONTRACT
           and then p.transferLink.Active and then clientQueues (pending).owner = No_Process
         then
            declare
               c : Client_Queue renames clientQueues (pending);
            begin
               CuBit.Channels.Accept_Open
                 (sender, msg, channelNumber (pending, connector), c.queueLink, answer);
               if c.queueLink.Active then
                  c.owner := sender;
                  c.clientBase := System.Storage_Elements.To_Address
                    (System.Storage_Elements.Integer_Address (c.queueLink.Peer_Base));
                  c.serverBase := System.Storage_Elements.To_Address
                    (System.Storage_Elements.Integer_Address (c.queueLink.Own_Base));
                  c.transferLink := p.transferLink;
                  c.arena := CuBit.Channels.Buffer_Address (c.transferLink, 0);
                  c.arenaBytes := Unsigned_64 (c.transferLink.Item.Buffers) * FQ.Page_Bytes;
                  c.server := (others => <>);
                  c.wake := Queue_Wakes.Idle;
                  if p.dirtyLink.Active then
                     --  Adopt the exact-sized dirty arena once the queue pair
                     --  is live so buffered write-delegation pages survive
                     --  creator exit until handleReleaseOwner harvests them.
                     if Dirty_Arena_Exact_And_Live (p.dirtyLink)
                       and then CuBit.Handles.Memory_Objects.Adopt (p.dirtyLink.Peer_Mem) =
                         Memory_Object_ABI.Done
                     then
                        c.dirtyLink := p.dirtyLink;
                        c.dirty := CuBit.Channels.Buffer_Address (c.dirtyLink, 0);
                     else
                        CuBit.Channels.Close (p.dirtyLink);
                     end if;
                  end if;
                  p := (others => <>);
                  publishNamespace (pending);
               end if;
               ignore := CuBit.Channels.Reply_Open (sender, answer);
            end;
         else
            refuse (CuBit.Channel_Protocol.Unknown_Type);
         end if;
      end;
   end handleChannelOpen;

   procedure releaseClientQueue (owner : Process_ID) is
      wakeHeld : Boolean;
   begin
      for q in clientQueues'Range loop
         if clientQueues (q).owner = owner then
            --  Its delegations end with the queue, and its buffered pages
            --  are written before the dirty arena is returned: a client
            --  that died (its channels' grant events can come before
            --  procmgr's OP_RELEASE_OWNER) loses no write it made.
            recallOwner (q);
            --  A held wake is answered (failed), so its slot is free for the
            --  queue's next owner.
            Queue_Wakes.Ended (clientQueues (q).wake, wakeHeld);
            if wakeHeld then
               answerWake (q, REPLY_ERR);
            end if;
            CuBit.Channels.Close (clientQueues (q).queueLink);
            CuBit.Channels.Close (clientQueues (q).transferLink);
            CuBit.Channels.Close (clientQueues (q).dirtyLink);
            CuBit.Channels.Close (clientQueues (q).eventLink);
            forgetWatches (q);
            --  Its copies and lock waits end unanswered: the queue is gone.
            forgetCopies (q);
            forgetLockWaits (q);
            clientQueues (q) := (others => <>);
         end if;
      end loop;
      for p of pendingArenas loop
         if p.owner = owner then
            CuBit.Channels.Close (p.transferLink);
            CuBit.Channels.Close (p.dirtyLink);
            p := (others => <>);
         end if;
      end loop;
   end releaseClientQueue;

   --  A grant event: a client that let go of any of its channels (or died)
   --  is done with all of them, as on its OP_CLOSE, which a full mailbox
   --  may have refused. The kernel's notice always arrives
   --  (docs/ipc-delivery.md).
   procedure clientChannelEnded (event : CuBit.Control_Events.Event) is
      function Ends (link : CuBit.Channels.Channel) return Boolean is
        (CuBit.Channels.Ended (link, event));
   begin
      for c of clientQueues loop
         if c.owner /= No_Process and then
           (Ends (c.queueLink) or else Ends (c.transferLink) or else Ends (c.dirtyLink)
            or else Ends (c.eventLink))
         then
            releaseClientQueue (c.owner);
         end if;
      end loop;
      for p of pendingArenas loop
         if p.owner /= No_Process and then (Ends (p.transferLink) or else Ends (p.dirtyLink)) then
            releaseClientQueue (p.owner);
         end if;
      end loop;
   end clientChannelEnded;

   --  Take the client's reaped index: its answers' slots are free again.
   procedure acceptReaped (q : Client_Queue_Index) is
      consumed : Unsigned_32 with Volatile, Import,
        Address => clientWord (q, FQ.Client_Reaped_At);
      ignore : Boolean;
   begin
      FQueues.Accept_Reaped
        (clientQueues (q).server, FQueues.Completions.Index (consumed), ignore);
   end acceptReaped;

   --  A wake request (FQ.OP_FS_WAKE, a call or an asynchronous submit):
   --  answered now if answers wait, else held until one is posted
   --  (Queue_Wakes). A held one it supersedes is answered first, which
   --  frees its slot for this one.
   procedure handleWake (sender : Process_ID) is
      outcome : Queue_Wakes.Arrival;
   begin
      for q in clientQueues'Range loop
         if clientQueues (q).owner = sender then
            acceptReaped (q);
            Queue_Wakes.Arrive
              (clientQueues (q).wake,
               clientQueues (q).server.Answers.Fill > 0 or else eventsWaiting (q), outcome);
            if outcome.Answer_Held then
               answerWake (q, REPLY_OK);
            end if;
            if outcome.Answer_Now then
               sendReply (sender, REPLY_OK, 0);
            else
               declare
                  Saved : constant CuBit.Handles.IPC.Saved_Reply := CuBit.Handles.IPC.Save_Reply;
               begin
                  if Saved.Saved then
                     wakeReplies (q) := Saved.Handle;
                  else
                     Queue_Wakes.Hold_Failed (clientQueues (q).wake);
                     sendReply (sender, REPLY_ERR, 0);
                  end if;
               end;
            end if;
            return;
         end if;
      end loop;
      sendReply (sender, REPLY_ERR, 0);
   end handleWake;

   --  Handle one request entry of queue q as its message twin would be.
   procedure dispatchEntry (q : Client_Queue_Index; item : FQueues.Submission) is
      owner : constant Process_ID := clientQueues (q).owner;
      r : FQ.Request renames item.Item;
      m : Message :=
        (tag => (label => 0, length => 0, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [others => 0], senderDomain => <>);
      inArena : constant Boolean :=
        FQ.In_Arena (r.Arena_Offset, r.Length, clientQueues (q).arenaBytes);
   begin
      curRoute := (queue => q, token => item.Tag);
      if inArena then
         curArena := clientQueues (q).arena + Storage_Offset (r.Arena_Offset);
         curArenaBytes := r.Length;
      end if;
      case r.Operation is
         when FQ.Queue_Open =>
            if inArena then
               m.tag := (label => OP_OPEN, length => 4, protocol => 0, ipc => <>, reserved => 0);
               m.words := [0 => 0, 1 => r.Length, 2 => Unsigned_64 (r.Options), 3 => 1];
               handleOpen (owner, m);
            else
               sendReply (owner, REPLY_ERR, Unsigned_64'Last);
            end if;
         when FQ.Queue_Read_At | FQ.Queue_Write_At =>
            if inArena then
               m.tag := (label => (if r.Operation = FQ.Queue_Read_At then OP_READ_AT
                                   else OP_WRITE_AT),
                         length => 4, protocol => 0, ipc => <>, reserved => 0);
               m.words := [0 => r.Handle, 1 => 0, 2 => r.Length, 3 => 1];
               if r.Operation = FQ.Queue_Read_At then
                  handleRead (owner, m, Explicit_Offset, r.Position);
               else
                  handleWrite (owner, m, Explicit_Offset, r.Position);
               end if;
            else
               sendReply (owner, REPLY_ERR, 0);
            end if;
         when FQ.Queue_Close =>
            m.tag := (label => OP_CLOSE, length => 1, protocol => 0, ipc => <>, reserved => 0);
            m.words (0) := r.Handle;
            handleClose (owner, m);
         when FQ.Queue_Park =>
            handlePark (owner, r.Handle);
         when FQ.Queue_Flush =>
            m.tag := (label => OP_FLUSH_FILE, length => 1, protocol => 0, ipc => <>, reserved => 0);
            m.words (0) := r.Handle;
            handleFlush (owner, m);
         when FQ.Queue_Unlink | FQ.Queue_Mkdir | FQ.Queue_Rmdir =>
            if inArena then
               m.tag := (label => (case r.Operation is
                                     when FQ.Queue_Unlink => OP_UNLINK,
                                     when FQ.Queue_Mkdir  => OP_MKDIR,
                                     when others          => OP_RMDIR),
                         length => 4, protocol => 0, ipc => <>, reserved => 0);
               m.words := [0 => 0, 1 => r.Length,
                           2 => (if r.Operation = FQ.Queue_Unlink then r.Handle else 0),
                           3 => 1];
               case r.Operation is
                  when FQ.Queue_Unlink => handleUnlink (owner, m);
                  when FQ.Queue_Mkdir  => handleMkdir (owner, m);
                  when others          => handleRmdir (owner, m);
               end case;
            else
               sendReply (owner, REPLY_ERR, 0);
            end if;
            --  An unlink's parked handle is closed whatever became of
            --  the unlink (handleUnlink took it already if it got far).
            if r.Operation = FQ.Queue_Unlink and then r.Handle /= 0 then
               declare
                  parked : constant Integer := resolveHandle (r.Handle, owner, FILE_OBJECT);
               begin
                  if parked >= 0 then
                     writebackFailed (parked) := False;
                     releaseHandle (parked);
                  end if;
               end;
            end if;
         when FQ.Queue_Open_Directory =>
            if inArena then
               m.tag := (label => OP_OPEN_DIRECTORY, length => 3, protocol => 0, ipc => <>, reserved => 0);
               m.words := [0 => 0, 1 => r.Length, 2 => 1, 3 => 0];
               handleOpenDirectory (owner, m);
            else
               sendReply (owner, REPLY_ERR, 0);
            end if;
         when FQ.Queue_Close_Directory =>
            m.tag := (label => OP_CLOSE_DIRECTORY, length => 1, protocol => 0, ipc => <>, reserved => 0);
            m.words (0) := r.Handle;
            handleCloseDirectory (owner, m);
         when FQ.Queue_Read_Directory =>
            --  Consecutive Directory.Page.V2 pages until the directory ends
            --  or the range is full.
            declare
               handle : constant Integer := resolveHandle (r.Handle, owner, DIRECTORY_OBJECT);
               pages : constant Natural :=
                 (if inArena then Natural (r.Length / Unsigned_64 (DIRECTORY_PAGE_BYTES)) else 0);
               metadata : constant Boolean := (r.Options and FQ.Directory_Metadata) /= 0;
               filled : Natural := 0;
               label : Unsigned_32 := REPLY_OK;
            begin
               if handle < 0 then
                  label := REPLY_WRONG_OBJECT_TYPE;
               elsif pages = 0 or else (r.Options and not FQ.Directory_Metadata) /= 0 then
                  label := REPLY_ERR;
               else
                  Read_Directory_Batch_Into
                    (handle,
                     clientQueues (q).arena + Storage_Offset (r.Arena_Offset),
                     pages, metadata, label, filled);
               end if;
               sendReply (owner, label, Unsigned_64 (filled));
            end;
         when FQ.Queue_Seek_Directory =>
            handleSeekDirectory (owner, r.Handle, r.Position);
         when FQ.Queue_Watch =>
            handleWatch (q, r.Handle, r.Options);
         when FQ.Queue_Unwatch =>
            handleUnwatch (q, r.Handle);
         when FQ.Queue_Copy =>
            handleCopy (q, r);
         when FQ.Queue_Cancel =>
            handleCancel (q, r.Handle);
         when FQ.Queue_Lock =>
            handleLock (q, r);
         when FQ.Queue_Unlock =>
            handleUnlock (q, r.Handle);
         when FQ.Queue_Byte_Lock =>
            handleByteLock (q, r);
         when FQ.Queue_Byte_Get_Lock =>
            handleByteGetLock (q, r);
         when FQ.Queue_List_Scopes =>
            if inArena then
               handleListScopes (owner, r.Length);
            else
               sendReply (owner, REPLY_ERR, 0);
            end if;
         when FQ.Queue_List_Places =>
            if inArena then
               handleListPlaces (owner, r.Length);
            else
               sendReply (owner, REPLY_ERR, 0);
            end if;
         when FQ.Queue_Describe_Volume =>
            if inArena then
               handleDescribeVolume (owner, r.Handle, r.Position, r.Length);
            else
               sendReply (owner, REPLY_ERR, 0);
            end if;
         when FQ.Queue_Eject =>
            if inArena then
               handleEject (owner, r.Position, r.Length, r.Options);
            else
               sendReply (owner, REPLY_ERR, 0);
            end if;
         when FQ.Queue_Rename =>
            --  Both paths in the arena range, split at Position; the
            --  handler copies them out before it checks either.
            if inArena and then r.Length >= 2 and then r.Position in 1 .. r.Length - 1 then
               m.tag := (label => OP_RENAME, length => 4, protocol => 0, ipc => <>, reserved => 0);
               m.words := [0 => 0, 1 => r.Position, 2 => r.Length - r.Position, 3 => 1];
               handleRename (owner, m);
            else
               sendReply (owner, REPLY_ERR, 0);
            end if;
         when FQ.Queue_Resize =>
            m.tag := (label => OP_RESIZE_FILE, length => 2, protocol => 0, ipc => <>, reserved => 0);
            m.words (0) := r.Handle;
            m.words (1) := r.Length;
            handleResize (owner, m);
         when FQ.Queue_Describe =>
            if inArena then
               handleDescribe (owner, r.Handle);
            else
               sendReply (owner, REPLY_ERR, 0);
            end if;
         when FQ.Queue_Writeback =>
            declare
               handle : constant Integer := resolveHandle (r.Handle, owner, FILE_OBJECT);
            begin
               if handle >= 0 and then writeDelegated (handle) then
                  --  The arena is shared by the client's handles: free it
                  --  of all of them.
                  harvestOwner (q);
                  sendReply (owner, REPLY_OK, 0);
               else
                  sendReply (owner, REPLY_ERR, 0);
               end if;
            end;
         when others =>
            sendReply (owner, REPLY_ERR, 0);
      end case;
      curRoute := (others => <>);
      curArena := System.Null_Address;
      curArenaBytes := 0;
      --  The poll window runs from the last request handled.
      lastQueueActivity := CuBit.Busy_Poll.Now;
   end dispatchEntry;

   --  Take queue q's requests and handle each.
   procedure serviceQueue (q : Client_Queue_Index) is
      produced : Unsigned_32 with Volatile, Import,
        Address => clientWord (q, FQ.Client_Submitted_At);
      consumed : Unsigned_32 with Volatile, Import,
        Address => serverWord (q, FQ.Server_Taken_At);
      wake : Unsigned_32 with Volatile, Import,
        Address => serverWord (q, FQ.Server_Wake_At);
      requests : constant FQueues.Submissions.Ring with Import,
        Address => clientWord (q, FQ.Client_Requests_At);
      item : FQueues.Submission;
      ok   : Boolean;
      took : Boolean := False;
   begin
      --  Awake: the client need not kick until the word is armed again.
      if wake /= 0 then
         wake := 0;
      end if;
      acceptReaped (q);
      --  The client's count, read once; one that goes back or overfills the
      --  ring is ignored.
      FQueues.Submissions.Accept_Produced
        (clientQueues (q).server.Requests, FQueues.Submissions.Index (produced), ok);
      if not ok then
         return;
      end if;
      --  The requests were written before the count was: read them after.
      CuBit.Barriers.Read_Barrier;
      while FQueues.Can_Take (clientQueues (q).server) loop
         --  A private copy of the entry: what is checked is what is used.
         FQueues.Take (clientQueues (q).server, requests, item);
         took := True;
         dispatchEntry (q, item);
      end loop;
      if took then
         CuBit.Barriers.Write_Barrier;
         consumed := Unsigned_32 (clientQueues (q).server.Requests.Consumed);
      end if;
   end serviceQueue;


   function queueCanTake (q : Client_Queue_Index) return Boolean is
      produced : Unsigned_32 with Volatile, Import,
        Address => clientWord (q, FQ.Client_Submitted_At);
      ok : Boolean;
   begin
      acceptReaped (q);
      FQueues.Submissions.Accept_Produced
        (clientQueues (q).server.Requests, FQueues.Submissions.Index (produced), ok);
      return ok and then FQueues.Can_Take (clientQueues (q).server);
   end queueCanTake;

   function queuesPending return Boolean is
   begin
      for q in clientQueues'Range loop
         if clientQueues (q).owner /= No_Process and then queueCanTake (q) then
            return True;
         end if;
      end loop;
      return False;
   end queuesPending;

   function queuesBackpressured return Boolean is
   begin
      for q in clientQueues'Range loop
         if clientQueues (q).owner /= No_Process then
            declare
               produced : Unsigned_32 with Volatile, Import,
                 Address => clientWord (q, FQ.Client_Submitted_At);
               pending : FQueues.Submissions.Count;
            begin
               acceptReaped (q);
               pending := FQueues.Submissions.Distance
                 (clientQueues (q).server.Requests.Consumed,
                  FQueues.Submissions.Index (produced));
               if pending in 1 .. FQueues.Submissions.Count (FQueues.Submissions.Slots)
                 and then not FQueues.Can_Take (clientQueues (q).server)
               then
                  return True;
               end if;
            end;
         end if;
      end loop;
      return False;
   end queuesBackpressured;

   procedure serviceClientQueues is
      polling : Boolean := True;
   begin
      while polling loop
         for q in clientQueues'Range loop
            if clientQueues (q).owner /= No_Process then
               serviceQueue (q);
            end if;
         end loop;
         --  Keep looking while takeable requests keep coming, then briefly after.
         loop
            if queuesPending then
               lastQueueActivity := CuBit.Busy_Poll.Now;
               exit;
            end if;
            if not CuBit.Busy_Poll.Within
              (lastQueueActivity, CuBit.Busy_Poll.Default_Window_Microseconds)
            then
               polling := False;
               exit;
            end if;
            CuBit.Busy_Poll.Relax;
         end loop;
      end loop;
   end serviceClientQueues;

   --  About to block: arm each queue's wake word so its client kicks, then
   --  look once more. True if takeable requests wait: do not block.
   function armClientQueues return Boolean is
      found : Boolean := False;
   begin
      clientQueueEpoch :=
        (if clientQueueEpoch = Unsigned_32'Last then 1 else clientQueueEpoch + 1);
      for q in clientQueues'Range loop
         if clientQueues (q).owner /= No_Process then
            declare
               wake : Unsigned_32 with Volatile, Import,
                 Address => serverWord (q, FQ.Server_Wake_At);
            begin
               wake := clientQueueEpoch;
               CuBit.Barriers.Full_Barrier;
               if queueCanTake (q) then
                  found := True;
               end if;
            end;
         end if;
      end loop;
      return found;
   end armClientQueues;

end Fs_Server.Client_Queues;
