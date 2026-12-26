with Fs_Path_Checks;
with Fs_Reply_Labels;
with Fs_Server.Access_Control; use Fs_Server.Access_Control;
with Fs_Server.Delegations; use Fs_Server.Delegations;
with Fs_Server.Handles; use Fs_Server.Handles;
with Fs_Server.Replies; use Fs_Server.Replies;
with Fs_Server.Storage; use Fs_Server.Storage;
with Fs_Server.Watches; use Fs_Server.Watches;
with Fs_Volumes;
with NineP_Host;

package body Fs_Server.Namespace_Requests is

   use type Ext2.Read_Status, Ext2.Directory_Lookup_Status, Ext2.Rename_Status,
     Ext2.Remove_Status;
   use ASCII;
   package Labels renames Fs_Reply_Labels;

   procedure handleRename (sender : Process_ID; msg : Message) is
      oldPathLen : constant Unsigned_64 := msg.words (1);
      newPathLen : constant Unsigned_64 := msg.words (2);
      grantAddr  : System.Address := System.Null_Address;
      grantOk    : Boolean := False;
      returned   : Boolean := False;
      pathBuffer : String
        (1 .. 2 * Natural (MAXIMUM_PATH_BYTES));
      oldCanonBuf : String (1 .. Natural (MAXIMUM_PATH_BYTES));
      newCanonBuf : String (1 .. Natural (MAXIMUM_PATH_BYTES));
      oldCanonLen : Natural := 0;
      newCanonLen : Natural := 0;
      oldCanonOk  : Boolean := False;
      newCanonOk  : Boolean := False;
   begin
      if msg.tag.length /= 4 or else
         oldPathLen = 0 or else newPathLen = 0 or else
         oldPathLen > MAXIMUM_PATH_BYTES or else
         newPathLen > MAXIMUM_PATH_BYTES
      then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;

      acquireClientMemory
        (sender, oldPathLen + newPathLen, False, grantAddr, grantOk);
      if not grantOk then
         sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;

      declare
         totalLen : constant Natural := Natural (oldPathLen + newPathLen);
         grantedPaths : String (1 .. totalLen)
           with Import, Address => grantAddr;
      begin
         pathBuffer (1 .. totalLen) := grantedPaths;
      end;
      returnClientMemory (returned);
      if not returned then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;

      declare
         totalLen : constant Natural :=
           Natural (oldPathLen + newPathLen);
         bothPaths : String renames pathBuffer (1 .. totalLen);
      begin
         Canonicalize_Path
           (sender, bothPaths (1 .. Natural (oldPathLen)),
            oldCanonBuf, oldCanonLen, oldCanonOk);
         Canonicalize_Path
           (sender, bothPaths (Natural (oldPathLen) + 1 .. totalLen),
            newCanonBuf, newCanonLen, newCanonOk);
         if not oldCanonOk or else not newCanonOk
           or else oldCanonLen = 0 or else newCanonLen = 0
         then
            sendReply (sender, REPLY_ACCESS_DENIED, 0);
            return;
         end if;
      end;

      declare
         oldPath : String renames oldCanonBuf (1 .. oldCanonLen);
         newPath : String renames newCanonBuf (1 .. newCanonLen);

         oldSelection, newSelection : Path_Selection;
         oldVolume, newVolume : Volume_Reference;
         oldRelStart, newRelStart : Natural;
      begin
         if Fs_Path_Checks.Has_Traversal (oldPath) or else Fs_Path_Checks.Has_Traversal (newPath) then
            sendReply (sender, REPLY_ERR, 0);
            return;
         end if;

         if not checkAccess (sender, oldPath, ACL_WRITE) or else
            not checkAccess (sender, newPath, ACL_WRITE)
         then
            sendReply (sender, REPLY_ACCESS_DENIED, 0);
            return;
         end if;

         Select_Path (Volumes, oldPath, oldSelection, oldVolume, oldRelStart);
         Select_Path (Volumes, newPath, newSelection, newVolume, newRelStart);
         if oldSelection = Unqualified then
            oldVolume := Default_Write_Volume;
         end if;
         if newSelection = Unqualified then
            newVolume := Default_Write_Volume;
         end if;
         if oldSelection in Unknown_Volume | Invalid_Path or else
           newSelection in Unknown_Volume | Invalid_Path
         then
            sendReply (sender, REPLY_NOT_FOUND, 0);
            return;
         elsif oldSelection /= newSelection or else oldVolume /= newVolume then
            sendReply (sender, REPLY_CROSS_VOLUME, 0);
            return;
         elsif oldSelection = Host_Share_Volume then
            if NineP_Host.Is_Read_Only then
               sendReply (sender, REPLY_READ_ONLY, 0);
               return;
            end if;
            declare
               st : Unsigned_32;
            begin
               bumpNamespace;
               NineP_Host.Rename
                 (oldPath (oldRelStart .. oldPath'Last),
                  newPath (newRelStart .. newPath'Last), st);
               sendReply (sender, st, 0);
               return;
            end;
         elsif oldVolume = No_Volume then
            sendReply (sender, REPLY_READ_ONLY, 0);
            return;
         end if;
         declare
            status : Ext2.Rename_Status;
            target, replacedNumber : Unsigned_32 := 0;
            replaced : Ext2.Inode;
            holder : Integer := -1;
            volume : constant Volume_Index := Volume_Index (oldVolume);
            admission : Admission_Result;
            inodeNum : Unsigned_32;
            lookup : Ext2.Directory_Lookup_Status;
         begin
            ensureVolume (Volume_Index (oldVolume), admission);
            if admission /= Admitted then
               sendReply (sender, Labels.Admission_Label (admission), 0);
               return;
            end if;
            --  Do not rename an exclusively held inode. Check identity after
            --  authority, before any mutation;
            --  path spelling and caller PID cannot bypass an exclusive hold.
            Fs_Volumes.resolvePath
              (Contexts (Volume_Index (oldVolume)).Fs,
               oldPath (oldRelStart .. oldPath'Last), inodeNum, lookup);
            if lookup not in Ext2.Lookup_Found | Ext2.Lookup_Not_Found then
               sendReply (sender, Labels.Lookup_Label (lookup), 0);
               return;
            elsif lookup = Ext2.Lookup_Found and then Open_Inodes.Exclusively_Held
              (inodeObjects, (Volume_Index (oldVolume), inodeNum))
            then
               sendReply (sender, REPLY_SHARING_VIOLATION, 0);
               return;
            end if;
            --  A replaced destination is checked as unlink checks its file:
            --  no exclusive hold, and a held one keeps its inode until the
            --  last close (the ext3 orphan list).
            Fs_Volumes.resolvePath
              (Contexts (volume).Fs, newPath (newRelStart .. newPath'Last),
               target, lookup);
            if lookup not in Ext2.Lookup_Found | Ext2.Lookup_Not_Found then
               sendReply (sender, Labels.Lookup_Label (lookup), 0);
               return;
            elsif lookup = Ext2.Lookup_Found and then target /= inodeNum then
               if Open_Inodes.Exclusively_Held (inodeObjects, (volume, target)) then
                  sendReply (sender, REPLY_SHARING_VIOLATION, 0);
                  return;
               end if;
               holder := holderOf (volume, target);
            else
               target := 0;
            end if;
            --  No source identity means no hold can conflict. Let rename's
            --  own preflight distinguish an unsupported parent layout from
            --  an absent source; failed metadata I/O was already stopped above.
            bumpNamespace;
            Fs_Volumes.renamePath
              (Contexts (volume).Fs,
               oldPath (oldRelStart .. oldPath'Last),
               newPath (newRelStart .. newPath'Last),
               holder >= 0, replacedNumber, replaced, status);
            if target /= 0 and then replacedNumber = target and then holder >= 0 then
               keepOrphan (volume, target, holder);
            end if;
            if target /= 0 and then Ext2."=" (status, Ext2.Rename_Complete) then
               if replaced.numHardLinks /= 0 then
                  --  The replaced name's file keeps its other names (FS-031).
                  keepLinks ((volume, target), replaced);
               else
                  --  The replaced file's number may name another file next.
                  bumpVersion ((volume, target));
               end if;
            end if;

            declare
               label : Unsigned_32;
            begin
               label := Labels.Rename_Label (status);
               if status = Ext2.Rename_Recovery_Required then
                  debugPrint ("FS Server: rename rollback failed; volume write-quarantined" & LF);
               end if;
               if label = REPLY_OK then
                  declare
                     moved : Ext2.Inode;
                     movedStatus : Ext2.Read_Status;
                     isDirectory : Boolean := False;
                     cookie : Unsigned_64;
                  begin
                     Fs_Volumes.readInode (Contexts (volume).Fs, inodeNum, moved, movedStatus);
                     if movedStatus = Ext2.Read_Complete then
                        isDirectory := Ext2.inodeType (moved) = Ext2.INODE_DIRECTORY;
                     end if;
                     cookie := nextRenameCookie;
                     notify (volume, oldPath (oldRelStart .. oldPath'Last), FE.Renamed_From,
                             isDirectory, objectOf ((volume, inodeNum)), cookie);
                     notify (volume, newPath (newRelStart .. newPath'Last), FE.Renamed_To,
                             isDirectory, objectOf ((volume, inodeNum)), cookie);
                     renameNoticePaths (oldPath (oldRelStart .. oldPath'Last),
                                        newPath (newRelStart .. newPath'Last));
                  end;
               end if;
               sendReply (sender, label, 0);
            end;
         end;
      end;
   end handleRename;

   ---------------------------------------------------------------------------
   --  [filesystem-journal agent] Namespace operations: unlink, mkdir, rmdir.
   --  Not yet dispatched (no protocol constants); the main session wires
   --  them. Request like OP_OPEN: words 0 = path grant slot, 1 = path
   --  length, 3 = grant generation. Authority: ACL_WRITE and ACL_CREATE on
   --  the path, as for OPEN_CREATE.
   ---------------------------------------------------------------------------

   --  Copy the path, check authority, select and admit its writable volume.
   --  On failure a reply has been sent and ok is False.
   --
   --  mkdir's rule (forMkdir) for a caller without write and create rights
   --  on the path: one of its scope places or a directory above one (whose
   --  existence it may know: its grant lives beneath), or a path inside a
   --  scope it may read: ok with mayCreate False, for handleMkdir to say
   --  EEXIST if the path exists and EACCES if it does not. Anywhere else:
   --  EACCES, whether or not the path exists (no oracle).
   procedure namespaceRequest
     (sender : Process_ID; msg : Message; pathBuffer : out String;
      pathLen : out Natural; volume : out Volume_Index;
      relStart : out Natural; ok : out Boolean;
      forMkdir : Boolean := False; mayCreate : out Boolean;
      isHostShare : out Boolean)
   is
      rawLength : constant Unsigned_64 := msg.words (1);
      grantAddr : System.Address := System.Null_Address;
      grantOk, returned : Boolean := False;
      selection : Path_Selection;
      reference : Volume_Reference;
      admission : Admission_Result;
   begin
      ok := False;
      mayCreate := True;
      isHostShare := False;
      pathLen := 0;
      volume := Volume_Index'First;
      relStart := pathBuffer'First;
      if msg.tag.length /= 4 or else rawLength = 0 or else
        rawLength > MAXIMUM_PATH_BYTES or else rawLength > pathBuffer'Length
      then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;
      acquireClientMemory (sender, rawLength, False, grantAddr, grantOk);
      if not grantOk then
         sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;
      pathLen := Natural (rawLength);
      declare
         granted : String (1 .. pathLen) with Import, Address => grantAddr;
      begin
         pathBuffer (pathBuffer'First .. pathBuffer'First + pathLen - 1) := granted;
      end;
      returnClientMemory (returned);
      if not returned then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;
      declare
         canonBuf : String (1 .. Natural (MAXIMUM_PATH_BYTES));
         canonLen : Natural := 0;
         canonOk  : Boolean := False;
      begin
         Canonicalize_Path
           (sender, pathBuffer (pathBuffer'First .. pathBuffer'First + pathLen - 1),
            canonBuf, canonLen, canonOk);
         if not canonOk or else canonLen = 0 or else canonLen > pathBuffer'Length then
            sendReply (sender, REPLY_ACCESS_DENIED, 0);
            return;
         end if;
         pathBuffer (pathBuffer'First .. pathBuffer'First + canonLen - 1) :=
           canonBuf (1 .. canonLen);
         pathLen := canonLen;
      end;
      declare
         path : String renames
           pathBuffer (pathBuffer'First .. pathBuffer'First + pathLen - 1);
      begin
         if Fs_Path_Checks.Has_Traversal (path) then
            sendReply (sender, REPLY_ERR, 0);
            return;
         elsif not checkAccess (sender, path, ACL_WRITE or ACL_CREATE) then
            if not (forMkdir and then
                    (enclosesScope (sender, path) or else checkAccess (sender, path, ACL_READ)))
            then
               --  As opens are (handleOpen): the log says what was refused.
               debugPrint ("FS: access denied for PID" & Process_ID'Image (sender) & ": " & path & LF);
               sendReply (sender, REPLY_ACCESS_DENIED, 0);
               return;
            end if;
            mayCreate := False;
         end if;
         Select_Path (Volumes, path, selection, reference, relStart);
      end;
      if selection = Unqualified then
         reference := Default_Write_Volume;
      end if;
      if selection in Unknown_Volume | Invalid_Path then
         sendReply (sender, REPLY_NOT_FOUND, 0);
         return;
      elsif selection = Host_Share_Volume then
         if NineP_Host.Is_Read_Only then
            sendReply (sender, REPLY_READ_ONLY, 0);
            return;
         end if;
         if mayCreate then
            bumpNamespace;
         end if;
         isHostShare := True;
         ok := True;
         return;
      elsif reference = No_Volume then
         sendReply (sender, REPLY_READ_ONLY, 0);
         return;
      end if;
      volume := Volume_Index (reference);
      ensureVolume (volume, admission);
      if admission /= Admitted then
         sendReply (sender, Labels.Admission_Label (admission), 0);
         return;
      end if;
      --  unlink, mkdir, rmdir: names change from here on.
      if mayCreate then
         bumpNamespace;
      end if;
      ok := True;
   end namespaceRequest;

   --  An unlink's parked handle (FQ.Queue_Unlink's Handle, 0: none),
   --  checked against the service's own table: -1 if it names no live
   --  handle of the sender. With dropping, it alone holds the file being
   --  unlinked (key, one holder, one link), under a write delegation: its
   --  buffered pages may be dropped unwritten, but only once the unlink
   --  has succeeded (handleUnlink); otherwise they are written.
   procedure checkParked
     (sender : Process_ID; handleWord : Unsigned_64; key : Inode_Identity;
      handle : out Integer; dropping : out Boolean)
   is
      object : Open_Inodes.Link;
      q : Client_Queue_Count;
   begin
      dropping := False;
      handle := (if handleWord = 0 then -1
                 else resolveHandle (handleWord, sender, FILE_OBJECT));
      if handle < 0 then
         return;
      end if;
      object := Open_Inodes.Object_Of_Owner (inodeObjects, Open_Inodes.Owner_Index (handle));
      q := queueOf (sender);
      dropping := writeDelegated (handle) and then object /= 0 and then
        Open_Inodes.Key_Of_Object (inodeObjects, object) = key and then
        Open_Inodes.Holding (inodeObjects, object) = 1 and then
        Open_Inodes.Value (inodeObjects, Open_Inodes.Owner_Index (handle)).numHardLinks = 1 and then
        q /= No_Client_Queue and then clientQueues (q).dirty /= System.Null_Address;
   end checkParked;

   --  Unlink a regular file. While handles hold it, the name and link go
   --  now and the inode at the last close (releaseHandle).
   procedure handleUnlink (sender : Process_ID; msg : Message) is
      pathBuffer : String (1 .. Natural (MAXIMUM_PATH_BYTES));
      pathLen, relStart : Natural;
      volume : Volume_Index;
      ok : Boolean;
      target, unlinkedNumber : Unsigned_32 := 0;
      lookup : Ext2.Directory_Lookup_Status;
      unlinked : Ext2.Inode;
      status : Ext2.Remove_Status;
      holder : Integer := -1;
      parked : Integer := -1;
      dropping : Boolean := False;
      Ignored_Create : Boolean;
      isHost : Boolean;
   begin
      namespaceRequest (sender, msg, pathBuffer, pathLen, volume, relStart, ok,
                        mayCreate => Ignored_Create, isHostShare => isHost);
      if not ok then
         return;
      end if;
      if isHost then
         declare
            st : Unsigned_32;
         begin
            NineP_Host.Unlink (pathBuffer (relStart .. pathLen), False, st);
            sendReply (sender, st, 0);
            return;
         end;
      end if;
      declare
         relPath : String renames pathBuffer (relStart .. pathLen);
      begin
         Fs_Volumes.resolvePath (Contexts (volume).Fs, relPath, target, lookup);
         if lookup /= Ext2.Lookup_Found then
            sendReply (sender, Labels.Lookup_Label (lookup), 0);
            return;
         elsif Open_Inodes.Exclusively_Held (inodeObjects, (volume, target)) then
            sendReply (sender, REPLY_SHARING_VIOLATION, 0);
            return;
         end if;
         checkParked (sender, msg.words (2), (volume, target), parked, dropping);
         if parked >= 0 and then not dropping then
            --  Closed as CLOSE would, its pages written first.
            writebackFailed (parked) := False;
            releaseHandle (parked);
            parked := -1;
         elsif dropping then
            --  The client may not buffer more; what it has waits for the
            --  outcome of the unlink.
            delegate (parked, False);
         end if;
         --  A handle that outlives this request keeps the inode (the ext3
         --  orphan list, freed at its last close). A dropped parked handle
         --  is the file's only holder (checkParked) and is released below
         --  in this same request, before anything else can run: the inode
         --  goes with its name, under the unlink's own journal handle, as
         --  an unheld file's does.
         declare
            object : constant Open_Inodes.Link :=
              Open_Inodes.Object_Of (inodeObjects, (volume, target));
         begin
            if not dropping and then object /= 0 and then
              Open_Inodes.Holding (inodeObjects, object) > 0
            then
               holder := Open_Inodes.Holder (inodeObjects, object, 0);
            end if;
         end;
         Fs_Volumes.unlinkPath
           (Contexts (volume).Fs, relPath, holder >= 0, unlinkedNumber, unlinked, status);
      end;
      if holder >= 0 and then unlinkedNumber = target then
         keepOrphan (volume, target, holder);
      elsif status = Ext2.Remove_Complete and then unlinked.numHardLinks /= 0 then
         --  Its other names keep the file (FS-031).
         keepLinks ((volume, target), unlinked);
      end if;
      if unlinkedNumber = target and then target /= 0 then
         --  A later file with this inode number is another file: pages a
         --  client cached for this one must never be taken for it.
         bumpVersion ((volume, target));
      end if;
      if dropping then
         --  Once the name is gone, so is the file: nothing can read the
         --  pages, and once the handle is released its entries' tags name
         --  no live handle, so they are never written anywhere (a later
         --  harvest of the client frees them). A name still there keeps
         --  the file, and so its data.
         if unlinkedNumber /= target then
            harvest (parked);
         end if;
         writebackFailed (parked) := False;
         releaseHandle (parked);
      end if;
      if Labels.Remove_Label (status) = REPLY_OK then
         notify (volume, pathBuffer (relStart .. pathLen), FE.Removed, False,
                 objectOf ((volume, target)));
      end if;
      sendReply (sender, Labels.Remove_Label (status), 0);
   end handleUnlink;

   procedure handleMkdir (sender : Process_ID; msg : Message) is
      pathBuffer : String (1 .. Natural (MAXIMUM_PATH_BYTES));
      pathLen, relStart : Natural;
      volume : Volume_Index;
      ok : Boolean;
      created : Unsigned_32;
      lookup : Ext2.Directory_Lookup_Status;
      status : Ext2.Write_Status;
      mayCreate : Boolean;
      isHost : Boolean;
   begin
      namespaceRequest (sender, msg, pathBuffer, pathLen, volume, relStart, ok, forMkdir => True,
                        mayCreate => mayCreate, isHostShare => isHost);
      if not ok then
         return;
      end if;
      if isHost then
         if not mayCreate then
            sendReply (sender, REPLY_ACCESS_DENIED, 0);
            return;
         end if;
         declare
            st : Unsigned_32;
         begin
            NineP_Host.Mkdir (pathBuffer (relStart .. pathLen), 8#755#, st);
            sendReply (sender, st, 0);
            return;
         end;
      end if;
      if not mayCreate then
         --  Above its scopes, or inside one it may only read: whether the
         --  path exists is its to know, creating it is not.
         declare
            existing : Unsigned_32;
         begin
            Fs_Volumes.resolvePath (Contexts (volume).Fs, pathBuffer (relStart .. pathLen), existing, lookup);
            sendReply (sender, (if lookup = Ext2.Lookup_Found then REPLY_ALREADY_EXISTS else REPLY_ACCESS_DENIED), 0);
         end;
         return;
      end if;
      Fs_Volumes.makeDirectoryPath
        (Contexts (volume).Fs, pathBuffer (relStart .. pathLen), created, lookup, status);
      if lookup /= Ext2.Lookup_Found then
         sendReply (sender, Labels.Lookup_Label (lookup), 0);
      else
         if Labels.Write_Label (status) = REPLY_OK then
            notify (volume, pathBuffer (relStart .. pathLen), FE.Created, True,
                    objectOf ((volume, created)));
         end if;
         sendReply (sender, Labels.Write_Label (status), Unsigned_64 (created));
      end if;
   end handleMkdir;

   --  Remove an empty directory. Refused while a directory handle has it
   --  open: its blocks would be freed under the enumeration.
   procedure handleRmdir (sender : Process_ID; msg : Message) is
      pathBuffer : String (1 .. Natural (MAXIMUM_PATH_BYTES));
      pathLen, relStart : Natural;
      volume : Volume_Index;
      ok : Boolean;
      target, removed : Unsigned_32;
      lookup : Ext2.Directory_Lookup_Status;
      status : Ext2.Remove_Status;
      Ignored_Create : Boolean;
      isHost : Boolean;
   begin
      namespaceRequest (sender, msg, pathBuffer, pathLen, volume, relStart, ok,
                        mayCreate => Ignored_Create, isHostShare => isHost);
      if not ok then
         return;
      end if;
      if isHost then
         declare
            st : Unsigned_32;
         begin
            NineP_Host.Unlink (pathBuffer (relStart .. pathLen), True, st);
            sendReply (sender, st, 0);
            return;
         end;
      end if;
      declare
         relPath : String renames pathBuffer (relStart .. pathLen);
      begin
         Fs_Volumes.resolvePath (Contexts (volume).Fs, relPath, target, lookup);
         if lookup /= Ext2.Lookup_Found then
            sendReply (sender, Labels.Lookup_Label (lookup), 0);
            return;
         end if;
         for j in 0 .. EXTENDED_HANDLES - 1 loop   --  directory handles
            if files (j).active and then files (j).objectKind = DIRECTORY_OBJECT and then
              files (j).filesystemKind = EXT2_FILESYSTEM and then
              files (j).volume = volume and then files (j).inodeNum = target
            then
               sendReply (sender, REPLY_SHARING_VIOLATION, 0);
               return;
            end if;
         end loop;
         Fs_Volumes.removeDirectoryPath (Contexts (volume).Fs, relPath, removed, status);
         if Labels.Remove_Label (status) = REPLY_OK then
            notify (volume, relPath, FE.Removed, True, objectOf ((volume, target)));
         end if;
      end;
      sendReply (sender, Labels.Remove_Label (status), 0);
   end handleRmdir;

end Fs_Server.Namespace_Requests;
