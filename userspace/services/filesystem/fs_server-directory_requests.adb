with CuBit.Directory_Pages;
with CuBit.Host_Share_Protocol;
with Fs_Path_Checks;
with Fs_Reply_Labels;
with Fs_Server.Access_Control; use Fs_Server.Access_Control;
with Fs_Server.Handles; use Fs_Server.Handles;
with Fs_Server.Replies; use Fs_Server.Replies;
with Fs_Server.Storage; use Fs_Server.Storage;
with Fs_Volumes;
with NineP_Host;

package body Fs_Server.Directory_Requests is

   use type VBP.Object_Kind;
   use type Codes.Directory_Check;
   package Labels renames Fs_Reply_Labels;

   procedure handleOpenDirectory (sender : Process_ID; msg : Message) is
      pathLen : constant Unsigned_64 := msg.words (1);
      grantAddr : System.Address := System.Null_Address;
      grantOk : Boolean := False;
      returned : Boolean := False;
      pathBuffer : String (1 .. Natural (MAXIMUM_PATH_BYTES));
      canonBuf   : String (1 .. Natural (MAXIMUM_PATH_BYTES));
      canonLen   : Natural := 0;
      canonOk    : Boolean := False;
      selection : Path_Selection := Unqualified;
      reference : Volume_Reference;
      selectedVolume : Volume_Index := Volume_Index'First;
      relStart : Natural := 1;
      filesystemKind : Filesystem_Kind := CPIO_ARCHIVE;
      inodeNum : VBP.Volume_Object_ID := VBP.No_Object;
      dirAttr : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
      lookupLabel : Unsigned_32 := REPLY_OK;
      handleSlot : Integer;
      handleId : Unsigned_64;
      allocated : Boolean;
      hostHandle : CuBit.Host_Share_Protocol.Remote_Handle_ID :=
        CuBit.Host_Share_Protocol.No_Remote_Handle;
      hostStat : CuBit.Host_Share_Protocol.Stat_Record;

      mayCreate : Boolean := False;
   begin
      if msg.tag.length /= 3 or else pathLen > MAXIMUM_PATH_BYTES then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;

      if pathLen > 0 then
         acquireClientMemory (sender, pathLen, False, grantAddr, grantOk);
         if not grantOk then
            sendReply (sender, REPLY_ACCESS_DENIED, 0);
            return;
         end if;
         declare
            grantedPath : String (1 .. Natural (pathLen))
              with Import, Address => grantAddr;
         begin
            pathBuffer (1 .. Natural (pathLen)) := grantedPath;
         end;
         returnClientMemory (returned);
         if not returned then
            sendReply (sender, REPLY_ERR, 0);
            return;
         end if;
      end if;

      if pathLen > 0 then
         Canonicalize_Path
           (sender, pathBuffer (1 .. Natural (pathLen)), canonBuf, canonLen, canonOk);
         if not canonOk or else canonLen = 0 then
            sendReply (sender, REPLY_ACCESS_DENIED, 0);
            return;
         end if;
      end if;

      declare
         path : String renames canonBuf (1 .. canonLen);
         onlySeparators : Boolean := True;
      begin
         if canonLen > 0 then
            if Fs_Path_Checks.Has_Traversal (path) then
               sendReply (sender, REPLY_ERR, 0);
               return;
            end if;
            if not checkAccess (sender, path, ACL_READ) then
               sendReply (sender, REPLY_ACCESS_DENIED, 0);
               return;
            end if;
            --  Whether the policy would let it create here (access(W_OK)).
            mayCreate := checkAccess (sender, path, ACL_WRITE or ACL_CREATE);
            Select_Path (Volumes, path, selection, reference, relStart);
            for index in path'Range loop
               if path (index) /= '/' then
                  onlySeparators := False;
                  exit;
               end if;
            end loop;
         elsif not checkAccess (sender, "", ACL_READ) then
            sendReply (sender, REPLY_ACCESS_DENIED, 0);
            return;
         end if;

         if canonLen = 0 or else
           (selection = Unqualified and then onlySeparators) or else
           (selection = Boot_Archive and then
              (for all index in relStart .. path'Last => path (index) = '/'))
         then
            if not cpioOk then
               sendReply (sender, REPLY_ERR, 0);
               return;
            end if;
            filesystemKind := CPIO_ARCHIVE;
            inodeNum := 1;
         elsif selection = Known_Volume then
            selectedVolume := Volume_Index (reference);
            declare
               admission : Admission_Result;
            begin
               ensureVolume (selectedVolume, admission);
               if admission /= Admitted then
                  sendReply (sender, Labels.Admission_Label (admission), 0);
                  return;
               end if;
            end;
            filesystemKind := BACKEND_FILESYSTEM;
            Fs_Volumes.Lookup_Path
              (Contexts (selectedVolume).Fs, path (relStart .. path'Last),
               dirAttr, lookupLabel);
            inodeNum := dirAttr.Object_ID;
         elsif selection = Host_Share_Volume then
            if not NineP_Host.Present then
               sendReply (sender, REPLY_VOLUME_UNAVAILABLE, 0);
               return;
            end if;
            declare
               st : Unsigned_32;
            begin
               NineP_Host.Open
                 (path (relStart .. path'Last),
                  CuBit.Host_Share_Protocol.Mode_Read_Dir, 0,
                  hostHandle, hostStat, st);
               if st /= REPLY_OK then
                  sendReply (sender, st, 0);
                  return;
               end if;
            end;
            filesystemKind := NINEP_FILESYSTEM;
            inodeNum := 1;
         elsif selection in Unknown_Volume | Invalid_Path then
            sendReply (sender, REPLY_NOT_FOUND, 0);
            return;
         else
            sendReply (sender, REPLY_WRONG_OBJECT_TYPE, 0);
            return;
         end if;
      end;

      if lookupLabel /= REPLY_OK then
         sendReply (sender, lookupLabel, 0);
         return;
      end if;

      if filesystemKind = BACKEND_FILESYSTEM then
         if dirAttr.Kind /= VBP.Kind_Directory then
            sendReply (sender, REPLY_WRONG_OBJECT_TYPE, 0);
            return;
         end if;
      end if;

      allocHandle (handleId, handleSlot, allocated, extended => True);
      if not allocated then
         if filesystemKind = NINEP_FILESYSTEM then
            NineP_Host.Close (hostHandle);
         end if;
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;
      files (handleSlot).active := True;
      files (handleSlot).filesystemKind := filesystemKind;
      files (handleSlot).volume := selectedVolume;
      files (handleSlot).inodeNum := inodeNum;
      files (handleSlot).hostHandle := Unsigned_32 (hostHandle);
      files (handleSlot).hostQid :=
        (if filesystemKind = NINEP_FILESYSTEM then hostStat.Qid_Path else 0);
      if filesystemKind = BACKEND_FILESYSTEM then
         extras (handleSlot).directoryInode := dirAttr;
      end if;
      files (handleSlot).offset := 0;
      files (handleSlot).ownerPID := sender;
      files (handleSlot).openRights := ACL_READ;
      files (handleSlot).objectKind := DIRECTORY_OBJECT;
      CuBit.Directory_Paths.Set_Root
        (canonBuf (1 .. canonLen),
         extras (handleSlot).directoryPath, allocated);

      declare
         Generation : constant Unsigned_64 :=
           (if filesystemKind = BACKEND_FILESYSTEM then Unsigned_64 (dirAttr.Generation)
            elsif filesystemKind = NINEP_FILESYSTEM then Unsigned_64 (hostStat.Qid_Version)
            else 0);
         replyMsg : constant Message := Encode_Open_Directory_Reply
           ((Handle     => Directory_Handle (handleId),
             Generation => Generation));
         ignored : Unsigned_64;
      begin
         if curRoute.queue /= No_Client_Queue then
            answerEntry
              (REPLY_OK, handleId, Generation,
               rights => (if mayCreate and then
                             (filesystemKind = BACKEND_FILESYSTEM
                              or else (filesystemKind = NINEP_FILESYSTEM
                                       and then not NineP_Host.Is_Read_Only))
                          then FQ.Rights_Policy_Write else 0));
         else
            ignored := reply (sender, replyMsg);
         end if;
      end;
   end handleOpenDirectory;

   procedure handleOpenChildDirectory (sender : Process_ID; msg : Message) is
      parent : constant Integer :=
        resolveHandle (msg.words (0), sender, DIRECTORY_OBJECT);
      nameLength : constant Unsigned_64 := msg.words (1);
      nameBuffer : String (1 .. MAXIMUM_DIRECTORY_NAME_BYTES);
      childPath : CuBit.Directory_Paths.Path;
      address : System.Address;
      ok : Boolean;
      inodeNum : VBP.Volume_Object_ID := VBP.No_Object;
      childAttr : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
      slot : Integer;
      identity : Unsigned_64;
      lookupReply : Unsigned_32 := REPLY_ERR;

      procedure Lookup (fs : Fs_Volumes.Store) is
         parentAttr : VBP.Object_Attr_Record;
         st : Unsigned_32;
      begin
         --  Refresh metadata: directory contents may have grown since open.
         Fs_Volumes.Stat_Object (fs, files (parent).inodeNum, parentAttr, st);
         if st /= REPLY_OK then
            lookupReply := st;
            return;
         elsif parentAttr.Kind /= VBP.Kind_Directory then
            lookupReply := REPLY_WRONG_OBJECT_TYPE;
            return;
         end if;
         Fs_Volumes.Lookup_Child
           (fs, files (parent).inodeNum,
            nameBuffer (1 .. Natural (nameLength)), childAttr, st);
         if st = REPLY_OK then
            inodeNum := childAttr.Object_ID;
            lookupReply := REPLY_OK;
         else
            inodeNum := VBP.No_Object;
            lookupReply := Labels.Child_Lookup_Label (st);
         end if;
      end Lookup;
   begin
      if msg.tag.length /= 4 or else
        nameLength not in 1 .. MAXIMUM_DIRECTORY_NAME_BYTES
      then
         sendReply (sender, REPLY_ERR, 0);
         return;
      elsif parent < 0 then
         sendReply (sender, REPLY_WRONG_OBJECT_TYPE, 0);
         return;
      elsif (files (parent).openRights and ACL_READ) = 0 then
         sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;

      acquireClientMemory (sender, nameLength, False, address, ok);
      if not ok then
         sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;
      declare
         name : String (1 .. Natural (nameLength))
           with Import, Address => address;
      begin
         nameBuffer (name'Range) := name;
      end;
      returnClientMemory (ok);
      if not ok then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;
      CuBit.Directory_Paths.Append_Child
        (extras (parent).directoryPath,
         nameBuffer (1 .. Natural (nameLength)), childPath, ok);
      if not ok then
         sendReply (sender, REPLY_OUT_OF_RANGE, 0);
         return;
      elsif not checkAccess
        (sender, CuBit.Directory_Paths.Value (childPath), ACL_READ)
      then
         sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;

      case files (parent).filesystemKind is
         when BACKEND_FILESYSTEM => Lookup (Contexts (files (parent).volume).Fs);
         when NINEP_FILESYSTEM =>
            declare
               fullChild : constant String := CuBit.Directory_Paths.Value (childPath);
               sel : Path_Selection;
               vol : Volume_Reference;
               relFirst : Integer;
               hHandle : CuBit.Host_Share_Protocol.Remote_Handle_ID;
               hStat : CuBit.Host_Share_Protocol.Stat_Record;
               st : Unsigned_32;
            begin
               Select_Path (Volumes, fullChild, sel, vol, relFirst);
               if sel /= Host_Share_Volume then
                  sendReply (sender, REPLY_ERR, 0);
                  return;
               end if;
               NineP_Host.Open
                 (fullChild (relFirst .. fullChild'Last),
                  CuBit.Host_Share_Protocol.Mode_Read_Dir, 0, hHandle, hStat, st);
               if st /= REPLY_OK then
                  sendReply (sender, st, 0);
                  return;
               end if;
               allocHandle (identity, slot, ok, extended => True);
               if not ok then
                  NineP_Host.Close (hHandle);
                  sendReply (sender, REPLY_NO_SPACE, 0);
                  return;
               end if;
               files (slot).filesystemKind := NINEP_FILESYSTEM;
               files (slot).volume := files (parent).volume;
               files (slot).inodeNum := 1;
               files (slot).hostHandle := Unsigned_32 (hHandle);
               files (slot).hostQid := hStat.Qid_Path;
               files (slot).offset := 0;
               files (slot).ownerPID := sender;
               files (slot).openRights := ACL_READ;
               files (slot).objectKind := DIRECTORY_OBJECT;
               extras (slot).directoryPath := childPath;
               files (slot).active := True;
               sendReply (sender, REPLY_OK, identity);
               return;
            end;
         when CPIO_ARCHIVE | ISO_FILESYSTEM =>
            --  The bootstrap archive exposes flat names, not directory objects.
            sendReply (sender, REPLY_WRONG_OBJECT_TYPE, 0);
            return;
      end case;
      if inodeNum = VBP.No_Object then
         sendReply (sender, lookupReply, 0);
         return;
      elsif childAttr.Kind /= VBP.Kind_Directory then
         --  Do not follow symlinks or trust the directory entry's kind hint.
         sendReply (sender, REPLY_WRONG_OBJECT_TYPE, 0);
         return;
      end if;
      allocHandle (identity, slot, ok, extended => True);
      if not ok then
         sendReply (sender, REPLY_NO_SPACE, 0);
         return;
      end if;
      files (slot).filesystemKind := files (parent).filesystemKind;
      files (slot).volume := files (parent).volume;
      files (slot).inodeNum := inodeNum;
      extras (slot).directoryInode := childAttr;
      files (slot).offset := 0;
      files (slot).ownerPID := sender;
      files (slot).openRights := ACL_READ;
      files (slot).objectKind := DIRECTORY_OBJECT;
      extras (slot).directoryPath := childPath;
      files (slot).active := True;
      sendReply (sender, REPLY_OK, identity);
   end handleOpenChildDirectory;

   procedure handleRewindDirectory (sender : Process_ID; msg : Message) is
      handle : constant Integer :=
        resolveHandle (msg.words (0), sender, DIRECTORY_OBJECT);
      candidate : VBP.Object_Attr_Record := VBP.Null_Object_Attr;
      st : Unsigned_32 := REPLY_OK;
   begin
      if msg.tag.length /= 1 or else handle < 0 then
         sendReply (sender, REPLY_WRONG_OBJECT_TYPE, 0);
         return;
      end if;
      case files (handle).filesystemKind is
         when BACKEND_FILESYSTEM =>
            Fs_Volumes.Stat_Object
              (Contexts (files (handle).volume).Fs, files (handle).inodeNum, candidate, st);
         when CPIO_ARCHIVE | ISO_FILESYSTEM | NINEP_FILESYSTEM => null;
      end case;
      if st /= REPLY_OK then
         sendReply (sender, st, 0);
         return;
      end if;
      if files (handle).filesystemKind = BACKEND_FILESYSTEM then
         if candidate.Kind /= VBP.Kind_Directory then
            sendReply (sender, REPLY_WRONG_OBJECT_TYPE, 0);
            return;
         end if;
         extras (handle).directoryInode := candidate;
      end if;
      files (handle).offset := 0;
      sendReply (sender, REPLY_OK, 0);
   end handleRewindDirectory;

   function inspectionOf
     (attr : VBP.Object_Attr_Record; volume : Volume_Index)
      return Entry_Inspection
   is
      MS_PER_SECOND : constant := 1_000;
      function Ms (seconds : Unsigned_64) return Unsigned_64 is
        (seconds * MS_PER_SECOND);
      Times : constant Unsigned_32 :=
        (if (attr.Object_Flags and VBP.Object_Flag_No_Times) /= 0
            or else attr.Modified_Sec = 0
         then 0 else INSPECTED_TIMES);
   begin
      return
        (valid => INSPECTED_SIZE or Times or INSPECTED_MODE or
                  INSPECTED_LINKS or INSPECTED_OWNER or INSPECTED_OBJECT,
         mode => attr.Mode,
         sizeBytes => attr.Size_Bytes,
         modifiedMs => Ms (attr.Modified_Sec),
         changedMs => Ms (attr.Changed_Sec),
         accessedMs => Ms (attr.Accessed_Sec),
         links => attr.Nlink,
         owner => attr.Uid,
         group => attr.Gid,
         reserved => 0,
         objectId => Codes.Object_Id_64 (volume, Unsigned_64 (attr.Object_ID)));
   end inspectionOf;

   --  Directory resume tokens (Fs_Handle_Codes): the check naming the
   --  handle's directory, and a token for a position in it.
   function directoryCheck (handle : Natural) return Codes.Directory_Check is
     (Codes.Check_Of_64
        (Unsigned_64 (files (handle).inodeNum), files (handle).volume,
         (if files (handle).filesystemKind = BACKEND_FILESYSTEM
          then extras (handle).directoryInode.Generation else 0)));

   function resumeToken (handle : Natural; position : Unsigned_64) return Unsigned_64 is
     (Unsigned_64 (Codes.Token_Of (directoryCheck (handle), position)));

   procedure handleSeekDirectory (owner : Process_ID; handleWord, token : Unsigned_64) is
      handle : constant Integer := resolveHandle (handleWord, owner, DIRECTORY_OBJECT);
   begin
      if handle < 0 then
         sendReply (owner, REPLY_WRONG_OBJECT_TYPE, 0);
      elsif token = 0 then
         files (handle).offset := 0;
         sendReply (owner, REPLY_OK, 0);
      elsif Codes.Check_In (Codes.Resume_Token (token)) /= directoryCheck (handle) then
         sendReply (owner, REPLY_OUT_OF_RANGE, 0);
      else
         files (handle).offset := Codes.Position_In (Codes.Resume_Token (token));
         sendReply (owner, REPLY_OK, 0);
      end if;
   end handleSeekDirectory;

   --  Write one Directory.Page.V2 (CuBit.Directory_Pages) of the handle's
   --  directory at target, continuing from its cursor. Metadata: fill each
   --  entry's facts from its inode (else only kind and object). The page is
   --  built in service memory and copied out whole.
   procedure readDirectoryInto
     (handle : Natural; target : System.Address; metadata : Boolean;
      label : out Unsigned_32; listed : out Natural; ended : out Boolean)
   is
      package DP renames CuBit.Directory_Pages;
      page : DP.Page;
      writer : DP.Writer;
      nextCursor : Unsigned_64 := files (handle).offset;
      atEnd : Boolean := False;
      count : Natural := 0;
      shared : DP.Page with Import, Address => target;
   begin
      label := REPLY_OK;
      listed := 0;
      ended := False;
      DP.Start (page, writer);
      if files (handle).filesystemKind = CPIO_ARCHIVE then
         if files (handle).offset > Unsigned_64 (cpioArchive.count) then
            label := REPLY_MALFORMED_FILESYSTEM;
         else
            while nextCursor < Unsigned_64 (cpioArchive.count) loop
               declare
                  archiveIndex : constant Natural := Natural (nextCursor);
                  nameLength : constant Natural := cpioArchive.files (archiveIndex).nameLen;
                  name : DP.Name_Bytes := [others => 0];
               begin
                  if nameLength = 0 or else nameLength > DP.Maximum_Name_Bytes then
                     label := REPLY_MALFORMED_FILESYSTEM;
                     exit;
                  end if;
                  exit when not DP.Fits (writer, nameLength);
                  declare
                     archiveName : String (1 .. nameLength)
                       with Import,
                            Address => cpioArchive.base + Storage_Offset
                              (cpioArchive.files (archiveIndex).nameOff);
                  begin
                     for index in 1 .. nameLength loop
                        name (index) := Unsigned_8 (Character'Pos (archiveName (index)));
                     end loop;
                  end;
                  DP.Append
                    (page, writer,
                     (Kind => DP.Kind_File, Valid => DP.Valid_Size or DP.Valid_Object,
                      Object => nextCursor + 1,
                      Size => cpioArchive.files (archiveIndex).dataSize, others => <>),
                     name, nameLength);
                  nextCursor := nextCursor + 1;
               end;
            end loop;
            atEnd := nextCursor = Unsigned_64 (cpioArchive.count);
         end if;
      elsif files (handle).filesystemKind = NINEP_FILESYSTEM then
         declare
            package HSP renames CuBit.Host_Share_Protocol;
            batch : HSP.Dir_Entry_Batch;
            pragma Suppress_Initialization (batch);
            batchCount : Natural := 0;
            batchEnd : Boolean := True;
            batchCookie : Unsigned_64 := nextCursor;
            st : Unsigned_32 := REPLY_OK;
         begin
            NineP_Host.Readdir
              (HSP.Remote_Handle_ID (files (handle).hostHandle),
               files (handle).offset, metadata,
               batch, batchCount, batchEnd, batchCookie, st);
            label := st;
            if label = REPLY_OK then
               atEnd := batchEnd;
               nextCursor := batchCookie;
               for idx in 1 .. batchCount loop
                  declare
                     ent : HSP.Dir_Entry_Record renames batch (idx);
                     nlen : constant Natural := Natural (ent.Name_Length);
                     name : DP.Name_Bytes := [others => 0];
                     dpKind : constant Unsigned_8 :=
                       (if ent.Kind = HSP.Object_Kind'Enum_Rep (HSP.Kind_Directory)
                        then DP.Kind_Directory else DP.Kind_File);
                     facts : DP.Facts :=
                       (Kind => dpKind, Valid => DP.Valid_Object,
                        Object => ent.Qid_Path, others => <>);
                  begin
                     if nlen in 1 .. DP.Maximum_Name_Bytes then
                        if not DP.Fits (writer, nlen) then
                           atEnd := False;
                           nextCursor := (if idx > 1 then batch (idx - 1).Next_Cookie
                                          else files (handle).offset);
                           exit;
                        end if;
                        if metadata and then ent.Has_Stat /= 0 then
                           facts :=
                             (Kind     => dpKind,
                              Valid    => DP.Valid_Size or DP.Valid_Times or DP.Valid_Mode
                                          or DP.Valid_Links or DP.Valid_Owner or DP.Valid_Object,
                              Object   => ent.Qid_Path,
                              Size     => ent.Size_Bytes,
                              Modified => ent.Mtime_Sec * 1_000,
                              Changed  => ent.Ctime_Sec * 1_000,
                              Accessed => ent.Atime_Sec * 1_000,
                              Mode     => ent.Mode,
                              Links    => ent.Nlink,
                              Owner    => ent.Uid,
                              Group    => ent.Gid);
                        end if;
                        for k in 1 .. nlen loop
                           name (k) := ent.Name (k);
                        end loop;
                        DP.Append (page, writer, facts, name, nlen);
                        nextCursor := ent.Next_Cookie;
                     end if;
                  end;
               end loop;
            end if;
         end;
      else
         declare
            batch : Fs_Volumes.Dir_Entry_Batch;
            pragma Suppress_Initialization (batch);
         begin
            Fs_Volumes.Read_Dir
              (Contexts (files (handle).volume).Fs,
               files (handle).inodeNum,
               files (handle).offset,
               metadata,
               batch, count, nextCursor, atEnd, label);
            if label = REPLY_OK then
               for idx in 1 .. count loop
                  declare
                     ent   : VBP.Backend_Dir_Entry renames batch (idx);
                     nlen  : constant Natural := Natural (ent.Name_Len);
                     name  : DP.Name_Bytes := [others => 0];
                     objId : constant Unsigned_64 :=
                       Codes.Object_Id_64 (files (handle).volume, Unsigned_64 (ent.Object_ID));
                     facts : DP.Facts :=
                       (Kind => ent.Kind, Valid => DP.Valid_Object,
                        Object => objId, others => <>);
                  begin
                     if nlen in 1 .. DP.Maximum_Name_Bytes then
                        if not DP.Fits (writer, nlen) then
                           atEnd := False;
                           nextCursor := (if idx > 1 then batch (idx - 1).Next_Cursor
                                          else files (handle).offset);
                           exit;
                        end if;
                        if metadata and then ent.Has_Stat /= 0 then
                           declare
                              Times_Flag : constant Unsigned_32 :=
                                (if ent.Modified_Sec = 0 then 0 else DP.Valid_Times);
                           begin
                              facts :=
                                (Kind     => ent.Kind,
                                 Valid    => DP.Valid_Size or Times_Flag or DP.Valid_Mode
                                             or DP.Valid_Links or DP.Valid_Owner
                                             or DP.Valid_Object,
                                 Object   => objId,
                                 Size     => ent.Size_Bytes,
                                 Modified => ent.Modified_Sec * 1_000,
                                 Changed  => ent.Changed_Sec * 1_000,
                                 Accessed => ent.Accessed_Sec * 1_000,
                                 Mode     => ent.Mode,
                                 Links    => ent.Nlink,
                                 Owner    => ent.Uid,
                                 Group    => ent.Gid);
                           end;
                        end if;
                        for k in 1 .. nlen loop
                           name (k) := ent.Name (k);
                        end loop;
                        DP.Append (page, writer, facts, name, nlen);
                        nextCursor := ent.Next_Cursor;
                     end if;
                  end;
               end loop;
            end if;
         end;
      end if;
      if label = REPLY_OK then
         DP.Finish (page, writer, atEnd, resumeToken (handle, nextCursor),
                    Unsigned_64 (namespaceGeneration));
         shared := page;
         files (handle).offset := nextCursor;
         listed := writer.Count;
         ended := atEnd;
      end if;
   end readDirectoryInto;

   procedure Read_Directory_Batch_Into
     (Handle    : Natural;
      Target    : System.Address;
      Max_Pages : Positive;
      Metadata  : Boolean;
      Label     : out Unsigned_32;
      Filled    : out Natural)
   is
      Ended      : Boolean := False;
      Page_Label : Unsigned_32;
      Listed     : Natural;
   begin
      Label  := REPLY_OK;
      Filled := 0;
      if not Metadata and then files (Handle).filesystemKind = BACKEND_FILESYSTEM then
         declare
            Cursor    : Unsigned_64 := files (Handle).offset;
            Supported : Boolean := False;
         begin
            Fs_Volumes.Read_Dir_Pages
              (Fs              => Contexts (files (Handle).volume).Fs,
               Dir_ID          => files (Handle).inodeNum,
               Object_Prefix   => Codes.Object_Id_64 (files (Handle).volume, 0),
               Resume_Prefix   => Unsigned_64 (Codes.Token_Of (directoryCheck (Handle), 0)),
               Namespace_Stamp => Unsigned_64 (namespaceGeneration),
               Cursor          => Cursor,
               Target          => Target,
               Max_Pages       => Max_Pages,
               Filled          => Filled,
               At_End          => Ended,
               Supported       => Supported,
               Reply_Label     => Label);
            if Supported then
               if Label = REPLY_OK then
                  files (Handle).offset := Cursor;
               end if;
               return;
            end if;
            Label  := REPLY_OK;
            Filled := 0;
         end;
      end if;
      for P in 0 .. Max_Pages - 1 loop
         readDirectoryInto
           (Handle, Target + Storage_Offset (P * DIRECTORY_PAGE_BYTES),
            Metadata, Page_Label, Listed, Ended);
         if Page_Label /= REPLY_OK then
            if Filled = 0 then
               Label := Page_Label;
            end if;
            exit;
         end if;
         Filled := Filled + 1;
         exit when Ended;
      end loop;
   end Read_Directory_Batch_Into;

   --  OP_READ_DIRECTORY_PAGE: one Directory.Page.V2, with metadata, into a
   --  one-page writable grant.
   procedure handleReadDirectoryPage (sender : Process_ID; msg : Message) is
      handle : constant Integer :=
        resolveHandle (msg.words (0), sender, DIRECTORY_OBJECT);
      grantAddr : System.Address := System.Null_Address;
      grantOk : Boolean := False;
      returned : Boolean := False;
      label : Unsigned_32;
      listed : Natural;
      ended : Boolean;
      wantMeta : constant Boolean := (msg.words (3) and DIR_READ_NAMES_ONLY) = 0;
   begin
      if msg.tag.length /= 4 or else
         msg.words (2) /= Unsigned_64 (PROTOCOL_VERSION) or else handle < 0
      then
         sendReply
           (sender, (if handle < 0 then REPLY_WRONG_OBJECT_TYPE else
              REPLY_ERR), 0);
         return;
      end if;
      acquireClientMemory
        (sender, Unsigned_64 (DIRECTORY_PAGE_BYTES), True, grantAddr, grantOk);
      if not grantOk then
         sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;
      readDirectoryInto (handle, grantAddr, wantMeta, label, listed, ended);
      returnClientMemory (returned);
      if not returned then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;
      sendReply (sender, label, Unsigned_64 (listed));
   end handleReadDirectoryPage;

   procedure handleCloseDirectory (sender : Process_ID; msg : Message) is
      handle : constant Integer :=
        resolveHandle (msg.words (0), sender, DIRECTORY_OBJECT);
   begin
      if msg.tag.length /= 1 or else handle < 0 then
         sendReply (sender, REPLY_WRONG_OBJECT_TYPE, 0);
         return;
      end if;
      releaseHandle (handle);
      sendReply (sender, REPLY_OK, 0);
   end handleCloseDirectory;

end Fs_Server.Directory_Requests;
