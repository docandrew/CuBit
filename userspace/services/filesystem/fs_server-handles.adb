with Fs_Server.Access_Control;
with Fs_Server.Delegations; use Fs_Server.Delegations;
with Fs_Server.Watches; use Fs_Server.Watches;
with Fs_Server.Copies; use Fs_Server.Copies;
with Fs_Server.Locks; use Fs_Server.Locks;
with Fs_Volumes;
with NineP_Host;
with CuBit.Host_Share_Protocol;
with Fs_Server.Replies; use Fs_Server.Replies;

package body Fs_Server.Handles is

   use ASCII;
   use type Codes.Generation;

   --  Plain file handles are sought from a cursor over the slots above
   --  EXTENDED_HANDLES (found at once while the table is not nearly full);
   --  extended ones (directories, optical files) in the slots below.
   plainCursor : Natural range EXTENDED_HANDLES .. MAX_OPEN_FILES - 1 := EXTENDED_HANDLES;

   procedure allocHandle
     (handle  : out Unsigned_64;
      slot    : out Integer;
      success : out Boolean;
      extended : Boolean := False)
   is
      i : Natural;
   begin
      if extended then
         for j in 0 .. EXTENDED_HANDLES - 1 loop
            if not files (j).active and then not files (j).retired then
               slot := j;
               goneMarks (j) := (others => <>);
               handle := Unsigned_64 (Codes.Encode (Codes.Handle_Slot (j), files (j).generation));
               success := True;
               return;
            end if;
         end loop;
      else
         for step in EXTENDED_HANDLES .. MAX_OPEN_FILES - 1 loop
            i := plainCursor;
            plainCursor := (if plainCursor = MAX_OPEN_FILES - 1 then EXTENDED_HANDLES
                            else plainCursor + 1);
            if not files (i).active and then not files (i).retired then
               slot := i;
               goneMarks (i) := (others => <>);
               handle := Unsigned_64 (Codes.Encode (Codes.Handle_Slot (i), files (i).generation));
               success := True;
               return;
            end if;
         end loop;
      end if;

      handle := 0;
      slot := -1;
      success := False;
   end allocHandle;

   function resolveHandle
     (handle : Unsigned_64;
      sender : Process_ID;
      expectedKind : Open_Object_Kind) return Integer
   is
      word : constant Codes.Handle_Word := Codes.Handle_Word (handle);
      slot : Handle_Slot;
   begin
      if not Codes.Valid_Slot_Code (word) then
         return -1;
      end if;

      slot := Handle_Slot (Codes.Slot_Of (word));
      if not files (slot).active or else
         files (slot).retired or else
         files (slot).generation /= Codes.Generation_Of (word) or else
         files (slot).ownerPID /= sender or else
         files (slot).objectKind /= expectedKind or else
         Fs_Server.Access_Control.ownerDomainFrozen (sender)
      then
         return -1;
      end if;

      parkedIdle (slot) := False;   --  used again: open as far as Eject knows
      return slot;
   end resolveHandle;

   --  Versions of files seen during this service's life. An entry reused
   --  for another file gives the old one a fresh version when it is seen
   --  again, so no client keeps pages of an older version. Entries are
   --  found by hashing the identity to a home entry and probing a short
   --  window after it (Fs_Handle_Codes); a miss takes a free entry of the
   --  window, or evicts one round-robin.
   type Inode_Version is record
      used    : Boolean := False;
      key     : Inode_Identity := (Volume_Index'First, VBP.No_Object);
      version : Unsigned_64 := 0;
   end record;
   inodeVersions : array (Codes.Version_Slot) of Inode_Version;
   versionClock : Unsigned_64 := 0;
   nextVersionProbe : Codes.Version_Probe := Codes.Version_Probe'First;

   function versionSlotOf (key : Inode_Identity) return Codes.Version_Slot is
      home  : constant Codes.Version_Slot :=
        Codes.Version_Home_64 (key.volume, Unsigned_64 (key.number));
      fresh : Codes.Version_Slot := Codes.Probe (home, nextVersionProbe);
   begin
      for p in Codes.Version_Probe loop
         declare
            i : constant Codes.Version_Slot := Codes.Probe (home, p);
         begin
            if inodeVersions (i).used and then inodeVersions (i).key = key then
               return i;
            end if;
         end;
      end loop;
      for p in Codes.Version_Probe loop
         if not inodeVersions (Codes.Probe (home, p)).used then
            fresh := Codes.Probe (home, p);
            exit;
         end if;
      end loop;
      nextVersionProbe := Codes.Next_Probe (nextVersionProbe);
      versionClock := versionClock + 1;
      inodeVersions (fresh) := (used => True, key => key, version => versionClock);
      return fresh;
   end versionSlotOf;

   function versionOf (key : Inode_Identity) return Unsigned_64 is
     (inodeVersions (versionSlotOf (key)).version);

   procedure bumpVersion (key : Inode_Identity) is
      i : constant Codes.Version_Slot := versionSlotOf (key);
   begin
      versionClock := versionClock + 1;
      inodeVersions (i).version := versionClock;
   end bumpVersion;

   procedure forgetVolumeVersions (volume : Volume_Index) is
   begin
      for item of inodeVersions loop
         if item.used and then item.key.volume = volume then
            item := (others => <>);
         end if;
      end loop;
   end forgetVolumeVersions;

   procedure reclaimOrphan (key : Inode_Identity) is
      replyLabel : Unsigned_32;
   begin
      if orphanCount = 0 or else Open_Inodes.Object_Of (inodeObjects, key) /= 0 then
         return;   --  nothing unlinked is held, or this file still is
      end if;
      for orphan of orphans loop
         if orphan.number /= VBP.No_Object and then orphan = key then
            orphan := NO_ORPHAN;
            orphanCount := orphanCount - 1;
            Fs_Volumes.Reclaim_Object (Contexts (key.volume).Fs, key.number, replyLabel);
            --  The number may name another file next: no cached page of
            --  this one may be taken for it.
            bumpVersion (key);
            if replyLabel /= REPLY_OK then
               debugPrint ("FS Server: unlinked object not reclaimed: " &
                           Unsigned_32'Image (replyLabel) & LF);
            end if;
         end if;
      end loop;
   end reclaimOrphan;

   procedure releaseHandle (slot : Integer) is
      --  Last-close reclaim of an unlinked file.
      heldFile : constant Boolean :=
        files (slot).active and then files (slot).objectKind = FILE_OBJECT and then
        files (slot).filesystemKind = BACKEND_FILESYSTEM;
      key : constant Inode_Identity := (files (slot).volume, files (slot).inodeNum);
   begin
      --  A client must never keep using a released handle's delegation
      --  (a parked handle, say, after its owner's access was revoked).
      dropDelegation (slot);
      keepWriteError (slot);
      if files (slot).objectKind = FILE_OBJECT then
         forgetNoticePath (slot);
         copyHandleGone (slot);
         lockHandleGone (slot);
      end if;
      if files (slot).active and then files (slot).filesystemKind = NINEP_FILESYSTEM
        and then files (slot).hostHandle in 1 .. CuBit.Host_Share_Protocol.Max_Remote_Handles
      then
         NineP_Host.Close (CuBit.Host_Share_Protocol.Remote_Handle_ID (files (slot).hostHandle));
      end if;
      Open_Inodes.Detach (inodeObjects, Open_Inodes.Owner_Index (slot));
      files (slot).active := False;
      parkedIdle (slot) := False;
      files (slot).ownerPID := No_Process;
      files (slot).openRights := 0;
      files (slot).hostHandle := 0;
      files (slot).hostSize := 0;
      files (slot).hostQid := 0;
      files (slot).offset := 0;
      files (slot).objectKind := FILE_OBJECT;

      --  Never wrap a generation: retire the slot instead.  This makes stale
      --  handle rejection unconditional rather than merely probabilistic.
      if Codes.Retires (files (slot).generation) then
         files (slot).retired := True;
      else
         files (slot).generation := Codes.Next (files (slot).generation);
      end if;
      if heldFile then
         reclaimOrphan (key);
      end if;
   end releaseHandle;

   procedure releaseHandlesForOwner (owner : Process_ID) is
   begin
      for slot in files'Range loop
         if files (slot).active and then files (slot).ownerPID = owner then
            releaseHandle (slot);
         end if;
      end loop;
   end releaseHandlesForOwner;

   procedure closeForGone (slot : Handle_Slot; reason : Volume_Gone_Reason) is
      mark : constant Gone_Mark :=
        (gone => True, reason => reason, generation => files (slot).generation,
         ownerPID => files (slot).ownerPID);
   begin
      releaseHandle (slot);
      goneMarks (slot) := mark;
   end closeForGone;

   procedure goneAnswer
     (handle : Unsigned_64; sender : Process_ID; label : out Unsigned_32; reason : out Unsigned_64)
   is
      word : constant Codes.Handle_Word := Codes.Handle_Word (handle);
   begin
      label := REPLY_ERR;
      reason := 0;
      if Codes.Valid_Slot_Code (word) then
         declare
            mark : Gone_Mark renames goneMarks (Handle_Slot (Codes.Slot_Of (word)));
         begin
            if mark.gone and then mark.generation = Codes.Generation_Of (word)
              and then mark.ownerPID = sender and then sender /= No_Process
            then
               label := REPLY_VOLUME_GONE;
               reason := Unsigned_64 (Volume_Gone_Reason'Enum_Rep (mark.reason));
            end if;
         end;
      end if;
   end goneAnswer;

   procedure refuseHandle
     (sender : Process_ID; handle : Unsigned_64; otherwise : Unsigned_32 := REPLY_ERR)
   is
      label : Unsigned_32;
      reason : Unsigned_64;
   begin
      goneAnswer (handle, sender, label, reason);
      sendReply (sender, (if label = REPLY_VOLUME_GONE then label else otherwise), reason);
   end refuseHandle;

   procedure keepOrphan (volume : Volume_Index; target : VBP.Volume_Object_ID; holder : Natural) is
      current : VBP.Object_Attr_Record :=
        Open_Inodes.Value (inodeObjects, Open_Inodes.Owner_Index (holder));
      recorded : Boolean := False;
   begin
      current.Nlink := 0;
      Open_Inodes.Replace
        (inodeObjects, Open_Inodes.Owner_Index (holder), current);
      for orphan of orphans loop
         if orphan.number = VBP.No_Object then
            orphan := (volume, target);
            orphanCount := orphanCount + 1;
            recorded := True;
         end if;
         exit when recorded;
      end loop;
   end keepOrphan;

   procedure keepLinks (key : Inode_Identity; written : VBP.Object_Attr_Record) is
      object : constant Open_Inodes.Link := Open_Inodes.Object_Of (inodeObjects, key);
      holder : Open_Inodes.Owner_Index;
      current : VBP.Object_Attr_Record;
   begin
      if object = 0 or else Open_Inodes.Holding (inodeObjects, object) = 0 then
         return;
      end if;
      holder := Open_Inodes.Holder (inodeObjects, object, 0);
      current := Open_Inodes.Value (inodeObjects, holder);
      current.Nlink       := written.Nlink;
      current.Changed_Sec := written.Changed_Sec;
      Open_Inodes.Replace (inodeObjects, holder, current);
   end keepLinks;

   --  A handle on (volume, target) other than a dropped parked one, or -1.
   function holderOf (volume : Volume_Index; target : VBP.Volume_Object_ID) return Integer is
      object : constant Open_Inodes.Link :=
        Open_Inodes.Object_Of (inodeObjects, (volume, target));
   begin
      if object /= 0 and then Open_Inodes.Holding (inodeObjects, object) > 0 then
         return Open_Inodes.Holder (inodeObjects, object, 0);
      end if;
      return -1;
   end holderOf;

   function currentPlainCursor return Unsigned_32 is (Unsigned_32 (plainCursor));

   function currentVersionClock return Unsigned_64 is (versionClock);

   procedure restoreCursorAndClock (Cursor : Unsigned_32; Clock : Unsigned_64) is
   begin
      if Cursor in EXTENDED_HANDLES .. MAX_OPEN_FILES - 1 then
         plainCursor := Natural (Cursor);
      end if;
      if Clock > versionClock then
         versionClock := Clock;
      end if;
   end restoreCursorAndClock;

end Fs_Server.Handles;
