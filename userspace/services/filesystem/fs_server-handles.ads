------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The filesystem service's handle table, held unlinked files, file versions.
------------------------------------------------------------------------------
private package Fs_Server.Handles is

   --  File handles are opaque service objects (Fs_Handle_Codes): the
   --  one-based table slot in the low word, its generation in the high word.
   --  A closed handle therefore cannot become valid merely because its slot
   --  is reused for a different file. Extended handles (directories,
   --  optical files) take the slots below EXTENDED_HANDLES.
   procedure allocHandle
     (handle  : out Unsigned_64;
      slot    : out Integer;
      success : out Boolean;
      extended : Boolean := False);

   function resolveHandle
     (handle : Unsigned_64;
      sender : Process_ID;
      expectedKind : Open_Object_Kind) return Integer;

   --  Release a handle: its delegation, kept write error, notice path,
   --  copies and lock go; an unlinked file it held last is reclaimed.
   procedure releaseHandle (slot : Integer);

   procedure releaseHandlesForOwner (owner : Process_ID);

   --  FS-034: the slot's handle is closed because its volume went away;
   --  its owner's next use of it is answered REPLY_VOLUME_GONE (goneLabel).
   procedure closeForGone (slot : Handle_Slot; reason : Volume_Gone_Reason);
   --  The answer for a handle word resolveHandle refused: REPLY_VOLUME_GONE
   --  for one closeForGone closed (Reason set), else REPLY_ERR.
   procedure goneAnswer
     (handle : Unsigned_64; sender : Process_ID; label : out Unsigned_32; reason : out Unsigned_64);
   --  Sends goneAnswer's answer (Otherwise instead of REPLY_ERR).
   procedure refuseHandle
     (sender : Process_ID; handle : Unsigned_64; otherwise : Unsigned_32 := REPLY_ERR);

   --  The version of a file seen during this service's life (each change
   --  moves it on), and moving it on.
   function versionOf (key : Inode_Identity) return Unsigned_64;
   procedure bumpVersion (key : Inode_Identity);
   --  FS-034: the volume went away: its files' versions are forgotten, so
   --  the files of the next disk attached under the same name (which may
   --  reuse the numbers) get versions no client has pages of.
   procedure forgetVolumeVersions (volume : Volume_Index);

   --  A file's last name is gone while handles hold it: they keep a
   --  zero-link inode (their writes must not restore the link), freed at
   --  the last close (reclaimOrphan).
   procedure keepOrphan (volume : Volume_Index; target : VBP.Volume_Object_ID; holder : Natural);

   --  One name of a file is gone and others remain (FS-031): handles that
   --  hold it keep written's link count and change time (their writes
   --  must not restore the old count). Nothing if none holds it.
   procedure keepLinks (key : Inode_Identity; written : VBP.Object_Attr_Record);

   --  A handle on (volume, target) other than a dropped parked one, or -1.
   function holderOf (volume : Volume_Index; target : VBP.Volume_Object_ID) return Integer;

   --  HOTSWAP-001.3: handoff accessors for handle allocation cursor & version clock.
   function currentPlainCursor return Unsigned_32;
   function currentVersionClock return Unsigned_64;
   procedure restoreCursorAndClock (Cursor : Unsigned_32; Clock : Unsigned_64);

end Fs_Server.Handles;
