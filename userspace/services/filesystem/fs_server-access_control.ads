------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Per-process file access policies of the filesystem service, and their administration.
------------------------------------------------------------------------------
with CuBit.File_Access;
with Domain_Identities;

private package Fs_Server.Access_Control is

   --  Administrative identity comes only from the kernel's authenticated
   --  service registry. Query it for each rare policy operation so a cached
   --  raw PID cannot become authority after process death and PID reuse.
   function isAdmin (sender : Process_ID) return Boolean;

   --  Whether sender has the access rights for path. A scope prefix must end
   --  at a path-component boundary: authority for "apps/foo" must not also
   --  authorize "apps/foobar".
   function checkAccess
     (sender : Process_ID;
      path : String;
      rights : Unsigned_8) return Boolean;

   --  CTX-003.1: Canonicalize a leading "@home" / "@home/..." alias against
   --  sender's active Trust Domain home root BEFORE checkAccess / Select_Path.
   --  Non-"@home" paths pass through unchanged. Zero-storage or frozen domains
   --  and traversal attempts fail closed (OK = False).
   procedure Canonicalize_Path
     (sender   : Process_ID;
      Raw_Path : String;
      Out_Buf  : out String;
      Out_Len  : out Natural;
      OK       : out Boolean)
     with Pre => Out_Buf'First = 1;

   --  path is one of sender's scope places or a directory above one
   --  (CuBit.File_Access.Encloses_Scope), either spelling of the system
   --  volume.
   function enclosesScope (sender : Process_ID; path : String) return Boolean;

   --  OP_SET_ACL: words (0) = target PID, (1) = entry count (0 = wildcard
   --  full access), (2) = grant slot and (3) = grant generation (when the
   --  count is not 0).
   procedure handleSetACL (sender : Process_ID; msg : Message);

   --  OP_REVOKE_ACL: words (0) = target PID.
   procedure handleRevokeACL (sender : Process_ID; msg : Message);

   --  OP_RELEASE_OWNER (procmgr, once a process has exited): nothing it
   --  held survives to be found through a reused PID. Its handles are
   --  released (a write delegation's dirty pages are harvested first: the
   --  service's acquisition keeps the arena's frames), then its queue and
   --  its access profile go.
   procedure handleReleaseOwner (sender : Process_ID; msg : Message);

   --  Trust Domain two-tier ceilings (CTX-001, broker_ceiling):
   --  Record kernel-stamped senderDomain on a client's active ACL profile.
   procedure noteSenderDomain
     (sender : Process_ID;
      domain : Domain_Identities.Domain_Identity);

   --  True when owner belongs to a non-System Trust Domain that is currently
   --  Frozen (or has no installed domain ceiling). Used to block I/O on
   --  already-open handles and scope enumeration while frozen.
   function ownerDomainFrozen (owner : Process_ID) return Boolean;
   procedure handleSetDomainCeiling (sender : Process_ID; msg : Message);
   procedure handleFreezeDomain (sender : Process_ID; msg : Message);
   procedure handleUnfreezeDomain (sender : Process_ID; msg : Message);
   procedure handleRevokeDomain (sender : Process_ID; msg : Message);

   --  Queue_List_Scopes (docs/filesystem-protocol-v2.md step 6): the
   --  caller's own access profile, as CuBit.File_Access wire entries. A
   --  process learns only its own grants. Without a profile: no entries.
   procedure handleListScopes (owner : Process_ID; rangeBytes : Unsigned_64);

   --  The caller's own access profile as those wire entries (Count of
   --  them from Wire'First; none without a profile), for Queue_List_Places.
   procedure scopesOf
     (owner : Process_ID;
      wire  : out CuBit.File_Access.Wire_Bytes;
      count : out Natural)
     with Pre => wire'First = 1 and then
                 wire'Length = CuBit.File_Access.Maximum_Entries *
                               CuBit.File_Access.Wire_Entry_Bytes;

end Fs_Server.Access_Control;
