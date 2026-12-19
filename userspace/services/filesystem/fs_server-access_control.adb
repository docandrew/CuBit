with Ada.Unchecked_Deallocation;
with CuBit.Broker_Domains;
with CuBit.Domain_Control_IPC;
with Domain_Control_ABI;
with Fs_Home_Alias;
with Fs_Server.Client_Queues; use Fs_Server.Client_Queues;
with Fs_Server.Delegations; use Fs_Server.Delegations;
with Fs_Server.Handles; use Fs_Server.Handles;
with Fs_Server.Replies; use Fs_Server.Replies;

package body Fs_Server.Access_Control is

   use ASCII;
   package DCA renames Domain_Control_ABI;
   package DCI renames CuBit.Domain_Control_IPC;
   package DI renames Domain_Identities;

   ---------------------------------------------------------------------------
   --  Per-process file ACL and unbounded Trust Domain ceiling infrastructure
   ---------------------------------------------------------------------------
   MAX_ACL_ENTRIES : constant := CuBit.File_Access.Maximum_Entries;
   MAX_ACL_PROFILES : constant := 64;
   --  Maximum entries per single Op_Set_Domain_Ceiling IPC chunk; callers with
   --  more entries stream additional chunks using words (2) = 1 (Append).
   MAX_CEILING_BATCH : constant := 256;
   --  Room past the longest scope for a name respelled with a longer
   --  volume name ("@system" is 7 bytes; Volume_Lists names up to 48).
   Volume_Lists_Spare : constant := Volume_List.Maximum_Name_Bytes;

   type Ceiling_Entry is record
      Prefix : String (1 .. CuBit.File_Access.Maximum_Prefix_Bytes) := [others => ' '];
      Length : Natural range 0 .. CuBit.File_Access.Maximum_Prefix_Bytes := 0;
      Rights : CuBit.File_Access.Rights_Set := CuBit.File_Access.No_Rights;
   end record;

   type Ceiling_Entry_Array is array (Positive range <>) of Ceiling_Entry;
   type Ceiling_Entry_Array_Access is access Ceiling_Entry_Array;

   procedure Free_Ceiling_Entries is new Ada.Unchecked_Deallocation
     (Ceiling_Entry_Array, Ceiling_Entry_Array_Access);

   type Dynamic_Ceiling is record
      Entries       : Ceiling_Entry_Array_Access := null;
      Count         : Natural := 0;
      Home_Root     : String (1 .. CuBit.File_Access.Maximum_Prefix_Bytes) := [others => ' '];
      Home_Root_Len : Natural range 0 .. CuBit.File_Access.Maximum_Prefix_Bytes := 0;
   end record;

   Empty_Dynamic_Ceiling : constant Dynamic_Ceiling :=
     (Entries => null, Count => 0, Home_Root => [others => ' '], Home_Root_Len => 0);

   procedure Free_Ceiling (C : in out Dynamic_Ceiling) is
   begin
      if C.Entries /= null then
         Free_Ceiling_Entries (C.Entries);
      end if;
      C.Count := 0;
      C.Home_Root_Len := 0;
   end Free_Ceiling;

   type ACLProfile is record
      pid    : Process_ID := No_Process;
      domain : DI.Domain_Identity := DI.No_Domain;
      active : Boolean   := False;
      policy : CuBit.File_Access.Policy;
   end record;

   aclProfiles : array (0 .. MAX_ACL_PROFILES - 1) of ACLProfile;

   --  Package-level scratch buffers (filesystem.svc is single-threaded) so
   --  raising CuBit.File_Access.Maximum_Entries never inflates stack frames.
   setAclCandidate : CuBit.File_Access.Policy;
   setAclWire      : CuBit.File_Access.Wire_Bytes
     (1 .. CuBit.File_Access.Maximum_Entries * CuBit.File_Access.Wire_Entry_Bytes);
   scopesProcWire  : CuBit.File_Access.Wire_Bytes
     (1 .. CuBit.File_Access.Maximum_Entries * CuBit.File_Access.Wire_Entry_Bytes);
   listScopesWire  : CuBit.File_Access.Wire_Bytes
     (1 .. CuBit.File_Access.Maximum_Entries * CuBit.File_Access.Wire_Entry_Bytes);

   package Domain_Ceilings is new CuBit.Broker_Domains
     (Ceiling        => Dynamic_Ceiling,
      Empty_Ceiling  => Empty_Dynamic_Ceiling,
      Max_Partitions => 64);

   domainCeilings : Domain_Ceilings.Table;

   function First_Slash (Path : String) return Natural is
   begin
      for K in Path'Range loop
         if Path (K) = '/' then
            return K;
         end if;
      end loop;
      return 0;
   end First_Slash;

   --  True when Prefix names a bare volume root ("@system", "@system/",
   --  "@nvme:0", "@nvme:0/", etc.) with no subdirectory components.
   function Is_Bare_Volume_Root (Prefix : String) return Boolean is
      Slash : constant Natural := First_Slash (Prefix);
   begin
      if Prefix'Length < 2 or else Prefix (Prefix'First) /= '@' then
         return False;
      end if;
      return Slash = 0 or else Slash = Prefix'Last;
   end Is_Bare_Volume_Root;

   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   --  Relative path without a volume prefix (and without leading separators),
   --  so reserved exclusions apply to both "@volume/..." and unqualified paths.
   function Volume_Relative_Path (Path : String) return String is
      Start : Natural;
   begin
      if Path'Length = 0 then
         return "";
      elsif Path (Path'First) = '@' then
         declare
            Slash : constant Natural := First_Slash (Path);
         begin
            if Slash = 0 then
               return "";
            end if;
            Start := Slash + 1;
         end;
      else
         Start := Path'First;
      end if;
      while Start <= Path'Last and then Path (Start) = '/' loop
         Start := Start + 1;
      end loop;
      if Start > Path'Last then
         return "";
      end if;
      return Path (Start .. Path'Last);
   end Volume_Relative_Path;

   --  Hard TCB exclusion: non-System Trust Domains may NEVER access the
   --  at-rest secrets vault or trust store ("<vol>/secrets", "<vol>/trust"
   --  or descendants), even when granted read-only volume-root browsing.
   function Is_TCB_Secrets_Path (Path : String) return Boolean is
      function Starts_Secrets (Rel : String) return Boolean is
         function Starts (Keyword : String) return Boolean is
         begin
            if Rel'Length < Keyword'Length then
               return False;
            end if;
            for I in 0 .. Keyword'Length - 1 loop
               if To_Lower (Rel (Rel'First + I)) /= Keyword (Keyword'First + I) then
                  return False;
               end if;
            end loop;
            return Rel'Length = Keyword'Length
              or else Rel (Rel'First + Keyword'Length) = '/';
         end Starts;
      begin
         return Starts ("secrets") or else Starts ("trust");
      end Starts_Secrets;
   begin
      return Starts_Secrets (Volume_Relative_Path (Path));
   end Is_TCB_Secrets_Path;

   --  Cross-zone isolation guard: paths inside any specific Zone / legacy
   --  domain / user home ("<vol>/zones/<slug>...", "<vol>/domains/<slug>...",
   --  "<vol>/users/<slug>...") may ONLY match an explicit zone-scoped ceiling
   --  entry, NEVER a bare volume-root ceiling entry such as RO "@system".
   function Is_Isolated_Zone_Path (Path : String) return Boolean is
      function Has_Child_Under (Rel, Dir : String) return Boolean is
      begin
         if Rel'Length <= Dir'Length then
            return False;
         end if;
         for I in 0 .. Dir'Length - 1 loop
            if To_Lower (Rel (Rel'First + I)) /= Dir (Dir'First + I) then
               return False;
            end if;
         end loop;
         return True;
      end Has_Child_Under;
   begin
      declare
         Rel : constant String := Volume_Relative_Path (Path);
      begin
         return Has_Child_Under (Rel, "zones/")
           or else Has_Child_Under (Rel, "domains/")
           or else Has_Child_Under (Rel, "users/");
      end;
   end Is_Isolated_Zone_Path;

   function ceilingAllowsDirect
     (pol    : Dynamic_Ceiling;
      path   : String;
      rights : CuBit.File_Access.Rights_Set) return Boolean
   is
      use type CuBit.File_Access.Rights_Set;
      Zone_Scoped : constant Boolean := Is_Isolated_Zone_Path (path);
   begin
      if rights = CuBit.File_Access.No_Rights
        or else not CuBit.File_Access.Valid_Path (path)
        or else Is_TCB_Secrets_Path (path)
        or else pol.Entries = null
        or else pol.Count = 0
      then
         return False;
      end if;
      for I in 1 .. pol.Count loop
         declare
            Prefix : constant String := pol.Entries (I).Prefix (1 .. pol.Entries (I).Length);
         begin
            if not (Zone_Scoped and then Is_Bare_Volume_Root (Prefix))
              and then CuBit.File_Access.Includes (pol.Entries (I).Rights, rights)
              and then CuBit.File_Access.Scope_Matches (Prefix, path)
            then
               return True;
            end if;
         end;
      end loop;
      return False;
   end ceilingAllowsDirect;

   function ceilingAllows
     (pol    : Dynamic_Ceiling;
      path   : String;
      rights : Unsigned_8) return Boolean
   is
      req         : constant CuBit.File_Access.Rights_Set :=
        CuBit.File_Access.Rights_From_Wire (rights);
      other       : String (1 .. path'Length + Volume_Lists_Spare);
      otherLength : Natural;
      spelled     : Boolean := False;
   begin
      if Is_TCB_Secrets_Path (path) then
         return False;
      end if;
      if ceilingAllowsDirect (pol, path, req) then
         return True;
      end if;
      if path'Last < Positive'Last then
         Other_Spelling (Volumes, path, other, otherLength, spelled);
      end if;
      return spelled and then ceilingAllowsDirect (pol, other (1 .. otherLength), req);
   end ceilingAllows;

   function ceilingEnclosesDirect
     (pol  : Dynamic_Ceiling;
      path : String) return Boolean
   is
      Zone_Scoped : constant Boolean := Is_Isolated_Zone_Path (path);
   begin
      if path'Length = 0
        or else not CuBit.File_Access.Valid_Path (path)
        or else Is_TCB_Secrets_Path (path)
        or else pol.Entries = null
        or else pol.Count = 0
      then
         return False;
      end if;
      for I in 1 .. pol.Count loop
         if pol.Entries (I).Length > 0 then
            declare
               Prefix : constant String := pol.Entries (I).Prefix (1 .. pol.Entries (I).Length);
            begin
               if not (Zone_Scoped and then Is_Bare_Volume_Root (Prefix))
                 and then CuBit.File_Access.Scope_Matches (path, Prefix)
               then
                  return True;
               end if;
            end;
         end if;
      end loop;
      return False;
   end ceilingEnclosesDirect;

   function ceilingEncloses
     (pol  : Dynamic_Ceiling;
      path : String) return Boolean
   is
      other       : String (1 .. path'Length + Volume_Lists_Spare);
      otherLength : Natural;
      spelled     : Boolean := False;
   begin
      if ceilingEnclosesDirect (pol, path) then
         return True;
      end if;
      if path'Last < Positive'Last then
         Other_Spelling (Volumes, path, other, otherLength, spelled);
      end if;
      return spelled and then ceilingEnclosesDirect (pol, other (1 .. otherLength));
   end ceilingEncloses;

   function policyAllows
     (pol    : CuBit.File_Access.Policy;
      path   : String;
      rights : Unsigned_8) return Boolean
   is
      other : String (1 .. path'Length + Volume_Lists_Spare);
      otherLength : Natural;
      spelled : Boolean := False;
   begin
      if CuBit.File_Access.Allows
        (pol, path, CuBit.File_Access.Rights_From_Wire (rights))
      then
         return True;
      end if;
      if path'Last < Positive'Last then
         Other_Spelling (Volumes, path, other, otherLength, spelled);
      end if;
      return spelled and then CuBit.File_Access.Allows
        (pol, other (1 .. otherLength),
         CuBit.File_Access.Rights_From_Wire (rights));
   end policyAllows;

   function policyEncloses
     (pol  : CuBit.File_Access.Policy;
      path : String) return Boolean
   is
      other : String (1 .. path'Length + Volume_Lists_Spare);
      otherLength : Natural;
      spelled : Boolean := False;
   begin
      if CuBit.File_Access.Encloses_Scope (pol, path) then
         return True;
      end if;
      if path'Last < Positive'Last then
         Other_Spelling (Volumes, path, other, otherLength, spelled);
      end if;
      return spelled and then
        CuBit.File_Access.Encloses_Scope (pol, other (1 .. otherLength));
   end policyEncloses;

   function domainCeilingAllows
     (domain : DI.Domain_Identity;
      path   : String;
      rights : Unsigned_8) return Boolean
   is
      permitted : Boolean;
      isSystem  : Boolean;
      pol       : Dynamic_Ceiling;
   begin
      Domain_Ceilings.Lookup_Active (domainCeilings, domain, permitted, isSystem, pol);
      if not permitted then
         return False;
      elsif isSystem then
         return True;
      end if;
      return ceilingAllows (pol, path, rights);
   end domainCeilingAllows;

   function domainCeilingEncloses
     (domain : DI.Domain_Identity;
      path   : String) return Boolean
   is
      permitted : Boolean;
      isSystem  : Boolean;
      pol       : Dynamic_Ceiling;
   begin
      Domain_Ceilings.Lookup_Active (domainCeilings, domain, permitted, isSystem, pol);
      if not permitted then
         return False;
      elsif isSystem then
         return True;
      end if;
      return ceilingEncloses (pol, path);
   end domainCeilingEncloses;

   procedure noteSenderDomain
     (sender : Process_ID;
      domain : DI.Domain_Identity)
   is
   begin
      if domain = DI.No_Domain then
         return;
      end if;
      for profile of aclProfiles loop
         if profile.active and then profile.pid = sender then
            if profile.domain = DI.No_Domain then
               profile.domain := domain;
            end if;
            return;
         end if;
      end loop;
   end noteSenderDomain;

   function isAdmin (sender : Process_ID) return Boolean is
      devmgrAdmin : constant Process_ID :=
        Registered_Driver (DRIVER_DEVMGR);
      procmgrAdmin : constant Process_ID :=
        Registered_Driver (DRIVER_PROCMGR);
   begin
      return
        (devmgrAdmin /= No_Process and then
         sender = devmgrAdmin) or else
        (procmgrAdmin /= No_Process and then
         sender = procmgrAdmin);
   end isAdmin;

   --  Two-tier check: Process_Scope ∩ Domain_Ceiling.
   --  A scope prefix must end at a path-component boundary: authority for
   --  "apps/foo" must not also authorize "apps/foobar".
   function checkAccess
     (sender : Process_ID;
      path : String;
      rights : Unsigned_8) return Boolean
   is
   begin
      for profile of aclProfiles loop
         if profile.active and then profile.pid = sender then
            if not policyAllows (profile.policy, path, rights) then
               return False;
            end if;
            return domainCeilingAllows (profile.domain, path, rights);
         end if;
      end loop;
      return False;
   end checkAccess;

   procedure Canonicalize_Path
     (sender   : Process_ID;
      Raw_Path : String;
      Out_Buf  : out String;
      Out_Len  : out Natural;
      OK       : out Boolean)
   is
      permitted : Boolean := False;
      isSystem  : Boolean := False;
      pol       : Dynamic_Ceiling;
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      OK := False;

      if Raw_Path'Last = Positive'Last or else Out_Buf'Last = Positive'Last then
         return;
      end if;

      if not Fs_Home_Alias.Is_Home_Path (Raw_Path) then
         Fs_Home_Alias.Expand_Home_Path
           (Path      => Raw_Path,
            Home_Root => "",
            Is_System => False,
            Out_Buf   => Out_Buf,
            Out_Len   => Out_Len,
            OK        => OK);
         return;
      end if;

      for profile of aclProfiles loop
         if profile.active and then profile.pid = sender then
            Domain_Ceilings.Lookup_Active (domainCeilings, profile.domain, permitted, isSystem, pol);
            if not permitted then
               return;
            end if;
            Fs_Home_Alias.Expand_Home_Path
              (Path      => Raw_Path,
               Home_Root => pol.Home_Root (1 .. pol.Home_Root_Len),
               Is_System => isSystem,
               Out_Buf   => Out_Buf,
               Out_Len   => Out_Len,
               OK        => OK);
            return;
         end if;
      end loop;
   end Canonicalize_Path;

   function enclosesScope (sender : Process_ID; path : String) return Boolean is
   begin
      for profile of aclProfiles loop
         if profile.active and then profile.pid = sender then
            if not policyEncloses (profile.policy, path) then
               return False;
            end if;
            return domainCeilingEncloses (profile.domain, path);
         end if;
      end loop;
      return False;
   end enclosesScope;

   procedure handleSetACL (sender : Process_ID; msg : Message) is
      targetPID     : constant Process_ID := From_Word (msg.words (0));
      entryCountRaw : constant Unsigned_64 := msg.words (1);
      entryCount    : Natural := 0;
      slotIdx       : Integer := -1;
      grantAddr     : System.Address := System.Null_Address;
      grantOk       : Boolean := False;
      returned      : Boolean := False;
      decoded       : Boolean := False;
   begin
      if not isAdmin (sender) then
         sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;
      --  Policy for the target changes: none of its parked handles may
      --  be reused past this point.
      bumpNamespace (targetPID);
      --  A policy change takes back every delegation the client holds
      --  (buffered writes are written first): from here its handles write
      --  and read only through the service, under the rights each was
      --  opened with, and a parked handle can no longer buffer writes.
      for slot in Handle_Slot loop
         if files (slot).active and then files (slot).ownerPID = targetPID then
            dropDelegation (slot);
         end if;
      end loop;

      if msg.tag.length /= 4 or else targetPID = No_Process or else
        entryCountRaw > Unsigned_64 (MAX_ACL_ENTRIES)
      then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;

      entryCount := Natural (entryCountRaw);

      --  Find existing profile or allocate a free slot
      for i in aclProfiles'Range loop
         if aclProfiles (i).active and then
            aclProfiles (i).pid = targetPID
         then
            slotIdx := i;
            exit;
         end if;
      end loop;

      if slotIdx < 0 then
         for i in aclProfiles'Range loop
            if not aclProfiles (i).active then
               slotIdx := i;
               exit;
            end if;
         end loop;
      end if;

      if slotIdx < 0 then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;

      if entryCount > 0 then
         acquireClientMemory
           (sender, Unsigned_64 (entryCount * CuBit.File_Access.Wire_Entry_Bytes),
            False, grantAddr, grantOk);
         if not grantOk then
            sendReply (sender, REPLY_ACCESS_DENIED, 0);
            return;
         end if;
      end if;

      if entryCount = 0 then
         --  Existing trusted bootstrap operation, not the default Policy.
         CuBit.File_Access.Allow_All_For_Bootstrap (setAclCandidate);
      else
         declare
            Byte_Len : constant Positive := entryCount * CuBit.File_Access.Wire_Entry_Bytes;
            buf : CuBit.File_Access.Wire_Bytes (1 .. Byte_Len)
              with Import, Address => grantAddr;
         begin
            setAclWire (1 .. Byte_Len) := buf;
            CuBit.File_Access.Decode (setAclWire (1 .. Byte_Len), setAclCandidate, decoded);
         end;
         returnClientMemory (returned);
         if not returned or else not decoded then
            sendReply (sender, REPLY_ERR, 0);
            return;
         end if;
      end if;

      --  Publish one validated policy. Invalid requests above neither change
      --  the old policy nor revoke its handles. The service serializes updates.
      releaseHandlesForOwner (targetPID);
      declare
         explicitDomain : constant DI.Domain_Identity := DI.From_Word (msg.words (2));
         devmgrAdmin    : constant Process_ID := Registered_Driver (DRIVER_DEVMGR);
      begin
         if explicitDomain /= DI.No_Domain then
            aclProfiles (slotIdx).domain := explicitDomain;
         elsif entryCount = 0 and then devmgrAdmin /= No_Process and then sender = devmgrAdmin then
            aclProfiles (slotIdx).domain := DI.System_Domain;
         elsif not aclProfiles (slotIdx).active or else
            aclProfiles (slotIdx).pid /= targetPID
         then
            aclProfiles (slotIdx).domain := DI.No_Domain;
         end if;
      end;
      aclProfiles (slotIdx).pid := targetPID;
      aclProfiles (slotIdx).policy := setAclCandidate;
      aclProfiles (slotIdx).active := True;
      debugPrint ("FS Server: ACL set for PID" & LF);
      sendReply (sender, REPLY_OK, 0);
   end handleSetACL;

   procedure Clear_ACL_Slot (Idx : Natural) is
   begin
      aclProfiles (Idx).active := False;
      aclProfiles (Idx).pid    := No_Process;
      aclProfiles (Idx).domain := DI.No_Domain;
      CuBit.File_Access.Clear (aclProfiles (Idx).policy);
   end Clear_ACL_Slot;

   procedure handleRevokeACL (sender : Process_ID; msg : Message) is
      targetPID : constant Process_ID := From_Word (msg.words (0));
   begin
      if not isAdmin (sender) then
         sendReply (sender, REPLY_ACCESS_DENIED, 0); return;
      end if;
      bumpNamespace (targetPID);
      for i in aclProfiles'Range loop
         if aclProfiles (i).active and then aclProfiles (i).pid = targetPID then
            Clear_ACL_Slot (i);
         end if;
      end loop;
      releaseHandlesForOwner (targetPID);
      releaseClientQueue (targetPID);
      sendReply (sender, REPLY_OK, 0);
   end handleRevokeACL;

   procedure handleReleaseOwner (sender : Process_ID; msg : Message) is
      targetPID : constant Process_ID := From_Word (msg.words (0));
   begin
      if not isAdmin (sender) then
         sendReply (sender, REPLY_ACCESS_DENIED, 0); return;
      elsif msg.tag.length /= 1 or else targetPID = No_Process then
         sendReply (sender, REPLY_ERR, 0); return;
      end if;
      declare
         held : Natural := 0;
      begin
         for f of files loop
            if f.active and then f.ownerPID = targetPID then held := held + 1; end if;
         end loop;
         if held > 0 or else queueOf (targetPID) /= No_Client_Queue then
            debugPrint ("FS: released exited process" & targetPID'Image & ":" & held'Image & " handles" &
                        (if queueOf (targetPID) /= No_Client_Queue then ", its queue" else "") & LF);
         end if;
      end;
      releaseHandlesForOwner (targetPID);
      forgetWriteErrors (targetPID);
      releaseClientQueue (targetPID);
      for i in aclProfiles'Range loop
         if aclProfiles (i).active and then aclProfiles (i).pid = targetPID then
            Clear_ACL_Slot (i);
         end if;
      end loop;
      sendReply (sender, REPLY_OK, 0);
   end handleReleaseOwner;

   function ownerDomainFrozen (owner : Process_ID) return Boolean is
      dom : DI.Domain_Identity := DI.No_Domain;
   begin
      for profile of aclProfiles loop
         if profile.active and then profile.pid = owner then
            dom := profile.domain;
            exit;
         end if;
      end loop;
      return not Domain_Ceilings.Is_Permitted (domainCeilings, dom);
   end ownerDomainFrozen;

   procedure scopesOf
     (owner : Process_ID;
      wire  : out CuBit.File_Access.Wire_Bytes;
      count : out Natural)
   is
      package FA renames CuBit.File_Access;

      function Read_Wire_Len (Buf : FA.Wire_Bytes; Idx : Positive) return Natural is
         Base : constant Positive := (Idx - 1) * FA.Wire_Entry_Bytes + 1;
      begin
         return Natural (Buf (Base + 1)) + 256 * Natural (Buf (Base + 2));
      end Read_Wire_Len;

      function Read_Wire_Path (Buf : FA.Wire_Bytes; Idx : Positive; Len : Natural) return String is
         Base : constant Positive := (Idx - 1) * FA.Wire_Entry_Bytes + 1;
         Res  : String (1 .. Len);
      begin
         for K in 1 .. Len loop
            Res (K) := Character'Val (Buf (Base + FA.Wire_Header_Bytes + K - 1));
         end loop;
         return Res;
      end Read_Wire_Path;

      function Strip_Trailing_Slash (S : String) return String is
      begin
         if S'Length > 1 and then S (S'Last) = '/' then
            --  Keep volume roots ("@system/", "@nvme:0/") intact; only strip
            --  a trailing '/' on subpaths ("@system/domains/work/").
            for K in S'First .. S'Last - 1 loop
               if S (K) = '/' then
                  return S (S'First .. S'Last - 1);
               end if;
            end loop;
         end if;
         return S;
      end Strip_Trailing_Slash;

      function Already_Emitted (Path : String) return Boolean is
         Norm : constant String := Strip_Trailing_Slash (Path);
      begin
         for I in 1 .. count loop
            declare
               L : constant Natural := Read_Wire_Len (wire, I);
            begin
               if L > 0 and then Strip_Trailing_Slash (Read_Wire_Path (wire, I, L)) = Norm then
                  return True;
               end if;
            end;
         end loop;
         return False;
      end Already_Emitted;

      procedure Emit (Rights : Unsigned_8; Path : String) is
         Norm : constant String := Strip_Trailing_Slash (Path);
         Base : Positive;
      begin
         if Rights = 0 or else Norm'Length > FA.Maximum_Prefix_Bytes
           or else count >= FA.Maximum_Entries
           or else Already_Emitted (Norm)
         then
            return;
         end if;
         count := count + 1;
         Base := (count - 1) * FA.Wire_Entry_Bytes + 1;
         wire (Base) := Rights;
         wire (Base + 1) := Unsigned_8 (Norm'Length mod 256);
         wire (Base + 2) := Unsigned_8 (Norm'Length / 256);
         for K in 3 .. FA.Wire_Header_Bytes - 1 loop
            wire (Base + K) := 0;
         end loop;
         for K in 1 .. Norm'Length loop
            wire (Base + FA.Wire_Header_Bytes + K - 1) :=
              Unsigned_8 (Character'Pos (Norm (Norm'First + K - 1)));
         end loop;
      end Emit;

      function Intersect_Rights
        (Proc_Pol : FA.Policy;
         Dom_Pol  : Dynamic_Ceiling;
         Path     : String) return Unsigned_8
      is
         function Both_Allow (Bit : Unsigned_8) return Boolean is
            P_Direct : constant Boolean := policyAllows (Proc_Pol, Path, Bit);
            P_Dir    : constant Boolean :=
              P_Direct
              or else (Path'Length > 0 and then Path (Path'Last) /= '/'
                       and then Path'Last < Positive'Last
                       and then policyAllows (Proc_Pol, Path & "/", Bit));
            D_Direct : constant Boolean := ceilingAllows (Dom_Pol, Path, Bit);
            D_Dir    : constant Boolean :=
              D_Direct
              or else (Path'Length > 0 and then Path (Path'Last) /= '/'
                       and then Path'Last < Positive'Last
                       and then ceilingAllows (Dom_Pol, Path & "/", Bit));
         begin
            return P_Dir and then D_Dir;
         end Both_Allow;

         R : Unsigned_8 := 0;
      begin
         for Shift in 0 .. 3 loop
            declare
               Bit : constant Unsigned_8 := Shift_Left (1, Shift);
            begin
               if Both_Allow (Bit) then R := R or Bit; end if;
            end;
         end loop;
         return R;
      end Intersect_Rights;

      permitted : Boolean;
      isSystem  : Boolean;
      domPol    : Dynamic_Ceiling;
      procCount : Natural := 0;
   begin
      wire := [others => 0];
      count := 0;
      if ownerDomainFrozen (owner) then
         return;
      end if;
      for profile of aclProfiles loop
         if profile.active and then profile.pid = owner then
            Domain_Ceilings.Lookup_Active (domainCeilings, profile.domain, permitted, isSystem, domPol);
            if not permitted then
               return;
            elsif isSystem then
               FA.Encode (profile.policy, wire, count);
               return;
            end if;

            --  Non-System Trust Domain: advertise Process_Scope ∩ Domain_Ceiling so
            --  Queue_List_Places / Queue_List_Scopes only surface reachable places
            --  (e.g. Files in Work sees @nvme:0/Documents, @nvme:0/work, @nvme:0/Assets
            --  instead of the denied @nvme:0/ root).
            FA.Encode (profile.policy, scopesProcWire, procCount);
            for P_Idx in 1 .. procCount loop
               declare
                  PLen : constant Natural := Read_Wire_Len (scopesProcWire, P_Idx);
                  PPath : constant String :=
                    (if PLen <= FA.Maximum_Prefix_Bytes
                     then Read_Wire_Path (scopesProcWire, P_Idx, PLen) else "");
                  Direct_R : constant Unsigned_8 :=
                    (if PLen > 0 then Intersect_Rights (profile.policy, domPol, PPath) else 0);
               begin
                  if Direct_R /= 0 then
                     Emit (Direct_R, PPath);
                     --  When a volume root is granted RO (e.g. Machine_Owner browsing
                     --  @system/), still surface any more-specific ceiling entry under
                     --  PPath that carries strictly higher rights (e.g. a shared RW
                     --  folder) or an isolated zone grant (which bare volume roots
                     --  cannot traverse into).
                     if Is_Bare_Volume_Root (PPath)
                       and then domPol.Entries /= null
                       and then domPol.Count > 0
                     then
                        for D_Idx in 1 .. domPol.Count loop
                           declare
                              DLen : constant Natural := domPol.Entries (D_Idx).Length;
                           begin
                              if DLen in 1 .. FA.Maximum_Prefix_Bytes then
                                 declare
                                    Raw_D : constant String := domPol.Entries (D_Idx).Prefix (1 .. DLen);
                                 begin
                                    if not Is_Bare_Volume_Root (Raw_D)
                                      and then not Is_TCB_Secrets_Path (Raw_D)
                                      and then FA.Scope_Matches (PPath, Raw_D)
                                    then
                                       declare
                                          R : constant Unsigned_8 :=
                                            Intersect_Rights (profile.policy, domPol, Raw_D);
                                       begin
                                          if R /= 0
                                            and then ((R and not Direct_R) /= 0
                                                      or else Is_Isolated_Zone_Path (Raw_D))
                                          then
                                             Emit (R, Raw_D);
                                          end if;
                                       end;
                                    end if;
                                 end;
                              end if;
                           end;
                        end loop;
                     end if;
                  elsif domPol.Entries /= null and then domPol.Count > 0 then
                     for D_Idx in 1 .. domPol.Count loop
                        declare
                           DLen : constant Natural := domPol.Entries (D_Idx).Length;
                        begin
                           if DLen in 1 .. FA.Maximum_Prefix_Bytes then
                              declare
                                 Raw_D : constant String := domPol.Entries (D_Idx).Prefix (1 .. DLen);
                                 R     : constant Unsigned_8 :=
                                   Intersect_Rights (profile.policy, domPol, Raw_D);
                              begin
                                 if R /= 0 then
                                    Emit (R, Raw_D);
                                 end if;
                              end;
                           end if;
                        end;
                     end loop;
                  end if;
               end;
            end loop;
            exit;
         end if;
      end loop;
   end scopesOf;

   procedure handleListScopes (owner : Process_ID; rangeBytes : Unsigned_64) is
      package FA renames CuBit.File_Access;
      count : Natural;
   begin
      scopesOf (owner, listScopesWire, count);
      if Unsigned_64 (count) * FA.Wire_Entry_Bytes > rangeBytes then
         sendReply (owner, REPLY_NO_SPACE, Unsigned_64 (count));
         return;
      end if;
      if count > 0 then
         declare
            target : FA.Wire_Bytes (1 .. count * FA.Wire_Entry_Bytes)
              with Import, Address => curArena;
         begin
            target := listScopesWire (1 .. count * FA.Wire_Entry_Bytes);
         end;
      end if;
      sendReply (owner, REPLY_OK, Unsigned_64 (count));
   end handleListScopes;

   procedure handleSetDomainCeiling (sender : Process_ID; msg : Message) is
      targetDomain  : constant DI.Domain_Identity := DI.From_Word (msg.words (0));
      entryCountRaw : constant Unsigned_64 := msg.words (1);
      appendMode    : constant Boolean := msg.tag.length >= 3 and then msg.words (2) = 1;
      hasHomeRoot   : constant Boolean :=
        not appendMode and then msg.tag.length >= 4 and then msg.words (3) = 1;
      entryCount    : Natural := 0;
      grantAddr     : System.Address := System.Null_Address;
      grantOk       : Boolean := False;
      returned      : Boolean := False;
      existing      : Dynamic_Ceiling := Empty_Dynamic_Ceiling;
      candidate     : Dynamic_Ceiling := Empty_Dynamic_Ceiling;
      decoded       : Boolean := True;
      status        : Domain_Ceilings.Update_Result;
      use type Domain_Ceilings.Update_Result;

      function Find_Existing (Domain : DI.Domain_Identity) return Dynamic_Ceiling is
      begin
         for I in domainCeilings.Entries'Range loop
            if domainCeilings.Entries (I).Used
              and then domainCeilings.Entries (I).Domain = Domain
            then
               return domainCeilings.Entries (I).Data;
            end if;
         end loop;
         return Empty_Dynamic_Ceiling;
      end Find_Existing;
   begin
      if not isAdmin (sender) then
         sendReply (sender, DCA.Reply_Broker_Denied, 0);
         return;
      end if;
      if msg.tag.length < 2 or else
         not DCA.Is_Restricted_Domain (targetDomain) or else
         entryCountRaw > Unsigned_64 (MAX_CEILING_BATCH)
      then
         sendReply (sender, DCA.Reply_Broker_Invalid, 0);
         return;
      end if;

      entryCount := Natural (entryCountRaw);
      existing := Find_Existing (targetDomain);

      if appendMode and then entryCount = 0 then
         sendReply (sender, DCA.Reply_Broker_OK, 0);
         return;
      end if;

      declare
         Max_Ceiling_Entries : constant := 128;
         Base_Count          : constant Natural := (if appendMode then existing.Count else 0);
         Total_Count         : constant Natural := Base_Count + entryCount;
      begin
         if Total_Count > Max_Ceiling_Entries then
            sendReply (sender, DCA.Reply_Broker_Full, 0);
            return;
         end if;
         if Total_Count > 0 then
            candidate.Entries := new Ceiling_Entry_Array (1 .. Total_Count);
            candidate.Count := Total_Count;
            if appendMode and then existing.Entries /= null and then existing.Count > 0 then
               candidate.Entries (1 .. existing.Count) := existing.Entries (1 .. existing.Count);
               candidate.Home_Root := existing.Home_Root;
               candidate.Home_Root_Len := existing.Home_Root_Len;
            end if;
         end if;

         if entryCount > 0 then
            acquireClientMemory
              (sender, Unsigned_64 (entryCount * CuBit.File_Access.Wire_Entry_Bytes),
               False, grantAddr, grantOk);
            if not grantOk then
               Free_Ceiling (candidate);
               sendReply (sender, DCA.Reply_Broker_Denied, 0);
               return;
            end if;
            declare
               type Raw_Wire_Bytes is array (Positive range <>) of Unsigned_8;
               buf : Raw_Wire_Bytes
                 (1 .. entryCount * CuBit.File_Access.Wire_Entry_Bytes)
                 with Import, Address => grantAddr;
               snapshot : constant Raw_Wire_Bytes := buf;
            begin
               for Idx in 1 .. entryCount loop
                  declare
                     Base : constant Positive :=
                       (Idx - 1) * CuBit.File_Access.Wire_Entry_Bytes + 1;
                     Rights_Byte : constant Unsigned_8 := snapshot (Base);
                     Len : constant Natural :=
                       Natural (snapshot (Base + 1)) + 256 * Natural (snapshot (Base + 2));
                     Dst : Ceiling_Entry renames candidate.Entries (Base_Count + Idx);
                  begin
                     if not CuBit.File_Access.Valid_Rights (Rights_Byte)
                       or else Len > CuBit.File_Access.Maximum_Prefix_Bytes
                     then
                        decoded := False;
                        exit;
                     end if;
                     for Reserved in 3 .. 7 loop
                        if snapshot (Base + Reserved) /= 0 then
                           decoded := False;
                           exit;
                        end if;
                     end loop;
                     exit when not decoded;
                     Dst.Length := Len;
                     Dst.Rights := CuBit.File_Access.Rights_From_Wire (Rights_Byte);
                     for Offset in 1 .. Len loop
                        Dst.Prefix (Offset) := Character'Val (snapshot (Base + 7 + Offset));
                     end loop;
                     if not CuBit.File_Access.Valid_Path (Dst.Prefix (1 .. Len)) then
                        decoded := False;
                        exit;
                     end if;
                  end;
               end loop;
            end;
            returnClientMemory (returned);
            if not returned or else not decoded then
               Free_Ceiling (candidate);
               sendReply (sender, DCA.Reply_Broker_Invalid, 0);
               return;
            end if;
            if hasHomeRoot and then entryCount >= 1 then
               declare
                  HLen : Natural := candidate.Entries (1).Length;
               begin
                  if HLen > 1 and then candidate.Entries (1).Prefix (HLen) = '/' then
                     HLen := HLen - 1;
                  end if;
                  if HLen > 0
                    and then Fs_Home_Alias.Valid_Home_Root
                               (candidate.Entries (1).Prefix (1 .. HLen))
                  then
                     candidate.Home_Root := [others => ' '];
                     candidate.Home_Root (1 .. HLen) := candidate.Entries (1).Prefix (1 .. HLen);
                     candidate.Home_Root_Len := HLen;
                  end if;
               end;
            end if;
         end if;
      end;

      Domain_Ceilings.Set_Ceiling (domainCeilings, targetDomain, candidate, status);
      if status not in Domain_Ceilings.Inserted | Domain_Ceilings.Updated then
         Free_Ceiling (candidate);
         sendReply
           (sender,
            (if status = Domain_Ceilings.Table_Full
             then DCA.Reply_Broker_Full
             else DCA.Reply_Broker_Invalid),
            0);
         return;
      end if;
      --  Free the prior ceiling allocation now that the new ceiling is active.
      Free_Ceiling (existing);

      for profile of aclProfiles loop
         if profile.active and then profile.domain = targetDomain then
            bumpNamespace (profile.pid);
            releaseHandlesForOwner (profile.pid);
         end if;
      end loop;

      sendReply (sender, DCA.Reply_Broker_OK, 0);
   end handleSetDomainCeiling;

   procedure Decode_Admin_Target
     (sender : Process_ID; msg : Message; target : out DI.Domain_Identity; ok : out Boolean)
   is
      valid : Boolean;
   begin
      target := DI.No_Domain;
      ok := False;
      if not isAdmin (sender) then
         sendReply (sender, DCA.Reply_Broker_Denied, 0); return;
      end if;
      DCA.Decode_Domain_Target (DCI.Words_Of (msg), Natural (msg.tag.length), target, valid);
      if not valid or else not DCA.Is_Restricted_Domain (target) then
         sendReply (sender, DCA.Reply_Broker_Invalid, 0); return;
      end if;
      ok := True;
   end Decode_Admin_Target;

   procedure handleFreezeDomain (sender : Process_ID; msg : Message) is
      targetDomain : DI.Domain_Identity;
      ok           : Boolean;
      status       : Domain_Ceilings.Update_Result;
      use type Domain_Ceilings.Update_Result;
   begin
      Decode_Admin_Target (sender, msg, targetDomain, ok);
      if not ok then return; end if;
      Domain_Ceilings.Freeze (domainCeilings, targetDomain, status);
      if status not in Domain_Ceilings.Inserted | Domain_Ceilings.Updated then
         sendReply (sender, DCA.Reply_Broker_Full, 0); return;
      end if;
      for profile of aclProfiles loop
         if profile.active and then profile.domain = targetDomain then
            bumpNamespace (profile.pid);
            for slot in Handle_Slot loop
               if files (slot).active and then files (slot).ownerPID = profile.pid then
                  dropDelegation (slot);
               end if;
            end loop;
         end if;
      end loop;
      sendReply (sender, DCA.Reply_Broker_OK, 0);
   end handleFreezeDomain;

   procedure handleUnfreezeDomain (sender : Process_ID; msg : Message) is
      targetDomain : DI.Domain_Identity;
      ok, found    : Boolean;
   begin
      Decode_Admin_Target (sender, msg, targetDomain, ok);
      if not ok then return; end if;
      Domain_Ceilings.Unfreeze (domainCeilings, targetDomain, found);
      sendReply (sender, (if found then DCA.Reply_Broker_OK else DCA.Reply_Broker_Invalid), 0);
   end handleUnfreezeDomain;

   procedure handleRevokeDomain (sender : Process_ID; msg : Message) is
      targetDomain : DI.Domain_Identity;
      ok, removed  : Boolean;
      oldPolicy    : Dynamic_Ceiling := Empty_Dynamic_Ceiling;
      pragma Warnings (Off, removed);
   begin
      Decode_Admin_Target (sender, msg, targetDomain, ok);
      if not ok then return; end if;
      for i in aclProfiles'Range loop
         if aclProfiles (i).active and then aclProfiles (i).domain = targetDomain then
            declare
               targetPID : constant Process_ID := aclProfiles (i).pid;
            begin
               bumpNamespace (targetPID);
               releaseHandlesForOwner (targetPID);
               forgetWriteErrors (targetPID);
               releaseClientQueue (targetPID);
               Clear_ACL_Slot (i);
            end;
         end if;
      end loop;
      Domain_Ceilings.Revoke (domainCeilings, targetDomain, removed, oldPolicy);
      Free_Ceiling (oldPolicy);
      sendReply (sender, DCA.Reply_Broker_OK, 0);
   end handleRevokeDomain;

end Fs_Server.Access_Control;
