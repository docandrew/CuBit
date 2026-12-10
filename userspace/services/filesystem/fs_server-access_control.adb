with CuBit.Broker_Domains;
with CuBit.Domain_Control_IPC;
with Domain_Control_ABI;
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
   --  Per-process file ACL and Trust Domain ceiling infrastructure (CTX-001)
   ---------------------------------------------------------------------------
   MAX_ACL_ENTRIES : constant := CuBit.File_Access.Maximum_Entries;
   MAX_ACL_PROFILES : constant := 32;
   --  Room past the longest scope for a name respelled with a longer
   --  volume name ("@system" is 7 bytes; Volume_Lists names up to 48).
   Volume_Lists_Spare : constant := Volume_List.Maximum_Name_Bytes;

   type ACLProfile is record
      pid    : Process_ID := No_Process;
      domain : DI.Domain_Identity := DI.No_Domain;
      active : Boolean   := False;
      policy : CuBit.File_Access.Policy;
   end record;

   aclProfiles : array (0 .. MAX_ACL_PROFILES - 1) of ACLProfile;

   function Empty_FS_Policy return CuBit.File_Access.Policy is
      Empty : CuBit.File_Access.Policy;
   begin
      CuBit.File_Access.Clear (Empty);
      return Empty;
   end Empty_FS_Policy;

   package Domain_Ceilings is new CuBit.Broker_Domains
     (Ceiling        => CuBit.File_Access.Policy,
      Empty_Ceiling  => Empty_FS_Policy,
      Max_Partitions => 32);

   domainCeilings : Domain_Ceilings.Table;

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
      pol       : CuBit.File_Access.Policy;
   begin
      Domain_Ceilings.Lookup_Active (domainCeilings, domain, permitted, isSystem, pol);
      if not permitted then
         return False;
      elsif isSystem then
         return True;
      end if;
      return policyAllows (pol, path, rights);
   end domainCeilingAllows;

   function domainCeilingEncloses
     (domain : DI.Domain_Identity;
      path   : String) return Boolean
   is
      permitted : Boolean;
      isSystem  : Boolean;
      pol       : CuBit.File_Access.Policy;
   begin
      Domain_Ceilings.Lookup_Active (domainCeilings, domain, permitted, isSystem, pol);
      if not permitted then
         return False;
      elsif isSystem then
         return True;
      end if;
      return policyEncloses (pol, path);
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
      candidate     : CuBit.File_Access.Policy;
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
         CuBit.File_Access.Allow_All_For_Bootstrap (candidate);
      else
         declare
            buf : CuBit.File_Access.Wire_Bytes (1 .. entryCount * CuBit.File_Access.Wire_Entry_Bytes)
              with Import, Address => grantAddr;
            snapshot : constant CuBit.File_Access.Wire_Bytes := buf;
         begin
            CuBit.File_Access.Decode (snapshot, candidate, decoded);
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
      if not aclProfiles (slotIdx).active or else
         aclProfiles (slotIdx).pid /= targetPID
      then
         aclProfiles (slotIdx).domain := DI.No_Domain;
      end if;
      aclProfiles (slotIdx).pid := targetPID;
      aclProfiles (slotIdx).policy := candidate;
      aclProfiles (slotIdx).active := True;
      debugPrint ("FS Server: ACL set for PID" & LF);
      sendReply (sender, REPLY_OK, 0);
   end handleSetACL;

   --  Handle OP_REVOKE_ACL
   --  words(0) = target PID
   procedure handleRevokeACL (sender : Process_ID; msg : Message) is
      targetPID : constant Process_ID := From_Word (msg.words (0));
   begin
      if not isAdmin (sender) then
         sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      end if;
      bumpNamespace (targetPID);

      for i in aclProfiles'Range loop
         if aclProfiles (i).active and then
            aclProfiles (i).pid = targetPID
         then
            aclProfiles (i).active := False;
            aclProfiles (i).pid    := No_Process;
            aclProfiles (i).domain := DI.No_Domain;
            CuBit.File_Access.Clear (aclProfiles (i).policy);
         end if;
      end loop;

      releaseHandlesForOwner (targetPID);

      sendReply (sender, REPLY_OK, 0);
   end handleRevokeACL;

   procedure handleReleaseOwner (sender : Process_ID; msg : Message) is
      targetPID : constant Process_ID := From_Word (msg.words (0));
   begin
      if not isAdmin (sender) then
         sendReply (sender, REPLY_ACCESS_DENIED, 0);
         return;
      elsif msg.tag.length /= 1 or else targetPID = No_Process then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;
      declare
         held : Natural := 0;
      begin
         for f of files loop
            if f.active and then f.ownerPID = targetPID then
               held := held + 1;
            end if;
         end loop;
         if held > 0 or else queueOf (targetPID) /= No_Client_Queue then
            debugPrint ("FS: released exited process" & targetPID'Image & ":" &
                        held'Image & " handles" &
                        (if queueOf (targetPID) /= No_Client_Queue then ", its queue"
                         else "") & LF);
         end if;
      end;
      releaseHandlesForOwner (targetPID);
      forgetWriteErrors (targetPID);
      releaseClientQueue (targetPID);
      for i in aclProfiles'Range loop
         if aclProfiles (i).active and then aclProfiles (i).pid = targetPID then
            aclProfiles (i).active := False;
            aclProfiles (i).pid    := No_Process;
            aclProfiles (i).domain := DI.No_Domain;
            CuBit.File_Access.Clear (aclProfiles (i).policy);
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
   begin
      wire := [others => 0];
      count := 0;
      if ownerDomainFrozen (owner) then
         return;
      end if;
      for profile of aclProfiles loop
         if profile.active and then profile.pid = owner then
            CuBit.File_Access.Encode (profile.policy, wire, count);
            exit;
         end if;
      end loop;
   end scopesOf;

   procedure handleListScopes (owner : Process_ID; rangeBytes : Unsigned_64) is
      package FA renames CuBit.File_Access;
      wire : FA.Wire_Bytes (1 .. FA.Maximum_Entries * FA.Wire_Entry_Bytes);
      count : Natural;
   begin
      scopesOf (owner, wire, count);
      if Unsigned_64 (count) * FA.Wire_Entry_Bytes > rangeBytes then
         sendReply (owner, REPLY_NO_SPACE, Unsigned_64 (count));
         return;
      end if;
      if count > 0 then
         declare
            target : FA.Wire_Bytes (1 .. count * FA.Wire_Entry_Bytes)
              with Import, Address => curArena;
         begin
            target := wire (1 .. count * FA.Wire_Entry_Bytes);
         end;
      end if;
      sendReply (owner, REPLY_OK, Unsigned_64 (count));
   end handleListScopes;

   procedure handleSetDomainCeiling (sender : Process_ID; msg : Message) is
      targetDomain  : constant DI.Domain_Identity := DI.From_Word (msg.words (0));
      entryCountRaw : constant Unsigned_64 := msg.words (1);
      entryCount    : Natural := 0;
      grantAddr     : System.Address := System.Null_Address;
      grantOk       : Boolean := False;
      returned      : Boolean := False;
      candidate     : CuBit.File_Access.Policy;
      decoded       : Boolean := False;
      status        : Domain_Ceilings.Update_Result;
      use type Domain_Ceilings.Update_Result;
   begin
      if not isAdmin (sender) then
         sendReply (sender, DCA.Reply_Broker_Denied, 0);
         return;
      end if;
      if msg.tag.length < 2 or else
         not DCA.Is_Restricted_Domain (targetDomain) or else
         entryCountRaw > Unsigned_64 (MAX_ACL_ENTRIES)
      then
         sendReply (sender, DCA.Reply_Broker_Invalid, 0);
         return;
      end if;

      entryCount := Natural (entryCountRaw);
      CuBit.File_Access.Clear (candidate);

      if entryCount > 0 then
         acquireClientMemory
           (sender, Unsigned_64 (entryCount * CuBit.File_Access.Wire_Entry_Bytes),
            False, grantAddr, grantOk);
         if not grantOk then
            sendReply (sender, DCA.Reply_Broker_Denied, 0);
            return;
         end if;
         declare
            buf : CuBit.File_Access.Wire_Bytes
              (1 .. entryCount * CuBit.File_Access.Wire_Entry_Bytes)
              with Import, Address => grantAddr;
            snapshot : constant CuBit.File_Access.Wire_Bytes := buf;
         begin
            CuBit.File_Access.Decode (snapshot, candidate, decoded);
         end;
         returnClientMemory (returned);
         if not returned or else not decoded then
            sendReply (sender, DCA.Reply_Broker_Invalid, 0);
            return;
         end if;
      end if;

      Domain_Ceilings.Set_Ceiling (domainCeilings, targetDomain, candidate, status);
      if status not in Domain_Ceilings.Inserted | Domain_Ceilings.Updated then
         sendReply
           (sender,
            (if status = Domain_Ceilings.Table_Full
             then DCA.Reply_Broker_Full
             else DCA.Reply_Broker_Invalid),
            0);
         return;
      end if;

      for profile of aclProfiles loop
         if profile.active and then profile.domain = targetDomain then
            bumpNamespace (profile.pid);
            releaseHandlesForOwner (profile.pid);
         end if;
      end loop;

      sendReply (sender, DCA.Reply_Broker_OK, 0);
   end handleSetDomainCeiling;

   procedure handleFreezeDomain (sender : Process_ID; msg : Message) is
      targetDomain : DI.Domain_Identity;
      valid        : Boolean;
      status       : Domain_Ceilings.Update_Result;
      use type Domain_Ceilings.Update_Result;
   begin
      if not isAdmin (sender) then
         sendReply (sender, DCA.Reply_Broker_Denied, 0);
         return;
      end if;
      DCA.Decode_Domain_Target (DCI.Words_Of (msg), Natural (msg.tag.length), targetDomain, valid);
      if not valid or else not DCA.Is_Restricted_Domain (targetDomain) then
         sendReply (sender, DCA.Reply_Broker_Invalid, 0);
         return;
      end if;

      Domain_Ceilings.Freeze (domainCeilings, targetDomain, status);
      if status not in Domain_Ceilings.Inserted | Domain_Ceilings.Updated then
         sendReply (sender, DCA.Reply_Broker_Full, 0);
         return;
      end if;

      for profile of aclProfiles loop
         if profile.active and then profile.domain = targetDomain then
            bumpNamespace (profile.pid);
            for slot in Handle_Slot loop
               if files (slot).active and then
                  files (slot).ownerPID = profile.pid
               then
                  dropDelegation (slot);
               end if;
            end loop;
         end if;
      end loop;

      sendReply (sender, DCA.Reply_Broker_OK, 0);
   end handleFreezeDomain;

   procedure handleUnfreezeDomain (sender : Process_ID; msg : Message) is
      targetDomain : DI.Domain_Identity;
      valid        : Boolean;
      found        : Boolean;
   begin
      if not isAdmin (sender) then
         sendReply (sender, DCA.Reply_Broker_Denied, 0);
         return;
      end if;
      DCA.Decode_Domain_Target (DCI.Words_Of (msg), Natural (msg.tag.length), targetDomain, valid);
      if not valid or else not DCA.Is_Restricted_Domain (targetDomain) then
         sendReply (sender, DCA.Reply_Broker_Invalid, 0);
         return;
      end if;

      Domain_Ceilings.Unfreeze (domainCeilings, targetDomain, found);
      sendReply
        (sender,
         (if found then DCA.Reply_Broker_OK else DCA.Reply_Broker_Invalid),
         0);
   end handleUnfreezeDomain;

   procedure handleRevokeDomain (sender : Process_ID; msg : Message) is
      targetDomain : DI.Domain_Identity;
      valid        : Boolean;
      removed      : Boolean;
      oldPolicy    : CuBit.File_Access.Policy;
      pragma Warnings (Off, removed);
      pragma Warnings (Off, oldPolicy);
   begin
      if not isAdmin (sender) then
         sendReply (sender, DCA.Reply_Broker_Denied, 0);
         return;
      end if;
      DCA.Decode_Domain_Target (DCI.Words_Of (msg), Natural (msg.tag.length), targetDomain, valid);
      if not valid or else not DCA.Is_Restricted_Domain (targetDomain) then
         sendReply (sender, DCA.Reply_Broker_Invalid, 0);
         return;
      end if;

      for i in aclProfiles'Range loop
         if aclProfiles (i).active and then
            aclProfiles (i).domain = targetDomain
         then
            declare
               targetPID : constant Process_ID := aclProfiles (i).pid;
            begin
               bumpNamespace (targetPID);
               releaseHandlesForOwner (targetPID);
               forgetWriteErrors (targetPID);
               releaseClientQueue (targetPID);
               aclProfiles (i).active := False;
               aclProfiles (i).pid    := No_Process;
               aclProfiles (i).domain := DI.No_Domain;
               CuBit.File_Access.Clear (aclProfiles (i).policy);
            end;
         end if;
      end loop;

      Domain_Ceilings.Revoke (domainCeilings, targetDomain, removed, oldPolicy);
      sendReply (sender, DCA.Reply_Broker_OK, 0);
   end handleRevokeDomain;

end Fs_Server.Access_Control;
