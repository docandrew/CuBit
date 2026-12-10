pragma Ada_2022;
------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Userspace Config Store Service
--
--  Hierarchical key-value store with capability-gated, per-app isolated
--  access. Follows the same IPC loop + ACL pattern as the FS server.
--
--  Capability slots:
--    7 = CAP_NOTIFICATION for DRIVER_CONFIG registration
--   15 = CAP_ENDPOINT to devmgr (for OP_READY signal)
------------------------------------------------------------------------------
with CuBit.Console_Route;
with Interfaces; use Interfaces;
with System;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Process_Events;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with CuBit.Handles.IPC;
with Startup;
with CuBit.Config_Inspection;
with Config_Authority;
with Config_Authority_Wire;
with Config_Store;
with CCL.Setting_Kinds;
with CCL.Setting_Secrets;
with CCL.Setting_Codecs.Checks;
with CuBit.Config_Protocol;
with Config_Typed_Service;
with Config_Worker_Startup;
with Config_Object_Messages;
with CuBit.Process_IDs.Text;
with CuBit.Refusal_Notes;
with CuBit.Broker_Domains;
with CuBit.Domain_Control_IPC;
with Domain_Control_ABI;
with Domain_Identities;

procedure main is
   use ASCII;
   package DCA renames Domain_Control_ABI;
   package DCI renames CuBit.Domain_Control_IPC;
   package DI renames Domain_Identities;

   --  IPC operation labels
   OP_SET_ACL       : constant Unsigned_32 := 16#0080#;
   OP_REVOKE_ACL    : constant Unsigned_32 := 16#0081#;
   REPLY_OK            : constant Unsigned_32 := 16#F000#;
   REPLY_ERR           : constant Unsigned_32 := 16#F001#;
   REPLY_ACCESS_DENIED : constant Unsigned_32 := 16#F007#;

   PAGE_SIZE : constant := 4096;

   MAX_KEY_LEN : constant := Config_Store.Maximum_Key;
   store : Config_Store.State;

   ---------------------------------------------------------------------------
   --  Per-process ACL infrastructure (same pattern as FS server)
   ---------------------------------------------------------------------------

   ACL_READ : constant Config_Authority.Operation := Config_Authority.Read_Config;
   ACL_WRITE : constant Config_Authority.Operation := Config_Authority.Write_Config;
   Authorities : Config_Authority.Authority_State;
   Typed_Objects : Config_Typed_Service.State;

   ---------------------------------------------------------------------------
   --  Trust Domain broker_partitioned isolation (CTX-001)
   ---------------------------------------------------------------------------
   type Config_Domain_Meta is record
      Isolated_RW     : Boolean            := False;
      Allow_System_RO : Boolean            := False;
      Root_Domain     : DI.Domain_Identity := DI.No_Domain;
   end record;

   Empty_Config_Domain_Meta : constant Config_Domain_Meta := (others => <>);

   package Config_Domain_Partitions is new CuBit.Broker_Domains
     (Ceiling        => Config_Domain_Meta,
      Empty_Ceiling  => Empty_Config_Domain_Meta,
      Max_Partitions => 64);

   Domain_Policies : Config_Domain_Partitions.Table;

   Max_Domain_KV_Entries : constant := 256;
   subtype Domain_KV_Slot is Positive range 1 .. Max_Domain_KV_Entries;

   type Domain_KV_Entry is record
      Used   : Boolean := False;
      Domain : DI.Domain_Identity := DI.No_Domain;
      Key    : Config_Store.Key_Text;
      Value  : Config_Store.Value_Text;
   end record;

   Domain_KV : array (Domain_KV_Slot) of Domain_KV_Entry;

   Max_Tracked_Processes : constant := 64;
   type Process_Domain_Entry is record
      Used   : Boolean := False;
      PID    : Process_ID := No_Process;
      Domain : DI.Domain_Identity := DI.No_Domain;
   end record;
   Process_Domains : array (1 .. Max_Tracked_Processes) of Process_Domain_Entry;

   procedure Note_Sender_Domain
     (Sender : Process_ID;
      Domain : DI.Domain_Identity)
   is
      Free_Slot : Natural := 0;
   begin
      if Sender = No_Process or else
         Domain = DI.No_Domain or else
         Domain = DI.System_Domain
      then
         return;
      end if;
      for I in Process_Domains'Range loop
         if Process_Domains (I).Used and then Process_Domains (I).PID = Sender then
            Process_Domains (I).Domain := Domain;
            return;
         elsif not Process_Domains (I).Used and then Free_Slot = 0 then
            Free_Slot := I;
         end if;
      end loop;
      if Free_Slot /= 0 then
         Process_Domains (Free_Slot) :=
           (Used => True, PID => Sender, Domain => Domain);
      end if;
   end Note_Sender_Domain;

   procedure Domain_KV_Read
     (Domain : DI.Domain_Identity;
      Key    : String;
      Value  : out Config_Store.Value_Text;
      Found  : out Boolean)
   is
   begin
      Value := (others => <>);
      Found := False;
      if Key'Length = 0 or else Key'Length > Config_Store.Maximum_Key then
         return;
      end if;
      for I in Domain_KV_Slot loop
         if Domain_KV (I).Used and then
            Domain_KV (I).Domain = Domain and then
            Domain_KV (I).Key.Length = Key'Length and then
            Domain_KV (I).Key.Data (1 .. Key'Length) = Key
         then
            Value := Domain_KV (I).Value;
            Found := True;
            return;
         end if;
      end loop;
   end Domain_KV_Read;

   procedure Domain_KV_Put
     (Domain : DI.Domain_Identity;
      Key    : String;
      Value  : String;
      Result : out Config_Store.Update_Result)
   is
      Free_Slot : Natural := 0;
   begin
      if Key'Length = 0 or else Key'Length > Config_Store.Maximum_Key or else
         Value'Length > Config_Store.Maximum_Value
      then
         Result := Config_Store.Invalid_Request;
         return;
      end if;
      for I in Domain_KV_Slot loop
         if Domain_KV (I).Used and then
            Domain_KV (I).Domain = Domain and then
            Domain_KV (I).Key.Length = Key'Length and then
            Domain_KV (I).Key.Data (1 .. Key'Length) = Key
         then
            Domain_KV (I).Value := (others => <>);
            Domain_KV (I).Value.Length := Value'Length;
            if Value'Length > 0 then
               Domain_KV (I).Value.Data (1 .. Value'Length) := Value;
            end if;
            Result := Config_Store.Stored;
            return;
         elsif not Domain_KV (I).Used and then Free_Slot = 0 then
            Free_Slot := I;
         end if;
      end loop;
      if Free_Slot = 0 then
         Result := Config_Store.Capacity_Exceeded;
         return;
      end if;
      Domain_KV (Free_Slot) := (others => <>);
      Domain_KV (Free_Slot).Used := True;
      Domain_KV (Free_Slot).Domain := Domain;
      Domain_KV (Free_Slot).Key.Length := Key'Length;
      Domain_KV (Free_Slot).Key.Data (1 .. Key'Length) := Key;
      Domain_KV (Free_Slot).Value.Length := Value'Length;
      if Value'Length > 0 then
         Domain_KV (Free_Slot).Value.Data (1 .. Value'Length) := Value;
      end if;
      Result := Config_Store.Stored;
   end Domain_KV_Put;

   procedure Domain_KV_Remove
     (Domain  : DI.Domain_Identity;
      Key     : String;
      Removed : out Boolean)
   is
   begin
      Removed := False;
      if Key'Length = 0 or else Key'Length > Config_Store.Maximum_Key then
         return;
      end if;
      for I in Domain_KV_Slot loop
         if Domain_KV (I).Used and then
            Domain_KV (I).Domain = Domain and then
            Domain_KV (I).Key.Length = Key'Length and then
            Domain_KV (I).Key.Data (1 .. Key'Length) = Key
         then
            Domain_KV (I) := (others => <>);
            Removed := True;
            return;
         end if;
      end loop;
   end Domain_KV_Remove;

   function Domain_KV_Contains
     (Domain : DI.Domain_Identity;
      Key    : String) return Boolean
   is
   begin
      for I in Domain_KV_Slot loop
         if Domain_KV (I).Used and then
            Domain_KV (I).Domain = Domain and then
            Domain_KV (I).Key.Length = Key'Length and then
            Domain_KV (I).Key.Data (1 .. Key'Length) = Key
         then
            return True;
         end if;
      end loop;
      return False;
   end Domain_KV_Contains;

   --  Resolve administrative roles on each check. These operations are
   --  control-plane traffic, and a live registry lookup avoids turning a
   --  cached raw PID into authority if its original process dies.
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

   --  Check if sender has access rights for the given key
   function checkAccess
     (sender : Process_ID;
      key    : String;
      rights : Config_Authority.Operation) return Boolean
   is
      use type Config_Authority.Operation;
   begin
      --  devmgr and procmgr may seed and manage settings, but read no
      --  secret: a Secret setting is read only through a scope naming it.
      if isAdmin (sender) and then
        not (rights = ACL_READ and then CCL.Setting_Secrets.Is_Secret (key))
      then
         return True;
      end if;

      if key'Length >= 11 and then key (key'First .. key'First + 10) = "clock.boot-"
        and then rights = ACL_WRITE
      then
         return False;
      end if;

      return Config_Authority.Allows (Authorities, sender, key, rights);
   end checkAccess;

   --  A request refused for want of a scope, logged once per process, key
   --  and operation (CAP-003): a key read or written outside the caller's
   --  declared Config scopes was silently taken as the default before.
   procedure Report_Refusal (Sender : Process_ID; Operation, Key, Why : String) is
      Who : constant String := CuBit.Process_IDs.Text.Image (Sender);
   begin
      CuBit.Refusal_Notes.Warn_Once
        ("config", Who & " " & Operation & " " & Key,
         "process " & Who & " " & Operation & " of """ & Key & """: " & Why);
   end Report_Refusal;

   No_Scope : constant String := "no config scope in its manifest covers it";

   --  Send a reply with the given label and word0 value
   procedure sendReply
     (dest   : Process_ID;
      label  : Unsigned_32;
      word0  : Unsigned_64)
   is
      replyMsg : Message;
      ignore   : Unsigned_64;
   begin
      replyMsg.tag := (label  => label,
                       length => 1,
                       protocol  => 0, ipc => <>,
                       reserved  => 0);
      replyMsg.words := [0 => word0, others => 0];
      ignore := reply (dest, replyMsg);
   end sendReply;

   ---------------------------------------------------------------------------
   --  Handle OP_SET_ACL using a checked Config grant reference
   --  words(0) = target PID
   --  words(1) = entry count (0 = wildcard full access)
   --  words(2..3) = grant slot and generation (zero when count = 0)
   ---------------------------------------------------------------------------
   procedure handleSetACL (sender : Process_ID; msg : Message) is
      use type Config_Authority.Install_Result;
      Candidate : Config_Authority.Rule_Set;
      Result : Config_Authority.Install_Result;
      Accepted, Acquired : Boolean;
      Mem : CuBit.Handles.Memory_Objects.Memory;
      Address : System.Address;
      Mapped_Bytes : Unsigned_64;
      Count : Natural;
   begin
      if not isAdmin (sender) then
         sendReply (sender, REPLY_ACCESS_DENIED, 0); return;
      end if;
      if msg.tag.length /= 4 or else From_Word (msg.words (0)) = No_Process or else
        msg.words (0) = Unsigned_64'Last or else
        msg.words (1) > Config_Authority.Maximum_Rules
      then sendReply (sender, REPLY_ERR, 0); return; end if;
      Count := Natural (msg.words (1));
      if Count = 0 then
         if msg.words (2) /= 0 or msg.words (3) /= 0 then
            sendReply (sender, REPLY_ERR, 0); return;
         end if;
         Config_Authority.Append (Candidate, "", Config_Authority.Read_Write, Accepted);
      else
         CuBit.Memory_Loans.Map_Offered
           (sender, Unsigned_64 (Count * Config_Authority_Wire.Entry_Bytes),
            Writable => False, Mem => Mem, Base => Address,
            Mapped_Bytes => Mapped_Bytes, OK => Acquired);
         if not Acquired then sendReply (sender, REPLY_ERR, 0); return; end if;
         declare
            Shared : String (1 .. Count * Config_Authority_Wire.Entry_Bytes)
              with Import, Address => Address;
            -- Snapshot once; subsequent authorization never rereads client bytes.
            Data : constant String := Shared;
         begin
            CuBit.Memory_Loans.Close_Mapped (Mem);
            Config_Authority_Wire.Decode (Data, Candidate, Accepted);
            if not Accepted then sendReply (sender, REPLY_ERR, 0); return; end if;
         end;
      end if;
      Config_Authority.Install (Authorities, From_Word (msg.words (0)), Candidate, Result);
      if Result = Config_Authority.Installed then
         debugPrint ("Config: ACL set for PID" & LF);
         sendReply (sender, REPLY_OK, 0);
      else sendReply (sender, REPLY_ERR, 0);
      end if;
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

      if msg.tag.length /= 1 then sendReply (sender, REPLY_ERR, 0); return; end if;
      Config_Authority.Revoke (Authorities, targetPID);
      Config_Typed_Service.Revoke_Subject (Typed_Objects, targetPID);
      for I in Process_Domains'Range loop
         if Process_Domains (I).Used and then Process_Domains (I).PID = targetPID then
            Process_Domains (I) := (others => <>);
         end if;
      end loop;

      sendReply (sender, REPLY_OK, 0);
   end handleRevokeACL;

   procedure handleDomainControl (sender : Process_ID; msg : Message) is
      use type Config_Domain_Partitions.Update_Result;
   begin
      if not isAdmin (sender) then
         sendReply (sender, DCA.Reply_Broker_Denied, 0);
         return;
      end if;

      case msg.tag.label is
         when DCA.Op_Set_Domain_Ceiling =>
            declare
               spec       : DCA.Config_Ceiling_Spec;
               valid      : Boolean;
               found      : Boolean;
               configured : Boolean;
               frozen     : Boolean;
               meta       : Config_Domain_Meta;
               status     : Config_Domain_Partitions.Update_Result;
               pragma Warnings (Off, configured);
               pragma Warnings (Off, frozen);
            begin
               DCA.Decode_Config_Ceiling
                 (DCI.Words_Of (msg), Natural (msg.tag.length), spec, valid);
               if not valid then
                  sendReply (sender, DCA.Reply_Broker_Invalid, 0);
                  return;
               end if;
               Config_Domain_Partitions.Lookup_Stored
                 (Domain_Policies, spec.Domain, found, configured, frozen, meta);
               if not found then
                  meta := Empty_Config_Domain_Meta;
               end if;
               meta.Isolated_RW := spec.Isolated_RW;
               meta.Allow_System_RO := spec.Allow_System_RO;
               if spec.Has_Parent then
                  meta.Root_Domain := spec.Parent_Domain;
               end if;
               Config_Domain_Partitions.Set_Ceiling (Domain_Policies, spec.Domain, meta, status);
               if status in Config_Domain_Partitions.Inserted | Config_Domain_Partitions.Updated then
                  sendReply (sender, DCA.Reply_Broker_OK, 0);
               elsif status = Config_Domain_Partitions.Table_Full then
                  sendReply (sender, DCA.Reply_Broker_Full, 0);
               else
                  sendReply (sender, DCA.Reply_Broker_Invalid, 0);
               end if;
            end;

         when DCA.Op_Freeze_Domain =>
            declare
               targetDomain : DI.Domain_Identity;
               valid        : Boolean;
               status       : Config_Domain_Partitions.Update_Result;
            begin
               DCA.Decode_Domain_Target
                 (DCI.Words_Of (msg), Natural (msg.tag.length), targetDomain, valid);
               if not valid or else not DCA.Is_Restricted_Domain (targetDomain) then
                  sendReply (sender, DCA.Reply_Broker_Invalid, 0);
                  return;
               end if;
               Config_Domain_Partitions.Freeze (Domain_Policies, targetDomain, status);
               sendReply
                 (sender,
                  (if status in Config_Domain_Partitions.Inserted | Config_Domain_Partitions.Updated
                   then DCA.Reply_Broker_OK
                   else DCA.Reply_Broker_Full),
                  0);
            end;

         when DCA.Op_Unfreeze_Domain =>
            declare
               targetDomain : DI.Domain_Identity;
               valid        : Boolean;
               found        : Boolean;
            begin
               DCA.Decode_Domain_Target
                 (DCI.Words_Of (msg), Natural (msg.tag.length), targetDomain, valid);
               if not valid or else not DCA.Is_Restricted_Domain (targetDomain) then
                  sendReply (sender, DCA.Reply_Broker_Invalid, 0);
                  return;
               end if;
               Config_Domain_Partitions.Unfreeze (Domain_Policies, targetDomain, found);
               sendReply
                 (sender,
                  (if found then DCA.Reply_Broker_OK else DCA.Reply_Broker_Invalid),
                  0);
            end;

         when DCA.Op_Revoke_Domain =>
            declare
               targetDomain : DI.Domain_Identity;
               valid        : Boolean;
               removed      : Boolean;
               oldMeta      : Config_Domain_Meta;
               pragma Warnings (Off, removed);
               pragma Warnings (Off, oldMeta);
            begin
               DCA.Decode_Domain_Target
                 (DCI.Words_Of (msg), Natural (msg.tag.length), targetDomain, valid);
               if not valid or else not DCA.Is_Restricted_Domain (targetDomain) then
                  sendReply (sender, DCA.Reply_Broker_Invalid, 0);
                  return;
               end if;
               for I in Domain_KV_Slot loop
                  if Domain_KV (I).Used and then Domain_KV (I).Domain = targetDomain then
                     Domain_KV (I) := (others => <>);
                  end if;
               end loop;
               for I in Process_Domains'Range loop
                  if Process_Domains (I).Used and then
                     Process_Domains (I).Domain = targetDomain
                  then
                     Config_Authority.Revoke (Authorities, Process_Domains (I).PID);
                     Config_Typed_Service.Revoke_Subject (Typed_Objects, Process_Domains (I).PID);
                     Process_Domains (I) := (others => <>);
                  end if;
               end loop;
               Config_Domain_Partitions.Revoke (Domain_Policies, targetDomain, removed, oldMeta);
               sendReply (sender, DCA.Reply_Broker_OK, 0);
            end;

         when others =>
            sendReply (sender, DCA.Reply_Broker_Invalid, 0);
      end case;
   end handleDomainControl;

   ---------------------------------------------------------------------------
   --  KV store helpers
   ---------------------------------------------------------------------------

   --  Check if key starts with "system/" prefix (7 chars)
   function isSystemKey (key : String) return Boolean is
   begin
      if key'Length < 7 then
         return False;
      end if;
      return key (key'First)     = 's' and then
             key (key'First + 1) = 'y' and then
             key (key'First + 2) = 's' and then
             key (key'First + 3) = 't' and then
             key (key'First + 4) = 'e' and then
             key (key'First + 5) = 'm' and then
             key (key'First + 6) = '/';
   end isSystemKey;

   --  Inspector protocol: bounded owned text over offered CAP_MEMORY page.
   --  words = (0, 0, key length, context).
   procedure handleInspection (sender : Process_ID; msg : Message) is
      use CuBit.Config_Inspection;
      Mem : CuBit.Handles.Memory_Objects.Memory;
      Address : System.Address;
      Mapped_Bytes : Unsigned_64;
      Acquired : Boolean;
      Result : Status := OK;
      Output : Text;
      Key_Length : Natural;
      Stored_Value : Config_Store.Value_Text;
      Found : Boolean;
      procedure Respond (Value : Status; Length : Natural := 0) is
      begin
         sendReply (sender, Status'Enum_Rep (Value), Unsigned_64 (Length));
      end Respond;
   begin
      if msg.tag.length /= 4 or else
        msg.words (3) /= Unsigned_64 (Machine_Context)
      then Respond (Invalid_Request); return; end if;
      declare
         Dom_Perm : Boolean;
         Dom_Sys  : Boolean;
         Meta     : Config_Domain_Meta;
      begin
         Config_Domain_Partitions.Lookup_Active
           (Domain_Policies, msg.senderDomain, Dom_Perm, Dom_Sys, Meta);
         if not Dom_Perm or else (not Dom_Sys and then not Meta.Allow_System_RO) then
            Respond (Denied);
            return;
         end if;
      end;
      if msg.tag.label = Operation'Enum_Rep (Probe) then
         -- A global inspector must have an explicit wildcard read grant.
         Respond ((if checkAccess (sender, "", ACL_READ) then OK else Denied));
         return;
      end if;
      if msg.words (2) > MAX_KEY_LEN then
         Respond (Invalid_Request); return;
      end if;
      Key_Length := Natural (msg.words (2));
      if msg.tag.label = Operation'Enum_Rep (Read_Value) and Key_Length = 0 then
         Respond (Invalid_Request); return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (sender, PAGE_SIZE, Writable => True,
         Mem => Mem, Base => Address, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired then Respond (Invalid_Request); return; end if;
      declare
         Is_System_Domain : constant Boolean :=
           msg.senderDomain = DI.No_Domain or else msg.senderDomain = DI.System_Domain;
         Buffer : String (1 .. PAGE_SIZE) with Import, Address => Address;
         Key : constant String := Buffer (1 .. Key_Length);
      begin
         if msg.tag.label = Operation'Enum_Rep (Read_Value)
           and then CCL.Setting_Secrets.Is_Secret (Key)
         then
            if Is_System_Domain
              and then not checkAccess (sender, Key, ACL_READ)
              and then checkAccess (sender, "", ACL_READ)
            then
               --  A System global inspector learns only whether a secret is there.
               Config_Store.Read (store, Key, Stored_Value, Found);
               Result := (if Found then Secret else Missing);
            elsif not Is_System_Domain or else not checkAccess (sender, Key, ACL_READ) then
               Result := Denied;
            else
               Config_Store.Read (store, Key, Stored_Value, Found);
               if not Found then Result := Missing;
               elsif Stored_Value.Length > Maximum_Text then Result := Too_Large;
               else
                  Output.Length := Stored_Value.Length;
                  Output.Data (1 .. Output.Length) :=
                    Stored_Value.Data (1 .. Output.Length);
               end if;
            end if;
         elsif not checkAccess (sender, Key, ACL_READ) then
            Result := Denied;
            Report_Refusal
              (sender, (if msg.tag.label = Operation'Enum_Rep (Read_Value) then "read" else "list"),
               Key, No_Scope);
         elsif msg.tag.label = Operation'Enum_Rep (Read_Value) then
            Config_Store.Read (store, Key, Stored_Value, Found);
            if not Found then Result := Missing;
            elsif Stored_Value.Length > Maximum_Text then Result := Too_Large;
            else
               Output.Length := Stored_Value.Length;
               Output.Data (1 .. Output.Length) :=
                 Stored_Value.Data (1 .. Output.Length);
            end if;
         else
            for I in Config_Store.Slot loop
               declare
                  Item : constant Config_Store.Key_Text := Config_Store.Key_At (store, I);
               begin
                  if Item.Length > 0 and then Contains (Key, Item.Data (1 .. Item.Length))
                    and then (if CCL.Setting_Secrets.Is_Secret (Item.Data (1 .. Item.Length))
                              then Is_System_Domain
                                and then (checkAccess (sender, Item.Data (1 .. Item.Length), ACL_READ)
                                          or else checkAccess (sender, "", ACL_READ))
                              else checkAccess (sender, Item.Data (1 .. Item.Length), ACL_READ))
                  then
                     if Item.Length + 1 > Maximum_Text - Output.Length then
                        Result := Too_Large; exit;
                     end if;
                     Output.Data (Output.Length + 1 .. Output.Length + Item.Length) :=
                       Item.Data (1 .. Item.Length);
                     Output.Length := Output.Length + Item.Length + 1;
                     Output.Data (Output.Length) := ASCII.LF;
                  end if;
               end;
            end loop;
         end if;
         if Result = OK then Buffer (1 .. Output.Length) := Output.Data (1 .. Output.Length); end if;
      end;
      CuBit.Memory_Loans.Close_Mapped (Mem);
      Respond (Result, (if Result = OK then Output.Length else 0));
   end handleInspection;

   -- All data messages carry an offered CAP_MEMORY buffer.
   procedure Handle_Data
     (Sender : Process_ID; Msg : Message; Op : CuBit.Config_Protocol.Operation)
   is
      use CuBit.Config_Protocol;
      use type Config_Store.Update_Result;
      Bounds : Request_Bounds;
      Valid, Acquired : Boolean;
      Mem : CuBit.Handles.Memory_Objects.Memory;
      Address : System.Address;
      Mapped_Bytes : Unsigned_64;
      Input : String (1 .. Maximum_Key + Maximum_Value);
      Output : String (1 .. Maximum_Value) := [others => ASCII.NUL];
      Output_Length, Count : Natural := 0;
      Stored_Value : Config_Store.Value_Text;
      Found : Boolean;
      Update : Config_Store.Update_Result;
      Status : Unsigned_32 := REPLY_OK;
      Writes_Output : constant Boolean := Op in Get_Value | List_Keys;
   begin
      Decode (Op, Natural (Msg.tag.length), Msg.words (2), Msg.words (3), Bounds, Valid);
      if not Valid then
         sendReply (Sender, REPLY_ERR, 0); return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (Sender, Unsigned_64 (Bounds.Mapping_Bytes),
         Writable => Writes_Output, Mem => Mem, Base => Address,
         Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired then sendReply (Sender, REPLY_ERR, 0); return; end if;
      declare
         Shared : String (1 .. Bounds.Mapping_Bytes) with Import, Address => Address;
      begin
         Input (1 .. Bounds.Input_Bytes) := Shared (1 .. Bounds.Input_Bytes);
         if not Writes_Output then
            CuBit.Memory_Loans.Close_Mapped (Mem);
         end if;
         declare
            Key           : constant String := Input (1 .. Bounds.Key);
            Caller_Domain : constant DI.Domain_Identity := Msg.senderDomain;
            Dom_Permitted : Boolean := False;
            Dom_Is_System : Boolean := False;
            Is_Partitioned : Boolean := False;
            Dom_Meta      : Config_Domain_Meta := Empty_Config_Domain_Meta;
         begin
            Config_Domain_Partitions.Lookup_Active
              (Domain_Policies, Caller_Domain, Dom_Permitted, Dom_Is_System, Dom_Meta);
            Is_Partitioned := not Dom_Is_System;
            if not Dom_Permitted then
               Status := REPLY_ACCESS_DENIED;
            elsif Is_Partitioned and then not Writes_Output and then
              (not Dom_Meta.Isolated_RW or else isSystemKey (Key))
            then
               Status := REPLY_ACCESS_DENIED;
            elsif not checkAccess (Sender, Key, (if Writes_Output then ACL_READ else ACL_WRITE)) or else
              (not Writes_Output and then isSystemKey (Key) and then not isAdmin (Sender))
            then
               Status := REPLY_ACCESS_DENIED;
               Report_Refusal
                 (Sender,
                  (case Op is
                      when Get_Value => "read", when Set_Value => "write",
                      when Delete_Value => "delete", when List_Keys => "list"),
                  Key,
                  (if checkAccess (Sender, Key, (if Writes_Output then ACL_READ else ACL_WRITE))
                   then "a system key: devmgr and procmgr only" else No_Scope));
            else
               case Op is
                  when Get_Value =>
                     if Is_Partitioned then
                        Found := False;
                        --  Tier 1: Zone-local override
                        if Dom_Meta.Isolated_RW then
                           Domain_KV_Read (Caller_Domain, Key, Stored_Value, Found);
                        end if;
                        --  Tier 2: Principal_Root fallback (shared across a
                        --  principal's own Zones, invisible to other principals)
                        if not Found
                          and then Dom_Meta.Isolated_RW
                          and then DCA.Is_Restricted_Domain (Dom_Meta.Root_Domain)
                          and then Dom_Meta.Root_Domain /= Caller_Domain
                        then
                           declare
                              Root_Perm : Boolean;
                              Root_Sys  : Boolean;
                              Root_Meta : Config_Domain_Meta;
                           begin
                              Config_Domain_Partitions.Lookup_Active
                                (Domain_Policies, Dom_Meta.Root_Domain, Root_Perm, Root_Sys, Root_Meta);
                              if Root_Perm and then not Root_Sys and then Root_Meta.Isolated_RW then
                                 Domain_KV_Read (Dom_Meta.Root_Domain, Key, Stored_Value, Found);
                              end if;
                           end;
                        end if;
                        --  Tier 3: System read-only defaults
                        if not Found and then
                           Dom_Meta.Allow_System_RO and then
                           not CCL.Setting_Secrets.Is_Secret (Key)
                        then
                           Config_Store.Read (store, Key, Stored_Value, Found);
                        end if;
                     else
                        Config_Store.Read (store, Key, Stored_Value, Found);
                     end if;
                     if not Found then Status := 16#F060#;
                     else
                        Output_Length := Stored_Value.Length;
                        Output (1 .. Output_Length) := Stored_Value.Data (1 .. Output_Length);
                     end if;
                  when Set_Value =>
                     --  A typed setting's value is stored only in its
                     --  canonical source, the one its readers decode
                     --  (CCL.Setting_Codecs, generated from the catalog).
                     if CCL.Setting_Kinds."/=" (CCL.Setting_Kinds.Kind_Of (Key), CCL.Setting_Kinds.Untyped)
                       and then not CCL.Setting_Codecs.Checks.Canonical
                         (CCL.Setting_Kinds.Kind_Of (Key), Input (Bounds.Key + 1 .. Bounds.Input_Bytes))
                     then
                        Status := REPLY_ERR;
                     elsif Is_Partitioned then
                        Domain_KV_Put
                          (Caller_Domain, Key, Input (Bounds.Key + 1 .. Bounds.Input_Bytes), Update);
                        if Update /= Config_Store.Stored then Status := REPLY_ERR; end if;
                     else
                        Config_Store.Put
                          (store, Key, Input (Bounds.Key + 1 .. Bounds.Input_Bytes), Update);
                        if Update /= Config_Store.Stored then Status := REPLY_ERR; end if;
                     end if;
                  when Delete_Value =>
                     if Is_Partitioned then
                        Domain_KV_Remove (Caller_Domain, Key, Found);
                     else
                        Config_Store.Remove (store, Key, Found);
                     end if;
                     if not Found then Status := 16#F060#; end if;
                  when List_Keys =>
                     if Is_Partitioned then
                        if Dom_Meta.Isolated_RW then
                           for I in Domain_KV_Slot loop
                              if Domain_KV (I).Used and then
                                 Domain_KV (I).Domain = Caller_Domain
                              then
                                 declare
                                    Item : Config_Store.Key_Text renames Domain_KV (I).Key;
                                 begin
                                    if Item.Length > 0 and then CuBit.Config_Inspection.Contains
                                      (Key, Item.Data (1 .. Item.Length)) and then
                                      checkAccess (Sender, Item.Data (1 .. Item.Length), ACL_READ)
                                    then
                                       if Item.Length + 1 > Maximum_Value - Output_Length then
                                          Status := 16#F061#; exit;
                                       end if;
                                       Output (Output_Length + 1 .. Output_Length + Item.Length) :=
                                         Item.Data (1 .. Item.Length);
                                       Output_Length := Output_Length + Item.Length + 1;
                                       Output (Output_Length) := ASCII.NUL;
                                       Count := Count + 1;
                                    end if;
                                 end;
                              end if;
                           end loop;
                        end if;
                        declare
                           Root_Readable : Boolean := False;
                        begin
                           if Status = REPLY_OK
                             and then Dom_Meta.Isolated_RW
                             and then DCA.Is_Restricted_Domain (Dom_Meta.Root_Domain)
                             and then Dom_Meta.Root_Domain /= Caller_Domain
                           then
                              declare
                                 Root_Perm : Boolean;
                                 Root_Sys  : Boolean;
                                 Root_Meta : Config_Domain_Meta;
                              begin
                                 Config_Domain_Partitions.Lookup_Active
                                   (Domain_Policies, Dom_Meta.Root_Domain, Root_Perm, Root_Sys, Root_Meta);
                                 Root_Readable :=
                                   Root_Perm and then not Root_Sys and then Root_Meta.Isolated_RW;
                                 if Root_Readable then
                                    for I in Domain_KV_Slot loop
                                       if Domain_KV (I).Used and then
                                          Domain_KV (I).Domain = Dom_Meta.Root_Domain
                                       then
                                          declare
                                             Item : Config_Store.Key_Text renames Domain_KV (I).Key;
                                          begin
                                             if Item.Length > 0
                                               and then not Domain_KV_Contains
                                                              (Caller_Domain, Item.Data (1 .. Item.Length))
                                               and then CuBit.Config_Inspection.Contains
                                                          (Key, Item.Data (1 .. Item.Length))
                                               and then checkAccess
                                                          (Sender, Item.Data (1 .. Item.Length), ACL_READ)
                                             then
                                                if Item.Length + 1 > Maximum_Value - Output_Length then
                                                   Status := 16#F061#; exit;
                                                end if;
                                                Output (Output_Length + 1 .. Output_Length + Item.Length) :=
                                                  Item.Data (1 .. Item.Length);
                                                Output_Length := Output_Length + Item.Length + 1;
                                                Output (Output_Length) := ASCII.NUL;
                                                Count := Count + 1;
                                             end if;
                                          end;
                                       end if;
                                    end loop;
                                 end if;
                              end;
                           end if;
                           if Status = REPLY_OK and then Dom_Meta.Allow_System_RO then
                              for I in Config_Store.Slot loop
                                 declare
                                    Item : constant Config_Store.Key_Text := Config_Store.Key_At (store, I);
                                 begin
                                    if Item.Length > 0 and then
                                      not CCL.Setting_Secrets.Is_Secret (Item.Data (1 .. Item.Length)) and then
                                      not Domain_KV_Contains (Caller_Domain, Item.Data (1 .. Item.Length)) and then
                                      (not Root_Readable
                                       or else not Domain_KV_Contains
                                                     (Dom_Meta.Root_Domain, Item.Data (1 .. Item.Length))) and then
                                      CuBit.Config_Inspection.Contains (Key, Item.Data (1 .. Item.Length)) and then
                                      checkAccess (Sender, Item.Data (1 .. Item.Length), ACL_READ)
                                    then
                                       if Item.Length + 1 > Maximum_Value - Output_Length then
                                          Status := 16#F061#; exit;
                                       end if;
                                       Output (Output_Length + 1 .. Output_Length + Item.Length) :=
                                         Item.Data (1 .. Item.Length);
                                       Output_Length := Output_Length + Item.Length + 1;
                                       Output (Output_Length) := ASCII.NUL;
                                       Count := Count + 1;
                                    end if;
                                 end;
                              end loop;
                           end if;
                        end;
                     else
                        for I in Config_Store.Slot loop
                           declare
                              Item : constant Config_Store.Key_Text := Config_Store.Key_At (store, I);
                           begin
                              if Item.Length > 0 and then CuBit.Config_Inspection.Contains
                                (Key, Item.Data (1 .. Item.Length)) and then
                                checkAccess (Sender, Item.Data (1 .. Item.Length), ACL_READ)
                              then
                                 if Item.Length + 1 > Maximum_Value - Output_Length then
                                    Status := 16#F061#; exit;
                                 end if;
                                 Output (Output_Length + 1 .. Output_Length + Item.Length) :=
                                   Item.Data (1 .. Item.Length);
                                 Output_Length := Output_Length + Item.Length + 1;
                                 Output (Output_Length) := ASCII.NUL;
                                 Count := Count + 1;
                              end if;
                           end;
                        end loop;
                     end if;
               end case;
            end if;
         end;
         if Writes_Output then
            if Status = REPLY_OK then Shared (1 .. Output_Length) := Output (1 .. Output_Length); end if;
            CuBit.Memory_Loans.Close_Mapped (Mem);
         end if;
      end;
      sendReply (Sender, Status,
        (if Status /= REPLY_OK then 0 elsif Op = List_Keys then Unsigned_64 (Count)
         else Unsigned_64 (Output_Length)));
   end Handle_Data;

   ---------------------------------------------------------------------------
   --  Main message loop variables
   ---------------------------------------------------------------------------
   sender : Process_ID;
   msg    : Message;
begin
   --  A request may bring handles (IPC revision 2, S2): they arrive at
   --  the meeting, within what the receive takes (Take_Offered names them).
   CuBit.Handles.IPC.Accept_Handles (4);
   --  ABI-002: debug text into its logstore ring, never the kernel console;
   --  queued until devmgr introduces logstore (CuBit.Late_Introduction).
   CuBit.Console_Route.Route_Named ("logstore");
   --  Stop (devmgr's, at shutdown): nothing to finish; the runtime ends
   --  the process when a receive returns it (CuBit.Messages).
   CuBit.Messages.Exit_On_Stop;
   debugPrint ("Config: starting..." & LF);

   --  Register as DRIVER_CONFIG so other services can discover us
   declare
      ignore : Unsigned_64;
   begin
      ignore := registerDriver (DRIVER_CONFIG, Startup.Registration);
   end;

   --  Signal devmgr that we are ready
   declare
      OP_READY       : constant Unsigned_32 := 16#FF00#;
      ignore : MessageTag;
   begin
      ignore := capSend (Startup.Ready,
         (tag      => (label => OP_READY, length => 0,
                       protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0,
          words    => [others => 0], senderDomain => <>), CuBit.Messages.Wait_Forever);
   end;

   debugPrint ("Config: entering message loop" & LF);

   --  Main IPC message loop
   loop
      declare
         Found : Boolean;
         Activity : Activity_Result;
      begin
         Poll_Service_Request (sender, msg, Found);
         if not Found then
            Activity := Wait_For_Activity_Until (Unsigned_64'Last);
            if Activity = Unavailable then
               debugPrint ("Config: activity wait unavailable" & LF);
               exit;
            end if;
            --  Kernel notices (a Stop among them) are read, not left to wake
            --  the wait again at once.
            CuBit.Process_Events.Serve_Defaults;
         else
            Note_Sender_Domain (sender, msg.senderDomain);

            case msg.tag.label is
               when Config_Worker_Startup.Operation'Enum_Rep (Config_Worker_Startup.Attach_Worker) =>
                  declare
                     Manager : constant Process_ID := Registered_Driver (DRIVER_PROCMGR);
                     Attached : Boolean := False;
                  begin
                     if Manager = No_Process or sender /= Manager then
                        sendReply (sender, REPLY_ACCESS_DENIED, 0);
                     elsif not Config_Worker_Startup.Valid_Attachment (msg)
                       or else not CuBit.Handles.IPC.Offers (msg)
                     then
                        sendReply (sender, REPLY_ERR, 0);
                     else
                        --  The worker's endpoint, offered with the call.
                        declare
                           Offered : constant CuBit.Handles.IPC.Accepted_Endpoint :=
                             CuBit.Handles.IPC.Accept_Endpoint
                               (CuBit.Handles.IPC.Carried_At (CuBit.Handles.IPC.Take_Offered (sender, 1), 1));
                        begin
                           if Offered.OK then
                              Config_Typed_Service.Attach (Typed_Objects,
                                Offered.Value, msg.words (0), Attached);
                           end if;
                        end;
                        sendReply (sender, (if Attached then REPLY_OK else REPLY_ERR), 0);
                        if Attached then debugPrint ("Config: storage worker attached" & LF); end if;
                     end if;
                  end;
               when Config_Object_Messages.Operation'Enum_Rep (Config_Object_Messages.Open_Collection) |
                    Config_Object_Messages.Operation'Enum_Rep (Config_Object_Messages.Get_Object) |
                    Config_Object_Messages.Operation'Enum_Rep (Config_Object_Messages.Set_Object) |
                    Config_Object_Messages.Operation'Enum_Rep (Config_Object_Messages.Close_Collection) |
                    Config_Object_Messages.Operation'Enum_Rep (Config_Object_Messages.Create_Collection) =>
                  --  Typed object collections are global (not yet domain-partitioned);
                  --  deny non-System domains to prevent cross-zone/cross-user leaks.
                  if msg.senderDomain /= DI.No_Domain and then
                     msg.senderDomain /= DI.System_Domain
                  then
                     sendReply (sender, REPLY_ACCESS_DENIED, 0);
                  else
                     Config_Typed_Service.Handle (Typed_Objects, Authorities, sender, msg);
                  end if;
               when CuBit.Config_Inspection.Operation'Enum_Rep (CuBit.Config_Inspection.Read_Value) |
                    CuBit.Config_Inspection.Operation'Enum_Rep (CuBit.Config_Inspection.List_Keys) |
                    CuBit.Config_Inspection.Operation'Enum_Rep (CuBit.Config_Inspection.Probe) =>
                  handleInspection (sender, msg);
               when CuBit.Config_Protocol.Operation'Enum_Rep (CuBit.Config_Protocol.Get_Value) =>
                  Handle_Data (sender, msg, CuBit.Config_Protocol.Get_Value);
               when CuBit.Config_Protocol.Operation'Enum_Rep (CuBit.Config_Protocol.Set_Value) =>
                  Handle_Data (sender, msg, CuBit.Config_Protocol.Set_Value);
               when CuBit.Config_Protocol.Operation'Enum_Rep (CuBit.Config_Protocol.Delete_Value) =>
                  Handle_Data (sender, msg, CuBit.Config_Protocol.Delete_Value);
               when CuBit.Config_Protocol.Operation'Enum_Rep (CuBit.Config_Protocol.List_Keys) =>
                  Handle_Data (sender, msg, CuBit.Config_Protocol.List_Keys);
               when OP_SET_ACL =>
                  handleSetACL (sender, msg);
               when OP_REVOKE_ACL =>
                  handleRevokeACL (sender, msg);
               when DCA.Op_Set_Domain_Ceiling |
                    DCA.Op_Freeze_Domain |
                    DCA.Op_Unfreeze_Domain |
                    DCA.Op_Revoke_Domain =>
                  handleDomainControl (sender, msg);
               when others =>
                  sendReply (sender, REPLY_ERR, 0);
            end case;
         end if;
      end;
   end loop;
end main;
