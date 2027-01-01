pragma Ada_2022;
with Call_Sequences;
with Capabilities.Operations;
with Capability_ABI;
with Channel_Wake_ABI;
with Endpoint_ABI;
with Endpoint_Lists;
with Endpoint_Objects;
with Endpoints;
with IPC_Labels;
with Object_Charges;
with Object_Table;
with PerCPUData;
with Process_Capabilities;
with Process_Identities;
with Quiescent_Reclamation;
with Readiness_Pages;
with Readiness_Publication;
with TextIO;
with Time;
with Transfer_Bundles;
with Undelivered_Reports;
with Process.Domains;
with Process.Memory_Objects;
with Process.Wait_Timers;

package body Process.Created_Endpoints is

    package EO renames Endpoint_Objects;
    package EA renames Endpoint_ABI;
    package Caps renames Capabilities;
    package Tables renames Process_Capabilities.Tables;
    use type Caps.CapabilityType;
    use type Tables.Slot_Count;
    use type Charges.Payer;
    use type EO.Use_Result;
    use type Endpoints.Endpoint_Or_None;
    use type Endpoint_Lists.Node;
    use type Capability_Transfer.Transfer_Mode;
    use type Trust_Domains.Domain_Slot_Or_None;
    use type Trust_Domains.Endpoint_Kind;
    use type Trust_Domains.Transfer_Result;
    use type Clock_Publication.Microseconds;

    -- Every endpoint is a created endpoint (Reserved_Last => 0).
    pragma Compile_Time_Error
      (EA.Default_Endpoints /= 0,
       "default endpoints are retired; Reserved_Last must be 0");
    pragma Compile_Time_Error
      (EA.Per_Process_Endpoints * Natural (ProcessID'Last) > EA.Max_Endpoint_Id,
       "the table must hold every process's endpoint limit");
    pragma Compile_Time_Error
      (EA.Per_Process_Endpoints > Object_Charges.Largest_Limit,
       "an account must count every process's endpoint limit");
    pragma Compile_Time_Error
      (Endpoint_Lists.List_Slots < Readiness_Publication.Maximum_Threads,
       "a process needs a list slot for each of its threads");
    pragma Compile_Time_Error
      (Natural (Endpoint_Lists.Real_Node'Last) < Natural (ThreadID'Last),
       "every thread must fit Endpoints' waiters");
    pragma Compile_Time_Error
      (Endpoint_Lists.Endpoint_Count /= EA.Max_Endpoint_Id,
       "Endpoints' ids must be the endpoint objects'");

    -- Pack (Owner_Domain, Kind, Bridge_Peer, Owner_Epoch) into a single
    -- 64-bit Atomic word: written under E.Lock, read lock-free in meet /
    -- transferReply with zero lock-order inversions.
    function packPolicy
      (Owner_Domain : Trust_Domains.Domain_Slot;
       Owner_Epoch  : Trust_Domains.Domain_Epoch;
       Kind         : Trust_Domains.Endpoint_Kind;
       Bridge_Peer  : Trust_Domains.Domain_Slot_Or_None) return Unsigned_64 is
      (Unsigned_64 (Owner_Domain)
       or Shift_Left (Unsigned_64 (Trust_Domains.Endpoint_Kind'Pos (Kind)), 8)
       or Shift_Left (Unsigned_64 (Bridge_Peer), 16)
       or Shift_Left (Unsigned_64 (Owner_Epoch), 32));

    function policyOwner (W : Unsigned_64) return Trust_Domains.Domain_Slot is
       Raw : constant Unsigned_64 := W and 16#FF#;
    begin
       if Raw >= Unsigned_64 (Trust_Domains.Domain_Slot'First)
         and then Raw <= Unsigned_64 (Trust_Domains.Domain_Slot'Last)
       then
          return Trust_Domains.Domain_Slot (Raw);
       end if;
       return Trust_Domains.System_Domain_Slot;
    end policyOwner;

    function policyKind (W : Unsigned_64) return Trust_Domains.Endpoint_Kind is
       Raw : constant Unsigned_64 := Shift_Right (W, 8) and 16#3#;
    begin
       case Raw is
          when 1      => return Trust_Domains.Broker_Endpoint;
          when 2      => return Trust_Domains.Bridge_Endpoint;
          when others => return Trust_Domains.Local_Only;
       end case;
    end policyKind;

    function policyBridgePeer (W : Unsigned_64) return Trust_Domains.Domain_Slot_Or_None is
       Raw : constant Unsigned_64 := Shift_Right (W, 16) and 16#FF#;
    begin
       if Raw <= Unsigned_64 (Trust_Domains.Domain_Slot'Last) then
          return Trust_Domains.Domain_Slot_Or_None (Raw);
       end if;
       return Trust_Domains.No_Domain_Slot;
    end policyBridgePeer;

    function policyEpoch (W : Unsigned_64) return Trust_Domains.Domain_Epoch is
       Raw : constant Unsigned_64 := Shift_Right (W, 32);
    begin
       if Raw >= 1 then
          return Trust_Domains.Domain_Epoch (Raw);
       end if;
       return 1;
    end policyEpoch;

    Default_Policy_Word : constant Unsigned_64 :=
      packPolicy (Trust_Domains.System_Domain_Slot, 1,
                  Trust_Domains.Local_Only, Trust_Domains.No_Domain_Slot);

    -- One endpoint: its lock (level 3), its state (Life, Gen, Ended), the
    -- payer of its charge, its atomic Trust Domain policy word, and its
    -- intrusive doubly-linked list of waiting receivers.
    type Kernel_Endpoint is record
        Lock              : Spinlocks.Spinlock;
        State             : EO.Endpoint := (others => <>);
        Payer             : Charges.Payer := Charges.No_Payer;
        Recv_Head         : ThreadID := NO_THREAD;
        Recv_Tail         : ThreadID := NO_THREAD;
        Policy_Word       : Unsigned_64 := Default_Policy_Word with Atomic;
        Bridge_Peer_Epoch : Unsigned_32 := 1 with Atomic;
    end record;

    Entries_Per_Page : constant := 40;
    type Page_Records is array (0 .. Entries_Per_Page - 1) of aliased Kernel_Endpoint;

    endpointsLockName : aliased String := "endpoints";
    endpointsLock : Spinlocks.Spinlock;

    procedure resetRecord (E : in out Kernel_Endpoint) is null;

    procedure allocPage (Page_Bytes : Natural; Addr : out System.Address) is
    begin
        allocTablePage (Page_Bytes, Addr);
        if Addr /= System.Null_Address then
            declare
                Page : Page_Records with Import, Address => Addr;
            begin
                for E of Page loop
                    Spinlocks.Initialize (E.Lock, Spinlocks.Endpoint_Lock_Name);
                    E.State := (others => <>);
                    E.Payer := Charges.No_Payer;
                    E.Recv_Head := NO_THREAD;
                    E.Recv_Tail := NO_THREAD;
                    E.Policy_Word := Default_Policy_Word;
                end loop;
            end;
        end if;
    end allocPage;

    procedure lockTable is
    begin
        Spinlocks.enterCriticalSection (endpointsLock);
    end lockTable;

    procedure unlockTable is
    begin
        Spinlocks.exitCriticalSection (endpointsLock);
    end unlockTable;

    package Table is new Object_Table
      (Element          => Kernel_Endpoint,
       Max_Id           => EA.Max_Endpoint_Id,
       Entries_Per_Page => Entries_Per_Page,
       Reserved_Last    => 0,
       Generation_Limit => Unsigned_32'Last - 1,
       Reset            => resetRecord,
       Alloc_Page       => allocPage,
       Free_Page        => freeTablePage,
       Lock             => lockTable,
       Unlock           => unlockTable);

    subtype Created_Id is Unsigned_64 range 1 .. EA.Max_Endpoint_Id;

    Drain_Chunk       : constant := 16;
    Refusals_Per_Take : constant := 16;

    ENDED_REPLY : constant Message :=
      (tag => (label => IPC_Labels.REPLY_ENDED, length => 0, protocol => 0,
               ipc => Capability_ABI.No_IPC_Flags, reserved => 0),
       authorityTag => 0, words => [others => 0],
       senderDomain => Domain_Identities.No_Domain);

    TIMEOUT_REPLY : constant Message :=
      (tag => (label => IPC_Labels.REPLY_TIMEOUT, length => 0, protocol => 0,
               ipc => Capability_ABI.No_IPC_Flags, reserved => 0),
       authorityTag => 0, words => [others => 0],
       senderDomain => Domain_Identities.No_Domain);

    type Reply_End is (Reply_Displaced, Reply_Holder_Exited, Reply_Undelivered);

    procedure Setup is
    begin
        Spinlocks.Initialize (endpointsLock, endpointsLockName'Access);
        Table.Initialize;
    end Setup;

    procedure Quiescent (cpu : Natural) is
    begin
        Table.Quiescent (Quiescent_Reclamation.CPU_Index (cpu));
    end Quiescent;

    procedure Reclaim is
    begin
        Table.Reclaim (cpuOnline);
    end Reclaim;

    ---------------------------------------------------------------------------
    -- Lock & low-level helpers
    ---------------------------------------------------------------------------
    function slot (id : Unsigned_64) return Table.Element_Ref is
      (Table.Lookup (if id in Created_Id then Table.Id (id) else 0));

    function waiting (id : Unsigned_64) return Endpoints.Endpoint is
      (Endpoints.Endpoint (id));

    procedure lockTables (A, B : ProcessID) is
        First  : constant ProcessID := ProcessID'Min (A, B);
        Second : constant ProcessID := ProcessID'Max (A, B);
    begin
        Spinlocks.enterCriticalSection (tableLock (First));
        if Second /= First then
            Spinlocks.enterCriticalSection (tableLock (Second));
        end if;
    end lockTables;

    procedure unlockTables (A, B : ProcessID) is
        First  : constant ProcessID := ProcessID'Min (A, B);
        Second : constant ProcessID := ProcessID'Max (A, B);
    begin
        if Second /= First then
            Spinlocks.exitCriticalSection (tableLock (Second));
        end if;
        Spinlocks.exitCriticalSection (tableLock (First));
    end unlockTables;

    procedure refund (payer : Charges.Payer) is
    begin
        Charges.Refund (payer, Object_Charges.Endpoint_Object);
    end refund;

    procedure answer (reply : out Message; o : EA.Outcome; w1 : Unsigned_64 := 0) is
    begin
        reply := NULL_MESSAGE;
        reply.tag.label := 0;
        reply.tag.length := 4;
        reply.words := [Unsigned_64 (EA.Outcome'Enum_Rep (o)), w1, 0, 0];
    end answer;

    function isRight (item : Caps.Capability; id : Unsigned_64; life : EO.Generation)
      return Boolean is
      (item.capType = Caps.CAP_ENDPOINT_RECV and then item.object.ref = id
       and then item.gen = life);

    function replyRights (msg : Message) return Caps.CapabilityRights is
      ([Caps.RIGHT_READ  => True,
        Caps.RIGHT_WRITE => True,
        Caps.RIGHT_GRANT => msg.tag.ipc.Accepts_Capability,
        others => False]);

    function stampedRequest
      (msg          : Message;
       authorityTag : Caps.Authority_Tag;
       senderDomain : Domain_Identities.Domain_Identity) return Message is
      ((tag => (label    => msg.tag.label,
                length   => msg.tag.length,
                protocol => msg.tag.protocol,
                ipc      => (Accepts_Capability     => msg.tag.ipc.Accepts_Capability,
                             Capability_Transferred => False,
                             Capability_Refused     => False,
                             Capability_Offered     => False),
                reserved => msg.tag.reserved),
        authorityTag => authorityTag,
        words        => msg.words,
        senderDomain => senderDomain));

    function sanitizedReply
      (msg          : Message;
       kernelFlags  : Capability_ABI.IPC_Flags;
       senderDomain : Domain_Identities.Domain_Identity) return Message is
      ((tag => (label    => msg.tag.label,
                length   => msg.tag.length,
                protocol => msg.tag.protocol,
                ipc      => (Accepts_Capability     => False,
                             Capability_Transferred => kernelFlags.Capability_Transferred,
                             Capability_Refused     => kernelFlags.Capability_Refused,
                             Capability_Offered     => kernelFlags.Capability_Offered),
                reserved => msg.tag.reserved),
        authorityTag => msg.authorityTag,
        words        => msg.words,
        senderDomain => senderDomain));

    function describe (pid : ProcessID) return String is
        raw : constant ProcessName := proctab (pid).name;
        last : Natural := raw'First - 1;
    begin
        for I in raw'Range loop
            exit when raw (I) = ASCII.NUL;
            if raw (I) /= ' ' then
                last := I;
            end if;
        end loop;
        return raw (raw'First .. last) & " (pid" & pid'Image & ")";
    end describe;

    procedure noteWake (owner : ProcessID) is
    begin
        if owner /= NO_PROCESS and then proctab (owner).readinessFrame /= 0 then
            Readiness_Pages.Note_Wake (proctab (owner).readinessFrame);
        end if;
    end noteWake;

    procedure noteRequest (owner : ProcessID; epId : Unsigned_64) is
    begin
        if owner /= NO_PROCESS
          and then proctab (owner).ownEndpointId = epId
          and then proctab (owner).readinessFrame /= 0
        then
            Readiness_Pages.Note (proctab (owner).readinessFrame, Readiness_Publication.Requests);
        end if;
    end noteRequest;

    ---------------------------------------------------------------------------
    -- Endpoints list-slot wrappers (caller holds E.Lock, level 3)
    ---------------------------------------------------------------------------
    procedure waitOnEndpoint
      (W : Endpoints.Endpoint; P : ProcessID; T : ThreadID; joined : out Boolean) is
    begin
        Spinlocks.enterCriticalSection (proctab (P).listSlotLock);
        Endpoints.Wait (W, Endpoints.Process (P), Endpoints.Waiter (T), joined);
        Spinlocks.exitCriticalSection (proctab (P).listSlotLock);
    end waitOnEndpoint;

    procedure takeWaiter (W : Endpoints.Endpoint; T : out Endpoints.Waiter) is
        P : constant ProcessID := ProcessID (Endpoints.Next_Process (W));
    begin
        Spinlocks.enterCriticalSection (proctab (P).listSlotLock);
        Endpoints.Take (W, T);
        Spinlocks.exitCriticalSection (proctab (P).listSlotLock);
    end takeWaiter;

    procedure refuseStaleWaiter (W : Endpoints.Endpoint; T : out Endpoints.Waiter) is
        P : constant ProcessID := ProcessID (Endpoints.Next_Process (W));
    begin
        Spinlocks.enterCriticalSection (proctab (P).listSlotLock);
        Endpoints.Refuse_Stale (W, T);
        Spinlocks.exitCriticalSection (proctab (P).listSlotLock);
    end refuseStaleWaiter;

    procedure cancelWaiter (W : Endpoints.Endpoint; T : Endpoints.Waiter) is
        P : constant ProcessID := processOf (ThreadID (T));
    begin
        Spinlocks.enterCriticalSection (proctab (P).listSlotLock);
        Endpoints.Cancel (W, T);
        Spinlocks.exitCriticalSection (proctab (P).listSlotLock);
    end cancelWaiter;

    procedure walkVisitWaiter (W : Endpoints.Endpoint; T : out Endpoint_Lists.Node) is
        R : constant Endpoint_Lists.Ring_List := Endpoint_Lists.Ring_Of (W);
        X : constant Endpoint_Lists.Real_Node :=
          (if Endpoints.First_Live (W) = Endpoint_Lists.None
           then Endpoint_Lists.Prev (Endpoint_Lists.Ring, Endpoint_Lists.Head (R))
           else Endpoint_Lists.Prev (Endpoint_Lists.Ring, Endpoints.First_Live (W)));
        P : constant ProcessID := processOf (ThreadID (X));
    begin
        Spinlocks.enterCriticalSection (proctab (P).listSlotLock);
        Endpoints.Walk_Visit (W, T);
        Spinlocks.exitCriticalSection (proctab (P).listSlotLock);
    end walkVisitWaiter;

    ---------------------------------------------------------------------------
    -- Receiver intrusive list helpers (caller holds E.Lock, level 3)
    ---------------------------------------------------------------------------
    procedure pushReceiverTail
      (E : in out Kernel_Endpoint; id : Unsigned_64; t : ThreadID; activityOnly : Boolean) is
    begin
        threadtab (t).recvNext := NO_THREAD;
        threadtab (t).recvPrev := E.Recv_Tail;
        if E.Recv_Tail /= NO_THREAD then
            threadtab (E.Recv_Tail).recvNext := t;
        else
            E.Recv_Head := t;
        end if;
        E.Recv_Tail := t;
        threadtab (t).waitEndpoint := id;
        threadtab (t).waitActivityOnly := activityOnly;
    end pushReceiverTail;

    procedure pushReceiverHead
      (E : in out Kernel_Endpoint; id : Unsigned_64; t : ThreadID) is
    begin
        threadtab (t).recvPrev := NO_THREAD;
        threadtab (t).recvNext := E.Recv_Head;
        if E.Recv_Head /= NO_THREAD then
            threadtab (E.Recv_Head).recvPrev := t;
        else
            E.Recv_Tail := t;
        end if;
        E.Recv_Head := t;
        threadtab (t).waitEndpoint := id;
        threadtab (t).waitActivityOnly := False;
    end pushReceiverHead;

    procedure unlinkReceiver (E : in out Kernel_Endpoint; t : ThreadID) is
        prevT : constant ThreadID := threadtab (t).recvPrev;
        nextT : constant ThreadID := threadtab (t).recvNext;
    begin
        if prevT /= NO_THREAD then
            threadtab (prevT).recvNext := nextT;
        elsif E.Recv_Head = t then
            E.Recv_Head := nextT;
        end if;
        if nextT /= NO_THREAD then
            threadtab (nextT).recvPrev := prevT;
        elsif E.Recv_Tail = t then
            E.Recv_Tail := prevT;
        end if;
        threadtab (t).recvPrev := NO_THREAD;
        threadtab (t).recvNext := NO_THREAD;
        threadtab (t).waitEndpoint := 0;
    end unlinkReceiver;

    -- Wake a caller that was just removed from Endpoints (caller holds E.Lock,
    -- NOT ipcLocks(t) and NOT Process.lock). Lock order: E(3) -> ipcLocks(3b) -> Process.lock(6).
    procedure endWaitingCaller (t : ThreadID) is
    begin
        Spinlocks.enterCriticalSection (ipcLocks (t));
        threadtab (t).replyMsg := ENDED_REPLY;
        threadtab (t).callAnswered := True;
        Spinlocks.enterCriticalSection (lock);
        if threadtab (t).state = SENDING then
            ready (t);
        end if;
        Spinlocks.exitCriticalSection (lock);
        Spinlocks.exitCriticalSection (ipcLocks (t));
    end endWaitingCaller;

    ---------------------------------------------------------------------------
    -- Endpoint draining and ending (Create / Close / Release_Held / Revoke)
    ---------------------------------------------------------------------------
    procedure drainEndpoint (id : Unsigned_64; life : EO.Generation) is
        done : Boolean := False;
    begin
        while not done loop
            declare
                R : constant Table.Element_Ref := slot (id);
            begin
                exit when Table.Is_Absent (R);
                declare
                    E : Kernel_Endpoint renames R.E.all;
                    W : constant Endpoints.Endpoint := waiting (id);
                    stuck : Endpoints.Waiter;
                    recT  : ThreadID;
                begin
                    Spinlocks.enterCriticalSection (E.Lock);
                    if E.State.Life /= life or else not E.State.Ended then
                        Spinlocks.exitCriticalSection (E.Lock);
                        exit;
                    end if;
                    -- Drain blocked callers from Endpoints in chunks.
                    for k in 1 .. Drain_Chunk loop
                        exit when Endpoints.Is_Empty (W);
                        if Endpoints.Is_Stale (Endpoints.Next_Waiter (W), W) then
                            refuseStaleWaiter (W, stuck);
                        else
                            takeWaiter (W, stuck);
                        end if;
                        endWaitingCaller (ThreadID (stuck));
                    end loop;
                    -- Drain blocked receivers (and activity waiters) in chunks.
                    for k in 1 .. Drain_Chunk loop
                        exit when E.Recv_Head = NO_THREAD;
                        recT := E.Recv_Head;
                        unlinkReceiver (E, recT);
                        Spinlocks.enterCriticalSection (lock);
                        if threadtab (recT).state = RECEIVING then
                            threadtab (recT).recvOutcome := Recv_Ended;
                            ready (recT);
                        end if;
                        Spinlocks.exitCriticalSection (lock);
                    end loop;
                    done := Endpoints.Is_Empty (W) and then E.Recv_Head = NO_THREAD;
                    if done and then EO.Releasable (E.State, Empty => True) then
                        declare
                            payer : constant Charges.Payer := E.Payer;
                        begin
                            E.Payer := Charges.No_Payer;
                            E.State.Life := EO.No_Generation;
                            Table.Release (Table.Id (id));
                            refund (payer);
                        end;
                    end if;
                    Spinlocks.exitCriticalSection (E.Lock);
                end;
            end;
        end loop;
    end drainEndpoint;

    procedure endEndpoint (id : Unsigned_64; life : EO.Generation;
                           holder : ProcessID; word : Unsigned_64; ender : ThreadID;
                           dropped : out Boolean)
    is
        R : constant Table.Element_Ref := slot (id);
        ended : Boolean := False;
    begin
        dropped := False;
        if Table.Is_Absent (R) then
            return;
        end if;
        declare
            E : Kernel_Endpoint renames R.E.all;
            still : Boolean := True;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            if E.State.Ended or else E.State.Life /= life or else not EO.Valid (E.State) then
                Spinlocks.exitCriticalSection (E.Lock);
                return;
            end if;
            if holder /= NO_PROCESS then
                declare
                    found : Process_Capabilities.Found;
                    removed : Caps.Capability;
                    result : Unsigned_64;
                begin
                    Spinlocks.enterCriticalSection (tableLock (holder));
                    found := Process_Capabilities.Find_Any (proctab (holder).caps, word);
                    still := found.OK and then isRight (found.Cap, id, life);
                    if still then
                        Process_Capabilities.Close (proctab (holder).caps, word, removed, result);
                        dropped := result = 0;
                    end if;
                    Spinlocks.exitCriticalSection (tableLock (holder));
                end;
            end if;
            if still then
                EO.End_Endpoint (E.State);
                Endpoints.Close (waiting (id));
                if ender /= NO_THREAD then
                    threadtab (ender).endingEndpoint := id;
                    threadtab (ender).endingLife := Unsigned_32 (life);
                end if;
                ended := True;
            end if;
            Spinlocks.exitCriticalSection (E.Lock);
        end;
        if ended then
            drainEndpoint (id, life);
            if ender /= NO_THREAD then
                threadtab (ender).endingEndpoint := 0;
                threadtab (ender).endingLife := 0;
            end if;
        end if;
    end endEndpoint;

    ---------------------------------------------------------------------------
    -- Creation, Object Calls (Mint_Send / Revoke), Close, Teardown
    ---------------------------------------------------------------------------
    procedure Create_Own_Endpoint (pid : ProcessID; ok : out Boolean) is
        who  : Charges.Payer;
        raw  : Table.Id;
        life : EO.Generation;
        recvWord, sendWord : Unsigned_64;
    begin
        ok := False;
        PerCPUData.pushCLI;
        Charges.Charge (pid, Object_Charges.Endpoint_Object,
                        EA.Per_Process_Endpoints, who);
        if who = Charges.No_Payer then
            PerCPUData.popCLI;
            return;
        end if;
        Table.Allocate (raw);
        if raw = 0 then
            refund (who);
            PerCPUData.popCLI;
            return;
        end if;
        life := EO.Generation (Table.Generation_Of (raw)) + 1;
        declare
            E : Kernel_Endpoint renames Table.Lookup (raw).E.all;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            EO.Create (E.State, life);
            Endpoints.Reopen (waiting (Unsigned_64 (raw)), Endpoints.Generation (life));
            E.Payer := who;
            E.Recv_Head := NO_THREAD;
            E.Recv_Tail := NO_THREAD;
            declare
                domSlot : constant Trust_Domains.Domain_Slot := Domains.Slot_Of (pid);
            begin
                E.Policy_Word := packPolicy
                  (domSlot, Domains.Current_Epoch (domSlot),
                   Trust_Domains.Local_Only, Trust_Domains.No_Domain_Slot);
            end;
            Spinlocks.exitCriticalSection (E.Lock);
        end;
        -- Receive right carries RIGHT_READ only (no RIGHT_GRANT: receive rights
        -- never move, so E.Payer is always the creator; E1 CRITICAL-4).
        Spinlocks.enterCriticalSection (tableLock (pid));
        Process_Capabilities.Insert
          (proctab (pid).caps,
           (capType      => Caps.CAP_ENDPOINT_RECV,
            rights       => [Caps.RIGHT_READ => True, others => False],
            authorityTag => 0,
            object       => (ref => Unsigned_64 (raw), param => 0),
            gen          => life), recvWord);
        if Capability_ABI.Is_Handle_Word (recvWord) then
            Process_Capabilities.Insert
              (proctab (pid).caps,
               (capType      => Caps.CAP_ENDPOINT,
                rights       => Caps.READ_WRITE,
                authorityTag => Process_Identities.To_Word (identityOf (pid)),
                object       => (ref => Unsigned_64 (raw), param => 0),
                gen          => life), sendWord);
        else
            sendWord := 0;
        end if;
        Spinlocks.exitCriticalSection (tableLock (pid));
        if not Capability_ABI.Is_Handle_Word (recvWord)
          or else not Capability_ABI.Is_Handle_Word (sendWord)
        then
            declare
                ignore : Boolean;
            begin
                endEndpoint (Unsigned_64 (raw), life, NO_PROCESS, Capability_ABI.No_Handle,
                             NO_THREAD, ignore);
            end;
            PerCPUData.popCLI;
            return;
        end if;
        proctab (pid).selfRecvHandle := recvWord;
        proctab (pid).selfHandle := sendWord;
        proctab (pid).ownEndpointId := Unsigned_64 (raw);
        proctab (pid).ownEndpointLife := Unsigned_32 (life);
        PerCPUData.popCLI;
        ok := True;
    end Create_Own_Endpoint;

    procedure Create_Call (caller : ProcessID; cap : Capabilities.Capability;
                           request : Message; reply : out Message)
    is
        pragma Unreferenced (request);
        who : Charges.Payer;
        raw : Table.Id;
        life : EO.Generation;
        word : Unsigned_64;
    begin
        if Unsigned_64 (caller) /= cap.object.ref or else cap.gen /= generationOf (caller)
          or else not cap.rights (Caps.RIGHT_WRITE)
        then
            answer (reply, EA.Refused_Call);
            return;
        end if;
        PerCPUData.pushCLI;
        Charges.Charge (caller, Object_Charges.Endpoint_Object,
                        EA.Per_Process_Endpoints, who);
        if who = Charges.No_Payer then
            PerCPUData.popCLI;
            answer (reply, EA.Limit_Reached);
            return;
        end if;
        Table.Allocate (raw);
        if raw = 0 then
            refund (who);
            PerCPUData.popCLI;
            answer (reply, EA.No_Memory);
            return;
        end if;
        life := EO.Generation (Table.Generation_Of (raw)) + 1;
        declare
            E : Kernel_Endpoint renames Table.Lookup (raw).E.all;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            EO.Create (E.State, life);
            Endpoints.Reopen (waiting (Unsigned_64 (raw)), Endpoints.Generation (life));
            E.Payer := who;
            E.Recv_Head := NO_THREAD;
            E.Recv_Tail := NO_THREAD;
            declare
                domSlot : constant Trust_Domains.Domain_Slot := Domains.Slot_Of (caller);
            begin
                E.Policy_Word := packPolicy
                  (domSlot, Domains.Current_Epoch (domSlot),
                   Trust_Domains.Local_Only, Trust_Domains.No_Domain_Slot);
            end;
            Spinlocks.exitCriticalSection (E.Lock);
        end;
        -- Receive right: RIGHT_READ only (no RIGHT_GRANT; E1 CRITICAL-4).
        Spinlocks.enterCriticalSection (tableLock (caller));
        Process_Capabilities.Insert
          (proctab (caller).caps,
           (capType      => Caps.CAP_ENDPOINT_RECV,
            rights       => [Caps.RIGHT_READ => True, others => False],
            authorityTag => 0,
            object       => (ref => Unsigned_64 (raw), param => 0),
            gen          => life), word);
        Spinlocks.exitCriticalSection (tableLock (caller));
        if not Capability_ABI.Is_Handle_Word (word) then
            declare
                ignore : Boolean;
            begin
                endEndpoint (Unsigned_64 (raw), life, NO_PROCESS, Capability_ABI.No_Handle,
                             NO_THREAD, ignore);
            end;
            PerCPUData.popCLI;
            answer (reply, EA.Handle_Refused, word);
            return;
        end if;
        PerCPUData.popCLI;
        answer (reply, EA.Ok, word);
    end Create_Call;

    procedure Object_Call (caller : ProcessID; cap : Capabilities.Capability;
                           request : Message; reply : out Message)
    is
        label : constant Unsigned_64 := Unsigned_64 (request.tag.label);
        id    : constant Unsigned_64 := cap.object.ref;
        ref   : constant Table.Element_Ref := slot (id);
    begin
        if cap.capType /= Caps.CAP_ENDPOINT_RECV or else not cap.rights (Caps.RIGHT_READ)
          or else id not in Created_Id or else Table.Is_Absent (ref)
        then
            answer (reply, EA.Refused_Call);
            return;
        end if;
        if label = EA.Mint_Send_Label then
            declare
                badge   : constant Unsigned_64 := request.words (0);
                grant   : constant Unsigned_64 := request.words (1);
                E       : Kernel_Endpoint renames ref.E.all;
                live    : Boolean := False;
                sendGen : EO.Generation := EO.No_Generation;
                word    : Unsigned_64;
            begin
                if grant > 1 then
                    answer (reply, EA.Refused_Call);
                    return;
                end if;
                Spinlocks.enterCriticalSection (E.Lock);
                if EO.Check_Receive (E.State, cap.gen) = EO.Authorised then
                    live := True;
                    sendGen := EO.Stamp (E.State);
                end if;
                Spinlocks.exitCriticalSection (E.Lock);
                if not live then
                    answer (reply, EA.Refused_Call);
                    return;
                end if;
                Spinlocks.enterCriticalSection (tableLock (caller));
                Process_Capabilities.Insert
                  (proctab (caller).caps,
                   (capType      => Caps.CAP_ENDPOINT,
                    rights       => [Caps.RIGHT_READ | Caps.RIGHT_WRITE => True,
                                     Caps.RIGHT_GRANT => grant = 1, others => False],
                    authorityTag => badge,
                    object       => (ref => id, param => 0),
                    gen          => sendGen), word);
                Spinlocks.exitCriticalSection (tableLock (caller));
                if Capability_ABI.Is_Handle_Word (word) then
                    answer (reply, EA.Ok, word);
                else
                    answer (reply, EA.Handle_Refused, word);
                end if;
            end;
        elsif label = EA.Revoke_Label then
            declare
                E         : Kernel_Endpoint renames ref.E.all;
                W         : constant Endpoints.Endpoint := waiting (id);
                saturated : Boolean := False;
                newGen    : EO.Generation := EO.No_Generation;
                ok        : Boolean := False;
                done      : Boolean := False;
                staleT    : Endpoint_Lists.Node;
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                if EO.Check_Receive (E.State, cap.gen) = EO.Authorised then
                    Table.Invalidate (Table.Id (id), saturated);
                    if not saturated then
                        newGen := EO.Generation (Table.Generation_Of (Table.Id (id))) + 1;
                        EO.Revoke (E.State, newGen);
                        Endpoints.Revoke (W, Endpoints.Generation (newGen));
                        ok := True;
                    end if;
                end if;
                Spinlocks.exitCriticalSection (E.Lock);
                if saturated then
                    answer (reply, EA.Limit_Reached);
                    return;
                elsif not ok then
                    answer (reply, EA.Refused_Call);
                    return;
                end if;
                -- Drain stale waiting callers in bounded chunks.
                while not done loop
                    Spinlocks.enterCriticalSection (E.Lock);
                    if EO.Check_Receive (E.State, cap.gen) /= EO.Authorised
                      or else Endpoints.Stale_Part_Empty (W)
                    then
                        done := True;
                    else
                        for k in 1 .. Drain_Chunk loop
                            exit when Endpoints.Stale_Part_Empty (W);
                            walkVisitWaiter (W, staleT);
                            if staleT /= Endpoint_Lists.None then
                                endWaitingCaller (ThreadID (staleT));
                            end if;
                        end loop;
                        done := Endpoints.Stale_Part_Empty (W);
                    end if;
                    Spinlocks.exitCriticalSection (E.Lock);
                end loop;
                answer (reply, EA.Ok);
            end;
        else
            answer (reply, EA.Refused_Call);
        end if;
    end Object_Call;

    procedure Close_Handle (holder : ProcessID; word : Unsigned_64; result : out Unsigned_64) is
        found : Process_Capabilities.Found;
        removed : Caps.Capability;
        dropped : Boolean := False;
    begin
        Spinlocks.enterCriticalSection (tableLock (holder));
        found := Process_Capabilities.Find_Any (proctab (holder).caps, word);
        Spinlocks.exitCriticalSection (tableLock (holder));
        if not found.OK then
            result := Capability_ABI.Refusal_Word (found.Why);
            return;
        end if;
        if found.Cap.capType = Caps.CAP_ENDPOINT_RECV and then found.Cap.object.ref in Created_Id then
            endEndpoint (found.Cap.object.ref, found.Cap.gen, holder, word,
                         PerCPUData.getCurrentThread, dropped);
        end if;
        if dropped then
            result := 0;
            return;
        end if;
        Spinlocks.enterCriticalSection (tableLock (holder));
        Process_Capabilities.Close (proctab (holder).caps, word, removed, result);
        Spinlocks.exitCriticalSection (tableLock (holder));
    end Close_Handle;

    ---------------------------------------------------------------------------
    -- Reply resolution, ending, and closing saved CAP_REPLY (E1 HIGH-6)
    ---------------------------------------------------------------------------
    procedure Reply_Target_Of (cap : Capabilities.Capability;
                               pid : out ProcessID;
                               tid : out ThreadID)
    is
    begin
        pid := NO_PROCESS;
        tid := NO_THREAD;
        if cap.capType /= Caps.CAP_REPLY or else cap.object.ref = 0 then
            return;
        end if;
        if cap.object.ref <= Unsigned_64 (ThreadID'Last) and then
           cap.gen = threadGenerationOf (ThreadID (cap.object.ref))
        then
            tid := ThreadID (cap.object.ref);
            pid := processOf (tid);
            if pid = NO_PROCESS then
                tid := NO_THREAD;
            end if;
        end if;
    end Reply_Target_Of;

    procedure endReplyNoted (cap : Caps.Capability; replier : ProcessID;
                             reason : Reply_End; ended : out Boolean)
    is
        targetPID : ProcessID;
        targetTID : ThreadID;
    begin
        ended := False;
        if cap.capType /= Caps.CAP_REPLY then
            return;
        end if;
        Reply_Target_Of (cap, targetPID, targetTID);
        if targetPID = NO_PROCESS or else targetTID = NO_THREAD then
            return;
        end if;
        Spinlocks.enterCriticalSection (ipcLocks (targetTID));
        if threadGenerationOf (targetTID) = cap.gen
          and then Call_Sequences.Accepts
                     (threadtab (targetTID).state = WAITINGFORREPLY,
                      threadtab (targetTID).callSequence, cap.authorityTag)
        then
            threadtab (targetTID).replyMsg := ENDED_REPLY;
            threadtab (targetTID).callAnswered := True;
            threadtab (targetTID).callSequence :=
              Call_Sequences.Next (threadtab (targetTID).callSequence);
            Spinlocks.enterCriticalSection (lock);
            if threadtab (targetTID).state = WAITINGFORREPLY then
                ready (targetTID);
                ended := True;
            end if;
            Spinlocks.exitCriticalSection (lock);
        end if;
        Spinlocks.exitCriticalSection (ipcLocks (targetTID));
        if ended and then reason = Reply_Displaced then
            TextIO.println
              ("REPLY-ENDED: " & describe (replier) &
               " started a new receive without answering " & describe (targetPID));
        end if;
    end endReplyNoted;

    procedure endReply (cap : Caps.Capability; replier : ProcessID; reason : Reply_End) is
        ignore : Boolean;
    begin
        endReplyNoted (cap, replier, reason, ignore);
    end endReply;

    -- E1 HIGH-6: peek under tableLock(4), release, then acquire target
    -- ipcLock(3b) -> tableLock(4), re-verify handle, close, and wake caller!
    procedure Close_Saved_Reply (holder : ProcessID; word : Unsigned_64; result : out Unsigned_64) is
        found     : Process_Capabilities.Found;
        targetPID : ProcessID;
        targetTID : ThreadID;
        removed   : Caps.Capability;
        matched   : Boolean := False;
    begin
        Spinlocks.enterCriticalSection (tableLock (holder));
        found := Process_Capabilities.Find_Any (proctab (holder).caps, word);
        Spinlocks.exitCriticalSection (tableLock (holder));
        if not found.OK then
            result := Capability_ABI.Refusal_Word (found.Why);
            return;
        end if;
        if found.Cap.capType /= Caps.CAP_REPLY then
            Spinlocks.enterCriticalSection (tableLock (holder));
            Process_Capabilities.Close (proctab (holder).caps, word, removed, result);
            Spinlocks.exitCriticalSection (tableLock (holder));
            return;
        end if;
        Reply_Target_Of (found.Cap, targetPID, targetTID);
        if targetPID = NO_PROCESS or else targetTID = NO_THREAD then
            Spinlocks.enterCriticalSection (tableLock (holder));
            Process_Capabilities.Close (proctab (holder).caps, word, removed, result);
            Spinlocks.exitCriticalSection (tableLock (holder));
            return;
        end if;
        -- Strict ascending order: target ipcLock(3b) -> holder tableLock(4) -> Process.lock(6).
        Spinlocks.enterCriticalSection (ipcLocks (targetTID));
        Spinlocks.enterCriticalSection (tableLock (holder));
        declare
            again : constant Process_Capabilities.Found :=
              Process_Capabilities.Find_Any (proctab (holder).caps, word);
        begin
            if again.OK and then again.Cap.capType = Caps.CAP_REPLY
              and then again.Cap.object.ref = found.Cap.object.ref
              and then again.Cap.gen = found.Cap.gen
              and then again.Cap.authorityTag = found.Cap.authorityTag
            then
                Process_Capabilities.Close (proctab (holder).caps, word, removed, result);
                matched := result = 0;
            end if;
        end;
        Spinlocks.exitCriticalSection (tableLock (holder));
        if matched and then threadGenerationOf (targetTID) = removed.gen
          and then Call_Sequences.Accepts
                     (threadtab (targetTID).state = WAITINGFORREPLY,
                      threadtab (targetTID).callSequence, removed.authorityTag)
        then
            threadtab (targetTID).replyMsg := ENDED_REPLY;
            threadtab (targetTID).callAnswered := True;
            threadtab (targetTID).callSequence :=
              Call_Sequences.Next (threadtab (targetTID).callSequence);
            Spinlocks.enterCriticalSection (lock);
            if threadtab (targetTID).state = WAITINGFORREPLY then
                ready (targetTID);
            end if;
            Spinlocks.exitCriticalSection (lock);
        end if;
        Spinlocks.exitCriticalSection (ipcLocks (targetTID));
        if not matched then
            Spinlocks.enterCriticalSection (tableLock (holder));
            Process_Capabilities.Close (proctab (holder).caps, word, removed, result);
            Spinlocks.exitCriticalSection (tableLock (holder));
        end if;
    end Close_Saved_Reply;

    ---------------------------------------------------------------------------
    -- Handle slot reservation and handle movement helpers
    ---------------------------------------------------------------------------
    -- Caller holds ipcLocks (tid) (level 3b). Acquires tableLock (pid) (level 4).
    procedure setHeldLocked (tid : ThreadID; capacity : Capability_Transfer.Handle_Count;
                             held : out Boolean; why : out Unsigned_64) is
        pid    : constant ProcessID := processOf (tid);
        have   : constant Natural := threadtab (tid).heldSlots;
        status : Tables.Reserve_Status;
        use type Tables.Reserve_Status;
    begin
        held := True;
        why := 0;
        if have = capacity then
            return;
        end if;
        Spinlocks.enterCriticalSection (tableLock (pid));
        if capacity > have then
            Tables.Reserve (proctab (pid).caps, Tables.Slot_Count (capacity - have), status);
            if status = Tables.Held then
                threadtab (tid).heldSlots := capacity;
            else
                held := False;
                why := Capability_ABI.Refusal_Word
                  (case status is
                     when Tables.Past_Limit => Capability_ABI.Limit_Reached,
                     when Tables.No_Room    => Capability_ABI.Table_Full,
                     when Tables.No_Memory  => Capability_ABI.Out_Of_Memory,
                     when Tables.Held       => Capability_ABI.Not_Accepted);
            end if;
        else
            Tables.Unreserve (proctab (pid).caps, Tables.Slot_Count (have - capacity));
            threadtab (tid).heldSlots := capacity;
        end if;
        Spinlocks.exitCriticalSection (tableLock (pid));
    end setHeldLocked;

    procedure Hold_Slots (capacity : Capability_Transfer.Handle_Count;
                          held     : out Boolean;
                          why      : out Unsigned_64) is
        me : constant ThreadID := PerCPUData.getCurrentThread;
    begin
        held := True;
        why := 0;
        if threadtab (me).heldSlots = capacity then
            return;
        end if;
        Spinlocks.enterCriticalSection (ipcLocks (me));
        setHeldLocked (me, capacity, held, why);
        Spinlocks.exitCriticalSection (ipcLocks (me));
    end Hold_Slots;

    -- Trust Domain capability membrane filter (CTX-001, TD-4):
    -- Called under lockTables (spid, rpid) (order 4) before Transfer_Direct
    Membrane_Audit_Count : Unsigned_64 := 0 with Atomic;

    function Endpoint_Policy_Name (K : Trust_Domains.Endpoint_Kind) return String is
      (case K is
          when Trust_Domains.Local_Only      => "Local_Only",
          when Trust_Domains.Broker_Endpoint => "Broker",
          when Trust_Domains.Bridge_Endpoint => "Bridge");

    function Cap_Kind_Name (C : Caps.CapabilityType) return String is
      (case C is
          when Caps.CAP_MEMORY              => "CAP_MEMORY",
          when Caps.CAP_ENDPOINT            => "CAP_ENDPOINT",
          when Caps.CAP_DOMAIN              => "CAP_DOMAIN",
          when Caps.CAP_KERNEL_UPGRADE      => "CAP_KERNEL_UPGRADE",
          when Caps.CAP_NOTIFICATION_OBJECT => "CAP_NOTIFICATION_OBJECT",
          when others                       => "CAP_OTHER");

    function Transfer_Result_Name (R : Trust_Domains.Transfer_Result) return String is
      (case R is
          when Trust_Domains.Transferred               => "Transferred",
          when Trust_Domains.Call_Refused              => "Call_Refused",
          when Trust_Domains.Cap_Stale                 => "Cap_Stale",
          when Trust_Domains.No_Grant_Right            => "No_Grant_Right",
          when Trust_Domains.Would_Amplify             => "Would_Amplify",
          when Trust_Domains.Third_Domain_Smuggle      => "Third_Domain_Smuggle",
          when Trust_Domains.Write_On_Export_RO        => "Write_On_Export_RO",
          when Trust_Domains.Endpoint_Membrane_Refused => "Endpoint_Membrane_Refused");

    -- Cross-domain capability transfer membrane (TD-4): validates every carried
    -- capability and strips RIGHT_GRANT on cross-domain mutable CAP_MEMORY
    -- whenever spid and rpid belong to different Trust Domains. Uses only
    -- atomic Policy_Word reads (lock-free), Memory_Objects.Membrane_Info
    -- (order 5a), and Process.Domains (leaf order 5b): strictly ascending!
    function safeBridgeEpoch (Raw : Unsigned_32) return Trust_Domains.Domain_Epoch is
      (if Raw >= 1 then Trust_Domains.Domain_Epoch (Raw) else 1);

    procedure filterCrossDomainEntries
      (spid, rpid     : ProcessID;
       epPolicy       : Unsigned_64;
       epBridgeEpoch  : Trust_Domains.Domain_Epoch;
       direction      : Trust_Domains.Flow_Direction;
       entries        : in out Capability_Transfer.Entry_Array;
       count          : Capability_Transfer.Handle_Count;
       allowed        : out Boolean;
       why            : out Capability_ABI.Refusal;
       at_entry       : out Capability_Transfer.Handle_Count)
    is
        sSlot : constant Trust_Domains.Domain_Slot := Domains.Slot_Of (spid);
        rSlot : constant Trust_Domains.Domain_Slot := Domains.Slot_Of (rpid);

        procedure Refuse_Cross_Domain
          (Entry_Idx : Capability_Transfer.Handle_Count;
           Cap_Kind  : Caps.CapabilityType;
           Detail    : String)
        is
            Seq : constant Unsigned_64 := Membrane_Audit_Count + 1;
        begin
            Membrane_Audit_Count := Seq;
            if Seq <= 32 or else (Seq mod 64) = 0 then
                TextIO.println
                  ("MEMBRANE-REFUSED #" & Seq'Image &
                   ": caller=" & spid'Image & "(dom" & sSlot'Image &
                   ") target=" & rpid'Image & "(dom" & rSlot'Image &
                   ") cap=" & Cap_Kind_Name (Cap_Kind) &
                   " epPolicy=" & Endpoint_Policy_Name (policyKind (epPolicy)) &
                   " (" & Detail & ")");
            end if;
            allowed := False;
            why := Capability_ABI.Cross_Domain_Refused;
            at_entry := Entry_Idx;
        end Refuse_Cross_Domain;
    begin
        allowed := True;
        why := Capability_ABI.Not_Permitted;
        at_entry := 0;

        if sSlot = rSlot then
            return;
        end if;

        for k in 1 .. count loop
            declare
                found : constant Process_Capabilities.Found :=
                  Process_Capabilities.Find_Any (proctab (spid).caps, entries (k).Source);
            begin
                if found.OK then
                    case found.Cap.capType is
                        when Caps.CAP_MEMORY =>
                            declare
                                live      : Boolean;
                                mOwner    : Trust_Domains.Domain_Slot;
                                mEpoch    : Trust_Domains.Domain_Epoch;
                                exportRO  : Boolean;
                                mode      : constant Trust_Domains.Cap_Transfer_Mode :=
                                  (if entries (k).Mode = Capability_Transfer.Copy
                                   then Trust_Domains.Copy_Cap
                                   else Trust_Domains.Move_Cap);
                                reqRights : constant Caps.CapabilityRights :=
                                  (if entries (k).Mode = Capability_Transfer.Copy
                                   then entries (k).As.Rights
                                   else found.Cap.rights);
                                effRights : Caps.CapabilityRights;
                                tRes      : Trust_Domains.Transfer_Result;
                            begin
                                Memory_Objects.Membrane_Info
                                  (found.Cap, live, mOwner, mEpoch, exportRO);
                                if not live then
                                    allowed := False;
                                    why := Capability_ABI.Stale_Handle;
                                    at_entry := k;
                                    return;
                                end if;
                                Domains.Check_Memory_Transfer
                                  (Sender_Slot      => sSlot,
                                   Receiver_Slot    => rSlot,
                                   Ep_Owner         => policyOwner (epPolicy),
                                   Ep_Epoch         => policyEpoch (epPolicy),
                                   Ep_Kind          => policyKind (epPolicy),
                                   Ep_Bridge_Peer   => policyBridgePeer (epPolicy),
                                   Ep_Bridge_Epoch  => epBridgeEpoch,
                                   Direction        => direction,
                                   Mode             => mode,
                                   Mem_Owner        => mOwner,
                                   Mem_Epoch        => mEpoch,
                                   Sealed_Export_RO => exportRO,
                                   Src_Rights       => found.Cap.rights,
                                   Requested_Rights => reqRights,
                                   Effective_Rights => effRights,
                                   Result           => tRes);
                                if tRes /= Trust_Domains.Transferred then
                                    Refuse_Cross_Domain
                                      (k, Caps.CAP_MEMORY, Transfer_Result_Name (tRes));
                                    return;
                                end if;
                                if entries (k).Mode = Capability_Transfer.Copy then
                                    entries (k).As.Rights := effRights;
                                elsif not exportRO and then found.Cap.rights (Caps.RIGHT_GRANT) then
                                    Refuse_Cross_Domain (k, Caps.CAP_MEMORY, "move-with-grant");
                                    return;
                                end if;
                            end;

                        when Caps.CAP_ENDPOINT =>
                            declare
                                targetRef : constant Table.Element_Ref :=
                                  slot (found.Cap.object.ref);
                                targetPol : Unsigned_64;
                                targetGen : EO.Generation;
                            begin
                                if Table.Is_Absent (targetRef) then
                                    allowed := False;
                                    why := Capability_ABI.Stale_Handle;
                                    at_entry := k;
                                    return;
                                end if;
                                targetGen := EO.Generation (found.Cap.gen);
                                if EO.Check (targetRef.E.State, targetGen) /= EO.Authorised
                                  or else targetRef.E.State.Ended
                                then
                                    allowed := False;
                                    why := Capability_ABI.Stale_Handle;
                                    at_entry := k;
                                    return;
                                end if;
                                targetPol := targetRef.E.Policy_Word;
                                if not Domains.Can_Transfer_Endpoint
                                  (Sender_Slot     => sSlot,
                                   Receiver_Slot   => rSlot,
                                   Ep_Owner        => policyOwner (targetPol),
                                   Ep_Epoch        => policyEpoch (targetPol),
                                   Ep_Kind         => policyKind (targetPol),
                                   Ep_Bridge_Peer  => policyBridgePeer (targetPol),
                                   Ep_Bridge_Epoch => safeBridgeEpoch (targetRef.E.Bridge_Peer_Epoch))
                                then
                                    Refuse_Cross_Domain (k, Caps.CAP_ENDPOINT, "endpoint-not-transferable");
                                    return;
                                end if;
                            end;

                        when Caps.CAP_DOMAIN | Caps.CAP_KERNEL_UPGRADE =>
                            if sSlot /= Trust_Domains.System_Domain_Slot then
                                Refuse_Cross_Domain (k, found.Cap.capType, "non-system-privileged-cap");
                                return;
                            end if;

                        when Caps.CAP_NOTIFICATION_OBJECT =>
                            --  System_Domain may transfer notification handles.
                            --  A non-System client may ONLY transfer a signal-only
                            --  (write-only, non-grantable, non-revocable) thread waker
                            --  to a System_Domain Broker_Endpoint (e.g. CuBit.Channels.Open
                            --  waking the client on desktop/logstore/filesystem rings).
                            if sSlot /= Trust_Domains.System_Domain_Slot then
                                if rSlot /= Trust_Domains.System_Domain_Slot
                                  or else policyKind (epPolicy) /= Trust_Domains.Broker_Endpoint
                                  or else not found.Cap.rights (Caps.RIGHT_WRITE)
                                  or else found.Cap.rights (Caps.RIGHT_READ)
                                  or else found.Cap.rights (Caps.RIGHT_GRANT)
                                  or else found.Cap.rights (Caps.RIGHT_REVOKE)
                                then
                                    Refuse_Cross_Domain (k, Caps.CAP_NOTIFICATION_OBJECT, "waker-requires-system-broker");
                                    return;
                                end if;
                            end if;

                        when others =>
                            --  SEC-027.6 (H6): Default-deny all other capability
                            --  kinds (CAP_PROCESS, CAP_DEBUG_*, CAP_DEVICE_MEM,
                            --  CAP_IOPORT, CAP_IRQ, CAP_VM_CREATE, etc.) when a
                            --  non-System domain transfers across a domain boundary.
                            if sSlot /= Trust_Domains.System_Domain_Slot then
                                Refuse_Cross_Domain
                                  (k, found.Cap.capType, "cap-kind-blocked-across-domain");
                                return;
                            end if;
                    end case;
                end if;
            end;
        end loop;
    end filterCrossDomainEntries;

    -- Caller holds E.Lock (3) and ipcLocks (receiver) (3b).
    -- Acquires tableLock(spid, rpid) (4, ascending) when count > 0.
    procedure meet (sender, receiver : ThreadID;
                    epPolicy         : Unsigned_64;
                    epBridgeEpoch    : Trust_Domains.Domain_Epoch;
                    ok               : out Boolean;
                    why              : out Unsigned_64;
                    at_entry         : out Capability_Transfer.Handle_Count) is
        spid  : constant ProcessID := processOf (sender);
        rpid  : constant ProcessID := processOf (receiver);
        count : constant Natural := threadtab (sender).callCount;
    begin
        threadtab (receiver).recvCount := 0;
        ok := True;
        why := 0;
        at_entry := 0;
        if count = 0 then
            return;
        end if;
        ok := False;
        if count > threadtab (receiver).recvCapacity
          or else count > threadtab (receiver).heldSlots
          or else threadtab (receiver).recvPage = System.Null_Address
          or else spid = rpid
        then
            why := Capability_ABI.Refusal_Word (Capability_ABI.Not_Accepted);
            return;
        end if;
        declare
            use type Process_Capabilities.Transfers.Direct_Status;
            entries : Capability_Transfer.Entry_Array
              with Import, Address => threadtab (sender).callEntries;
            R : Transfer_Bundles.Reply_Page
              with Import, Address => threadtab (receiver).recvPage;
            moved    : Process_Capabilities.Transfers.Direct_Result;
            memOK    : Boolean;
            memWhy   : Capability_ABI.Refusal;
            memAt    : Capability_Transfer.Handle_Count;
        begin
            lockTables (spid, rpid);
            filterCrossDomainEntries
              (spid, rpid, epPolicy, epBridgeEpoch, Trust_Domains.Request_Flow,
               entries, count, memOK, memWhy, memAt);
            if not memOK then
                unlockTables (spid, rpid);
                why := Capability_ABI.Refusal_Word (memWhy);
                at_entry := memAt;
                return;
            end if;
            Process_Capabilities.Transfers.Transfer_Direct
              (proctab (spid).caps, proctab (rpid).caps, entries, count,
               R.Handles, R.Items, moved, Reserved => True);
            if moved.Status = Process_Capabilities.Transfers.Transferred then
                for k in 1 .. count loop
                    if R.Items.Items (k).capType = Caps.CAP_MEMORY then
                        if entries (k).Mode = Capability_Transfer.Copy then
                            Memory_Objects.Copy_Counted_Locked (R.Items.Items (k));
                        else
                            Memory_Objects.Moved_Locked
                              (spid, rpid, entries (k).Source,
                               Tables.To_Word (R.Handles (k)), R.Items.Items (k));
                        end if;
                    end if;
                end loop;
            end if;
            unlockTables (spid, rpid);
            case moved.Status is
                when Process_Capabilities.Transfers.Transferred =>
                    threadtab (receiver).heldSlots := threadtab (receiver).heldSlots - count;
                    threadtab (receiver).recvCount := count;
                    ok := True;
                when Process_Capabilities.Transfers.Entry_Refused =>
                    why := Capability_ABI.Refusal_Word (moved.Why);
                    at_entry := moved.At_Entry;
                when Process_Capabilities.Transfers.Target_Refused =>
                    why := Capability_ABI.Refusal_Word (moved.Target_Why);
            end case;
        end;
    end meet;

    function replyCapacityOf (page : System.Address) return Capability_Transfer.Handle_Count is
    begin
        if page = System.Null_Address then
            return 1;
        end if;
        declare
            P : Transfer_Bundles.Call_Page with Import, Address => page;
        begin
            return P.Reply_Capacity;
        end;
    end replyCapacityOf;

    procedure transferReply
      (mypid, replyTo : ProcessID;
       target         : ThreadID;
       page           : System.Address;
       scratch        : System.Address;
       entries        : in out Capability_Transfer.Entry_Array;
       count          : Capability_Transfer.Handle_Count;
       moved          : out Process_Capabilities.Transfers.Direct_Result)
    is
        use type Process_Capabilities.Transfers.Direct_Status;
        S : Transfer_Bundles.Reply_Page with Import, Address => scratch;
        reserved : constant Boolean :=
          page /= System.Null_Address and then target /= NO_THREAD
          and then count <= threadtab (target).heldSlots;
        memOK    : Boolean;
        memWhy   : Capability_ABI.Refusal;
        memAt    : Capability_Transfer.Handle_Count;
        mySlot   : constant Trust_Domains.Domain_Slot := Domains.Slot_Of (mypid);
        --  SEC-027.6 (H6): Use the real originating endpoint's policy captured
        --  on the calling thread instead of fabricating a synthetic Broker_Endpoint.
        repPol   : constant Unsigned_64 :=
          (if target /= NO_THREAD and then threadtab (target).callEpPolicy /= 0
           then threadtab (target).callEpPolicy
           else packPolicy (mySlot, Domains.Current_Epoch (mySlot),
                            Trust_Domains.Local_Only, Trust_Domains.No_Domain_Slot));
        repBrEp  : constant Trust_Domains.Domain_Epoch :=
          (if target /= NO_THREAD
           then safeBridgeEpoch (threadtab (target).callEpBridgeEpoch)
           else 1);
    begin
        filterCrossDomainEntries
          (mypid, replyTo, repPol, repBrEp, Trust_Domains.Reply_Flow,
           entries, count, memOK, memWhy, memAt);
        if not memOK then
            moved :=
              (Status   => Process_Capabilities.Transfers.Entry_Refused,
               Why      => memWhy,
               At_Entry => memAt);
            return;
        end if;
        Process_Capabilities.Transfers.Transfer_Direct
          (proctab (mypid).caps, proctab (replyTo).caps, entries, count, S.Handles,
           S.Items, moved, Reserved => reserved);
        if moved.Status = Process_Capabilities.Transfers.Transferred then
            for k in 1 .. count loop
                if S.Items.Items (k).capType = Caps.CAP_MEMORY then
                    if entries (k).Mode = Capability_Transfer.Copy then
                        Memory_Objects.Copy_Counted_Locked (S.Items.Items (k));
                    else
                        Memory_Objects.Moved_Locked
                          (mypid, replyTo, entries (k).Source,
                           Tables.To_Word (S.Handles (k)), S.Items.Items (k));
                    end if;
                end if;
            end loop;
        end if;
        if reserved and then moved.Status = Process_Capabilities.Transfers.Transferred then
            threadtab (target).heldSlots := threadtab (target).heldSlots - count;
        end if;
        if moved.Status = Process_Capabilities.Transfers.Transferred
          and then page /= System.Null_Address
        then
            declare
                P : Transfer_Bundles.Call_Page with Import, Address => page;
            begin
                P.Handles := S.Handles;
                P.Reply_Count := count;
            end;
        end if;
    end transferReply;

    procedure stampReply
      (moved   : Process_Capabilities.Transfers.Direct_Result;
       first   : Unsigned_64;
       stamped : in out Message;
       flags   : out Capability_ABI.IPC_Flags)
    is
        use type Process_Capabilities.Transfers.Direct_Status;
    begin
        if moved.Status = Process_Capabilities.Transfers.Transferred then
            flags := (Capability_Transferred => True, others => False);
            stamped.authorityTag := first;
        else
            flags := (Capability_Refused => True, others => False);
            stamped.authorityTag := Capability_ABI.Refusal_Word
              (if moved.Status = Process_Capabilities.Transfers.Target_Refused
               then moved.Target_Why else Capability_ABI.Not_Permitted);
        end if;
    end stampReply;

    ---------------------------------------------------------------------------
    -- Call & Send on a created endpoint
    ---------------------------------------------------------------------------
    procedure resolveSendHandle
      (pid            : ProcessID;
       handle         : Unsigned_64;
       requiredRights : Caps.CapabilityRights;
       epId           : out Unsigned_64;
       epGen          : out EO.Generation;
       authorityTag   : out Caps.Authority_Tag;
       ok             : out Boolean)
    is
        found : Process_Capabilities.Found;
    begin
        epId := 0;
        epGen := EO.No_Generation;
        authorityTag := Caps.NO_AUTHORITY_TAG;
        ok := False;
        Spinlocks.enterCriticalSection (tableLock (pid));
        found := Process_Capabilities.Find (proctab (pid).caps, handle, Caps.CAP_ENDPOINT, requiredRights);
        if found.OK and then found.Cap.object.ref in Created_Id then
            epId := found.Cap.object.ref;
            epGen := found.Cap.gen;
            authorityTag := found.Cap.authorityTag;
            ok := True;
        end if;
        Spinlocks.exitCriticalSection (tableLock (pid));
    end resolveSendHandle;

    -- Core rendezvous Call / Send.
    procedure callCore
      (handle     : Unsigned_64;
       msg        : Message;
       deadlineUs : Clock_Publication.Microseconds;
       oneWay     : Boolean;
       entries    : System.Address;
       count      : Capability_Transfer.Handle_Count;
       capacity   : Capability_Transfer.Handle_Count;
       hasList    : Boolean;
       words      : out Capability_Transfer.Word_Array;
       replyCount : out Capability_Transfer.Handle_Count;
       answered   : out Boolean;
       met        : out Boolean;
       refusal    : out Unsigned_64;
       refusedAt  : out Capability_Transfer.Handle_Count;
       replyTag   : out MessageTag)
    is
        me     : constant ThreadID := PerCPUData.getCurrentThread;
        mypid  : constant ProcessID := PerCPUData.getCurrentPID;
        epId   : Unsigned_64;
        epGen  : EO.Generation;
        badge  : Caps.Authority_Tag;
        ok     : Boolean;
        block  : Boolean := deadlineUs /= Clock_Publication.Microseconds (EA.Now);
        timed  : Boolean := block and then deadlineUs /= Clock_Publication.Microseconds (EA.Forever);
        passed : Boolean := False;
        tsc    : Unsigned_64 := 0;
        page   : System.Address := System.Null_Address;
        stamped : Message;
    begin
        if hasList then
            words := [others => 0];
        end if;
        replyCount := 0;
        answered := False;
        met := False;
        refusal := 0;
        refusedAt := 0;
        replyTag := NULL_TAG;

        threadtab (me).callRefusal := 0;
        if Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc) then
            return;
        end if;
        resolveSendHandle
          (mypid, handle,
           (if oneWay then [Caps.RIGHT_WRITE => True, others => False] else Caps.READ_WRITE),
           epId, epGen, badge, ok);
        if not ok then
            return;
        end if;

        declare
            R : constant Table.Element_Ref := slot (epId);
        begin
            if Table.Is_Absent (R) then
                return;
            end if;

            -- Allocate reply handle buffer and reserve table slots when needed.
            if not oneWay and then capacity > 0 then
                declare
                    held : Boolean;
                    why  : Unsigned_64;
                begin
                    Hold_Slots (capacity, held, why);
                    if not held then
                        refusal := why;
                        threadtab (me).callRefusal := why;
                        return;
                    end if;
                    Transfer_Bundles.Allocate (proctab (mypid).memoryAccount, page);
                    if page = System.Null_Address then
                        refusal := Capability_ABI.Refusal_Word (Capability_ABI.Out_Of_Memory);
                        threadtab (me).callRefusal := refusal;
                        return;
                    end if;
                    declare
                        P : Transfer_Bundles.Call_Page with Import, Address => page;
                    begin
                        P.Reply_Capacity := capacity;
                        P.Reply_Count := 0;
                    end;
                end;
            end if;

            stamped := stampedRequest (msg, badge, Domains.Identity_Of (mypid));
            if not oneWay and then capacity > 0 then
                stamped.tag.ipc.Accepts_Capability := True;
            end if;

            if timed then
                Wait_Timers.Deadline_Of (deadlineUs, tsc, passed);
                if passed then
                    block := False;
                    timed := False;
                end if;
            end if;

            -- Initialize caller IPC state while me is RUNNING (not queued,
            -- not WAITINGFORREPLY, no timer armed yet, and no live CAP_REPLY
            -- matches the new callSequence). sendMsg is only written if we
            -- enter the handle-list or queued path (skipped on plain direct meet).
            threadtab (me).callSequence := Call_Sequences.Next (threadtab (me).callSequence);
            threadtab (me).oneWay := oneWay;
            threadtab (me).callEntries := entries;
            threadtab (me).callCount := count;
            threadtab (me).callTransfer := page;
            threadtab (me).callMet := False;
            threadtab (me).callAnswered := False;
            threadtab (me).callRefusal := 0;
            threadtab (me).callRefusedAt := 0;
            threadtab (me).callWaiting := True;
            threadtab (me).callTarget := NO_PROCESS;
            threadtab (me).callStartMs := Time.msTicks;
            if count > 0 then
                threadtab (me).sendMsg := stamped;
            end if;

            -- Arm deadline before entering E.Lock (level 1 -> released -> level 3).
            if timed then
                threadtab (me).oneWaitKind := Call_Wait;
                threadtab (me).oneWaitObject := Unsigned_32 (epId);
                threadtab (me).oneWaitGen := Unsigned_32 (epGen);
                threadtab (me).oneWaitStatus := Wait_Pending;
                Wait_Timers.Arm (me, tsc);
            end if;

            declare
                E       : Kernel_Endpoint renames R.E.all;
                W       : constant Endpoints.Endpoint := waiting (epId);
                recT    : ThreadID := NO_THREAD;
                needSleep : Boolean := False;
                earlyDone : Boolean := False;
                meetOk  : Boolean := False;
                meetWhy : Unsigned_64 := 0;
                meetAt  : Capability_Transfer.Handle_Count := 0;
                callSeq : constant Unsigned_64 := threadtab (me).callSequence;
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                if EO.Check (E.State, epGen) /= EO.Authorised then
                    Spinlocks.exitCriticalSection (E.Lock);
                    earlyDone := True;
                elsif not Domains.Can_Call_Endpoint
                            (Caller_Slot     => Domains.Slot_Of (mypid),
                             Ep_Owner        => policyOwner (E.Policy_Word),
                             Ep_Epoch        => policyEpoch (E.Policy_Word),
                             Ep_Kind         => policyKind (E.Policy_Word),
                             Ep_Bridge_Peer  => policyBridgePeer (E.Policy_Word),
                             Ep_Bridge_Epoch => safeBridgeEpoch (E.Bridge_Peer_Epoch))
                then
                    declare
                        callerSlot : constant Trust_Domains.Domain_Slot := Domains.Slot_Of (mypid);
                        ownerSlot  : constant Trust_Domains.Domain_Slot :=
                          policyOwner (E.Policy_Word);
                        whyCode    : constant Capability_ABI.Refusal :=
                          (if Domains.Is_Frozen (callerSlot) or else Domains.Is_Frozen (ownerSlot)
                           then Capability_ABI.Domain_Frozen
                           else Capability_ABI.Cross_Domain_Refused);
                    begin
                        Spinlocks.exitCriticalSection (E.Lock);
                        refusal := Capability_ABI.Refusal_Word (whyCode);
                        threadtab (me).callRefusal := refusal;
                        earlyDone := True;
                    end;
                elsif timed and then threadtab (me).oneWaitStatus = Wait_Timed_Out then
                    Spinlocks.exitCriticalSection (E.Lock);
                    Spinlocks.enterCriticalSection (ipcLocks (me));
                    threadtab (me).replyMsg := TIMEOUT_REPLY;
                    threadtab (me).callAnswered := True;
                    Spinlocks.exitCriticalSection (ipcLocks (me));
                    earlyDone := True;
                else
                    -- Record endpoint creator as callTarget for stuck-call diagnostics
                    -- and capture real endpoint policy for Reply_Flow membrane checks.
                    threadtab (me).callEpPolicy := E.Policy_Word;
                    threadtab (me).callEpBridgeEpoch := E.Bridge_Peer_Epoch;
                    if E.Payer.PID /= NO_PROCESS then
                        threadtab (me).callTarget := E.Payer.PID;
                    end if;
                    -- Try to claim a waiting receiver off E.Receivers (E1 CRITICAL-1).
                    -- Fast path when count = 0 (no handle transfer): deliver and
                    -- readySync in a single E.Lock -> Process.lock hold!
                    Spinlocks.enterCriticalSection (lock);
                    declare
                        cur  : ThreadID := E.Recv_Head;
                        nxt  : ThreadID;
                    begin
                        while cur /= NO_THREAD loop
                            nxt := threadtab (cur).recvNext;
                            if threadtab (cur).state /= RECEIVING then
                                unlinkReceiver (E, cur);
                            elsif not threadtab (cur).waitActivityOnly then
                                unlinkReceiver (E, cur);
                                recT := cur;
                                if count = 0 then
                                    threadtab (recT).recvCount := 0;
                                    threadtab (recT).recvMsg := stamped;
                                    threadtab (recT).recvExpectedFrom := mypid;
                                    threadtab (recT).recvOutcome := Recv_Message;
                                    if not oneWay then
                                        threadtab (recT).replyCap :=
                                          (capType      => Caps.CAP_REPLY,
                                           rights       => replyRights (stamped),
                                           authorityTag => callSeq,
                                           object       => (ref => Unsigned_64 (me), param => 0),
                                           gen          => threadGenerationOf (me));
                                    end if;
                                    noteRequest (E.Payer.PID, epId);
                                    threadtab (me).callMet := True;
                                    noteWake (processOf (recT));
                                    lendUrgency (recT);
                                    if oneWay then
                                        threadtab (me).replyMsg.tag.label := Unsigned_32 (EA.Taken);
                                        threadtab (me).callAnswered := True;
                                        ready (recT);
                                        earlyDone := True;
                                    else
                                        threadtab (me).state := WAITINGFORREPLY;
                                        needSleep := True;
                                    end if;
                                else
                                    threadtab (recT).state := MEETING;
                                end if;
                                exit;
                            end if;
                            cur := nxt;
                        end loop;
                    end;

                    if recT /= NO_THREAD and then count = 0 then
                        -- Release E.Lock while keeping Process.lock (numCLI 2 -> 1),
                        -- then hand this CPU straight to recT without enqueue/detach.
                        Spinlocks.exitCriticalSection (E.Lock);
                        if needSleep then
                            handoffDirectLocked (recT);
                            needSleep := False;
                        end if;
                        Spinlocks.exitCriticalSection (lock);
                    else
                        Spinlocks.exitCriticalSection (lock);
                    end if;

                    if recT /= NO_THREAD and then count = 0 then
                        null;
                    elsif recT /= NO_THREAD then
                        -- Meeting directly with claimed receiver recT (in MEETING state).
                        Spinlocks.enterCriticalSection (ipcLocks (recT));
                        meet (me, recT, E.Policy_Word,
                              safeBridgeEpoch (E.Bridge_Peer_Epoch),
                              meetOk, meetWhy, meetAt);
                        if meetOk then
                            declare
                                delivered : Message := stamped;
                            begin
                                delivered.tag.ipc.Capability_Offered :=
                                  threadtab (recT).recvCount > 0;
                                threadtab (recT).recvMsg := delivered;
                                threadtab (recT).recvExpectedFrom := mypid;
                                threadtab (recT).recvOutcome := Recv_Message;
                                if not oneWay then
                                    threadtab (recT).replyCap :=
                                      (capType      => Caps.CAP_REPLY,
                                       rights       => replyRights (delivered),
                                       authorityTag => callSeq,
                                       object       => (ref => Unsigned_64 (me), param => 0),
                                       gen          => threadGenerationOf (me));
                                end if;
                            end;
                        end if;
                        Spinlocks.exitCriticalSection (ipcLocks (recT));

                        if not meetOk then
                            -- Refused: return recT to E.Receivers (or wake if bound notif arrived).
                            Spinlocks.enterCriticalSection (lock);
                            declare
                                rpid : constant ProcessID := processOf (recT);
                            begin
                                if threadtab (recT).boundPending then
                                    threadtab (recT).boundPending := False;
                                    threadtab (recT).recvOutcome := Recv_Notification;
                                    ready (recT);
                                elsif rpid /= NO_PROCESS and then proctab (rpid).eventWakePending then
                                    proctab (rpid).eventWakePending := False;
                                    threadtab (recT).recvOutcome := Recv_Notification;
                                    ready (recT);
                                else
                                    pushReceiverHead (E, epId, recT);
                                    threadtab (recT).state := RECEIVING;
                                end if;
                            end;
                            Spinlocks.exitCriticalSection (lock);
                            Spinlocks.exitCriticalSection (E.Lock);
                            Spinlocks.enterCriticalSection (ipcLocks (me));
                            threadtab (me).callRefusal := meetWhy;
                            threadtab (me).callRefusedAt := meetAt;
                            Spinlocks.exitCriticalSection (ipcLocks (me));
                            earlyDone := True;
                        else
                            -- Meeting succeeded!
                            noteRequest (E.Payer.PID, epId);
                            Spinlocks.enterCriticalSection (ipcLocks (me));
                            threadtab (me).callMet := True;
                            if oneWay then
                                threadtab (me).replyMsg.tag.label := Unsigned_32 (EA.Taken);
                                threadtab (me).callAnswered := True;
                            end if;
                            Spinlocks.exitCriticalSection (ipcLocks (me));

                            Spinlocks.enterCriticalSection (lock);
                            noteWake (processOf (recT));
                            lendUrgency (recT);
                            if oneWay then
                                ready (recT);
                                earlyDone := True;
                            else
                                threadtab (me).state := WAITINGFORREPLY;
                                readySync (recT);
                                needSleep := True;
                            end if;
                            Spinlocks.exitCriticalSection (lock);
                            Spinlocks.exitCriticalSection (E.Lock);
                        end if;
                    elsif not block then
                        -- Non-blocking (Now) and no receiver waiting.
                        Spinlocks.exitCriticalSection (E.Lock);
                        Spinlocks.enterCriticalSection (ipcLocks (me));
                        threadtab (me).replyMsg := TIMEOUT_REPLY;
                        threadtab (me).callAnswered := True;
                        Spinlocks.exitCriticalSection (ipcLocks (me));
                        earlyDone := True;
                    else
                        -- Queue caller on Endpoints and wake any activity waiters.
                        if count = 0 then
                            threadtab (me).sendMsg := stamped;
                        end if;
                        declare
                            joined : Boolean;
                        begin
                            waitOnEndpoint (W, mypid, me, joined);
                            if not joined then
                                Spinlocks.exitCriticalSection (E.Lock);
                                earlyDone := True;
                            else
                                noteRequest (E.Payer.PID, epId);
                                Spinlocks.enterCriticalSection (lock);
                                threadtab (me).state := SENDING;
                                declare
                                    cur : ThreadID := E.Recv_Head;
                                    nxt : ThreadID;
                                begin
                                    while cur /= NO_THREAD loop
                                        nxt := threadtab (cur).recvNext;
                                        if threadtab (cur).state /= RECEIVING then
                                            unlinkReceiver (E, cur);
                                        elsif threadtab (cur).waitActivityOnly then
                                            unlinkReceiver (E, cur);
                                            threadtab (cur).recvOutcome := Recv_Message;
                                            noteWake (processOf (cur));
                                            lendUrgency (cur);
                                            ready (cur);
                                        end if;
                                        cur := nxt;
                                    end loop;
                                end;
                                Spinlocks.exitCriticalSection (lock);
                                Spinlocks.exitCriticalSection (E.Lock);
                                needSleep := True;
                            end if;
                        end;
                    end if;
                end if;

                if needSleep and then not earlyDone then
                    yieldToSyncWakee;
                end if;
            end;

            -- Disarm timer BEFORE clearing callWaiting so Time_Out_Call cannot
            -- race our cleanup.
            if timed then
                Wait_Timers.Disarm (me);
                threadtab (me).oneWaitKind := No_One_Wait;
            end if;

            -- Collect final outcome. On the common plain answered path (no timer,
            -- no transfer page, reply already advanced callSequence under ipcLocks(me)
            -- before waking me), no concurrent responder or timer can match callSequence.
            if not timed and then page = System.Null_Address
              and then threadtab (me).callAnswered
            then
                threadtab (me).callWaiting := False;
                met := threadtab (me).callMet;
                answered := True;
                refusal := threadtab (me).callRefusal;
                refusedAt := threadtab (me).callRefusedAt;
                replyTag := threadtab (me).replyMsg.tag;
                threadtab (me).callEntries := System.Null_Address;
                threadtab (me).callCount := 0;
            else
                Spinlocks.enterCriticalSection (ipcLocks (me));
                threadtab (me).callWaiting := False;
                met := threadtab (me).callMet;
                answered := threadtab (me).callAnswered;
                refusal := threadtab (me).callRefusal;
                refusedAt := threadtab (me).callRefusedAt;
                replyTag := (if answered then threadtab (me).replyMsg.tag else NULL_TAG);
                page := threadtab (me).callTransfer;
                threadtab (me).callTransfer := System.Null_Address;
                threadtab (me).callEntries := System.Null_Address;
                threadtab (me).callCount := 0;
                Spinlocks.exitCriticalSection (ipcLocks (me));
            end if;

            if page /= System.Null_Address then
                if hasList and then answered then
                    declare
                        P : Transfer_Bundles.Call_Page with Import, Address => page;
                    begin
                        replyCount := P.Reply_Count;
                        for K in 1 .. replyCount loop
                            words (K) := Tables.To_Word (P.Handles (K));
                        end loop;
                    end;
                end if;
                Transfer_Bundles.Release (page);
            end if;
        end;
    end callCore;

    procedure Call_Plain_Fast (handle : in  Unsigned_64;
                               msg    : in  Message;
                               reply  : out Message)
    is
        me      : constant ThreadID := PerCPUData.getCurrentThread;
        mypid   : constant ProcessID := PerCPUData.getCurrentPID;
        found   : Process_Capabilities.Found;
        epId    : Unsigned_64;
        epGen   : EO.Generation;
        badge   : Caps.Authority_Tag;
        stamped : Message;
    begin
        reply := NULL_MESSAGE;
        threadtab (me).callRefusal := 0;
        if Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc) then
            threadtab (me).callRefusal :=
              Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
            return;
        end if;

        Spinlocks.enterCriticalSection (tableLock (mypid));
        found := Process_Capabilities.Find
          (proctab (mypid).caps, handle, Caps.CAP_ENDPOINT,
           [Caps.RIGHT_WRITE => True, others => False]);
        Spinlocks.exitCriticalSection (tableLock (mypid));
        if not found.OK or else found.Cap.object.ref not in Created_Id then
            return;
        end if;
        epId  := found.Cap.object.ref;
        epGen := found.Cap.gen;
        badge := found.Cap.authorityTag;

        declare
            R : constant Table.Element_Ref := slot (epId);
        begin
            if Table.Is_Absent (R) then
                return;
            end if;

            stamped := stampedRequest (msg, badge, Domains.Identity_Of (mypid));
            threadtab (me).callSequence := Call_Sequences.Next (threadtab (me).callSequence);
            threadtab (me).oneWay := False;
            threadtab (me).callEntries := System.Null_Address;
            threadtab (me).callCount := 0;
            threadtab (me).callTransfer := System.Null_Address;
            threadtab (me).callMet := False;
            threadtab (me).callAnswered := False;
            threadtab (me).callRefusedAt := 0;
            threadtab (me).callWaiting := True;
            threadtab (me).callTarget := NO_PROCESS;
            threadtab (me).callStartMs := Time.msTicks;

            declare
                E         : Kernel_Endpoint renames R.E.all;
                W         : constant Endpoints.Endpoint := waiting (epId);
                recT      : ThreadID := NO_THREAD;
                needSleep : Boolean := False;
                callSeq   : constant Unsigned_64 := threadtab (me).callSequence;
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                if EO.Check (E.State, epGen) /= EO.Authorised then
                    Spinlocks.exitCriticalSection (E.Lock);
                elsif not Domains.Can_Call_Endpoint
                            (Caller_Slot     => Domains.Slot_Of (mypid),
                             Ep_Owner        => policyOwner (E.Policy_Word),
                             Ep_Epoch        => policyEpoch (E.Policy_Word),
                             Ep_Kind         => policyKind (E.Policy_Word),
                             Ep_Bridge_Peer  => policyBridgePeer (E.Policy_Word),
                             Ep_Bridge_Epoch => safeBridgeEpoch (E.Bridge_Peer_Epoch))
                then
                    declare
                        callerSlot : constant Trust_Domains.Domain_Slot := Domains.Slot_Of (mypid);
                        ownerSlot  : constant Trust_Domains.Domain_Slot :=
                          policyOwner (E.Policy_Word);
                        whyCode    : constant Capability_ABI.Refusal :=
                          (if Domains.Is_Frozen (callerSlot) or else Domains.Is_Frozen (ownerSlot)
                           then Capability_ABI.Domain_Frozen
                           else Capability_ABI.Cross_Domain_Refused);
                    begin
                        Spinlocks.exitCriticalSection (E.Lock);
                        threadtab (me).callRefusal := Capability_ABI.Refusal_Word (whyCode);
                    end;
                else
                    threadtab (me).callEpPolicy := E.Policy_Word;
                    threadtab (me).callEpBridgeEpoch := E.Bridge_Peer_Epoch;
                    if E.Payer.PID /= NO_PROCESS then
                        threadtab (me).callTarget := E.Payer.PID;
                    end if;
                    Spinlocks.enterCriticalSection (lock);
                    declare
                        cur : ThreadID := E.Recv_Head;
                        nxt : ThreadID;
                    begin
                        while cur /= NO_THREAD loop
                            nxt := threadtab (cur).recvNext;
                            if threadtab (cur).state /= RECEIVING then
                                unlinkReceiver (E, cur);
                            elsif not threadtab (cur).waitActivityOnly then
                                unlinkReceiver (E, cur);
                                recT := cur;
                                threadtab (recT).recvCount := 0;
                                threadtab (recT).recvMsg := stamped;
                                threadtab (recT).recvExpectedFrom := mypid;
                                threadtab (recT).recvOutcome := Recv_Message;
                                threadtab (recT).replyCap :=
                                  (capType      => Caps.CAP_REPLY,
                                   rights       => replyRights (stamped),
                                   authorityTag => callSeq,
                                   object       => (ref => Unsigned_64 (me), param => 0),
                                   gen          => threadGenerationOf (me));
                                noteRequest (E.Payer.PID, epId);
                                threadtab (me).callMet := True;
                                noteWake (processOf (recT));
                                lendUrgency (recT);
                                threadtab (me).state := WAITINGFORREPLY;
                                exit;
                            end if;
                            cur := nxt;
                        end loop;
                    end;

                    if recT /= NO_THREAD then
                        Spinlocks.exitCriticalSection (E.Lock);
                        handoffDirectLocked (recT);
                        Spinlocks.exitCriticalSection (lock);
                    else
                        Spinlocks.exitCriticalSection (lock);
                        threadtab (me).sendMsg := stamped;
                        declare
                            joined : Boolean;
                        begin
                            waitOnEndpoint (W, mypid, me, joined);
                            if not joined then
                                Spinlocks.exitCriticalSection (E.Lock);
                            else
                                noteRequest (E.Payer.PID, epId);
                                Spinlocks.enterCriticalSection (lock);
                                threadtab (me).state := SENDING;
                                declare
                                    cur : ThreadID := E.Recv_Head;
                                    nxt : ThreadID;
                                begin
                                    while cur /= NO_THREAD loop
                                        nxt := threadtab (cur).recvNext;
                                        if threadtab (cur).state /= RECEIVING then
                                            unlinkReceiver (E, cur);
                                        elsif threadtab (cur).waitActivityOnly then
                                            unlinkReceiver (E, cur);
                                            threadtab (cur).recvOutcome := Recv_Message;
                                            noteWake (processOf (cur));
                                            lendUrgency (cur);
                                            ready (cur);
                                        end if;
                                        cur := nxt;
                                    end loop;
                                end;
                                Spinlocks.exitCriticalSection (lock);
                                Spinlocks.exitCriticalSection (E.Lock);
                                needSleep := True;
                            end if;
                        end;
                    end if;
                end if;

                if needSleep then
                    yieldToSyncWakee;
                end if;
            end;

            if threadtab (me).callAnswered then
                threadtab (me).callWaiting := False;
                reply := threadtab (me).replyMsg;
            else
                Spinlocks.enterCriticalSection (ipcLocks (me));
                threadtab (me).callWaiting := False;
                if threadtab (me).callAnswered then
                    reply := threadtab (me).replyMsg;
                end if;
                Spinlocks.exitCriticalSection (ipcLocks (me));
            end if;
        end;
    end Call_Plain_Fast;

    function Call_Plain (handle     : Unsigned_64;
                         msg        : Message;
                         deadlineUs : Clock_Publication.Microseconds;
                         oneWay     : Boolean := False) return MessageTag
    is
        dummyWords : Capability_Transfer.Word_Array;
        dummyCount, dummyRefusedAt : Capability_Transfer.Handle_Count;
        answered, met : Boolean;
        refusal : Unsigned_64;
        tag : MessageTag;
    begin
        callCore
          (handle     => handle,
           msg        => msg,
           deadlineUs => deadlineUs,
           oneWay     => oneWay,
           entries    => System.Null_Address,
           count      => 0,
           capacity   => 0,
           hasList    => False,
           words      => dummyWords,
           replyCount => dummyCount,
           answered   => answered,
           met        => met,
           refusal    => refusal,
           refusedAt  => dummyRefusedAt,
           replyTag   => tag);
        return tag;
    end Call_Plain;

    function Call_Listed
        (handle     : Unsigned_64;
         msg        : Message;
         deadlineUs : Clock_Publication.Microseconds;
         oneWay     : Boolean;
         entries    : System.Address;
         count      : Capability_Transfer.Handle_Count;
         capacity   : Capability_Transfer.Handle_Count;
         words      : out Capability_Transfer.Word_Array;
         replyCount : out Capability_Transfer.Handle_Count;
         answered   : out Boolean;
         met        : out Boolean;
         refusal    : out Unsigned_64;
         refusedAt  : out Capability_Transfer.Handle_Count) return MessageTag
    is
        tag : MessageTag;
    begin
        callCore
          (handle     => handle,
           msg        => msg,
           deadlineUs => deadlineUs,
           oneWay     => oneWay,
           entries    => entries,
           count      => count,
           capacity   => capacity,
           hasList    => True,
           words      => words,
           replyCount => replyCount,
           answered   => answered,
           met        => met,
           refusal    => refusal,
           refusedAt  => refusedAt,
           replyTag   => tag);
        return tag;
    end Call_Listed;

    ---------------------------------------------------------------------------
    -- Receive on a CAP_ENDPOINT_RECV handle (ReplyRecv 155 receive phase)
    ---------------------------------------------------------------------------
    procedure Receive_On_Endpoint
        (recvHandle     : in  Unsigned_64;
         deadlineUs     : in  Clock_Publication.Microseconds;
         capacity       : in  Capability_Transfer.Handle_Count;
         page           : in  System.Address;
         from           : out ProcessID;
         msg            : out Message;
         count          : out Capability_Transfer.Handle_Count;
         outcome        : out Recv_Outcome;
         directWakee    : in  ThreadID := NO_THREAD;
         directWakeeGen : in  Capabilities.Generation := 0)
    is
        me        : constant ThreadID := PerCPUData.getCurrentThread;
        mypid     : constant ProcessID := PerCPUData.getCurrentPID;
        displaced : Caps.Capability;
        found     : Process_Capabilities.Found;
        epId      : Unsigned_64;
        epLife    : EO.Generation;
        is_poll   : constant Boolean := deadlineUs = Clock_Publication.Microseconds (EA.Now);
        block     : Boolean := not is_poll;
        timed     : Boolean := block and then deadlineUs /= Clock_Publication.Microseconds (EA.Forever);
        passed    : Boolean := False;
        tsc       : Unsigned_64 := 0;
        slept     : Boolean := False;
        wakee     : ThreadID := directWakee;
        wakeeGen  : constant Capabilities.Generation := directWakeeGen;

        procedure releaseWakee is
            w : constant ThreadID := wakee;
        begin
            if w = NO_THREAD then
                return;
            end if;
            wakee := NO_THREAD;
            Spinlocks.enterCriticalSection (lock);
            if threadtab (w).state = WAITINGFORREPLY
              and then threadGenerationOf (w) = wakeeGen
            then
                lendUrgency (w);
                ready (w);
            end if;
            Spinlocks.exitCriticalSection (lock);
        end releaseWakee;
    begin
        from := NO_PROCESS;
        msg := NULL_MESSAGE;
        count := 0;
        outcome := Recv_Refused;

        -- Rule 3 (BUG-004): capture any unanswered current reply before
        -- receiving, but defer waking the displaced caller until after our
        -- initial queue check (or before entering RECEIVING) so a displaced
        -- caller on another CPU cannot race into an empty poll (deadline = 0).
        -- me is RUNNING, so replyCap and recv* are exclusively owned by me.
        Caps.Operations.replaceReplyCap
          (slot => threadtab (me).replyCap,
           incoming => Caps.NULL_CAPABILITY,
           displaced => displaced);
        threadtab (me).recvCapacity := capacity;
        threadtab (me).recvPage := page;
        threadtab (me).recvCount := 0;

        -- Resolve the CAP_ENDPOINT_RECV handle.
        Spinlocks.enterCriticalSection (tableLock (mypid));
        found := Process_Capabilities.Find
          (proctab (mypid).caps, recvHandle, Caps.CAP_ENDPOINT_RECV,
           [Caps.RIGHT_READ => True, others => False]);
        Spinlocks.exitCriticalSection (tableLock (mypid));
        if not found.OK or else found.Cap.object.ref not in Created_Id then
            releaseWakee;
            if displaced.capType = Caps.CAP_REPLY then
                endReply (displaced, mypid, Reply_Displaced);
            end if;
            threadtab (me).recvCapacity := 0;
            outcome := Recv_Refused;
            return;
        end if;
        epId := found.Cap.object.ref;
        epLife := found.Cap.gen;

        declare
            R : constant Table.Element_Ref := slot (epId);
        begin
            if Table.Is_Absent (R) then
                releaseWakee;
                if displaced.capType = Caps.CAP_REPLY then
                    endReply (displaced, mypid, Reply_Displaced);
                end if;
                threadtab (me).recvCapacity := 0;
                outcome := Recv_Ended;
                return;
            end if;

            if timed then
                Wait_Timers.Deadline_Of (deadlineUs, tsc, passed);
                if passed then
                    block := False;
                    timed := False;
                end if;
            end if;

            if timed then
                threadtab (me).oneWaitKind := Recv_Wait;
                threadtab (me).oneWaitObject := Unsigned_32 (epId);
                threadtab (me).oneWaitGen := Unsigned_32 (epLife);
                threadtab (me).oneWaitStatus := Wait_Pending;
                Wait_Timers.Arm (me, tsc);
            end if;

            declare
                E : Kernel_Endpoint renames R.E.all;
                W : constant Endpoints.Endpoint := waiting (epId);
                sender : Endpoints.Waiter;
                senderT : ThreadID;
                meetOk : Boolean;
                meetWhy : Unsigned_64;
                meetAt : Capability_Transfer.Handle_Count;
                gotMsg : Boolean := False;
                callSeq : Unsigned_64 := 0;
                isOneWay : Boolean := False;
                retryAfterDisplace : Boolean;
            begin
                loop
                    retryAfterDisplace := False;
                    Spinlocks.enterCriticalSection (E.Lock);
                    if EO.Check_Receive (E.State, epLife) /= EO.Authorised then
                        Spinlocks.exitCriticalSection (E.Lock);
                        outcome := Recv_Ended;
                    else
                        -- Try to take a waiting caller from Endpoints.
                        for attempt in 1 .. Refusals_Per_Take loop
                            exit when Endpoints.Is_Empty (W);
                            if Endpoints.Is_Stale (Endpoints.Next_Waiter (W), W) then
                                refuseStaleWaiter (W, sender);
                                endWaitingCaller (ThreadID (sender));
                            else
                                takeWaiter (W, sender);
                                senderT := ThreadID (sender);
                                -- Re-verify sender's domain call admission at dequeue time
                                -- (defeats TOCTOU if sender was frozen/revoked while queued).
                                declare
                                    sDom : constant Trust_Domains.Domain_Slot :=
                                      Domains.Slot_Of (processOf (senderT));
                                begin
                                    if not Domains.Can_Call_Endpoint
                                      (Caller_Slot     => sDom,
                                       Ep_Owner        => policyOwner (E.Policy_Word),
                                       Ep_Epoch        => policyEpoch (E.Policy_Word),
                                       Ep_Kind         => policyKind (E.Policy_Word),
                                       Ep_Bridge_Peer  => policyBridgePeer (E.Policy_Word),
                                       Ep_Bridge_Epoch => safeBridgeEpoch (E.Bridge_Peer_Epoch))
                                    then
                                        meetOk := False;
                                        meetWhy := Capability_ABI.Refusal_Word
                                          (if Domains.Is_Frozen (sDom)
                                           then Capability_ABI.Domain_Frozen
                                           else Capability_ABI.Cross_Domain_Refused);
                                        meetAt := 0;
                                        count := 0;
                                    else
                                        -- Perform handle transfer under E(3) -> ipcLocks(me)(3b) -> tables(4).
                                        Spinlocks.enterCriticalSection (ipcLocks (me));
                                        meet (senderT, me, E.Policy_Word,
                                              safeBridgeEpoch (E.Bridge_Peer_Epoch),
                                              meetOk, meetWhy, meetAt);
                                        count := threadtab (me).recvCount;
                                        Spinlocks.exitCriticalSection (ipcLocks (me));
                                    end if;
                                end;
                                if not meetOk then
                                    Spinlocks.enterCriticalSection (ipcLocks (senderT));
                                    threadtab (senderT).callRefusal := meetWhy;
                                    threadtab (senderT).callRefusedAt := meetAt;
                                    Spinlocks.enterCriticalSection (lock);
                                    if threadtab (senderT).state = SENDING then
                                        ready (senderT);
                                    end if;
                                    Spinlocks.exitCriticalSection (lock);
                                    Spinlocks.exitCriticalSection (ipcLocks (senderT));
                                else
                                    msg := threadtab (senderT).sendMsg;
                                    msg.tag.ipc.Capability_Offered := count > 0;
                                    from := processOf (senderT);
                                    isOneWay := threadtab (senderT).oneWay;

                                    Spinlocks.enterCriticalSection (ipcLocks (senderT));
                                    threadtab (senderT).callMet := True;
                                    callSeq := threadtab (senderT).callSequence;
                                    if isOneWay then
                                        threadtab (senderT).replyMsg.tag.label :=
                                          Unsigned_32 (EA.Taken);
                                        threadtab (senderT).callAnswered := True;
                                    end if;
                                    Spinlocks.enterCriticalSection (lock);
                                    if isOneWay then
                                        if threadtab (senderT).state = SENDING then
                                            lendUrgency (senderT);
                                            ready (senderT);
                                        end if;
                                    else
                                        threadtab (senderT).state := WAITINGFORREPLY;
                                    end if;
                                    Spinlocks.exitCriticalSection (lock);
                                    Spinlocks.exitCriticalSection (ipcLocks (senderT));

                                    if not isOneWay then
                                        Spinlocks.enterCriticalSection (ipcLocks (me));
                                        threadtab (me).replyCap :=
                                          (capType      => Caps.CAP_REPLY,
                                           rights       => replyRights (msg),
                                           authorityTag => callSeq,
                                           object       => (ref => Unsigned_64 (senderT), param => 0),
                                           gen          => threadGenerationOf (senderT));
                                        Spinlocks.exitCriticalSection (ipcLocks (me));
                                    end if;
                                    gotMsg := True;
                                    outcome := Recv_Message;
                                    exit;
                                end if;
                            end if;
                        end loop;

                        if gotMsg then
                            Spinlocks.exitCriticalSection (E.Lock);
                        else
                            -- No waiting caller: a non-blocking poll (deadline = Now)
                            -- inspects queued IPC callers only and must never consume
                            -- boundPending or eventWakePending (otherwise polling IPC
                            -- after arming a shared-memory ring doorbell eats the wake
                            -- right before a blocking Receive_Until sleeps).
                            Spinlocks.enterCriticalSection (lock);
                            if is_poll then
                                outcome := Recv_Timed_Out;
                            elsif threadtab (me).boundPending then
                                threadtab (me).boundPending := False;
                                outcome := Recv_Notification;
                            elsif proctab (mypid).eventWakePending then
                                proctab (mypid).eventWakePending := False;
                                outcome := Recv_Notification;
                            elsif not block or else
                              (timed and then threadtab (me).oneWaitStatus = Wait_Timed_Out)
                            then
                                outcome := Recv_Timed_Out;
                            elsif displaced.capType = Caps.CAP_REPLY then
                                -- End displaced caller while RUNNING (no locks held)
                                -- before entering RECEIVING.
                                retryAfterDisplace := True;
                            else
                                pushReceiverTail (E, epId, me, activityOnly => False);
                                threadtab (me).recvOutcome := Recv_Pending;
                                threadtab (me).state := RECEIVING;
                                slept := True;
                            end if;
                            if slept then
                                -- Drop E.Lock while keeping Process.lock (numCLI 2 -> 1),
                                -- then hand this CPU straight to our replied caller with
                                -- zero runqueue enqueue/detach (or yieldToSyncWakeeLocked).
                                Spinlocks.exitCriticalSection (E.Lock);
                                if wakee /= NO_THREAD then
                                    declare
                                        w : constant ThreadID := wakee;
                                    begin
                                        wakee := NO_THREAD;
                                        if threadtab (w).state = WAITINGFORREPLY
                                          and then threadGenerationOf (w) = wakeeGen
                                        then
                                            lendUrgency (w);
                                            handoffDirectLocked (w);
                                        else
                                            yieldToSyncWakeeLocked;
                                        end if;
                                    end;
                                else
                                    yieldToSyncWakeeLocked;
                                end if;
                                Spinlocks.exitCriticalSection (lock);
                            else
                                Spinlocks.exitCriticalSection (lock);
                                Spinlocks.exitCriticalSection (E.Lock);
                            end if;
                        end if;
                    end if;

                    releaseWakee;
                    if displaced.capType = Caps.CAP_REPLY then
                        endReply (displaced, mypid, Reply_Displaced);
                        displaced := Caps.NULL_CAPABILITY;
                    end if;
                    exit when not retryAfterDisplace;
                end loop;

                if slept then
                    -- Lazily unlink if woken by Wake_Bound_Thread / Wake_Process_Event.
                    if threadtab (me).waitEndpoint /= 0 then
                        Spinlocks.enterCriticalSection (E.Lock);
                        if threadtab (me).waitEndpoint = epId
                          and then E.State.Life = epLife
                        then
                            unlinkReceiver (E, me);
                        end if;
                        Spinlocks.exitCriticalSection (E.Lock);
                    end if;
                    outcome := threadtab (me).recvOutcome;
                    if outcome = Recv_Message then
                        from := threadtab (me).recvExpectedFrom;
                        msg := threadtab (me).recvMsg;
                        count := threadtab (me).recvCount;
                    end if;
                end if;
            end;

            if timed then
                Wait_Timers.Disarm (me);
                threadtab (me).oneWaitKind := No_One_Wait;
            end if;
            threadtab (me).recvCapacity := 0;
        end;
    end Receive_On_Endpoint;

    ---------------------------------------------------------------------------
    -- Save_Current, Reply_Current, Reply_Saved
    ---------------------------------------------------------------------------
    procedure Save_Current (callerPID : ProcessID; retval : out Unsigned_64) is
        me : constant ThreadID := PerCPUData.getCurrentThread;
    begin
        Spinlocks.enterCriticalSection (ipcLocks (me));
        Spinlocks.enterCriticalSection (tableLock (callerPID));
        if threadtab (me).replyCap.capType /= Caps.CAP_REPLY then
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
        else
            Process_Capabilities.Insert
              (proctab (callerPID).caps, threadtab (me).replyCap, retval);
            if Capability_ABI.Is_Handle_Word (retval) then
                threadtab (me).replyCap := Caps.NULL_CAPABILITY;
            end if;
        end if;
        Spinlocks.exitCriticalSection (tableLock (callerPID));
        Spinlocks.exitCriticalSection (ipcLocks (me));
    end Save_Current;

    procedure Prepare_Reply_Current (callerPID : ProcessID;
                                     msg       : Message;
                                     wakee     : out ThreadID;
                                     wakeeGen  : out Capabilities.Generation;
                                     retval    : out Unsigned_64)
    is
        pragma Unreferenced (callerPID);
        me        : constant ThreadID := PerCPUData.getCurrentThread;
        cap       : Caps.Capability;
        targetPID : ProcessID;
        targetTID : ThreadID;
    begin
        wakee := NO_THREAD;
        wakeeGen := 0;
        retval := 0;
        if IPC_Labels.Is_Kernel_Reply (msg.tag.label)
          or else Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc)
        then
            return;
        end if;
        -- me is RUNNING, so replyCap is exclusively owned by me.
        Caps.Operations.replaceReplyCap
          (slot => threadtab (me).replyCap,
           incoming => Caps.NULL_CAPABILITY,
           displaced => cap);
        if cap.capType /= Caps.CAP_REPLY then
            return;
        end if;
        Reply_Target_Of (cap, targetPID, targetTID);
        if targetPID = NO_PROCESS or else targetTID = NO_THREAD or else targetTID = me then
            return;
        end if;
        Spinlocks.enterCriticalSection (ipcLocks (targetTID));
        if threadGenerationOf (targetTID) = cap.gen
          and then Call_Sequences.Accepts
                     (threadtab (targetTID).state = WAITINGFORREPLY,
                      threadtab (targetTID).callSequence, cap.authorityTag)
        then
            threadtab (targetTID).replyMsg := msg;
            threadtab (targetTID).replyMsg.tag.ipc := Capability_ABI.No_IPC_Flags;
            threadtab (targetTID).replyMsg.senderDomain := Domains.Identity_Of (processOf (me));
            threadtab (targetTID).callAnswered := True;
            threadtab (targetTID).callSequence :=
              Call_Sequences.Next (threadtab (targetTID).callSequence);
            wakee := targetTID;
            wakeeGen := cap.gen;
            retval := 1;
        end if;
        Spinlocks.exitCriticalSection (ipcLocks (targetTID));
    end Prepare_Reply_Current;

    procedure Reply_Current (callerPID : ProcessID;
                             msg       : Message;
                             sync      : Boolean;
                             retval    : out Unsigned_64)
    is
        pragma Unreferenced (callerPID);
        me        : constant ThreadID := PerCPUData.getCurrentThread;
        cap       : Caps.Capability;
        targetPID : ProcessID;
        targetTID : ThreadID;
        delivered : Boolean := False;
    begin
        retval := 0;
        if IPC_Labels.Is_Kernel_Reply (msg.tag.label)
          or else Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc)
        then
            return;
        end if;
        -- me is RUNNING, so replyCap is exclusively owned by me.
        Caps.Operations.replaceReplyCap
          (slot => threadtab (me).replyCap,
           incoming => Caps.NULL_CAPABILITY,
           displaced => cap);
        if cap.capType /= Caps.CAP_REPLY then
            return;
        end if;
        Reply_Target_Of (cap, targetPID, targetTID);
        if targetPID = NO_PROCESS or else targetTID = NO_THREAD or else targetTID = me then
            return;
        end if;
        Spinlocks.enterCriticalSection (ipcLocks (targetTID));
        if threadGenerationOf (targetTID) = cap.gen
          and then Call_Sequences.Accepts
                     (threadtab (targetTID).state = WAITINGFORREPLY,
                      threadtab (targetTID).callSequence, cap.authorityTag)
        then
            threadtab (targetTID).replyMsg := msg;
            threadtab (targetTID).replyMsg.tag.ipc := Capability_ABI.No_IPC_Flags;
            threadtab (targetTID).replyMsg.senderDomain := Domains.Identity_Of (processOf (me));
            threadtab (targetTID).callAnswered := True;
            threadtab (targetTID).callSequence :=
              Call_Sequences.Next (threadtab (targetTID).callSequence);
            Spinlocks.enterCriticalSection (lock);
            if threadtab (targetTID).state = WAITINGFORREPLY then
                lendUrgency (targetTID);
                if sync then
                    readySync (targetTID);
                else
                    ready (targetTID);
                end if;
                delivered := True;
            end if;
            Spinlocks.exitCriticalSection (lock);
        end if;
        Spinlocks.exitCriticalSection (ipcLocks (targetTID));
        retval := (if delivered then 1 else 0);
    end Reply_Current;

    procedure Reply_Current_With_Handles
        (callerPID : ProcessID;
         msg       : Message;
         entries   : in out Capability_Transfer.Entry_Array;
         count     : Capability_Transfer.Handle_Count;
         sync      : Boolean;
         refusedAt : out Capability_Transfer.Handle_Count;
         retval    : out Unsigned_64)
    is
        use type Process_Capabilities.Transfers.Direct_Status;
        me        : constant ThreadID := PerCPUData.getCurrentThread;
        cap       : Caps.Capability;
        targetPID : ProcessID;
        targetTID : ThreadID;
        scratch   : System.Address;
        page      : System.Address;
        moved     : Process_Capabilities.Transfers.Direct_Result;
        flags     : Capability_ABI.IPC_Flags;
        stamped   : Message := msg;
        consume   : Boolean := False;
    begin
        refusedAt := 0;
        if callerPID = NO_PROCESS
          or else IPC_Labels.Is_Kernel_Reply (msg.tag.label)
          or else Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc)
          or else count = 0
        then
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
            return;
        end if;
        -- Peek current replyCap (only me mutates me.replyCap while me runs).
        Spinlocks.enterCriticalSection (ipcLocks (me));
        cap := threadtab (me).replyCap;
        Spinlocks.exitCriticalSection (ipcLocks (me));
        if cap.capType /= Caps.CAP_REPLY then
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Not_Permitted);
            return;
        elsif not cap.rights (Caps.RIGHT_GRANT) then
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Not_Accepted);
            return;
        end if;
        Reply_Target_Of (cap, targetPID, targetTID);
        if targetPID = NO_PROCESS or else targetTID = NO_THREAD then
            Spinlocks.enterCriticalSection (ipcLocks (me));
            threadtab (me).replyCap := Caps.NULL_CAPABILITY;
            Spinlocks.exitCriticalSection (ipcLocks (me));
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Target_Gone);
            return;
        end if;
        if targetPID = callerPID or else targetTID = me then
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
            return;
        end if;
        Transfer_Bundles.Allocate (proctab (callerPID).memoryAccount, scratch);
        if scratch = System.Null_Address then
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Out_Of_Memory);
            return;
        end if;

        declare
            S : Transfer_Bundles.Reply_Page with Import, Address => scratch;
        begin
            Spinlocks.enterCriticalSection (ipcLocks (targetTID));
            if threadGenerationOf (targetTID) /= cap.gen
              or else not Call_Sequences.Accepts
                            (threadtab (targetTID).state = WAITINGFORREPLY,
                             threadtab (targetTID).callSequence, cap.authorityTag)
            then
                Spinlocks.exitCriticalSection (ipcLocks (targetTID));
                consume := True;
                retval := Capability_ABI.Refusal_Word (Capability_ABI.Target_Gone);
            else
                page := threadtab (targetTID).callTransfer;
                if count > replyCapacityOf (page) then
                    Spinlocks.exitCriticalSection (ipcLocks (targetTID));
                    retval := Capability_ABI.Refusal_Word (Capability_ABI.Not_Accepted);
                else
                    lockTables (callerPID, targetPID);
                    transferReply (callerPID, targetPID, targetTID, page, scratch, entries, count, moved);
                    unlockTables (callerPID, targetPID);
                    if moved.Status = Process_Capabilities.Transfers.Entry_Refused then
                        refusedAt := moved.At_Entry;
                        retval := Capability_ABI.Refusal_Word (moved.Why);
                    else
                        stampReply (moved, Tables.To_Word (S.Handles (1)), stamped, flags);
                        threadtab (targetTID).replyMsg :=
                          sanitizedReply (stamped, flags, Domains.Identity_Of (callerPID));
                        threadtab (targetTID).callAnswered := True;
                        threadtab (targetTID).callSequence :=
                          Call_Sequences.Next (threadtab (targetTID).callSequence);
                        Spinlocks.enterCriticalSection (lock);
                        if threadtab (targetTID).state = WAITINGFORREPLY then
                            lendUrgency (targetTID);
                            if sync then
                                readySync (targetTID);
                            else
                                ready (targetTID);
                            end if;
                        end if;
                        Spinlocks.exitCriticalSection (lock);
                        consume := True;
                        retval := stamped.authorityTag;
                    end if;
                    Spinlocks.exitCriticalSection (ipcLocks (targetTID));
                end if;
            end if;
        end;
        Transfer_Bundles.Release (scratch);
        if consume then
            Spinlocks.enterCriticalSection (ipcLocks (me));
            threadtab (me).replyCap := Caps.NULL_CAPABILITY;
            Spinlocks.exitCriticalSection (ipcLocks (me));
        end if;
    end Reply_Current_With_Handles;

    -- E1 HIGH-6: peek under tableLock(4), release, then acquire target
    -- ipcLock(3b) -> tableLock(4), re-verify, close handle, and wake caller!
    procedure Reply_Saved (callerPID : ProcessID;
                           handle    : Unsigned_64;
                           msg       : Message;
                           sync      : Boolean;
                           retval    : out Unsigned_64)
    is
        me        : constant ThreadID := PerCPUData.getCurrentThread;
        found     : Process_Capabilities.Found;
        removed   : Caps.Capability;
        closedRes : Unsigned_64;
        targetPID : ProcessID;
        targetTID : ThreadID;
        delivered : Boolean := False;
    begin
        retval := 0;
        if IPC_Labels.Is_Kernel_Reply (msg.tag.label)
          or else Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc)
        then
            return;
        end if;
        Spinlocks.enterCriticalSection (tableLock (callerPID));
        found := Process_Capabilities.Find_Any (proctab (callerPID).caps, handle);
        Spinlocks.exitCriticalSection (tableLock (callerPID));
        if not found.OK or else found.Cap.capType /= Caps.CAP_REPLY then
            return;
        end if;
        Reply_Target_Of (found.Cap, targetPID, targetTID);
        if targetPID = NO_PROCESS or else targetTID = NO_THREAD or else targetTID = me then
            -- Stale CAP_REPLY: consume it.
            Spinlocks.enterCriticalSection (tableLock (callerPID));
            declare
                again : constant Process_Capabilities.Found :=
                  Process_Capabilities.Find_Any (proctab (callerPID).caps, handle);
            begin
                if again.OK and then again.Cap.capType = Caps.CAP_REPLY then
                    Process_Capabilities.Close (proctab (callerPID).caps, handle, removed, closedRes);
                end if;
            end;
            Spinlocks.exitCriticalSection (tableLock (callerPID));
            return;
        end if;
        Spinlocks.enterCriticalSection (ipcLocks (targetTID));
        Spinlocks.enterCriticalSection (tableLock (callerPID));
        declare
            again : constant Process_Capabilities.Found :=
              Process_Capabilities.Find_Any (proctab (callerPID).caps, handle);
            matched : Boolean := False;
        begin
            if again.OK and then again.Cap.capType = Caps.CAP_REPLY
              and then again.Cap.object.ref = found.Cap.object.ref
              and then again.Cap.gen = found.Cap.gen
              and then again.Cap.authorityTag = found.Cap.authorityTag
            then
                Process_Capabilities.Close (proctab (callerPID).caps, handle, removed, closedRes);
                matched := closedRes = 0;
            end if;
            Spinlocks.exitCriticalSection (tableLock (callerPID));
            if matched and then threadGenerationOf (targetTID) = removed.gen
              and then Call_Sequences.Accepts
                         (threadtab (targetTID).state = WAITINGFORREPLY,
                          threadtab (targetTID).callSequence, removed.authorityTag)
            then
                threadtab (targetTID).replyMsg :=
                  sanitizedReply (msg, Capability_ABI.No_IPC_Flags, Domains.Identity_Of (callerPID));
                threadtab (targetTID).callAnswered := True;
                threadtab (targetTID).callSequence :=
                  Call_Sequences.Next (threadtab (targetTID).callSequence);
                Spinlocks.enterCriticalSection (lock);
                if threadtab (targetTID).state = WAITINGFORREPLY then
                    lendUrgency (targetTID);
                    if sync then
                        readySync (targetTID);
                    else
                        ready (targetTID);
                    end if;
                    delivered := True;
                end if;
                Spinlocks.exitCriticalSection (lock);
            end if;
        end;
        Spinlocks.exitCriticalSection (ipcLocks (targetTID));
        retval := (if delivered then 1 else 0);
    end Reply_Saved;

    procedure Reply_Saved_With_Handles
        (callerPID : ProcessID;
         handle    : Unsigned_64;
         msg       : Message;
         entries   : in out Capability_Transfer.Entry_Array;
         count     : Capability_Transfer.Handle_Count;
         sync      : Boolean;
         refusedAt : out Capability_Transfer.Handle_Count;
         retval    : out Unsigned_64)
    is
        use type Process_Capabilities.Transfers.Direct_Status;
        me        : constant ThreadID := PerCPUData.getCurrentThread;
        found     : Process_Capabilities.Found;
        removed   : Caps.Capability;
        closedRes : Unsigned_64;
        targetPID : ProcessID;
        targetTID : ThreadID;
        scratch   : System.Address;
        page      : System.Address;
        moved     : Process_Capabilities.Transfers.Direct_Result;
        flags     : Capability_ABI.IPC_Flags;
        stamped   : Message := msg;
    begin
        refusedAt := 0;
        if callerPID = NO_PROCESS
          or else IPC_Labels.Is_Kernel_Reply (msg.tag.label)
          or else Capability_ABI.Claims_Kernel_Flags (msg.tag.ipc)
          or else count = 0
        then
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
            return;
        end if;
        Spinlocks.enterCriticalSection (tableLock (callerPID));
        found := Process_Capabilities.Find_Any (proctab (callerPID).caps, handle);
        Spinlocks.exitCriticalSection (tableLock (callerPID));
        if not found.OK then
            retval := Capability_ABI.Refusal_Word (found.Why);
            return;
        end if;
        if found.Cap.capType /= Caps.CAP_REPLY then
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Wrong_Kind);
            return;
        elsif not found.Cap.rights (Caps.RIGHT_GRANT) then
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Not_Accepted);
            return;
        end if;
        Reply_Target_Of (found.Cap, targetPID, targetTID);
        if targetPID = NO_PROCESS or else targetTID = NO_THREAD then
            Spinlocks.enterCriticalSection (tableLock (callerPID));
            declare
                again : constant Process_Capabilities.Found :=
                  Process_Capabilities.Find_Any (proctab (callerPID).caps, handle);
            begin
                if again.OK and then again.Cap.capType = Caps.CAP_REPLY then
                    Process_Capabilities.Close (proctab (callerPID).caps, handle, removed, closedRes);
                end if;
            end;
            Spinlocks.exitCriticalSection (tableLock (callerPID));
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Target_Gone);
            return;
        end if;
        if targetPID = callerPID or else targetTID = me then
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Argument);
            return;
        end if;
        Transfer_Bundles.Allocate (proctab (callerPID).memoryAccount, scratch);
        if scratch = System.Null_Address then
            retval := Capability_ABI.Refusal_Word (Capability_ABI.Out_Of_Memory);
            return;
        end if;

        declare
            S : Transfer_Bundles.Reply_Page with Import, Address => scratch;
        begin
            -- Strict ascending lock order: target ipcLock(3b) -> tables(4, asc) -> Process.lock(6).
            Spinlocks.enterCriticalSection (ipcLocks (targetTID));
            lockTables (callerPID, targetPID);
            declare
                again : constant Process_Capabilities.Found :=
                  Process_Capabilities.Find_Any (proctab (callerPID).caps, handle);
            begin
                if not again.OK or else again.Cap.capType /= Caps.CAP_REPLY
                  or else again.Cap.object.ref /= found.Cap.object.ref
                  or else again.Cap.gen /= found.Cap.gen
                  or else again.Cap.authorityTag /= found.Cap.authorityTag
                then
                    unlockTables (callerPID, targetPID);
                    retval := Capability_ABI.Refusal_Word (Capability_ABI.Invalid_Handle);
                elsif threadGenerationOf (targetTID) /= again.Cap.gen
                  or else not Call_Sequences.Accepts
                                (threadtab (targetTID).state = WAITINGFORREPLY,
                                 threadtab (targetTID).callSequence, again.Cap.authorityTag)
                then
                    Process_Capabilities.Close (proctab (callerPID).caps, handle, removed, closedRes);
                    unlockTables (callerPID, targetPID);
                    retval := Capability_ABI.Refusal_Word (Capability_ABI.Target_Gone);
                else
                    page := threadtab (targetTID).callTransfer;
                    if count > replyCapacityOf (page) then
                        unlockTables (callerPID, targetPID);
                        retval := Capability_ABI.Refusal_Word (Capability_ABI.Not_Accepted);
                    else
                        transferReply (callerPID, targetPID, targetTID, page, scratch, entries, count, moved);
                        if moved.Status = Process_Capabilities.Transfers.Entry_Refused then
                            unlockTables (callerPID, targetPID);
                            refusedAt := moved.At_Entry;
                            retval := Capability_ABI.Refusal_Word (moved.Why);
                        else
                            Process_Capabilities.Close (proctab (callerPID).caps, handle, removed, closedRes);
                            unlockTables (callerPID, targetPID);
                            stampReply (moved, Tables.To_Word (S.Handles (1)), stamped, flags);
                            threadtab (targetTID).replyMsg :=
                              sanitizedReply (stamped, flags, Domains.Identity_Of (callerPID));
                            threadtab (targetTID).callAnswered := True;
                            threadtab (targetTID).callSequence :=
                              Call_Sequences.Next (threadtab (targetTID).callSequence);
                            Spinlocks.enterCriticalSection (lock);
                            if threadtab (targetTID).state = WAITINGFORREPLY then
                                lendUrgency (targetTID);
                                if sync then
                                    readySync (targetTID);
                                else
                                    ready (targetTID);
                                end if;
                            end if;
                            Spinlocks.exitCriticalSection (lock);
                            retval := stamped.authorityTag;
                        end if;
                    end if;
                end if;
            end;
            Spinlocks.exitCriticalSection (ipcLocks (targetTID));
        end;
        Transfer_Bundles.Release (scratch);
    end Reply_Saved_With_Handles;

    ---------------------------------------------------------------------------
    -- End_Undelivered
    ---------------------------------------------------------------------------
    procedure End_Undelivered (from : ProcessID; closed : Natural) is
        package Reports renames Undelivered_Reports;
        use type Reports.Outcome;
        me       : constant ThreadID := PerCPUData.getCurrentThread;
        pid      : constant ProcessID := PerCPUData.getCurrentPID;
        now      : constant Reports.Milliseconds := Time.msTicks;
        owed     : Caps.Capability;
        lost     : Unsigned_64;
        answered : Boolean;
        print    : Boolean;
        carried  : Reports.Loss_Count;
    begin
        Spinlocks.enterCriticalSection (ipcLocks (me));
        Caps.Operations.replaceReplyCap
          (slot => threadtab (me).replyCap,
           incoming => Caps.NULL_CAPABILITY,
           displaced => owed);
        Spinlocks.exitCriticalSection (ipcLocks (me));
        endReplyNoted (owed, pid, Reply_Undelivered, answered);
        Spinlocks.enterCriticalSection (lock);
        proctab (pid).undelivered := proctab (pid).undelivered + 1;
        lost := proctab (pid).undelivered;
        Reports.Note (proctab (pid).undeliveredLines, now, print, carried);
        Spinlocks.exitCriticalSection (lock);
        if not print then
            return;
        end if;
        declare
            owedReply : constant Boolean := owed.capType = Caps.CAP_REPLY;
            outcome : constant Reports.Outcome :=
              Reports.Classify (Reply_Owed => owedReply, Answered => answered);
        begin
            TextIO.println
              ("UNDELIVERED: " & describe (pid) & " could not be given " &
               (if owedReply then "a call" else "a one-way message") &
               " from " & (if from = NO_PROCESS then "the kernel" else describe (from)) &
               " (receive buffer unwritable): " &
               (if outcome = Reports.Caller_Answered then
                  "its caller was answered REPLY_ENDED"
                elsif outcome = Reports.Caller_Gave_Up then
                  "its caller had already stopped waiting"
                else "nobody will hear of it") &
               (if closed > 0 then "; closed" & closed'Image & " handle(s) it brought" else "") &
               ";" & lost'Image & " so far" &
               (if carried > 0 then ";" & carried'Image & " earlier not printed" else ""));
        end;
    end End_Undelivered;

    ---------------------------------------------------------------------------
    -- Notification & Process Event Wakeups (Process.lock (6) only!)
    ---------------------------------------------------------------------------
    procedure Wake_Bound_Thread
      (t : ThreadID; Badge : Unsigned_64 := 0;
       fromIRQ : Boolean := False; urgent : Boolean := False)
    is
        pid    : ProcessID;
        s      : ThreadID;
        wokeAc : Boolean := False;
    begin
        if t = NO_THREAD then
            return;
        end if;
        Spinlocks.enterCriticalSection (lock);
        threadtab (t).boundPending := True;
        threadtab (t).Bound_Badges := threadtab (t).Bound_Badges or Badge;
        if threadtab (t).state = RECEIVING then
            threadtab (t).boundPending := False;
            threadtab (t).recvOutcome := Recv_Notification;
            noteWake (processOf (t));
            if not fromIRQ then
                lendUrgency (t, input => urgent);
            end if;
            ready (t);
        else
            -- Interim E9 bridge: if t is not in RECEIVING, wake any sibling
            -- thread of the same process currently blocked in Wait_Activity
            -- (waitActivityOnly), or latch activityWakePending for Wait_Activity.
            -- Never wakes another thread's ReplyRecv (IPC-012 preserved).
            pid := processOf (t);
            if pid /= NO_PROCESS and then proctab (pid).admitted then
                s := mainThreadOf (pid);
                while s /= NO_THREAD loop
                    if threadtab (s).state = RECEIVING
                      and then threadtab (s).waitActivityOnly
                    then
                        threadtab (s).Bound_Badges := threadtab (s).Bound_Badges or Badge;
                        threadtab (s).recvOutcome := Recv_Notification;
                        noteWake (pid);
                        if not fromIRQ then
                            lendUrgency (s, input => urgent);
                        end if;
                        ready (s);
                        wokeAc := True;
                    end if;
                    s := threadtab (s).nextSibling;
                end loop;
                if not wokeAc then
                    proctab (pid).activityWakePending := True;
                    proctab (pid).Activity_Wake_Badges :=
                      proctab (pid).Activity_Wake_Badges or Badge;
                end if;
            end if;
        end if;
        Spinlocks.exitCriticalSection (lock);
    end Wake_Bound_Thread;

    procedure Wake_Process_Event
      (pid : ProcessID; fromIRQ : Boolean := False; urgent : Boolean := False)
    is
        t     : ThreadID;
        woken : Boolean := False;
    begin
        if pid = NO_PROCESS or else not proctab (pid).admitted then
            return;
        end if;
        if proctab (pid).readinessFrame /= 0 then
            Readiness_Pages.Note (proctab (pid).readinessFrame, Readiness_Publication.Events);
        end if;
        Spinlocks.enterCriticalSection (lock);
        t := mainThreadOf (pid);
        while t /= NO_THREAD loop
            if threadtab (t).state = RECEIVING then
                threadtab (t).recvOutcome := Recv_Notification;
                noteWake (pid);
                if not fromIRQ then
                    lendUrgency (t, input => urgent);
                end if;
                ready (t);
                woken := True;
                exit when not threadtab (t).waitActivityOnly;
            end if;
            t := threadtab (t).nextSibling;
        end loop;
        if not woken then
            proctab (pid).eventWakePending := True;
        end if;
        Spinlocks.exitCriticalSection (lock);
    end Wake_Process_Event;

    ---------------------------------------------------------------------------
    -- Endpoint_Activity Wait_One (Notification_ABI) handler.
    ---------------------------------------------------------------------------
    procedure Wait_Activity
      (deadlineUs : Clock_Publication.Microseconds; takeEvent : Boolean;
       event : out Message; result : out Unsigned_64)
    is
        me     : constant ThreadID := PerCPUData.getCurrentThread;
        mypid  : constant ProcessID := PerCPUData.getCurrentPID;
        epId   : constant Unsigned_64 := proctab (mypid).ownEndpointId;
        epLife : constant EO.Generation := EO.Generation (proctab (mypid).ownEndpointLife);
        R      : constant Table.Element_Ref := slot (epId);
        timed  : Boolean;
        passed : Boolean := False;
        tsc    : Unsigned_64 := 0;
        slept  : Boolean;
        got    : Recv_Outcome;
    begin
        event := NULL_MESSAGE;
        if epId = 0 or else Table.Is_Absent (R) then
            result := Activity_Closed;
            return;
        end if;
        loop
            slept := False;
            passed := False;
            timed := deadlineUs /= Clock_Publication.Microseconds'Last;
            if timed then
                Wait_Timers.Deadline_Of (deadlineUs, tsc, passed);
                if passed then
                    timed := False;
                end if;
            end if;
            if timed then
                threadtab (me).oneWaitKind := Recv_Wait;
                threadtab (me).oneWaitObject := Unsigned_32 (epId);
                threadtab (me).oneWaitGen := Unsigned_32 (epLife);
                threadtab (me).oneWaitStatus := Wait_Pending;
                Wait_Timers.Arm (me, tsc);
            end if;
            declare
                E : Kernel_Endpoint renames R.E.all;
                W : constant Endpoints.Endpoint := waiting (epId);
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                if EO.Check_Receive (E.State, epLife) /= EO.Authorised then
                    Spinlocks.exitCriticalSection (E.Lock);
                    if timed then Wait_Timers.Disarm (me); threadtab (me).oneWaitKind := No_One_Wait; end if;
                    result := Activity_Closed;
                    return;
                end if;
                if not Endpoints.Is_Empty (W) then
                    Spinlocks.exitCriticalSection (E.Lock);
                    if timed then Wait_Timers.Disarm (me); threadtab (me).oneWaitKind := No_One_Wait; end if;
                    result := Activity_Work;
                    return;
                end if;
                Spinlocks.enterCriticalSection (lock);
                if threadtab (me).boundPending
                  or else proctab (mypid).eventWakePending
                  or else proctab (mypid).activityWakePending
                then
                    declare
                        Badges : constant Unsigned_64 :=
                          threadtab (me).Bound_Badges or proctab (mypid).Activity_Wake_Badges;
                    begin
                        threadtab (me).boundPending := False;
                        proctab (mypid).eventWakePending := False;
                        proctab (mypid).activityWakePending := False;
                        if takeEvent then
                            threadtab (me).Bound_Badges := 0;
                            proctab (mypid).Activity_Wake_Badges := 0;
                        end if;
                        Spinlocks.exitCriticalSection (lock);
                        Spinlocks.exitCriticalSection (E.Lock);
                        if timed then Wait_Timers.Disarm (me); threadtab (me).oneWaitKind := No_One_Wait; end if;
                        if takeEvent then
                            event := NULL_MESSAGE;
                            event.tag.label := Channel_Wake_ABI.Wake_Label;
                            event.words (0) := Badges;
                            result := Activity_Event;
                        else
                            result := Activity_Work;
                        end if;
                        return;
                    end;
                elsif passed
                  or else (timed and then threadtab (me).oneWaitStatus = Wait_Timed_Out)
                then
                    Spinlocks.exitCriticalSection (lock);
                    Spinlocks.exitCriticalSection (E.Lock);
                    if timed then Wait_Timers.Disarm (me); threadtab (me).oneWaitKind := No_One_Wait; end if;
                    result := Activity_Deadline;
                    return;
                else
                    pushReceiverTail (E, epId, me, activityOnly => True);
                    threadtab (me).recvOutcome := Recv_Pending;
                    threadtab (me).state := RECEIVING;
                    slept := True;
                end if;
                Spinlocks.exitCriticalSection (lock);
                Spinlocks.exitCriticalSection (E.Lock);

                if slept then
                    yieldToSyncWakee;
                    if timed then
                        Wait_Timers.Disarm (me);
                        threadtab (me).oneWaitKind := No_One_Wait;
                    end if;
                    if threadtab (me).waitEndpoint /= 0 then
                        Spinlocks.enterCriticalSection (E.Lock);
                        if threadtab (me).waitEndpoint = epId
                          and then E.State.Life = epLife
                        then
                            unlinkReceiver (E, me);
                        end if;
                        Spinlocks.exitCriticalSection (E.Lock);
                    end if;
                    threadtab (me).waitActivityOnly := False;
                    got := threadtab (me).recvOutcome;
                    if got = Recv_Notification then
                        if takeEvent then
                            declare
                                Badges : Unsigned_64;
                            begin
                                Spinlocks.enterCriticalSection (lock);
                                Badges := threadtab (me).Bound_Badges
                                  or proctab (mypid).Activity_Wake_Badges;
                                threadtab (me).Bound_Badges := 0;
                                proctab (mypid).Activity_Wake_Badges := 0;
                                Spinlocks.exitCriticalSection (lock);
                                event := NULL_MESSAGE;
                                event.tag.label := Channel_Wake_ABI.Wake_Label;
                                event.words (0) := Badges;
                            end;
                            result := Activity_Event;
                        else
                            result := Activity_Work;
                        end if;
                        return;
                    elsif got = Recv_Ended then
                        result := Activity_Closed;
                        return;
                    elsif got = Recv_Timed_Out then
                        result := Activity_Deadline;
                        return;
                    end if;
                end if;
            end;
        end loop;
    end Wait_Activity;

    ---------------------------------------------------------------------------
    -- Wait_Timers Callbacks (heapLocks (1) held -> E(3) -> ipcLocks(3b) -> Process.lock(6))
    ---------------------------------------------------------------------------
    procedure Time_Out_Call (t : ThreadID) is
        epId  : constant Unsigned_64 := Unsigned_64 (threadtab (t).oneWaitObject);
        R     : constant Table.Element_Ref := slot (epId);
        cancelledFromEp : Boolean := False;
    begin
        if not Table.Is_Absent (R) then
            declare
                E : Kernel_Endpoint renames R.E.all;
                W : constant Endpoints.Endpoint := waiting (epId);
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                if Endpoints.Waits_At (Endpoints.Waiter (t), W) then
                    cancelWaiter (W, Endpoints.Waiter (t));
                    cancelledFromEp := True;
                end if;
                Spinlocks.exitCriticalSection (E.Lock);
            end;
        end if;
        Spinlocks.enterCriticalSection (ipcLocks (t));
        threadtab (t).oneWaitStatus := Wait_Timed_Out;
        if threadtab (t).callWaiting and then not threadtab (t).callAnswered
          and then threadtab (t).callRefusal = 0
        then
            if cancelledFromEp then
                threadtab (t).replyMsg := TIMEOUT_REPLY;
                threadtab (t).callAnswered := True;
                Spinlocks.enterCriticalSection (lock);
                if threadtab (t).state = SENDING then
                    ready (t);
                end if;
                Spinlocks.exitCriticalSection (lock);
            else
                Spinlocks.enterCriticalSection (lock);
                if threadtab (t).state = WAITINGFORREPLY then
                    threadtab (t).replyMsg := TIMEOUT_REPLY;
                    threadtab (t).callAnswered := True;
                    threadtab (t).callSequence :=
                      Call_Sequences.Next (threadtab (t).callSequence);
                    ready (t);
                end if;
                Spinlocks.exitCriticalSection (lock);
            end if;
        end if;
        Spinlocks.exitCriticalSection (ipcLocks (t));
    end Time_Out_Call;

    procedure Time_Out_Recv (t : ThreadID) is
        epId   : constant Unsigned_64 := Unsigned_64 (threadtab (t).oneWaitObject);
        epLife : constant EO.Generation := EO.Generation (threadtab (t).oneWaitGen);
        R      : constant Table.Element_Ref := slot (epId);
    begin
        if Table.Is_Absent (R) then
            return;
        end if;
        declare
            E : Kernel_Endpoint renames R.E.all;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            threadtab (t).oneWaitStatus := Wait_Timed_Out;
            if threadtab (t).waitEndpoint = epId and then E.State.Life = epLife then
                Spinlocks.enterCriticalSection (lock);
                if threadtab (t).state = RECEIVING then
                    unlinkReceiver (E, t);
                    threadtab (t).recvOutcome := Recv_Timed_Out;
                    ready (t);
                end if;
                Spinlocks.exitCriticalSection (lock);
            end if;
            Spinlocks.exitCriticalSection (E.Lock);
        end;
    end Time_Out_Recv;

    ---------------------------------------------------------------------------
    -- Idempotent Thread & Process Teardown (E1 MEDIUM-1)
    ---------------------------------------------------------------------------
    procedure Clean_Thread (t : ThreadID) is
        pid  : constant ProcessID := processOf (t);
        owed : Caps.Capability;
    begin
        if t = NO_THREAD then
            return;
        end if;
        -- Pass 1: Remove from any endpoint caller queue or receiver list.
        if Endpoints.Waiting (Endpoints.Waiter (t)) then
            declare
                ep : constant Endpoints.Endpoint_Or_None :=
                  Endpoints.Endpoint_Of (Endpoints.Waiter (t));
                R  : constant Table.Element_Ref := slot (Unsigned_64 (ep));
            begin
                if ep /= Endpoints.No_Endpoint and then not Table.Is_Absent (R) then
                    Spinlocks.enterCriticalSection (R.E.Lock);
                    if Endpoints.Waits_At (Endpoints.Waiter (t), Endpoints.Endpoint (ep)) then
                        cancelWaiter (Endpoints.Endpoint (ep), Endpoints.Waiter (t));
                    end if;
                    Spinlocks.exitCriticalSection (R.E.Lock);
                end if;
            end;
        end if;
        if threadtab (t).waitEndpoint /= 0 then
            declare
                ep : constant Unsigned_64 := threadtab (t).waitEndpoint;
                R  : constant Table.Element_Ref := slot (ep);
            begin
                if not Table.Is_Absent (R) then
                    Spinlocks.enterCriticalSection (R.E.Lock);
                    if threadtab (t).waitEndpoint = ep then
                        unlinkReceiver (R.E.all, t);
                    end if;
                    Spinlocks.exitCriticalSection (R.E.Lock);
                else
                    threadtab (t).waitEndpoint := 0;
                end if;
            end;
        end if;

        -- Pass 2: Displace current replyCap, release all bundle pages & reserved slots.
        Spinlocks.enterCriticalSection (ipcLocks (t));
        Caps.Operations.replaceReplyCap
          (slot => threadtab (t).replyCap,
           incoming => Caps.NULL_CAPABILITY,
           displaced => owed);
        threadtab (t).callWaiting := False;
        Transfer_Bundles.Release (threadtab (t).recvPage);
        threadtab (t).recvPage := System.Null_Address;
        Transfer_Bundles.Release (threadtab (t).callTransfer);
        threadtab (t).callTransfer := System.Null_Address;
        Transfer_Bundles.Release (threadtab (t).callList);
        threadtab (t).callList := System.Null_Address;
        Transfer_Bundles.Release (threadtab (t).replyBundlePage);
        threadtab (t).replyBundlePage := System.Null_Address;
        threadtab (t).recvCapacity := 0;
        if pid /= NO_PROCESS and then threadtab (t).heldSlots > 0 then
            declare
                held : Boolean;
                why  : Unsigned_64;
            begin
                setHeldLocked (t, 0, held, why);
            end;
        end if;
        Spinlocks.exitCriticalSection (ipcLocks (t));

        if owed.capType = Caps.CAP_REPLY then
            endReply (owed, pid, Reply_Holder_Exited);
        end if;
    end Clean_Thread;

    procedure Retire_Process (pid : ProcessID) is
        t      : ThreadID;
        Chunk  : constant := 16;
        words  : array (1 .. Chunk) of Unsigned_64;
        count  : Natural;
        cursor : Tables.Slot_Count := 0;
        high   : Tables.Slot_Count;
        item   : Caps.Capability;
        ignore : Unsigned_64;
    begin
        if pid = NO_PROCESS then
            return;
        end if;
        -- Cancel timers and clean every thread of this dead process.
        t := mainThreadOf (pid);
        while t /= NO_THREAD loop
            Wait_Timers.Cancel (t);
            Clean_Thread (t);
            t := threadtab (t).nextSibling;
        end loop;
        -- Pass 3: Close every saved CAP_REPLY in pid's table so waiting callers wake Ended.
        loop
            count := 0;
            Spinlocks.enterCriticalSection (tableLock (pid));
            high := Tables.High_Water (proctab (pid).caps);
            while cursor < high and then count < Chunk loop
                if Tables.Is_Live_At (proctab (pid).caps, cursor) then
                    item := Tables.Item_At (proctab (pid).caps, cursor);
                    if item.capType = Caps.CAP_REPLY then
                        count := count + 1;
                        words (count) :=
                          Tables.To_Word (Tables.Handle_At (proctab (pid).caps, cursor));
                    end if;
                end if;
                cursor := cursor + 1;
            end loop;
            Spinlocks.exitCriticalSection (tableLock (pid));
            for i in 1 .. count loop
                Close_Saved_Reply (pid, words (i), ignore);
            end loop;
            exit when cursor >= high;
        end loop;
    end Retire_Process;

    procedure Release_Held (pid : ProcessID) is
        type Pending is record
            Id   : Unsigned_64 := 0;
            Life : EO.Generation := 0;
            Word : Unsigned_64 := Capability_ABI.No_Handle;
        end record;
        Chunk  : constant := 16;
        found  : array (1 .. Chunk) of Pending;
        count  : Natural;
        cursor : Tables.Slot_Count := 0;
        high   : Tables.Slot_Count;
        item   : Caps.Capability;
    begin
        if pid = NO_PROCESS then
            return;
        end if;
        -- Finish any endings cut short by a kill.
        declare
            t      : ThreadID := mainThreadOf (pid);
            ignore : Boolean;
        begin
            while t /= NO_THREAD loop
                if threadtab (t).endingEndpoint /= 0 then
                    endEndpoint (threadtab (t).endingEndpoint, EO.Generation (threadtab (t).endingLife),
                                 NO_PROCESS, Capability_ABI.No_Handle, NO_THREAD, ignore);
                    drainEndpoint (threadtab (t).endingEndpoint,
                                   EO.Generation (threadtab (t).endingLife));
                    threadtab (t).endingEndpoint := 0;
                    threadtab (t).endingLife := 0;
                end if;
                t := threadtab (t).nextSibling;
            end loop;
        end;
        loop
            count := 0;
            Spinlocks.enterCriticalSection (tableLock (pid));
            high := Tables.High_Water (proctab (pid).caps);
            while cursor < high and then count < Chunk loop
                if Tables.Is_Live_At (proctab (pid).caps, cursor) then
                    item := Tables.Item_At (proctab (pid).caps, cursor);
                    if item.capType = Caps.CAP_ENDPOINT_RECV
                      and then item.object.ref in Created_Id
                    then
                        count := count + 1;
                        found (count) :=
                          (Id   => item.object.ref,
                           Life => item.gen,
                           Word => Tables.To_Word (Tables.Handle_At (proctab (pid).caps, cursor)));
                    end if;
                end if;
                cursor := cursor + 1;
            end loop;
            Spinlocks.exitCriticalSection (tableLock (pid));
            for i in 1 .. count loop
                declare
                    ignore : Boolean;
                begin
                    endEndpoint (found (i).Id, found (i).Life, pid, found (i).Word, NO_THREAD, ignore);
                end;
            end loop;
            exit when cursor >= high;
        end loop;
    end Release_Held;

    procedure Resolve_Creator
      (id   : Unsigned_64;
       gen  : Unsigned_32;
       pid  : out ProcessID;
       life : out Capabilities.Generation;
       ok   : out Boolean)
    is
        ref : constant Table.Element_Ref := slot (id);
    begin
        pid := NO_PROCESS;
        life := 0;
        ok := False;
        if Table.Is_Absent (ref) then
            return;
        end if;
        declare
            E : Kernel_Endpoint renames ref.E.all;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            if EO.Check (E.State, EO.Generation (gen)) = EO.Authorised
              and then E.Payer.PID /= NO_PROCESS
              and then Unsigned_32 (E.Payer.Life) = generationOf (E.Payer.PID)
            then
                pid := E.Payer.PID;
                life := Unsigned_32 (E.Payer.Life);
                ok := True;
            end if;
            Spinlocks.exitCriticalSection (E.Lock);
        end;
    end Resolve_Creator;

    procedure Report_Orphans (who : Charges.Payer) is
        orphan : Boolean;
    begin
        if who = Charges.No_Payer then
            return;
        end if;
        for id in Created_Id'First .. Unsigned_64 (Table.High_Water) loop
            declare
                R : constant Table.Element_Ref := Table.Lookup (Table.Id (id));
            begin
                if not Table.Is_Absent (R) then
                    Spinlocks.enterCriticalSection (R.E.Lock);
                    orphan := R.E.Payer = who and then EO.Valid (R.E.State);
                    Spinlocks.exitCriticalSection (R.E.Lock);
                    if orphan then
                        TextIO.println ("TEARDOWN-CHARGE-LEAK: pid" & who.PID'Image &
                                        " endpoint" & id'Image);
                    end if;
                end if;
            end;
        end loop;
    end Report_Orphans;

    procedure Rehome_Own_Endpoint
      (pid     : ProcessID;
       domSlot : Trust_Domains.Domain_Slot;
       epoch   : Trust_Domains.Domain_Epoch)
    is
        epId : constant Unsigned_64 := proctab (pid).ownEndpointId;
        ref  : constant Table.Element_Ref := slot (epId);
    begin
        if Table.Is_Absent (ref) then
            return;
        end if;
        declare
            E : Kernel_Endpoint renames ref.E.all;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            E.Policy_Word := packPolicy
              (domSlot, epoch, policyKind (E.Policy_Word), policyBridgePeer (E.Policy_Word));
            Spinlocks.exitCriticalSection (E.Lock);
        end;
    end Rehome_Own_Endpoint;

    procedure Set_Domain_Policy
      (Ep_Id             : Unsigned_64;
       Ep_Gen            : Unsigned_32;
       Kind              : Trust_Domains.Endpoint_Kind;
       Bridge_Peer       : Trust_Domains.Domain_Slot_Or_None;
       Result            : out Policy_Update_Result;
       Bridge_Peer_Epoch : Trust_Domains.Domain_Epoch := 1)
    is
        ref : constant Table.Element_Ref := slot (Ep_Id);
    begin
        Result := Policy_Invalid_Endpoint;
        if Table.Is_Absent (ref) then
            return;
        end if;
        declare
            E : Kernel_Endpoint renames ref.E.all;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            if EO.Check_Receive (E.State, EO.Generation (Ep_Gen)) = EO.Authorised
              or else EO.Check (E.State, EO.Generation (Ep_Gen)) = EO.Authorised
            then
                declare
                    Cur_Owner : constant Trust_Domains.Domain_Slot := policyOwner (E.Policy_Word);
                    Cur_Epoch : constant Trust_Domains.Domain_Epoch := policyEpoch (E.Policy_Word);
                    Cur_Kind  : constant Trust_Domains.Endpoint_Kind := policyKind (E.Policy_Word);
                    Cur_Peer  : constant Trust_Domains.Domain_Slot_Or_None := policyBridgePeer (E.Policy_Word);
                begin
                    if Trust_Domains.Can_Set_Endpoint_Policy
                      (Owner_Domain => Cur_Owner,
                       Current_Kind => Cur_Kind,
                       Current_Peer => Cur_Peer,
                       New_Kind     => Kind,
                       New_Peer     => Bridge_Peer)
                    then
                        if Cur_Kind = Trust_Domains.Local_Only then
                            E.Bridge_Peer_Epoch := Unsigned_32 (Bridge_Peer_Epoch);
                        end if;
                        E.Policy_Word := packPolicy (Cur_Owner, Cur_Epoch, Kind, Bridge_Peer);
                        Result := Policy_Updated;
                    else
                        Result := Policy_Conflict;
                    end if;
                end;
            end if;
            Spinlocks.exitCriticalSection (E.Lock);
            if Result = Policy_Conflict then
                TextIO.println
                  ("ENDPOINT-POLICY-CONFLICT: ep=" & Ep_Id'Image &
                   " requested=" & Endpoint_Policy_Name (Kind) &
                   " peer=" & Bridge_Peer'Image);
            end if;
        end;
    end Set_Domain_Policy;

    procedure Revoke_Domain_Endpoints (affected : Trust_Domains.Subtree_Mask) is
    begin
        for id in Created_Id'First .. Unsigned_64 (Table.High_Water) loop
            declare
                R : constant Table.Element_Ref := Table.Lookup (Table.Id (id));
            begin
                if not Table.Is_Absent (R) then
                    declare
                        E         : Kernel_Endpoint renames R.E.all;
                        W         : constant Endpoints.Endpoint := waiting (id);
                        saturated : Boolean := False;
                        newGen    : EO.Generation := EO.No_Generation;
                        revoked   : Boolean := False;
                        done      : Boolean := False;
                        staleT    : Endpoint_Lists.Node;
                    begin
                        Spinlocks.enterCriticalSection (E.Lock);
                        if EO.Valid (E.State)
                          and then not E.State.Ended
                          and then
                            (affected (policyOwner (E.Policy_Word))
                             or else
                               (policyKind (E.Policy_Word) = Trust_Domains.Bridge_Endpoint
                                and then policyBridgePeer (E.Policy_Word) /= Trust_Domains.No_Domain_Slot
                                and then affected (policyBridgePeer (E.Policy_Word))))
                        then
                            Table.Invalidate (Table.Id (id), saturated);
                            if not saturated then
                                newGen := EO.Generation (Table.Generation_Of (Table.Id (id))) + 1;
                                EO.Revoke (E.State, newGen);
                                Endpoints.Revoke (W, Endpoints.Generation (newGen));
                                revoked := True;
                            end if;
                        end if;
                        Spinlocks.exitCriticalSection (E.Lock);

                        while revoked and then not done loop
                            Spinlocks.enterCriticalSection (E.Lock);
                            if not EO.Valid (E.State)
                              or else E.State.Ended
                              or else Endpoints.Stale_Part_Empty (W)
                            then
                                done := True;
                            else
                                for k in 1 .. Drain_Chunk loop
                                    exit when Endpoints.Stale_Part_Empty (W);
                                    walkVisitWaiter (W, staleT);
                                    if staleT /= Endpoint_Lists.None then
                                        endWaitingCaller (ThreadID (staleT));
                                    end if;
                                end loop;
                                done := Endpoints.Stale_Part_Empty (W);
                            end if;
                            Spinlocks.exitCriticalSection (E.Lock);
                        end loop;
                    end;
                end if;
            end;
        end loop;
    end Revoke_Domain_Endpoints;

    procedure Unlink_Receiver_If_Linked (me : ThreadID) is
        epId : constant Unsigned_64 := threadtab (me).waitEndpoint;
    begin
        if epId = 0 then
            return;
        end if;
        declare
            ref : constant Table.Element_Ref := slot (epId);
        begin
            if Table.Is_Absent (ref) then
                threadtab (me).waitEndpoint := 0;
                return;
            end if;
            Spinlocks.enterCriticalSection (ref.E.Lock);
            if threadtab (me).waitEndpoint = epId then
                unlinkReceiver (ref.E.all, me);
            end if;
            Spinlocks.exitCriticalSection (ref.E.Lock);
        end;
    end Unlink_Receiver_If_Linked;

    type Endpoints_Extra_Wire is record
        W_Next           : Endpoint_Lists.Link_Array;
        W_Prev           : Endpoint_Lists.Link_Array;
        W_Owner          : Endpoint_Lists.Owner_Array;
        W_Head           : Endpoint_Lists.Head_Array;
        W_Ended          : Endpoints.Ended_Array;
        W_List_Endpoint  : Endpoints.List_Map;
        W_Gen            : Endpoints.Generation_Array;
        W_Stamp          : Endpoints.Stamp_Array;
        W_First_Live     : Endpoints.Live_Array;
        W_Callers        : Endpoints.Caller_Array;
        W_Ring_Processes : Endpoints.Ring_Count_Array;
    end record;

    function Round_Up_8 (N : Unsigned_64) return Unsigned_64 is
      (((N + 7) / 8) * 8);

    function Hot_Swap_State_Bytes return Unsigned_64 is
      (Round_Up_8 (Table.Hot_Swap_State_Bytes) +
       Round_Up_8 (Unsigned_64 (Endpoints_Extra_Wire'Size / System.Storage_Unit)));

    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64)
    is
        Need     : constant Unsigned_64 := Hot_Swap_State_Bytes;
        Tab_Off  : constant Unsigned_64 := Round_Up_8 (Table.Hot_Swap_State_Bytes);
        Tab_Wrot : Unsigned_64 := 0;
    begin
        Written := 0;
        if Dest = System.Null_Address or else Max_Bytes < Need then
            return;
        end if;
        Table.Export_Hot_Swap_State (Dest, Tab_Off, Tab_Wrot);
        if Tab_Wrot = 0 then
            return;
        end if;
        declare
            Wire : Endpoints_Extra_Wire
              with Import, Address => Dest + Storage_Offset (Tab_Off);
        begin
            Wire.W_Next           := Endpoint_Lists.Next;
            Wire.W_Prev           := Endpoint_Lists.Prev;
            Wire.W_Owner          := Endpoint_Lists.Owner;
            Wire.W_Head           := Endpoint_Lists.Head;
            Wire.W_Ended          := Endpoints.Ended;
            Wire.W_List_Endpoint  := Endpoints.List_Endpoint;
            Wire.W_Gen            := Endpoints.Gen;
            Wire.W_Stamp          := Endpoints.Stamp;
            Wire.W_First_Live     := Endpoints.First_Live;
            Wire.W_Callers        := Endpoints.Callers;
            Wire.W_Ring_Processes := Endpoints.Ring_Processes;
        end;
        Written := Need;
    end Export_Hot_Swap_State;

    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean)
    is
        Tab_Bytes : constant Unsigned_64 := Table.Hot_Swap_State_Bytes;
        Tab_Off   : constant Unsigned_64 := Round_Up_8 (Tab_Bytes);
        Tab_OK    : Boolean := False;
    begin
        OK := False;
        if Src = System.Null_Address or else Bytes /= Hot_Swap_State_Bytes then
            return;
        end if;
        Spinlocks.Initialize (endpointsLock, endpointsLockName'Access);
        Table.Adopt_Hot_Swap_State (Src, Tab_Bytes, Tab_OK);
        if not Tab_OK then
            return;
        end if;
        -- Re-bind per-endpoint spinlock name pointers into Kernel B's .rodata.
        for id in 1 .. Table.High_Water loop
            if Table.Present (id) then
                Spinlocks.Initialize (Table.Lookup (id).E.Lock, Spinlocks.Endpoint_Lock_Name);
            end if;
        end loop;
        declare
            Wire : Endpoints_Extra_Wire
              with Import, Address => Src + Storage_Offset (Tab_Off);
        begin
            Endpoint_Lists.Next      := Wire.W_Next;
            Endpoint_Lists.Prev      := Wire.W_Prev;
            Endpoint_Lists.Owner     := Wire.W_Owner;
            Endpoint_Lists.Head      := Wire.W_Head;
            Endpoints.Ended          := Wire.W_Ended;
            Endpoints.List_Endpoint  := Wire.W_List_Endpoint;
            Endpoints.Gen            := Wire.W_Gen;
            Endpoints.Stamp          := Wire.W_Stamp;
            Endpoints.First_Live     := Wire.W_First_Live;
            Endpoints.Callers        := Wire.W_Callers;
            Endpoints.Ring_Processes := Wire.W_Ring_Processes;
        end;
        OK := True;
    end Adopt_Hot_Swap_State;

end Process.Created_Endpoints;
