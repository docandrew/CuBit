pragma Ada_2022;
with System;
with Capability_ABI;
with Endpoint_ABI;
with Endpoint_Objects;
with Endpoints;
with Object_Charges;
with Object_Table;
with PerCPUData;
with Process_Capabilities;
with Quiescent_Reclamation;
with TextIO;
with Process.IPC;

package body Process.Created_Endpoints is

    package EO renames Endpoint_Objects;
    package EA renames Endpoint_ABI;
    package Caps renames Capabilities;
    package Tables renames Process_Capabilities.Tables;
    use type Caps.CapabilityType;
    use type Tables.Slot_Count;
    use type Charges.Payer;

    -- Default endpoints are the processes' own: their ids are the PIDs.
    pragma Compile_Time_Error
      (EA.Default_Endpoints /= Natural (ProcessID'Last),
       "the default endpoint ids must be exactly the PIDs");
    pragma Compile_Time_Error
      (EA.Per_Process_Endpoints * Natural (ProcessID'Last)
         > EA.Max_Endpoint_Id - EA.Default_Endpoints,
       "the table must hold every process's endpoint limit");
    pragma Compile_Time_Error
      (EA.Per_Process_Endpoints > Object_Charges.Largest_Limit,
       "an account must count every process's endpoint limit");

    -- One endpoint: its lock, its state (Life, Gen, Ended) and the payer
    -- of its charge, (PID, process generation). Written only under the
    -- lock; the lock is set up once, when its page is mapped, and never
    -- reset (a stale user may hold it while the slot is reused).
    type Kernel_Endpoint is record
        Lock  : Spinlocks.Spinlock;
        State : EO.Endpoint := (others => <>);
        Payer : Charges.Payer := Charges.No_Payer;
    end record;

    Entries_Per_Page : constant := 64;
    type Page_Records is array (0 .. Entries_Per_Page - 1) of aliased Kernel_Endpoint;

    endpointLockName : aliased String := "endpoint";
    endpointsLockName : aliased String := "endpoints";
    endpointsLock : Spinlocks.Spinlock;

    procedure resetRecord (E : in out Kernel_Endpoint) is null;

    procedure allocPage (Page_Bytes : Natural; Addr : out System.Address) is
    begin
        allocTablePage (Page_Bytes, Addr);
        if System."/=" (Addr, System.Null_Address) then
            declare
                Page : Page_Records with Import, Address => Addr;
            begin
                for E of Page loop
                    Spinlocks.Initialize (E.Lock, endpointLockName'Access);
                    E.State := (others => <>);
                    E.Payer := Charges.No_Payer;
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
       Reserved_Last    => EA.Default_Endpoints,
       -- A handle's generation is the ledger's plus one, never 0.
       Generation_Limit => Unsigned_32'Last - 1,
       Reset            => resetRecord,
       Alloc_Page       => allocPage,
       Free_Page        => freeTablePage,
       Lock             => lockTable,
       Unlock           => unlockTable);

    subtype Created_Id is Unsigned_64 range EA.Default_Endpoints + 1 .. EA.Max_Endpoint_Id;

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
    -- Helpers
    ---------------------------------------------------------------------------
    -- The record of id, looked up once: Table.Is_Absent when it is not
    -- live (its lock is then never taken and it is never written). A live
    -- record may still end and be reused after this; its lock and its Life
    -- decide, never a second look.
    function slot (id : Unsigned_64) return Table.Element_Ref is
      (Table.Lookup (if id in Created_Id then Table.Id (id) else 0));

    -- The charge back to the life of the PID that paid it, never to a
    -- later process at that PID.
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

    -- The receive right for (id, life) names this record.
    function isRight (item : Caps.Capability; id : Unsigned_64; life : EO.Generation)
      return Boolean is
      (item.capType = Caps.CAP_ENDPOINT_RECV and then item.object.ref = id
       and then item.gen = life);

    -- Its waiting structures (Endpoints): one per created id, under E's
    -- lock.
    function waiting (id : Unsigned_64) return Endpoints.Endpoint is (Endpoints.Endpoint (id));

    -- How many waiters one hold of E's lock wakes while draining: E's lock
    -- is dropped, with interrupts on, between chunks (DESIGN-CHECKLIST F).
    Drain_Chunk : constant := 16;

    -- Drain the ended endpoint id of life life, in chunks: each caller
    -- still waiting there wakes with REPLY_ENDED. The chunk that finds it
    -- empty releases its id and refunds its payer, in the same E hold, so
    -- nothing can fall between the last wake and the release. A drain of
    -- an endpoint released or reused since does nothing. Paid by whoever
    -- ended it (the closer, or the exiting holder), or by the teardown
    -- that finishes a drain a kill cut short (Release_Held).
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
                begin
                    Spinlocks.enterCriticalSection (E.Lock);
                    if E.State.Life /= life or else not E.State.Ended then
                        Spinlocks.exitCriticalSection (E.Lock);
                        exit;
                    end if;
                    Spinlocks.enterCriticalSection (lock);
                    for k in 1 .. Drain_Chunk loop
                        exit when Endpoints.Is_Empty (W);
                        if Endpoints.Is_Stale (Endpoints.Next_Waiter (W), W) then
                            IPC.refuseStaleWaiter (W, stuck);
                        else
                            IPC.takeWaiter (W, stuck);
                        end if;
                        IPC.endWaitingCaller (ThreadID (stuck));
                    end loop;
                    done := Endpoints.Is_Empty (W);
                    Spinlocks.exitCriticalSection (lock);
                    if done and then EO.Releasable (E.State, Empty => True) then
                        declare
                            payer : constant Charges.Payer := E.Payer;
                        begin
                            E.Payer := Charges.No_Payer;
                            -- No later lookup of this life, however stale,
                            -- can match it and release the id again.
                            E.State.Life := EO.No_Generation;
                            -- The id and the charge go back in this hold
                            -- (E, then the table's lock, then the charge
                            -- lock: leaves).
                            Table.Release (Table.Id (id));
                            refund (payer);
                        end;
                    end if;
                    Spinlocks.exitCriticalSection (E.Lock);
                end;
            end;
        end loop;
    end drainEndpoint;

    -- End endpoint id of life life, once: a later or repeated end, or one
    -- for an earlier life, finds it ended or another life and does
    -- nothing. When holder /= NO_PROCESS, the end happens only if the right
    -- is still at word in holder's table, and the right is dropped there in
    -- the same E hold (E, then the table): the drop and the end are one
    -- critical section, so no departure from the CPU (a preemption, a kill
    -- of the holder) can fall between them and orphan the endpoint
    -- (slice 1 review). In that hold ender (NO_THREAD: a teardown, which
    -- drains at once) records that it is ending (id, life), so a kill
    -- between the drain's chunks leaves the drain to its process's
    -- teardown. Then the drain runs to the release. dropped: the right was
    -- dropped here.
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
                -- No caller joins from now on (Join checks Ended in its
                -- hold of this lock).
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
    -- Operations
    ---------------------------------------------------------------------------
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
        -- Interrupts off from the charge until the right is in the table
        -- (or the endpoint has ended again): this thread does not leave the
        -- CPU in between, so no kill or preemption can reap it with a
        -- charge or an endpoint that no handle names (DESIGN-CHECKLIST M).
        -- Nothing in the span blocks or faults: it touches no user memory,
        -- takes only spinlocks, and its one allocation (Table.Allocate, at
        -- most one page from the buddy allocator under the table's
        -- spinlock) answers 0 rather than waiting.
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
        -- Every life of a slot starts above every generation an earlier
        -- life had (the release advanced the ledger), and never at 0.
        life := EO.Generation (Table.Generation_Of (raw)) + 1;
        declare
            -- Just allocated by this thread: live, and nothing names it yet.
            E : Kernel_Endpoint renames Table.Lookup (raw).E.all;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            EO.Create (E.State, life);
            -- Its waiting structures open with it (its last life drained
            -- them empty before its id was released).
            Endpoints.Reopen (waiting (Unsigned_64 (raw)), Endpoints.Generation (life));
            E.Payer := who;
            Spinlocks.exitCriticalSection (E.Lock);
        end;
        -- The receive right: receive (Read) and, from slice 3, move (Grant).
        -- It never carries Revoke: holding it is the authority to revoke.
        Spinlocks.enterCriticalSection (tableLock (caller));
        Process_Capabilities.Insert
          (proctab (caller).caps,
           (capType      => Caps.CAP_ENDPOINT_RECV,
            rights       => [Caps.RIGHT_READ | Caps.RIGHT_GRANT => True, others => False],
            authorityTag => 0,
            object       => (ref => Unsigned_64 (raw), param => 0),
            gen          => life), word);
        Spinlocks.exitCriticalSection (tableLock (caller));
        if not Capability_ABI.Is_Handle_Word (word) then
            -- Nothing names it: end and release it, and the charge comes back.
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
            -- The drop and the end in one E hold.
            endEndpoint (found.Cap.object.ref, found.Cap.gen, holder, word,
                         PerCPUData.getCurrentThread, dropped);
        end if;
        if dropped then
            result := 0;
            return;
        end if;
        -- Not a live endpoint's right (it ended, or the handle changed since
        -- the look): a plain close, which ends nothing.
        Spinlocks.enterCriticalSection (tableLock (holder));
        Process_Capabilities.Close (proctab (holder).caps, word, removed, result);
        Spinlocks.exitCriticalSection (tableLock (holder));
    end Close_Handle;

    procedure Release_Held (pid : ProcessID) is
        type Pending is record
            Id   : Unsigned_64 := 0;
            Life : EO.Generation := 0;
            Word : Unsigned_64 := Capability_ABI.No_Handle;
        end record;
        Chunk : constant := 16;
        found : array (1 .. Chunk) of Pending;
        count : Natural;
        cursor : Tables.Slot_Count := 0;
        high : Tables.Slot_Count;
        item : Caps.Capability;
    begin
        if pid = NO_PROCESS then
            return;
        end if;
        -- First, the endings its threads began and a kill cut short: they
        -- are off CPU for good now, so each ending they recorded is
        -- finished here: the end, if it had not happened yet (its right
        -- is already dropped), then the drain (the endpoint's charge is
        -- still on this process). Both do nothing for an endpoint
        -- released or reused since.
        declare
            t : ThreadID := mainThreadOf (pid);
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
            -- Collect a chunk under the table lock; end each without it,
            -- re-checked under its endpoint lock then the table's (an
            -- endpoint lock is never taken under a table lock).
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
                          (Id => item.object.ref, Life => item.gen,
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

end Process.Created_Endpoints;
