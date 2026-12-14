pragma Ada_2022;
with System;
with Capability_ABI;
with Notification_ABI;
with Notification_Objects;
with Object_Charges;
with Object_Table;
with PerCPUData;
with Process_Capabilities;
with Quiescent_Reclamation;
with TextIO;
with Process.Created_Endpoints;
with Process.Domains;
with Process.Wait_Timers;

package body Process.Notifications is

    package NO renames Notification_Objects;
    package NA renames Notification_ABI;
    package Caps renames Capabilities;
    use type Caps.CapabilityType;
    use type NO.Object_Id;
    use type NO.Thread_Ref;
    use type NO.Action;
    use type NO.Bind_Outcome;
    use type NA.Outcome;
    use type NO.Link;
    use type Charges.Payer;
    use type Clock_Publication.Microseconds;

    pragma Compile_Time_Error
      (Natural (NO.Thread_Ref'Last) /= Natural (ThreadID'Last),
       "Notification_Objects.Thread_Ref must cover ThreadID");
    pragma Compile_Time_Error
      (Natural (NO.Owner_Ref'Last) /= Natural (ProcessID'Last),
       "Notification_Objects.Owner_Ref must cover ProcessID");
    -- Every process may hold its whole limit at once.
    pragma Compile_Time_Error
      (NA.Per_Process_Limit * (Natural (ProcessID'Last) + 1) > NO.Max_Objects,
       "the table must hold every process's limit");
    pragma Compile_Time_Error
      (NA.Per_Process_Limit > Object_Charges.Largest_Limit,
       "an account must count every process's notification limit");

    -- One object: its lock, the generation its handles carry (Revoke
    -- advances it), its life (the generation it was created with, which
    -- Revoke keeps: what its owner's thread binding names), both 0 once it
    -- ended, and its state. A leaf's link names the generation of the Wake
    -- handle it was bound with, so a binding is only as good as that
    -- handle: Revoke and the end both make it stale. Written only under
    -- the lock; the lock is set up once, when its page is mapped, and never
    -- reset (a stale waker may hold it while the slot is reused). Payer:
    -- who its charge comes back to, (PID, process generation), so a late
    -- refund never lands on a later process at that PID.
    type Kernel_Notification is record
        Lock         : Spinlocks.Spinlock;
        Gen          : Unsigned_32 := 0;
        Life         : Unsigned_32 := 0;
        State        : NO.Notification := NO.Empty;
        Payer        : Charges.Payer := Charges.No_Payer;
        Owner_Domain : Trust_Domains.Domain_Slot := Trust_Domains.System_Domain_Slot;
        Owner_Epoch  : Trust_Domains.Domain_Epoch := 1;
    end record;

    Entries_Per_Page : constant := 40;
    type Page_Records is array (0 .. Entries_Per_Page - 1) of aliased Kernel_Notification;

    objectLockName : aliased String := "notification";
    objectsLockName : aliased String := "notifications";
    objectsLock : Spinlocks.Spinlock;

    procedure resetRecord (E : in out Kernel_Notification) is null;

    procedure allocPage (Page_Bytes : Natural; Addr : out System.Address) is
    begin
        allocTablePage (Page_Bytes, Addr);
        if System."/=" (Addr, System.Null_Address) then
            declare
                Page : Page_Records with Import, Address => Addr;
            begin
                for E of Page loop
                    Spinlocks.Initialize (E.Lock, objectLockName'Access);
                    E.Gen := 0;
                    E.Life := 0;
                    E.State := NO.Empty;
                    E.Payer := Charges.No_Payer;
                    E.Owner_Domain := Trust_Domains.System_Domain_Slot;
                    E.Owner_Epoch := 1;
                end loop;
            end;
        end if;
    end allocPage;

    procedure lockTable is
    begin
        Spinlocks.enterCriticalSection (objectsLock);
    end lockTable;

    procedure unlockTable is
    begin
        Spinlocks.exitCriticalSection (objectsLock);
    end unlockTable;

    package Table is new Object_Table
      (Element          => Kernel_Notification,
       Max_Id           => NO.Max_Objects,
       Entries_Per_Page => Entries_Per_Page,
       Reserved_Last    => 0,
       -- A handle's generation is the ledger's plus one, never 0.
       Generation_Limit => Unsigned_32'Last - 1,
       Reset            => resetRecord,
       Alloc_Page       => allocPage,
       Free_Page        => freeTablePage,
       Lock             => lockTable,
       Unlock           => unlockTable);

    procedure Setup is
    begin
        Spinlocks.Initialize (objectsLock, objectsLockName'Access);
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
    -- The record of object id, looked up once: Table.Is_Absent when it is
    -- not live (then its lock is never taken and it is never written: the
    -- table's Absent record is shared). A live record may still end and be
    -- reused after this; its lock and generation decide, never a second
    -- look.
    function slot (id : Unsigned_64) return Table.Element_Ref is
      (Table.Lookup (if id in 1 .. NO.Max_Objects then Table.Id (id) else 0));

    function current (E : Kernel_Notification; gen : Unsigned_32) return Boolean is
      (E.Gen = gen and then E.State.Live);

    -- What a stale handle answers: Revoked while the object lives on (its
    -- generation advanced), else Ended.
    function stale (E : Kernel_Notification) return Unsigned_64 is
      (if E.State.Live then NA.Revoked else NA.Ended);
    function staleOutcome (E : Kernel_Notification) return NA.Outcome is
      (if E.State.Live then NA.Revoked_Object else NA.Ended_Object);

    -- What a stale leaf link (made with generation gen) answers: Revoked
    -- while the root it was made with lives on (a slot's generations only
    -- advance, so that root's life is at most gen), else Ended.
    function staleLink (R : Kernel_Notification; gen : Unsigned_32) return Unsigned_64 is
      (if R.State.Live and then R.Life <= gen then NA.Revoked else NA.Ended);

    -- A leaf's link is stale: its root was revoked or ended since the leaf
    -- was bound (a racy read of the root's generation, which only advances;
    -- never a write).
    function rootGone (L : NO.Link) return Boolean is
      (Table.Is_Absent (slot (Unsigned_64 (L.Id)))
       or else not current (slot (Unsigned_64 (L.Id)).E.all, L.Gen));

    type Resolved is record
        OK    : Boolean := False;
        Id    : NO.Object_Id := NO.No_Object;
        Gen   : Unsigned_32 := 0;
        Badge : Unsigned_64 := 0;
    end record;

    -- The notification handle names in pid's table, if it holds Right.
    function resolve (pid : ProcessID; handle : Unsigned_64; right : Caps.CapabilityRight)
      return Resolved
    is
        need : Caps.CapabilityRights := Caps.NO_RIGHTS;
        found : Process_Capabilities.Found;
    begin
        need (right) := True;
        Spinlocks.enterCriticalSection (tableLock (pid));
        found := Process_Capabilities.Find (proctab (pid).caps, handle, Caps.CAP_NOTIFICATION_OBJECT, need);
        Spinlocks.exitCriticalSection (tableLock (pid));
        if not found.OK or else found.Cap.object.ref not in 1 .. NO.Max_Objects then
            return (others => <>);
        end if;
        return (OK => True, Id => NO.Object_Id (found.Cap.object.ref), Gen => found.Cap.gen,
                Badge => found.Cap.authorityTag);
    end resolve;

    -- Caller holds the object's lock: carry out a signal's action. A bound
    -- thread to ring is returned, rung after the lock is released.
    procedure act (r : NO.Signal_Result; ring : in out ThreadID;
                   fromIRQ : Boolean := False; urgent : Boolean := False) is
    begin
        case r.What is
            when NO.Wake_Waiter =>
                Wait_Timers.Finish (ThreadID (r.Thread), Wait_Woken, r.Taken,
                                    lend => not fromIRQ, urgent => urgent);
            when NO.Ring_Bound  => ring := ThreadID (r.Thread);
            when others         => null;
        end case;
    end act;

    -- A signal of a bound notification with no waiter wakes the bound thread's
    -- endpoint receive (E7b: Process.lock only, never takes an endpoint lock).
    procedure ringBound
      (t : ThreadID; Badge : Unsigned_64;
       fromIRQ : Boolean := False; urgent : Boolean := False)
    is
    begin
        if t /= NO_THREAD then
            Created_Endpoints.Wake_Bound_Thread
              (t, Badge => Badge, fromIRQ => fromIRQ, urgent => urgent);
        end if;
    end ringBound;

    -- Signal object id (generation gen) with badge: the object, then its
    -- root when it is a leaf, each under its own lock, one after the other.
    -- A leaf whose link is stale (its root revoked or ended since the leaf
    -- was bound) is unbound; the badge is kept in it for its own Wait, and
    -- the waker learns it was cut off: Revoked, or Ended. (Bound again with
    -- a fresh Wake handle of the root, it forwards again.)
    function signal (id : NO.Object_Id; gen : Unsigned_32; badge : Unsigned_64;
                     fromIRQ : Boolean := False; urgent : Boolean := False)
      return Unsigned_64 is
        r1, r2 : NO.Signal_Result;
        ring1, ring2 : ThreadID := NO_THREAD;
        delivered : Boolean := False;
        result : Unsigned_64 := NA.Signalled;
        ObjRef : constant Table.Element_Ref := slot (Unsigned_64 (id));
    begin
        if Table.Is_Absent (ObjRef) then
            return NA.Ended;
        end if;
        declare
            E : Kernel_Notification renames ObjRef.E.all;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            if not current (E, gen) then
                Spinlocks.exitCriticalSection (E.Lock);
                return stale (E);
            end if;
            if not Domains.Is_Domain_Live (E.Owner_Domain, E.Owner_Epoch) then
                Spinlocks.exitCriticalSection (E.Lock);
                return NA.Revoked;
            end if;
            NO.Signal (E.State, badge, NO.First, r1);
            act (r1, ring1, fromIRQ => fromIRQ, urgent => urgent);
            Spinlocks.exitCriticalSection (E.Lock);
        end;
        if r1.What = NO.Forward then
            declare
                RootRef : constant Table.Element_Ref := slot (Unsigned_64 (r1.To.Id));
            begin
                if Table.Is_Absent (RootRef) then
                    result := NA.Ended;
                else
                    declare
                        R : Kernel_Notification renames RootRef.E.all;
                    begin
                        Spinlocks.enterCriticalSection (R.Lock);
                        if current (R, r1.To.Gen) then
                            NO.Signal (R.State, r1.To_Badge, NO.Second, r2);
                            act (r2, ring2, fromIRQ => fromIRQ, urgent => urgent);
                            delivered := True;
                        else
                            result := staleLink (R, r1.To.Gen);
                        end if;
                        Spinlocks.exitCriticalSection (R.Lock);
                    end;
                end if;
            end;
            if not delivered then
                declare
                    E : Kernel_Notification renames ObjRef.E.all;
                begin
                    Spinlocks.enterCriticalSection (E.Lock);
                    if current (E, gen) and then E.State.Root = r1.To then
                        NO.Unbind_Leaf (E.State);
                    end if;
                    Spinlocks.exitCriticalSection (E.Lock);
                end;
            end if;
        end if;
        ringBound (ring1, Badge => badge, fromIRQ => fromIRQ, urgent => urgent);
        ringBound (ring2, Badge => r1.To_Badge, fromIRQ => fromIRQ, urgent => urgent);
        return result;
    end signal;

    -- End object id (generation gen): its waiter returns Ended, its bound
    -- thread is unbound, its slot and its owner's charge are given back.
    -- When holder /= NO_PROCESS (a CLOSE_HANDLE of the Wait handle at word
    -- in holder's table), the object ends only if the handle is still
    -- there, and the handle is dropped in the same object-lock hold (the
    -- object lock, then the table: levels 2, 4), so no departure from the
    -- CPU falls between the drop and the end (S1 follow-up, from S2b's
    -- slice 1 review). dropped: the handle was dropped here.
    procedure endObject (id : NO.Object_Id; gen : Unsigned_32;
                         holder : ProcessID; word : Unsigned_64; dropped : out Boolean) is
        waiter, bound : NO.Thread_Ref;
        payer : Charges.Payer;
        life : Unsigned_32;
        R : constant Table.Element_Ref := slot (Unsigned_64 (id));
    begin
        dropped := False;
        if Table.Is_Absent (R) then
            return;
        end if;
        declare
            E : Kernel_Notification renames R.E.all;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            if not current (E, gen) then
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
                    if found.OK and then found.Cap.capType = Caps.CAP_NOTIFICATION_OBJECT
                      and then found.Cap.object.ref = Unsigned_64 (id) and then found.Cap.gen = gen
                      and then found.Cap.rights (Caps.RIGHT_READ)
                    then
                        Process_Capabilities.Close (proctab (holder).caps, word, removed, result);
                        dropped := result = 0;
                    end if;
                    Spinlocks.exitCriticalSection (tableLock (holder));
                end;
                if not dropped then
                    Spinlocks.exitCriticalSection (E.Lock);
                    return;
                end if;
            end if;
            payer := E.Payer;
            E.Payer := Charges.No_Payer;
            life := E.Life;
            NO.Finish (E.State, waiter, bound);
            E.Gen := 0;
            E.Life := 0;
            if waiter /= NO.No_Thread then
                Wait_Timers.Finish (ThreadID (waiter), Wait_Ended);
            end if;
            if bound /= NO.No_Thread
              and then threadtab (ThreadID (bound)).boundNotification = Unsigned_32 (id)
              and then threadtab (ThreadID (bound)).boundGen = life
            then
                threadtab (ThreadID (bound)).boundNotification := 0;
                threadtab (ThreadID (bound)).boundGen := 0;
            end if;
            -- The slot and the charge go back in this hold (the object's
            -- lock, then the table's, then the charge lock: leaves), so no
            -- departure from the CPU between the end and the release can
            -- leave the slot taken and the charge on its payer (S2b slice
            -- 2, DESIGN-CHECKLIST M).
            Table.Release (Table.Id (id));
            Charges.Refund (payer, Object_Charges.Notification_Object);
            Spinlocks.exitCriticalSection (E.Lock);
        end;
    end endObject;

    ---------------------------------------------------------------------------
    -- Wait and Wake
    ---------------------------------------------------------------------------
    function wait
      (handle     : Unsigned_64;
       deadlineUs : Clock_Publication.Microseconds) return Unsigned_64
    is
        me  : constant ThreadID := PerCPUData.getCurrentThread;
        pid : constant ProcessID := processOf (me);
        h : Resolved;
    begin
        if pid = NO_PROCESS then
            return NA.Refused;
        end if;
        h := resolve (pid, handle, Caps.RIGHT_READ);
        if not h.OK then
            return NA.Refused;
        end if;
        declare
            -- The one lookup of the object.
            R : constant Table.Element_Ref := slot (Unsigned_64 (h.Id));
            block : Boolean := deadlineUs /= Clock_Publication.Microseconds (NA.Now);
            timed : Boolean := block and then deadlineUs /= Clock_Publication.Microseconds (NA.Forever);
            passed : Boolean := False;
            tsc : Unsigned_64 := 0;
            outcome : NO.Wait_Outcome;
            taken : Unsigned_64;
            result : Unsigned_64 := 0;
            slept : Boolean := False;
        begin
            if Table.Is_Absent (R) then
                return NA.Ended;
            end if;
            if timed then
                Wait_Timers.Deadline_Of (deadlineUs, tsc, passed);
                if passed then
                    block := False;
                    timed := False;
                end if;
            end if;
            threadtab (me).oneWaitKind := Notification_Wait;
            threadtab (me).oneWaitObject := Unsigned_32 (h.Id);
            threadtab (me).oneWaitGen := h.Gen;
            threadtab (me).oneWaitStatus := Wait_Pending;
            threadtab (me).oneWaitBits := 0;
            if timed then
                Wait_Timers.Arm (me, tsc);
            end if;
            declare
                E : Kernel_Notification renames R.E.all;
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                if not current (E, h.Gen) then
                    result := stale (E);
                else
                    -- A leaf whose root ended is a leaf no more.
                    if NO.Is_Leaf (E.State) and then rootGone (E.State.Root) then
                        NO.Unbind_Leaf (E.State);
                    end if;
                    -- The deadline came before this thread could block: it
                    -- still takes the bits pending, but does not block.
                    NO.Start_Wait (E.State, NO.Thread_Ref (me),
                                   block and then threadtab (me).oneWaitStatus /= Wait_Timed_Out,
                                   outcome, taken);
                    case outcome is
                        when NO.Got       => result := taken;
                        when NO.Empty_Now => result := 0;
                        when NO.Busy      => result := NA.Busy;
                        when NO.Blocked   =>
                            -- Published before the lock is released: a
                            -- waker, which needs it, always finds this state.
                            threadtab (me).state := FUTEXWAITING;
                            slept := True;
                    end case;
                end if;
                Spinlocks.exitCriticalSection (E.Lock);
            end;
            if slept then
                yield;
                result := (case threadtab (me).oneWaitStatus is
                             when Wait_Woken     => threadtab (me).oneWaitBits,
                             when Wait_Ended     => NA.Ended,
                             when Wait_Revoked   => NA.Revoked,
                             when others         => 0);
            end if;
            if timed then
                Wait_Timers.Disarm (me);
            end if;
            threadtab (me).oneWaitKind := No_One_Wait;
            return result;
        end;
    end wait;

    function wake (handle : Unsigned_64; urgent : Boolean := False) return Unsigned_64 is
        pid : constant ProcessID := PerCPUData.getCurrentPID;
        h : Resolved;
    begin
        if pid = NO_PROCESS then
            return NA.Refused;
        end if;
        h := resolve (pid, handle, Caps.RIGHT_WRITE);
        if not h.OK or else h.Badge = 0 or else h.Badge > NA.Badge_Last then
            return NA.Refused;
        end if;
        return signal (h.Id, h.Gen, h.Badge, urgent => urgent);
    end wake;

    ---------------------------------------------------------------------------
    -- Calls
    ---------------------------------------------------------------------------
    procedure answer (reply : out Message; o : NA.Outcome; w1 : Unsigned_64 := 0) is
    begin
        reply := NULL_MESSAGE;
        reply.tag.label := 0;
        reply.tag.length := 4;
        reply.words := [Unsigned_64 (NA.Outcome'Enum_Rep (o)), w1, 0, 0];
    end answer;

    function outcomeOf (b : NO.Bind_Outcome) return NA.Outcome is
      (case b is
         when NO.Bound_Now   => NA.Ok,
         when NO.Not_Allowed => NA.Not_Allowed,
         when NO.Already     => NA.Already,
         when NO.Busy        => NA.Busy_Object);

    -- Place a handle for object id in caller's table: the handle word, or a
    -- Capability_ABI refusal word.
    function insertHandle (caller : ProcessID; id : NO.Object_Id; gen : Unsigned_32;
                           rights : Caps.CapabilityRights; badge : Unsigned_64) return Unsigned_64
    is
        word : Unsigned_64;
    begin
        Spinlocks.enterCriticalSection (tableLock (caller));
        Process_Capabilities.Insert
          (proctab (caller).caps,
           (capType      => Caps.CAP_NOTIFICATION_OBJECT,
            rights       => rights,
            authorityTag => badge,
            object       => (ref => Unsigned_64 (id), param => 0),
            gen          => gen), word);
        Spinlocks.exitCriticalSection (tableLock (caller));
        return word;
    end insertHandle;

    procedure Create_Call (caller : ProcessID; cap : Capabilities.Capability;
                           request : Message; reply : out Message)
    is
        pragma Unreferenced (request);
        who : Charges.Payer;
        raw : Table.Id;
        id : NO.Object_Id;
        gen : Unsigned_32;
        word : Unsigned_64;
    begin
        if Unsigned_64 (caller) /= cap.object.ref or else cap.gen /= generationOf (caller)
          or else not cap.rights (Caps.RIGHT_WRITE)
        then
            answer (reply, NA.Refused_Call);
            return;
        end if;
        -- Interrupts off from the charge until the Wait handle is in the
        -- table (or the object has ended again): this thread does not leave
        -- the CPU in between, so no kill or preemption can reap it with a
        -- charge or an object that no handle names (DESIGN-CHECKLIST M).
        -- Nothing in the span blocks or faults: it touches no user memory,
        -- takes only spinlocks, and its one allocation (Table.Allocate, at
        -- most one page from the buddy allocator under the table's
        -- spinlock) answers 0 rather than waiting.
        PerCPUData.pushCLI;
        Charges.Charge (caller, Object_Charges.Notification_Object, NA.Per_Process_Limit, who);
        if who = Charges.No_Payer then
            PerCPUData.popCLI;
            answer (reply, NA.Limit_Reached);
            return;
        end if;
        Table.Allocate (raw);
        if raw = 0 then
            Charges.Refund (who, Object_Charges.Notification_Object);
            PerCPUData.popCLI;
            answer (reply, NA.No_Memory);
            return;
        end if;
        id := NO.Object_Id (raw);
        gen := Unsigned_32 (Table.Generation_Of (raw)) + 1;
        declare
            -- Just allocated by this thread: live (only its own Wait handle,
            -- placed below, could end it).
            E : Kernel_Notification renames Table.Lookup (raw).E.all;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            NO.Create (E.State, NO.Owner_Ref (caller));
            E.Gen := gen;
            E.Life := gen;
            E.Payer := who;
            E.Owner_Domain := Domains.Slot_Of (caller);
            E.Owner_Epoch := Domains.Current_Epoch (E.Owner_Domain);
            Spinlocks.exitCriticalSection (E.Lock);
        end;
        -- The Wait handle: Wait and Revoke, never copied (no Grant), and no
        -- Wake (it has no badge: Mint_Wake gives Wake handles).
        word := insertHandle (caller, id, gen,
                              [Caps.RIGHT_READ | Caps.RIGHT_REVOKE => True, others => False], 0);
        if not Capability_ABI.Is_Handle_Word (word) then
            declare
                ignore : Boolean;
            begin
                endObject (id, gen, NO_PROCESS, 0, ignore);
            end;
            PerCPUData.popCLI;
            answer (reply, NA.Limit_Reached);
            return;
        end if;
        PerCPUData.popCLI;
        answer (reply, NA.Ok, word);
    end Create_Call;

    procedure bindLeaf (caller : ProcessID; leaf : Resolved; rootHandle : Unsigned_64;
                        reply : out Message)
    is
        root : constant Resolved := resolve (caller, rootHandle, Caps.RIGHT_WRITE);
        outcome : NO.Bind_Outcome := NO.Not_Allowed;
        told : NO.Signal_Result;
        ring : ThreadID := NO_THREAD;
        live : Boolean;
        why : NA.Outcome := NA.Ended_Object;
    begin
        if not root.OK or else root.Badge = 0 or else root.Badge > NA.Badge_Last then
            answer (reply, NA.Refused_Call);
            return;
        elsif root.Id = leaf.Id then
            answer (reply, NA.Not_Allowed);
            return;
        end if;
        declare
            LR : constant Table.Element_Ref := slot (Unsigned_64 (leaf.Id));
            RR : constant Table.Element_Ref := slot (Unsigned_64 (root.Id));
        begin
            -- Each looked up once; an ended object is never locked (both
            -- could be the shared Absent record).
            if Table.Is_Absent (LR) or else Table.Is_Absent (RR) then
                answer (reply, NA.Ended_Object);
                return;
            end if;
            declare
                L : Kernel_Notification renames LR.E.all;
                R : Kernel_Notification renames RR.E.all;
            begin
                -- The one place two notification locks are held: ascending
                -- slot (two distinct live records).
                if leaf.Id < root.Id then
                    Spinlocks.enterCriticalSection (L.Lock);
                    Spinlocks.enterCriticalSection (R.Lock);
                else
                    Spinlocks.enterCriticalSection (R.Lock);
                    Spinlocks.enterCriticalSection (L.Lock);
                end if;
                live := current (L, leaf.Gen) and then current (R, root.Gen);
                if not current (L, leaf.Gen) then
                    why := staleOutcome (L);
                elsif not current (R, root.Gen) then
                    -- A revoked root's old Wake handle binds nothing.
                    why := staleOutcome (R);
                end if;
                if live then
                    -- A leaf whose link is stale is a leaf no more.
                    if NO.Is_Leaf (L.State) and then rootGone (L.State.Root) then
                        NO.Unbind_Leaf (L.State);
                    end if;
                    NO.Bind_Leaf (L.State, R.State, leaf.Id, (Id => root.Id, Gen => root.Gen),
                                  root.Badge, outcome, told);
                    act (told, ring);
                end if;
                Spinlocks.exitCriticalSection (L.Lock);
                Spinlocks.exitCriticalSection (R.Lock);
            end;
        end;
        if not live then
            answer (reply, why);
            return;
        end if;
        ringBound (ring, Badge => root.Badge);
        answer (reply, outcomeOf (outcome));
    end bindLeaf;

    -- Revoke: the object's generation advances (the table's ledger, so it
    -- never goes back, not even when the slot is reused); the waiter, which
    -- holds the old Wait right, wakes Revoked; every other handle is stale,
    -- and so is every leaf link made with one (a leaf's next Wake answers
    -- Revoked and unbinds it). Its bits, its charge and its life, so its
    -- owner's thread binding, stay. The
    -- revoker's handle is replaced, under one hold of its table lock, by
    -- one of the new generation (the slot it frees is the one taken); if
    -- even that fails, the object ends rather than live on with no handle.
    procedure revoke (caller : ProcessID; handle : Unsigned_64; cap : Capabilities.Capability;
                      reply : out Message)
    is
        id : constant NO.Object_Id := NO.Object_Id (cap.object.ref);
        RR : constant Table.Element_Ref := slot (cap.object.ref);
        waiter : NO.Thread_Ref;
        saturated : Boolean := False;
        outcome : NA.Outcome := NA.Ok;
        gen : Unsigned_32 := 0;
        removed : Capabilities.Capability;
        closed, word : Unsigned_64;
    begin
        if Table.Is_Absent (RR) then
            answer (reply, NA.Ended_Object);
            return;
        end if;
        declare
            E : Kernel_Notification renames RR.E.all;
        begin
            Spinlocks.enterCriticalSection (E.Lock);
            if not current (E, cap.gen) then
                outcome := staleOutcome (E);
            else
                Table.Invalidate (Table.Id (id), saturated);
                if saturated then
                    outcome := NA.Limit_Reached;
                else
                    gen := Unsigned_32 (Table.Generation_Of (Table.Id (id))) + 1;
                    E.Gen := gen;
                    NO.Revoke (E.State, waiter);
                    if waiter /= NO.No_Thread then
                        Wait_Timers.Finish (ThreadID (waiter), Wait_Revoked);
                    end if;
                end if;
            end if;
            Spinlocks.exitCriticalSection (E.Lock);
        end;
        if outcome /= NA.Ok then
            answer (reply, outcome);
            return;
        end if;
        Spinlocks.enterCriticalSection (tableLock (caller));
        Process_Capabilities.Close (proctab (caller).caps, handle, removed, closed);
        Process_Capabilities.Insert
          (proctab (caller).caps, (cap with delta gen => gen), word);
        Spinlocks.exitCriticalSection (tableLock (caller));
        if not Capability_ABI.Is_Handle_Word (word) then
            declare
                ignore : Boolean;
            begin
                endObject (id, gen, NO_PROCESS, 0, ignore);
            end;
            answer (reply, NA.Ended_Object);
            return;
        end if;
        answer (reply, NA.Ok, word);
    end revoke;

    procedure Call (caller : ProcessID; handle : Unsigned_64; cap : Capabilities.Capability;
                    request : Message; reply : out Message)
    is
        label : constant Unsigned_64 := Unsigned_64 (request.tag.label);
        me : constant ThreadID := PerCPUData.getCurrentThread;
        id : NO.Object_Id;
        h : Resolved;
    begin
        if cap.capType /= Caps.CAP_NOTIFICATION_OBJECT or else cap.object.ref not in 1 .. NO.Max_Objects
          or else not cap.rights (Caps.RIGHT_READ) or else label = NA.Create_Label
          or else not NA.Is_Label (label)
        then
            answer (reply, NA.Refused_Call);
            return;
        end if;
        id := NO.Object_Id (cap.object.ref);
        h := (OK => True, Id => id, Gen => cap.gen, Badge => cap.authorityTag);
        if Table.Is_Absent (slot (cap.object.ref)) then
            answer (reply, NA.Ended_Object);
            return;
        end if;
        if label = NA.Revoke_Label then
            if cap.rights (Caps.RIGHT_REVOKE) then
                revoke (caller, handle, cap, reply);
            else
                answer (reply, NA.Refused_Call);
            end if;
        elsif label = NA.Mint_Wake_Label then
            declare
                badge : constant Unsigned_64 := request.words (0);
                grant : constant Unsigned_64 := request.words (1);
                live : Boolean;
                word : Unsigned_64;
                why : NA.Outcome;
                ER : constant Table.Element_Ref := slot (cap.object.ref);
            begin
                if Table.Is_Absent (ER) then
                    answer (reply, NA.Ended_Object);
                    return;
                end if;
                if badge = 0 or else badge > NA.Badge_Last or else grant > 1 then
                    answer (reply, NA.Not_Allowed);
                    return;
                end if;
                Spinlocks.enterCriticalSection (ER.E.Lock);
                live := current (ER.E.all, cap.gen);
                why := staleOutcome (ER.E.all);
                Spinlocks.exitCriticalSection (ER.E.Lock);
                if not live then
                    answer (reply, why);
                    return;
                end if;
                word := insertHandle
                  (caller, id, cap.gen,
                   [Caps.RIGHT_WRITE => True, Caps.RIGHT_GRANT => grant = 1, others => False],
                   badge);
                if Capability_ABI.Is_Handle_Word (word) then
                    answer (reply, NA.Ok, word);
                else
                    answer (reply, NA.Limit_Reached);
                end if;
            end;
        elsif label = NA.Bind_Leaf_Label then
            bindLeaf (caller, h, request.words (0), reply);
        else
            declare
                ER : constant Table.Element_Ref := slot (cap.object.ref);
                outcome : NO.Bind_Outcome := NO.Bound_Now;
                told : NO.Signal_Result;
                removed : Boolean := False;
                ring : ThreadID := NO_THREAD;
                Pending_Bits : Unsigned_64 := 0;
                ended : Boolean := False;
                why : NA.Outcome := NA.Ended_Object;
            begin
                if Table.Is_Absent (ER) then
                    answer (reply, NA.Ended_Object);
                    return;
                end if;
                Spinlocks.enterCriticalSection (ER.E.Lock);
                if not current (ER.E.all, cap.gen) then
                    ended := True;
                    why := staleOutcome (ER.E.all);
                elsif label = NA.Unbind_Leaf_Label then
                    NO.Unbind_Leaf (ER.E.State);
                elsif label = NA.Bind_Thread_Label then
                    if threadtab (me).boundNotification /= 0 then
                        outcome := NO.Already;
                    else
                        NO.Bind_Thread (ER.E.State, NO.Thread_Ref (me), outcome, told);
                        if outcome = NO.Bound_Now then
                            threadtab (me).boundNotification := Unsigned_32 (id);
                            threadtab (me).boundGen := ER.E.Life;
                        end if;
                        if told.What = NO.Ring_Bound then
                            ring := me;
                            Pending_Bits := ER.E.State.Bits;
                        end if;
                    end if;
                else
                    NO.Unbind_Thread (ER.E.State, NO.Thread_Ref (me), removed);
                    if removed then
                        threadtab (me).boundNotification := 0;
                        threadtab (me).boundGen := 0;
                    else
                        outcome := NO.Not_Allowed;
                    end if;
                end if;
                Spinlocks.exitCriticalSection (ER.E.Lock);
                if ended then
                    answer (reply, why);
                else
                    ringBound (ring, Badge => Pending_Bits);
                    answer (reply, outcomeOf (outcome));
                end if;
            end;
        end if;
    end Call;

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
        if found.Cap.capType = Caps.CAP_NOTIFICATION_OBJECT and then found.Cap.rights (Caps.RIGHT_READ)
          and then found.Cap.object.ref in 1 .. NO.Max_Objects
        then
            endObject (NO.Object_Id (found.Cap.object.ref), found.Cap.gen, holder, word, dropped);
        end if;
        if dropped then
            result := 0;
            return;
        end if;
        -- A Wake handle, or a Wait handle whose object already ended: a
        -- plain close.
        Spinlocks.enterCriticalSection (tableLock (holder));
        Process_Capabilities.Close (proctab (holder).caps, word, removed, result);
        Spinlocks.exitCriticalSection (tableLock (holder));
    end Close_Handle;

    procedure Release_Held (pid : ProcessID) is
        package Tables renames Process_Capabilities.Tables;
        use type Tables.Slot_Count;
        type Pending is record
            Id  : NO.Object_Id := NO.No_Object;
            Gen : Unsigned_32 := 0;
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
        loop
            -- Collect a chunk under the table lock; end them without it
            -- (an object lock is never taken under a mailbox lock).
            count := 0;
            Spinlocks.enterCriticalSection (tableLock (pid));
            high := Tables.High_Water (proctab (pid).caps);
            while cursor < high and then count < Chunk loop
                if Tables.Is_Live_At (proctab (pid).caps, cursor) then
                    item := Tables.Item_At (proctab (pid).caps, cursor);
                    if item.capType = Caps.CAP_NOTIFICATION_OBJECT
                      and then item.rights (Caps.RIGHT_READ)
                      and then item.object.ref in 1 .. NO.Max_Objects
                    then
                        count := count + 1;
                        found (count) := (Id => NO.Object_Id (item.object.ref), Gen => item.gen);
                    end if;
                end if;
                cursor := cursor + 1;
            end loop;
            Spinlocks.exitCriticalSection (tableLock (pid));
            for i in 1 .. count loop
                declare
                    ignore : Boolean;
                begin
                    endObject (found (i).Id, found (i).Gen, NO_PROCESS, 0, ignore);
                end;
            end loop;
            exit when cursor >= high;
        end loop;
    end Release_Held;

    -- t leaves the object it waits on: timed out (its heap lock held; t is
    -- readied if it blocked, or sees the timeout under the object's lock
    -- before it blocks), or reaped (cancel).
    procedure leave (t : ThreadID; cancel : Boolean) is
        id : constant Unsigned_64 := Unsigned_64 (threadtab (t).oneWaitObject);
        removed : Boolean;
        R : constant Table.Element_Ref := slot (id);
    begin
        if not Table.Is_Absent (R) then
            declare
                E : Kernel_Notification renames R.E.all;
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                if threadtab (t).oneWaitStatus = Wait_Pending
                  and then current (E, threadtab (t).oneWaitGen)
                then
                    NO.Cancel_Wait (E.State, NO.Thread_Ref (t), removed);
                    if cancel then
                        threadtab (t).oneWaitStatus := Wait_Ended;
                    else
                        Wait_Timers.Finish (t, Wait_Timed_Out);
                    end if;
                end if;
                Spinlocks.exitCriticalSection (E.Lock);
            end;
        end if;
    end leave;

    procedure Time_Out (t : ThreadID) is
    begin
        leave (t, cancel => False);
    end Time_Out;

    procedure Cancel (t : ThreadID) is
    begin
        leave (t, cancel => True);
        threadtab (t).oneWaitKind := No_One_Wait;
    end Cancel;

    procedure Unbind_Thread_Of (t : ThreadID) is
        id : constant Unsigned_64 := Unsigned_64 (threadtab (t).boundNotification);
        removed : Boolean;
        R : constant Table.Element_Ref := slot (id);
    begin
        if id /= 0 and then not Table.Is_Absent (R) then
            declare
                E : Kernel_Notification renames R.E.all;
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                if E.Life = threadtab (t).boundGen then
                    NO.Unbind_Thread (E.State, NO.Thread_Ref (t), removed);
                end if;
                Spinlocks.exitCriticalSection (E.Lock);
            end;
        end if;
        threadtab (t).boundNotification := 0;
        threadtab (t).boundGen := 0;
    end Unbind_Thread_Of;

    function Resolve_Wake (pid : ProcessID; handle : Unsigned_64) return Target is
        r : constant Resolved := resolve (pid, handle, Caps.RIGHT_WRITE);
    begin
        if not r.OK or else r.Badge = 0 then
            return Unbound_Target;
        end if;
        return (Bound => True, Id => Unsigned_32 (r.Id), Gen => r.Gen, Badge => r.Badge);
    end Resolve_Wake;

    procedure Signal_Kernel (T : Target; From_IRQ : Boolean := False) is
        ignore : Unsigned_64;
    begin
        if T.Bound and then T.Id in 1 .. NO.Max_Objects and then T.Badge /= 0 then
            ignore := signal (NO.Object_Id (T.Id), T.Gen, T.Badge, fromIRQ => From_IRQ);
        end if;
    end Signal_Kernel;

    procedure Report_Orphans (who : Charges.Payer) is
        orphan : Boolean;
    begin
        if who = Charges.No_Payer then
            return;
        end if;
        for id in 1 .. Table.High_Water loop
            declare
                R : constant Table.Element_Ref := Table.Lookup (id);
            begin
                if not Table.Is_Absent (R) then
                    Spinlocks.enterCriticalSection (R.E.Lock);
                    orphan := R.E.Payer = who and then R.E.Gen /= 0;
                    Spinlocks.exitCriticalSection (R.E.Lock);
                    if orphan then
                        TextIO.println ("TEARDOWN-CHARGE-LEAK: pid" & who.PID'Image &
                                        " notification" & id'Image);
                    end if;
                end if;
            end;
        end loop;
    end Report_Orphans;

    procedure Revoke_Domain_Notifications (affected : Trust_Domains.Subtree_Mask) is
        saturated : Boolean;
        newGen    : Unsigned_32;
    begin
        for id in 1 .. Table.High_Water loop
            declare
                R : constant Table.Element_Ref := Table.Lookup (id);
            begin
                if not Table.Is_Absent (R) then
                    declare
                        E : Kernel_Notification renames R.E.all;
                    begin
                        Spinlocks.enterCriticalSection (E.Lock);
                        if E.Gen /= 0 and then affected (E.Owner_Domain) then
                            Table.Invalidate (id, saturated);
                            if not saturated then
                                newGen := Unsigned_32 (Table.Generation_Of (id)) + 1;
                                E.Gen := newGen;
                            else
                                E.Gen := 0;
                            end if;
                        end if;
                        Spinlocks.exitCriticalSection (E.Lock);
                    end;
                end if;
            end;
        end loop;
    end Revoke_Domain_Notifications;

    function Hot_Swap_State_Bytes return Unsigned_64 is
      (Table.Hot_Swap_State_Bytes);

    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64)
    is
    begin
        Table.Export_Hot_Swap_State (Dest, Max_Bytes, Written);
    end Export_Hot_Swap_State;

    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean)
    is
    begin
        Spinlocks.Initialize (objectsLock, objectsLockName'Access);
        Table.Adopt_Hot_Swap_State (Src, Bytes, OK);
        if OK then
            for id in 1 .. Table.High_Water loop
                if Table.Present (id) then
                    Spinlocks.Initialize (Table.Lookup (id).E.Lock, objectLockName'Access);
                end if;
            end loop;
        end if;
    end Adopt_Hot_Swap_State;

end Process.Notifications;
