pragma Ada_2022;
with System;
with Capability_ABI;
with Interrupt_Windows;
with Memory_Accounting;
with Memory_Object_ABI;
with Memory_Objects;
with Object_Table;
with Process_Capabilities;
with Process_Memory_Budget;
with Quiescent_Reclamation;
with TextIO;
with Util;
with Virtmem;

package body Process.Memory_Objects is

    package MO renames Standard.Memory_Objects;
    package MA renames Memory_Object_ABI;
    package Caps renames Capabilities;
    use type Caps.CapabilityType;
    use type MO.Object_State;
    use type MO.Create_Result;
    use type Capability_ABI.Refusal;

    -- Every process may hold its whole limit at once, with as many again
    -- released and still freeing.
    Max_Objects : constant := 2 * MA.Per_Process_Objects * (Natural (ProcessID'Last) + 1);
    subtype Object_Id is Natural range 0 .. Max_Objects;
    No_Object : constant Object_Id := 0;

    pragma Compile_Time_Error
      (MA.Maximum_Pages /= MO.Maximum_Pages or else MA.Index_Entries /= MO.Index_Entries,
       "Memory_Object_ABI and Memory_Objects must agree on the frame index");
    pragma Compile_Time_Error
      (MA.Page_Bytes /= Virtmem.PAGE_SIZE, "a memory object's page is a frame");

    -- Which of a process's lists a record is on (Release_Held's order):
    --   Created  Active objects it created (the creator's exit ends them);
    --   Pending  released objects whose frames it is to free, unclaimed;
    --   Running  Building records of its Creates, and released objects a
    --            thread of it is freeing.
    type List_Kind is (No_List, Created, Pending, Running);
    subtype Listed is List_Kind range Created .. Running;

    -- Unused: no object (never created, or released). Building: Create's
    -- frames are being allocated; no handle exists. Active: published (its
    -- handles may live; it may have Ended with mappings left). Freeing:
    -- released (MO-1: no current handle, no attached mapping); its frames
    -- are being freed.
    type Phase_Kind is (Unused, Building, Active, Freeing);

    -- One object. Lock is set up once, when its page is mapped, and never
    -- reset (a stale handle's lookup may hold it while the slot is reused).
    -- Life is the generation it was created with (0: none): a handle names
    -- this object exactly when Life <= its generation (generations of one
    -- slot only grow, and Obj.Gen is the newest). Phase, Obj and Creator are
    -- written under Lock; Owner, List, Prev and Next under ownersLock, taken
    -- inside Lock. The frame fields (Index .. Unbound) are written only by
    -- the one thread that runs the record (its Building or Freeing work: the
    -- creator, or the claimer on its Running list) or, once every thread of
    -- that process has stopped, by its teardown; each frame's allocation or
    -- free and its field's update happen in one stretch, with no interrupt
    -- window between them.
    type Kernel_Object is record
        Lock      : Spinlocks.Spinlock;
        Life      : Unsigned_32 := 0;
        Phase     : Phase_Kind := Unused;
        Obj       : MO.Object;
        Creator   : ProcessID := NO_PROCESS;
        Owner     : ProcessID := NO_PROCESS;
        List      : List_Kind := No_List;
        Prev      : Object_Id := No_Object;
        Next      : Object_Id := No_Object;
        -- It counts in createdCount (Owner) while linked: decided at the
        -- link, so a phase change while listed cannot unbalance it.
        Counts    : Boolean := False;
        -- The frame index: one page of frames, or (Two_Level) a directory
        -- page of leaf pages of frames; 0: not allocated.
        Index     : Virtmem.PhysAddress := 0;
        Two_Level : Boolean := False;
        -- Data frames recorded and not yet freed (pages 0 .. Built - 1).
        Built     : MO.Page_Total := 0;
        -- Leaf index pages recorded and not yet freed (Two_Level).
        Leaves    : Natural range 0 .. MO.Index_Entries := 0;
        -- The creator's charge for the frames and index pages, and its part
        -- not yet bound to a frame (cancelled when the object is released).
        Charge    : Unsigned_64 := 0;
        Unbound   : Unsigned_64 := 0;
    end record;

    Entries_Per_Page : constant := 8;
    type Page_Records is array (0 .. Entries_Per_Page - 1) of aliased Kernel_Object;

    objectLockName : aliased String := "memory-object";
    tableLockName  : aliased String := "memory-objects";
    ownersLockName : aliased String := "memory-object-owners";
    objectsLock : Spinlocks.Spinlock;
    -- The owner lists and per-process counts below. A leaf lock (5b).
    ownersLock : Spinlocks.Spinlock;

    type List_Heads is array (ProcessID, Listed) of Object_Id;
    heads : List_Heads := [others => [others => No_Object]];
    -- Objects each process created and has not released: its Building
    -- records and its Created list (MA.Per_Process_Objects at most).
    createdCount : array (ProcessID) of Natural := [others => 0];

    procedure resetRecord (E : in out Kernel_Object) is null;

    procedure allocPage (Page_Bytes : Natural; Addr : out System.Address) is
    begin
        allocTablePage (Page_Bytes, Addr);
        if System."/=" (Addr, System.Null_Address) then
            declare
                Page : Page_Records with Import, Address => Addr;
            begin
                for E of Page loop
                    Spinlocks.Initialize (E.Lock, objectLockName'Access);
                    E.Life := 0;
                    E.Phase := Unused;
                    E.Owner := NO_PROCESS;
                    E.List := No_List;
                    E.Prev := No_Object;
                    E.Next := No_Object;
                    E.Counts := False;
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
      (Element          => Kernel_Object,
       Max_Id           => Max_Objects,
       Entries_Per_Page => Entries_Per_Page,
       Reserved_Last    => 0,
       -- The object's generation is the ledger's plus one; with this limit
       -- a ledger Invalidate can still advance is one whose object can
       -- still End (Memory_Objects.Table_Generation_Limit).
       Generation_Limit => MO.Table_Generation_Limit,
       Reset            => resetRecord,
       Alloc_Page       => allocPage,
       Free_Page        => freeTablePage,
       Lock             => lockTable,
       Unlock           => unlockTable);

    procedure Setup is
    begin
        Spinlocks.Initialize (objectsLock, tableLockName'Access);
        Spinlocks.Initialize (ownersLock, ownersLockName'Access);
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
    -- Records and lists
    ---------------------------------------------------------------------------
    -- The record of object id, looked up once: Table.Is_Absent when it is
    -- not live (then it is never locked or written).
    function slot (id : Unsigned_64) return Table.Element_Ref is
      (Table.Lookup (if id in 1 .. Max_Objects then Table.Id (id) else 0));

    -- A listed record (live: a record leaves its list before its release).
    function recordOf (id : Object_Id) return Table.Element_Ref is
      (Table.Lookup (Table.Id (id)));

    -- The record names the object of a handle of generation gen.
    function names (E : Kernel_Object; gen : Unsigned_32) return Boolean is
      (E.Phase = Active and then not E.Obj.Released and then E.Life /= 0
       and then gen >= E.Life);

    -- Counted in createdCount: a creator's Building record or Created one.
    function counted (E : Kernel_Object; L : List_Kind) return Boolean is
      (L = Created or else (L = Running and then E.Phase = Building));

    -- ownersLock held (and E's lock, or E is the caller's alone).
    procedure linkLocked (id : Object_Id; E : in out Kernel_Object;
                          pid : ProcessID; L : Listed) is
    begin
        E.Owner := pid;
        E.List := L;
        E.Prev := No_Object;
        E.Next := heads (pid, L);
        if E.Next /= No_Object then
            recordOf (E.Next).E.Prev := id;
        end if;
        heads (pid, L) := id;
        E.Counts := counted (E, L);
        if E.Counts then
            createdCount (pid) := createdCount (pid) + 1;
        end if;
    end linkLocked;

    procedure unlinkLocked (E : in out Kernel_Object) is
    begin
        if E.List = No_List then
            return;
        end if;
        if E.Counts and then createdCount (E.Owner) > 0 then
            createdCount (E.Owner) := createdCount (E.Owner) - 1;
        end if;
        E.Counts := False;
        if E.Prev /= No_Object then
            recordOf (E.Prev).E.Next := E.Next;
        else
            heads (E.Owner, E.List) := E.Next;
        end if;
        if E.Next /= No_Object then
            recordOf (E.Next).E.Prev := E.Prev;
        end if;
        E.List := No_List;
        E.Owner := NO_PROCESS;
        E.Prev := No_Object;
        E.Next := No_Object;
    end unlinkLocked;

    -- E's lock held: E moves to pid's list L.
    procedure moveTo (id : Object_Id; E : in out Kernel_Object; pid : ProcessID; L : Listed) is
    begin
        Spinlocks.enterCriticalSection (ownersLock);
        unlinkLocked (E);
        linkLocked (id, E, pid, L);
        Spinlocks.exitCriticalSection (ownersLock);
    end moveTo;

    -- The head of pid's list L, or No_Object.
    function headOf (pid : ProcessID; L : Listed) return Object_Id is
        id : Object_Id;
    begin
        Spinlocks.enterCriticalSection (ownersLock);
        id := heads (pid, L);
        Spinlocks.exitCriticalSection (ownersLock);
        return id;
    end headOf;

    -- E's lock held: the object's generation advanced (an End); the slot's
    -- ledger follows, so ledger + 1 is the generation again.
    procedure advanced (id : Object_Id) is
        saturated : Boolean;
    begin
        Table.Invalidate (Table.Id (id), saturated);
        if saturated then
            -- Memory_Objects proves a Live object has an End left (MO-8),
            -- and Table_Generation_Limit makes that the ledger's advance.
            TextIO.println ("memory objects: object" & id'Image & " ledger saturated at End");
        end if;
    end advanced;

    ---------------------------------------------------------------------------
    -- Frames (H2's index, reshaped as resumable steps)
    ---------------------------------------------------------------------------
    type Frame_Table is array (0 .. MO.Index_Entries - 1) of Virtmem.PhysAddress;

    function entryOf (table : Virtmem.PhysAddress; i : Natural) return Virtmem.PhysAddress is
        t : Frame_Table with Import, Address => Virtmem.P2Va (table);
    begin
        return t (i);
    end entryOf;

    procedure setEntry (table : Virtmem.PhysAddress; i : Natural; v : Virtmem.PhysAddress) is
        t : Frame_Table with Import, Address => Virtmem.P2Va (table);
    begin
        t (i) := v;
    end setEntry;

    function frameAt (E : Kernel_Object; page : Natural) return Virtmem.PhysAddress is
      (if E.Two_Level
       then entryOf (entryOf (E.Index, page / MO.Index_Entries), page mod MO.Index_Entries)
       else entryOf (E.Index, page));

    function leavesFor (pages : MO.Page_Count) return Natural is
      (if pages <= MO.Index_Entries then 0
       else (pages + MO.Index_Entries - 1) / MO.Index_Entries);

    -- Frames and index pages one object of pages takes.
    function totalFor (pages : MO.Page_Count) return Unsigned_64 is
      (Unsigned_64 (pages) + Unsigned_64 (leavesFor (pages)) + 1);

    -- One zeroed frame bound to E's charge, or 0. In one stretch with the
    -- caller's recording of it: no interrupt window in between, so a kill
    -- finds it either not allocated or recorded.
    function fresh (E : in out Kernel_Object) return Virtmem.PhysAddress is
        f : Virtmem.PhysAddress;
        bound : Boolean;
        ignore : System.Address;
    begin
        BuddyAllocator.allocFrame (f);
        if f = 0 then
            return 0;
        end if;
        ignore := Util.memset (Virtmem.P2Va (f), 0, MA.Page_Bytes);
        BuddyAllocator.bindKernelFrameCharge (f, E.Charge, bound);
        if not bound then
            BuddyAllocator.freeFrame (f);
            return 0;
        end if;
        E.Unbound := E.Unbound - 1;
        return f;
    end fresh;

    -- Create's frames, a window between frames; False when one could not
    -- be had (what was recorded stays for the rollback).
    function build (E : in out Kernel_Object; pages : MO.Page_Count) return Boolean is
        pace : Interrupt_Windows.Pace := Interrupt_Windows.Start;
        f : Virtmem.PhysAddress;
    begin
        E.Two_Level := pages > MO.Index_Entries;
        f := fresh (E);
        if f = 0 then
            return False;
        end if;
        E.Index := f;
        for p in 0 .. pages - 1 loop
            if E.Two_Level and then p mod MO.Index_Entries = 0 then
                f := fresh (E);
                if f = 0 then
                    return False;
                end if;
                setEntry (E.Index, p / MO.Index_Entries, f);
                E.Leaves := E.Leaves + 1;
            end if;
            f := fresh (E);
            if f = 0 then
                return False;
            end if;
            setEntry ((if E.Two_Level then entryOf (E.Index, p / MO.Index_Entries) else E.Index),
                      p mod MO.Index_Entries, f);
            E.Built := p + 1;
            Interrupt_Windows.Point (pace);
        end loop;
        return True;
    end build;

    -- Free every recorded frame, from the cursor down, then the leaves and
    -- the index; then cancel the unbound charge. Each free and its field's
    -- step in one stretch, a window between; so it resumes where it stopped
    -- (W9). Each freed frame refunds its bound charge.
    procedure freeFrames (E : in out Kernel_Object; freed : in out Natural;
                          budget : Natural; done : out Boolean) is
        pace : Interrupt_Windows.Pace := Interrupt_Windows.Start;
        cancelled : Boolean;
        left : Natural := budget;
    begin
        done := False;
        while E.Built > 0 loop
            if left = 0 then
                return;
            end if;
            left := left - 1;
            BuddyAllocator.freeFrame (frameAt (E, E.Built - 1));
            E.Built := E.Built - 1;
            freed := freed + 1;
            Interrupt_Windows.Point (pace);
        end loop;
        while E.Leaves > 0 loop
            if left = 0 then
                return;
            end if;
            left := left - 1;
            BuddyAllocator.freeFrame (entryOf (E.Index, E.Leaves - 1));
            E.Leaves := E.Leaves - 1;
            freed := freed + 1;
            Interrupt_Windows.Point (pace);
        end loop;
        if E.Index /= 0 then
            BuddyAllocator.freeFrame (E.Index);
            E.Index := 0;
            freed := freed + 1;
        end if;
        if E.Unbound > 0 then
            Memory_Accounting.Cancel_Unbound (E.Charge, E.Unbound, cancelled);
            E.Unbound := 0;
            if not cancelled then
                raise ProcessException with "Memory object charge rollback failed";
            end if;
        end if;
        done := True;
    end freeFrames;

    -- No budget: every frame.
    All_Frames : constant Natural := Natural'Last;

    -- The record, its frames freed, off its list and released, in one
    -- stretch.
    procedure retire (id : Object_Id; E : in out Kernel_Object) is
    begin
        Spinlocks.enterCriticalSection (E.Lock);
        Spinlocks.enterCriticalSection (ownersLock);
        unlinkLocked (E);
        Spinlocks.exitCriticalSection (ownersLock);
        E.Phase := Unused;
        E.Life := 0;
        Spinlocks.exitCriticalSection (E.Lock);
        -- The ledger reaches the object's generation (an End mirrored it),
        -- so the slot's next object is newer than every handle of this one.
        Table.Release (Table.Id (id));
    end retire;

    -- Run a record on the caller's Running list (Freeing, or a Building
    -- record that will not be published) to its end: its frames freed, then
    -- the record off its list and released, in one stretch.
    procedure finish (id : Object_Id; freed : in out Natural) is
        R : constant Table.Element_Ref := recordOf (id);
        done : Boolean;
    begin
        freeFrames (R.E.all, freed, All_Frames, done);
        retire (id, R.E.all);
    end finish;

    -- E's lock held: a Building record on pid's Running list will not be
    -- published. MO's Close of its root, never placed, releases it
    -- (Handles 1 -> 0); it stays on the Running list, Freeing (no longer
    -- counted as a creation).
    procedure abandonLocked (id : Object_Id; E : in out Kernel_Object; pid : ProcessID) is
        r : MO.Close_Result;
    begin
        MO.Close (E.Obj, E.Obj.Gen, E.Obj.Writers > 0, False, r);
        Spinlocks.enterCriticalSection (ownersLock);
        unlinkLocked (E);
        E.Phase := Freeing;
        linkLocked (id, E, pid, Running);
        Spinlocks.exitCriticalSection (ownersLock);
    end abandonLocked;

    ---------------------------------------------------------------------------
    -- Replies
    ---------------------------------------------------------------------------
    procedure answer (reply : out Message; o : MA.Outcome;
                      w1, w2, w3 : Unsigned_64 := 0) is
    begin
        reply := NULL_MESSAGE;
        reply.tag.label := 0;
        reply.tag.length := MA.Reply_Words;
        reply.words := [MA.Outcome_Word_Of (o), w1, w2, w3];
    end answer;

    -- The words past an operation's are 0, and the length is its own.
    function wellFormed (request : Message; words : Natural) return Boolean is
      (Natural (request.tag.length) = words
       and then (for all i in words .. MA.Reply_Words - 1 => request.words (i) = 0));

    ---------------------------------------------------------------------------
    -- Create
    ---------------------------------------------------------------------------
    procedure Create_Call (caller : ProcessID; cap : Capabilities.Capability;
                           request : Message; reply : out Message)
    is
        pagesWord  : constant Unsigned_64 := request.words (MA.Pages_Word);
        rightsWord : constant Unsigned_64 := request.words (MA.Rights_Word);
        authority  : constant Unsigned_64 := request.words (MA.Authority_Word);
        rights : Caps.CapabilityRights := Caps.NO_RIGHTS;
        pages : MO.Page_Count;
        raw : Table.Id := 0;
        id : Object_Id;
        gen : Unsigned_32 := 0;
        made : MO.Create_Result := MO.Generation_Exhausted;
        full, reserved : Boolean;
        word : Unsigned_64;
        -- A slot whose ledger is at the limit retires at its release; one
        -- more slot is tried.
        Attempts : constant := 2;
    begin
        if Unsigned_64 (caller) /= cap.object.ref or else cap.gen /= generationOf (caller)
          or else not cap.rights (Caps.RIGHT_WRITE)
        then
            answer (reply, MA.Not_Memory);
            return;
        end if;
        if not wellFormed (request, MA.Create_Words)
          or else pagesWord not in MA.Page_Count
          or else (rightsWord and not MA.Create_Rights) /= 0
          or else authority /= 0
        then
            answer (reply, MA.Malformed);
            return;
        end if;
        -- Until Seal and the code-object authority (S3a path 5).
        if (rightsWord and MA.Right_Execute) /= 0 then
            answer (reply, MA.Not_Authorized);
            return;
        end if;
        -- No copy until adoption at the meeting counts copies (S3a path
        -- 3); a root must be readable.
        if (rightsWord and MA.Right_Grant) /= 0 or else (rightsWord and MA.Right_Read) = 0 then
            answer (reply, MA.Rights_Refused);
            return;
        end if;
        pages := MO.Page_Count (pagesWord);
        rights (Caps.RIGHT_READ) := True;
        rights (Caps.RIGHT_WRITE) := (rightsWord and MA.Right_Write) /= 0;
        -- Revoke stays with the root (Capability_Derivation.Sent_Rights).
        rights (Caps.RIGHT_REVOKE) := True;

        -- A record, Building, on the caller's Running list before any frame.
        for attempt in 1 .. Attempts loop
            Table.Allocate (raw);
            if raw = 0 then
                answer (reply, MA.No_Memory);
                return;
            end if;
            gen := Unsigned_32 (Table.Generation_Of (raw)) + 1;
            declare
                -- Just allocated by this thread: live.
                E : Kernel_Object renames Table.Lookup (raw).E.all;
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                MO.Create (E.Obj, gen, pages, rights, made);
                full := False;
                if made = MO.Created then
                    Spinlocks.enterCriticalSection (ownersLock);
                    full := createdCount (caller) >= MA.Per_Process_Objects;
                    if not full then
                        E.Life := gen;
                        E.Phase := Building;
                        E.Creator := caller;
                        E.Index := 0;
                        E.Two_Level := False;
                        E.Built := 0;
                        E.Leaves := 0;
                        E.Charge := 0;
                        E.Unbound := 0;
                        linkLocked (Object_Id (raw), E, caller, Running);
                    end if;
                    Spinlocks.exitCriticalSection (ownersLock);
                end if;
                Spinlocks.exitCriticalSection (E.Lock);
            end;
            if full then
                Table.Release (raw);
                answer (reply, MA.Too_Many);
                return;
            end if;
            exit when made = MO.Created;
            -- Generation_Exhausted: the record is released (MO); the slot
            -- retires.
            Table.Release (raw);
        end loop;
        if made /= MO.Created then
            answer (reply, MA.No_Memory);
            return;
        end if;
        id := Object_Id (raw);

        declare
            E : Kernel_Object renames recordOf (id).E.all;
            why : MA.Outcome := MA.No_Memory;
            published : Boolean := False;
            ignoreFreed : Natural := 0;
        begin
            -- One reservation for the frames and index pages, recorded in
            -- the same stretch.
            Memory_Accounting.Reserve
              (proctab (caller).memoryAccount, Process_Memory_Budget.Ordinary,
               totalFor (pages), E.Charge, reserved);
            if reserved then
                E.Unbound := totalFor (pages);
                if build (E, pages) then
                    -- Publish: the handle and Active in one hold.
                    Spinlocks.enterCriticalSection (tableLock (caller));
                    Spinlocks.enterCriticalSection (E.Lock);
                    Process_Capabilities.Insert
                      (proctab (caller).caps,
                       (capType      => Caps.CAP_MEMORY,
                        rights       => rights,
                        authorityTag => Caps.NO_AUTHORITY_TAG,
                        object       => (ref => Unsigned_64 (id), param => 0),
                        gen          => gen), word);
                    published := Capability_ABI.Is_Handle_Word (word);
                    if published then
                        -- Off Running while still Building (so its count
                        -- goes with it), onto Created as Active.
                        Spinlocks.enterCriticalSection (ownersLock);
                        unlinkLocked (E);
                        E.Phase := Active;
                        linkLocked (id, E, caller, Created);
                        Spinlocks.exitCriticalSection (ownersLock);
                    end if;
                    Spinlocks.exitCriticalSection (E.Lock);
                    Spinlocks.exitCriticalSection (tableLock (caller));
                    why := (if not published
                              and then Capability_ABI.To_Refusal (word) = Capability_ABI.Out_Of_Memory
                            then MA.No_Memory else MA.Too_Many);
                end if;
            else
                E.Charge := 0;
                why := MA.Quota;
            end if;
            if published then
                answer (reply, MA.Done, word);
                return;
            end if;
            -- Roll back: still Building on the caller's Running list, so a
            -- kill from here on is finished by its exit release.
            Spinlocks.enterCriticalSection (E.Lock);
            abandonLocked (id, E, caller);
            Spinlocks.exitCriticalSection (E.Lock);
            finish (id, ignoreFreed);
            answer (reply, why);
        end;
    end Create_Call;

    ---------------------------------------------------------------------------
    -- Describe
    ---------------------------------------------------------------------------
    function stateOf (S : MO.Object_State) return MA.Object_State is
      (case S is
         when MO.Live        => MA.Live,
         when MO.Ending      => MA.Ending,
         when MO.Ended       => MA.Ended,
         when MO.Quarantined => MA.Quarantined);

    function bit (b : Boolean; flag : Unsigned_64) return Unsigned_64 is
      (if b then flag else 0);

    function count (n : MO.Reference_Count) return Unsigned_64 is (Unsigned_64 (n));

    procedure Call (caller : ProcessID; cap : Capabilities.Capability;
                    request : Message; reply : out Message)
    is
        pragma Unreferenced (caller);
        label : constant Unsigned_64 := Unsigned_64 (request.tag.label);
        view : constant Unsigned_64 := request.words (MA.View_Word);
        O : MO.Object;
        same : Boolean;
    begin
        if label /= MA.Describe_Label then
            answer (reply, MA.Unknown_Operation);
            return;
        end if;
        if not wellFormed (request, MA.Describe_Words)
          or else view not in MA.Handle_View | MA.Counts_View
        then
            answer (reply, MA.Malformed);
            return;
        end if;
        declare
            R : constant Table.Element_Ref := slot (cap.object.ref);
        begin
            if Table.Is_Absent (R) then
                answer (reply, MA.Ended);
                return;
            end if;
            Spinlocks.enterCriticalSection (R.E.Lock);
            same := names (R.E.all, cap.gen);
            O := R.E.Obj;
            Spinlocks.exitCriticalSection (R.E.Lock);
        end;
        if not same then
            answer (reply, MA.Ended);
        elsif view = MA.Handle_View then
            answer (reply, MA.Done,
                    MA.Pair (Unsigned_64 (O.Pages), MO.Adopted_Pages (cap)),
                    0,
                    MA.Pair (bit (cap.rights (Caps.RIGHT_READ), MA.Describe_Read)
                             + bit (cap.rights (Caps.RIGHT_WRITE), MA.Describe_Write)
                             + bit (cap.rights (Caps.RIGHT_EXECUTE), MA.Describe_Execute)
                             + bit (cap.rights (Caps.RIGHT_GRANT), MA.Describe_Grant)
                             + bit (cap.rights (Caps.RIGHT_REVOKE), MA.Describe_Revoke)
                             + bit (MO.Current (O, cap.gen), MA.Describe_Current)
                             + bit (O.Sealed, MA.Describe_Sealed)
                             + bit (O.Creator_Live, MA.Describe_Creator_Live)
                             + Unsigned_64 (MA.Object_State'Enum_Rep (stateOf (O.State)))
                               * 2 ** MA.State_Shift,
                             count (O.Retiring_Marked)));
        else
            answer (reply, MA.Done,
                    MA.Pair (count (O.Handles), count (O.Writers)),
                    MA.Pair (count (O.Adopters), count (O.Attached)),
                    MA.Pair (count (O.Writable_Attached), count (O.Exec_Attached)));
        end if;
    end Call;

    ---------------------------------------------------------------------------
    -- Close and exit
    ---------------------------------------------------------------------------
    procedure closeLocked (pid : ProcessID; id : Object_Id; E : in out Kernel_Object;
                           cap : Capabilities.Capability);

    procedure Closed_Locked (pid : ProcessID; cap : Capabilities.Capability) is
    begin
        if cap.capType /= Caps.CAP_MEMORY or else cap.object.ref not in 1 .. Max_Objects then
            return;
        end if;
        declare
            R : constant Table.Element_Ref := slot (cap.object.ref);
        begin
            if Table.Is_Absent (R) then
                return;
            end if;
            closeLocked (pid, Object_Id (cap.object.ref), R.E.all, cap);
        end;
    end Closed_Locked;

    procedure closeLocked (pid : ProcessID; id : Object_Id; E : in out Kernel_Object;
                           cap : Capabilities.Capability) is
        result : MO.Close_Result;
        ended, release : Boolean := False;
    begin
        Spinlocks.enterCriticalSection (E.Lock);
        -- A handle of an older object of this slot, or of one already
        -- released, counts for nothing here.
        if names (E, cap.gen) then
            MO.Close (E.Obj, cap.gen, cap.rights (Caps.RIGHT_WRITE),
                      MO.Adopted_Pages (cap) > 0, result);
            release := result.Release;
            if result.Began_Ending then
                advanced (id);
                if not result.Release then
                    MO.Finish_Ending (E.Obj);
                    MO.Release_Ended (E.Obj, ended);
                    release := ended;
                end if;
            end if;
            -- In this hold: the closer owns the freeing (Pending until a
            -- thread of it, or its exit release, claims it).
            if release then
                E.Phase := Freeing;
                moveTo (id, E, pid, Pending);
            end if;
        end if;
        Spinlocks.exitCriticalSection (E.Lock);
    end closeLocked;

    -- Claim the head of pid's list L onto its Running list (E's lock, then
    -- ownersLock, re-checked: another thread of pid may have claimed it).
    function claim (pid : ProcessID; L : Listed) return Object_Id is
        id : Object_Id;
        claimed : Boolean := False;
    begin
        loop
            id := headOf (pid, L);
            exit when id = No_Object;
            declare
                -- Looked up once: another thread of pid may have claimed
                -- and released it since the head was read.
                R : constant Table.Element_Ref := recordOf (id);
                E : Kernel_Object renames R.E.all;
            begin
                if Table.Is_Absent (R) then
                    goto Again;
                end if;
                Spinlocks.enterCriticalSection (E.Lock);
                Spinlocks.enterCriticalSection (ownersLock);
                if E.List = L and then E.Owner = pid then
                    unlinkLocked (E);
                    linkLocked (id, E, pid, Running);
                    claimed := True;
                end if;
                Spinlocks.exitCriticalSection (ownersLock);
                Spinlocks.exitCriticalSection (E.Lock);
            end;
            exit when claimed;
            <<Again>>
        end loop;
        return id;
    end claim;

    -- Drain, counting the frames it gave back.
    procedure drainCounting (pid : ProcessID; freed : in out Natural) is
        id : Object_Id;
    begin
        if pid = NO_PROCESS then
            return;
        end if;
        loop
            id := claim (pid, Pending);
            exit when id = No_Object;
            finish (id, freed);
        end loop;
    end drainCounting;

    procedure Drain (pid : ProcessID) is
        ignoreFreed : Natural := 0;
    begin
        drainCounting (pid, ignoreFreed);
    end Drain;

    resumedLine : constant String := "memory objects: exit resumed an in-flight ";

    -- Frames and index pages every record holds now (a diagnostic read with
    -- no lock: exact when nothing else runs a record).
    function framesHeld return Natural is
        total : Natural := 0;
    begin
        for i in 1 .. Table.High_Water loop
            declare
                R : constant Table.Element_Ref := Table.Lookup (i);
            begin
                if not Table.Is_Absent (R) then
                    total := total + R.E.Built + R.E.Leaves + (if R.E.Index /= 0 then 1 else 0);
                end if;
            end;
        end loop;
        return total;
    end framesHeld;

    ---------------------------------------------------------------------------
    -- The reaper (review F1, design #10): an exit's releases are queued on
    -- the kernel's own lists (owner NO_PROCESS) and freed by the retirement
    -- worker a chunk at a time, between the processes it reclaims, so no
    -- exit's reclamation waits behind another's frames. Written only by the
    -- worker (Release_Held and Reap_Chunk both run in it).
    ---------------------------------------------------------------------------
    -- Frames freed per turn: about half a millisecond (31 ms per 2^18).
    Reap_Budget_Frames : constant := 4096;
    reaperQueued : Natural := 0 with Volatile;
    -- The current drain's start (for its line).
    reaperFreeBefore : Natural := 0;
    reaperFreed : Natural := 0;

    -- pid's record id (on one of pid's lists) to the reaper's queue.
    -- Deferred: it is charged to pid's account.
    procedure toReaper (pid : ProcessID; id : Object_Id; deferred : in out Boolean) is
        E : Kernel_Object renames recordOf (id).E.all;
    begin
        Spinlocks.enterCriticalSection (E.Lock);
        deferred := deferred or else E.Creator = pid;
        moveTo (id, E, NO_PROCESS, Pending);
        Spinlocks.exitCriticalSection (E.Lock);
        if reaperQueued = 0 then
            reaperFreeBefore := BuddyAllocator.getFreeFrames;
            reaperFreed := 0;
        end if;
        reaperQueued := reaperQueued + 1;
    end toReaper;

    -- Every record on pid's Pending list, to the reaper.
    procedure pendingToReaper (pid : ProcessID; deferred : in out Boolean) is
        id : Object_Id;
    begin
        loop
            id := claim (pid, Pending);
            exit when id = No_Object;
            toReaper (pid, id, deferred);
        end loop;
    end pendingToReaper;

    function Reap_Pending return Boolean is (reaperQueued > 0);

    procedure Reap_Chunk is
        id : Object_Id := headOf (NO_PROCESS, Running);
        done : Boolean;
    begin
        if id = No_Object then
            id := claim (NO_PROCESS, Pending);
        end if;
        if id = No_Object then
            return;
        end if;
        declare
            E : Kernel_Object renames recordOf (id).E.all;
        begin
            freeFrames (E, reaperFreed, Reap_Budget_Frames, done);
            if done then
                retire (id, E);
                reaperQueued := reaperQueued - 1;
            end if;
        end;
        if reaperQueued = 0 then
            TextIO.println ("memory objects: reaper drained; frames held" & framesHeld'Image
                            & "; gave back" & reaperFreed'Image & " frames; free frames"
                            & reaperFreeBefore'Image & " ->" & BuddyAllocator.getFreeFrames'Image);
        end if;
    end Reap_Chunk;


    -- Release_Held's step (3) for one record of pid's Created list: if it
    -- is still there (re-checked under its lock: a closer may have moved
    -- it), the creator's exit; an ending with no mapping left is released
    -- and its frames freed now.
    procedure createdExit (pid : ProcessID; id : Object_Id; E : in out Kernel_Object;
                           deferred : in out Boolean) is
        began, ended : Boolean;
        release : Boolean := False;
    begin
        Spinlocks.enterCriticalSection (E.Lock);
        if E.List = Created and then E.Owner = pid then
            Spinlocks.enterCriticalSection (ownersLock);
            unlinkLocked (E);
            Spinlocks.exitCriticalSection (ownersLock);
            MO.Creator_Exit (E.Obj, began);
            if began then
                advanced (id);
                MO.Finish_Ending (E.Obj);
                MO.Release_Ended (E.Obj, ended);
                release := ended;
            end if;
            if release then
                E.Phase := Freeing;
                moveTo (id, E, pid, Running);
            end if;
        end if;
        Spinlocks.exitCriticalSection (E.Lock);
        if release then
            toReaper (pid, id, deferred);
        end if;
    end createdExit;

    procedure Release_Held (pid : ProcessID; deferred : out Boolean) is
        package Tables renames Process_Capabilities.Tables;
        use type Tables.Slot_Count;
        Chunk : constant := 16;
        id : Object_Id;
        cursor : Tables.Slot_Count := 0;
        high : Tables.Slot_Count;
        closed : Natural;
        item, removed : Caps.Capability;
        word : Unsigned_64;
    begin
        deferred := False;
        if pid = NO_PROCESS then
            return;
        end if;
        -- (1) What it had in flight, from where it stopped: a Create's
        -- Building record (never published), a release's frames a thread
        -- was freeing (Running), or one no thread had claimed (Pending): to
        -- the reaper, which frees from the record's cursor. Every exit's
        -- frames are the reaper's, a chunk per turn (Reap_Chunk).
        loop
            id := headOf (pid, Running);
            if id = No_Object then
                id := claim (pid, Pending);
            end if;
            exit when id = No_Object;
            declare
                E : Kernel_Object renames recordOf (id).E.all;
                wasBuilding : Boolean;
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                wasBuilding := E.Phase = Building;
                if wasBuilding then
                    abandonLocked (id, E, pid);
                end if;
                Spinlocks.exitCriticalSection (E.Lock);
                TextIO.println (resumedLine & (if wasBuilding then "create" else "release"));
            end;
            toReaper (pid, id, deferred);
        end loop;

        -- (2) Its memory handles: each dropped and counted out in one hold
        -- of its table lock, a chunk at a time; releases go to its Pending
        -- list, then to the reaper.
        loop
            closed := 0;
            Spinlocks.enterCriticalSection (tableLock (pid));
            high := Tables.High_Water (proctab (pid).caps);
            while cursor < high and then closed < Chunk loop
                if Tables.Is_Live_At (proctab (pid).caps, cursor) then
                    item := Tables.Item_At (proctab (pid).caps, cursor);
                    if item.capType = Caps.CAP_MEMORY then
                        Process_Capabilities.Close
                          (proctab (pid).caps,
                           Tables.To_Word (Tables.Handle_At (proctab (pid).caps, cursor)),
                           removed, word);
                        if word = 0 then
                            Closed_Locked (pid, removed);
                        end if;
                        closed := closed + 1;
                    end if;
                end if;
                cursor := cursor + 1;
            end loop;
            Spinlocks.exitCriticalSection (tableLock (pid));
            pendingToReaper (pid, deferred);
            exit when cursor >= high;
        end loop;

        -- (3) The objects it created: the creator's exit (MO-6). With no
        -- adopter left the object ends; with no mapping it is released and
        -- its frames go to the reaper.
        loop
            id := headOf (pid, Created);
            exit when id = No_Object;
            declare
                -- Looked up once: a closer may have released it since (then
                -- the next head is another record).
                R : constant Table.Element_Ref := recordOf (id);
            begin
                if not Table.Is_Absent (R) then
                    createdExit (pid, id, R.E.all, deferred);
                end if;
            end;
        end loop;
        Spinlocks.enterCriticalSection (ownersLock);
        if createdCount (pid) /= 0 then
            -- Said like Process's own charge check (every headless case
            -- fails on it), never silent.
            TextIO.println ("TEARDOWN-CHARGE-LEAK: pid" & pid'Image & " memory objects"
                            & createdCount (pid)'Image);
            createdCount (pid) := 0;
        end if;
        Spinlocks.exitCriticalSection (ownersLock);
    end Release_Held;

end Process.Memory_Objects;
