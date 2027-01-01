pragma Ada_2022;
pragma Unevaluated_Use_Of_Old (Allow);
with System;
with x86;
with BuddyAllocator;
with Capability_ABI;
with Grant_Windows;
with Interrupt_Windows;
with Kernel_Window;
with Memory_Accounting;
with Memory_Object_ABI;
with Memory_Object_Windows;
with Memory_Objects;
with Memory_Objects.In_Place;
with Object_Table;
with Process_Capabilities;
with Process_Frames;
with Process_Memory_Budget;
with Process_Pool;
with Quiescent_Reclamation;
with TextIO;
with TLB_Shootdown;
with Util;
with Virtmem;
with Process.Domains;
with Process.Owned_Memory;

package body Process.Memory_Objects is

    package MO renames Standard.Memory_Objects;
    package MA renames Memory_Object_ABI;
    package MW renames Memory_Object_Windows;
    package Caps renames Capabilities;
    package Tables renames Process_Capabilities.Tables;
    package In_Place is new MO.In_Place (Tables);
    use type Caps.CapabilityType;
    use type MO.Object_State;
    use type MO.Create_Result;
    use type MO.Map_Result;
    use type MO.Mapping_Mode;
    use type MO.Mapping_Phase;
    use type MO.Pass_Kind;
    use type MO.Finalize_Result;
    use type MO.Adopt_Result;
    use type MO.Revoke_Result;
    use type MA.Outcome;
    use type Capability_ABI.Refusal;
    use type MO.Holder_Id;

    Max_Objects : constant := 32768;
    subtype Object_Id is Natural range 0 .. Max_Objects;
    No_Object : constant Object_Id := 0;

    Max_Mappings : constant := 32768;
    subtype Mapping_Id is Natural range 0 .. Max_Mappings;
    No_Mapping : constant Mapping_Id := 0;

    Max_Adoptions : constant := 8192;
    subtype Adoption_Id is Natural range 0 .. Max_Adoptions;
    No_Adoption : constant Adoption_Id := 0;

    pragma Compile_Time_Error
      (MA.Maximum_Pages /= MO.Maximum_Pages or else MA.Index_Entries /= MO.Index_Entries,
       "Memory_Object_ABI and Memory_Objects must agree on the frame index");
    pragma Compile_Time_Error
      (MA.Page_Bytes /= Virtmem.PAGE_SIZE, "a memory object's page is a frame");
    pragma Compile_Time_Error
      (MW.Maximum_Pages /= MO.Maximum_Pages,
       "Memory_Object_Windows and Memory_Objects must agree on Maximum_Pages");

    -- Distinct PID role types (zero runtime cost): prevents passing a mapping
    -- Holder or List_Owner where the billed Creator or Exiting process is
    -- required at compile time.
    type Creator_PID is new ProcessID;
    No_Creator : constant Creator_PID := Creator_PID (NO_PROCESS);

    type List_Owner_PID is new ProcessID;
    Reaper_Owner : constant List_Owner_PID := List_Owner_PID (NO_PROCESS);

    type Holder_PID is new ProcessID;
    No_Holder : constant Holder_PID := Holder_PID (NO_PROCESS);

    type Exiting_PID is new ProcessID;
    subtype Valid_Exiting_PID is Exiting_PID range 1 .. Exiting_PID'Last;

    -- Reclaim target for mapping retirement: when For_Reaper is True the
    -- compiler requires a Valid_Exiting_PID (cannot be Holder_PID,
    -- List_Owner_PID, or NO_PROCESS); when False, a List_Owner_PID.
    type Reclaim_Target (For_Reaper : Boolean := False) is record
        case For_Reaper is
            when True  => Exiting       : Valid_Exiting_PID;
            when False => Pending_Owner : List_Owner_PID;
        end case;
    end record;

    -- Which of a process's lists an object record is on (Release_Held's order):
    --   Created  Active objects it created (the creator's exit ends them);
    --   Pending  released objects whose frames it is to free, unclaimed;
    --   Running  Building records of its Creates, and released objects a
    --            thread of it is freeing.
    type List_Kind is (No_List, Created, Pending, Running, Ending_Swap);
    subtype Listed is List_Kind range Created .. Ending_Swap;

    type Phase_Kind is (Unused, Building, Active, Freeing);

    type Kernel_Object is record
        Lock          : Spinlocks.Spinlock;
        Life          : Unsigned_32 := 0;
        Phase         : Phase_Kind := Unused;
        Obj           : MO.Object;
        Creator       : Creator_PID := No_Creator;
        Owner         : List_Owner_PID := Reaper_Owner;
        List          : List_Kind := No_List;
        Prev          : Object_Id := No_Object;
        Next          : Object_Id := No_Object;
        Counts        : Boolean := False;
        -- Attached mappings of this object (protected by Lock).
        Mappings_Head : Mapping_Id := No_Mapping;
        -- Frame index: one page of frames, or (Two_Level) a directory page of
        -- leaf pages of frames; 0: not allocated.
        Index         : Virtmem.PhysAddress := 0;
        Two_Level     : Boolean := False;
        Pinned        : Boolean := False;
        Built         : MO.Page_Total := 0;
        Leaves        : Natural range 0 .. MO.Index_Entries := 0;
        Charge        : Unsigned_64 := 0;
        Unbound       : Unsigned_64 := 0;
        -- Trust Domain ownership (CTX-001).
        Owner_Domain  : Trust_Domains.Domain_Slot := Trust_Domains.System_Domain_Slot;
        Owner_Epoch   : Trust_Domains.Domain_Epoch := 1;
    end record;

    -- One mapping record (S3a path 2 & 3; W11/W12).
    type Map_Rec_State is (Free, Preparing, Mapped, Rehomed, Cleaning);

    type Kernel_Mapping is record
        Life             : Unsigned_32 := 0;
        State            : Map_Rec_State := Free;
        Holder           : Holder_PID := No_Holder;
        Object           : Object_Id := No_Object;
        Detached_Pending : Boolean := False;
        -- Object-lock view (under E.Lock while Mapped; addressSpaceLock once Rehomed).
        M                : MO.Mapping;
        -- Address-space view (under addressSpaceLock (Holder)).
        P                : MO.Progress;
        First_Win        : Grant_Windows.Window := 0;
        Win_Count        : Grant_Windows.Run_Length := 1;
        Base_VA          : Unsigned_64 := 0;
        PT_Charge        : Unsigned_64 := 0;
        PT_Unbound       : Unsigned_64 := 0;
        Roster           : Virtmem.PhysAddress := 0;
        -- Doubly-linked list on holderMappings (Holder) (under ownersLock).
        Holder_Prev      : Mapping_Id := No_Mapping;
        Holder_Next      : Mapping_Id := No_Mapping;
        -- Doubly-linked list on E.Mappings_Head (under E.Lock).
        Obj_Prev         : Mapping_Id := No_Mapping;
        Obj_Next         : Mapping_Id := No_Mapping;
    end record;

    -- One adoption charge record (S3a path 3): tracks the Memory_Accounting
    -- reservation for an adopted CAP_MEMORY handle so Unadopt, Close, Move,
    -- and Exit always refund the exact Charge reserved.
    type Kernel_Adoption is record
        Holder       : ProcessID := NO_PROCESS;
        Payer        : ProcessID := NO_PROCESS;
        Handle_Word  : Unsigned_64 := 0;
        Charge       : Unsigned_64 := 0;
        Pages        : MO.Page_Count := 1;
        Pending_Free : Boolean := False;
        Prev         : Adoption_Id := No_Adoption;
        Next         : Adoption_Id := No_Adoption;
    end record;

    Entries_Per_Page       : constant := 8;
    Map_Entries_Per_Page   : constant := 16;
    Adopt_Entries_Per_Page : constant := 64;

    pragma Compile_Time_Error
      ((Kernel_Object'Size / 8) * Entries_Per_Page > Virtmem.PAGE_SIZE,
       "Kernel_Object page overflow");
    pragma Compile_Time_Error
      ((Kernel_Mapping'Size / 8) * Map_Entries_Per_Page > Virtmem.PAGE_SIZE,
       "Kernel_Mapping page overflow");
    pragma Compile_Time_Error
      ((Kernel_Adoption'Size / 8) * Adopt_Entries_Per_Page > Virtmem.PAGE_SIZE,
       "Kernel_Adoption page overflow");

    type Page_Records is array (0 .. Entries_Per_Page - 1) of aliased Kernel_Object;
    type Map_Page_Records is array (0 .. Map_Entries_Per_Page - 1) of aliased Kernel_Mapping;
    type Adopt_Page_Records is array (0 .. Adopt_Entries_Per_Page - 1) of aliased Kernel_Adoption;

    objectLockName : aliased String := "memory-object";
    tableLockName  : aliased String := "memory-objects";
    mapTabLockName : aliased String := "memory-mappings";
    adpTabLockName : aliased String := "memory-adoptions";
    ownersLockName : aliased String := "memory-object-owners";

    objectsLock : Spinlocks.Spinlock;
    mapTabLock  : Spinlocks.Spinlock;
    adpTabLock  : Spinlocks.Spinlock;
    ownersLock  : Spinlocks.Spinlock;

    -- Shared read-only zero frame mapped by Swap passes (Revoke / End).
    zeroFrame : Virtmem.PhysAddress := 0;

    type List_Heads is array (List_Owner_PID, Listed) of Object_Id;
    heads        : List_Heads := [others => [others => No_Object]];
    createdCount : array (List_Owner_PID) of Natural := [others => 0];
    pinnedActive : array (Creator_PID) of Natural := [others => 0];

    -- Per-process mapping windows (protected by addressSpaceLock (pid)).
    holderWindows  : array (Holder_PID) of Grant_Windows.Window_Set :=
      [others => Grant_Windows.Empty];
    -- Per-process mapping list (protected by ownersLock).
    holderMappings : array (Holder_PID) of Mapping_Id := [others => No_Mapping];

    -- Per-process live and pending-refund adoption lists (protected by ownersLock).
    holderAdoptions        : array (ProcessID) of Adoption_Id := [others => No_Adoption];
    pendingRefundAdoptions : array (ProcessID) of Adoption_Id := [others => No_Adoption];
    -- Live + pending-refund adoptions billed to Payer's memory account (under ownersLock).
    adoptedChargedCount    : array (ProcessID) of Natural := [others => 0];

    procedure resetRecord (E : in out Kernel_Object) is null;
    procedure resetMapping (M : in out Kernel_Mapping) is null;
    procedure resetAdoption (A : in out Kernel_Adoption) is null;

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
                    E.Creator := No_Creator;
                    E.Owner := Reaper_Owner;
                    E.List := No_List;
                    E.Prev := No_Object;
                    E.Next := No_Object;
                    E.Counts := False;
                    E.Mappings_Head := No_Mapping;
                end loop;
            end;
        end if;
    end allocPage;

    procedure allocMapPage (Page_Bytes : Natural; Addr : out System.Address) is
    begin
        allocTablePage (Page_Bytes, Addr);
        if System."/=" (Addr, System.Null_Address) then
            declare
                Page : Map_Page_Records with Import, Address => Addr;
            begin
                for M of Page loop
                    M.Life := 0;
                    M.State := Free;
                    M.Holder := No_Holder;
                    M.Object := No_Object;
                    M.Detached_Pending := False;
                    M.Roster := 0;
                    M.PT_Charge := 0;
                    M.PT_Unbound := 0;
                    M.Holder_Prev := No_Mapping;
                    M.Holder_Next := No_Mapping;
                    M.Obj_Prev := No_Mapping;
                    M.Obj_Next := No_Mapping;
                end loop;
            end;
        end if;
    end allocMapPage;

    procedure allocAdoptPage (Page_Bytes : Natural; Addr : out System.Address) is
    begin
        allocTablePage (Page_Bytes, Addr);
        if System."/=" (Addr, System.Null_Address) then
            declare
                Page : Adopt_Page_Records with Import, Address => Addr;
            begin
                for A of Page loop
                    A.Holder := NO_PROCESS;
                    A.Payer := NO_PROCESS;
                    A.Handle_Word := 0;
                    A.Charge := 0;
                    A.Pages := 1;
                    A.Pending_Free := False;
                    A.Prev := No_Adoption;
                    A.Next := No_Adoption;
                end loop;
            end;
        end if;
    end allocAdoptPage;

    procedure lockTable is
    begin
        Spinlocks.enterCriticalSection (objectsLock);
    end lockTable;

    procedure unlockTable is
    begin
        Spinlocks.exitCriticalSection (objectsLock);
    end unlockTable;

    procedure lockMapTable is
    begin
        Spinlocks.enterCriticalSection (mapTabLock);
    end lockMapTable;

    procedure unlockMapTable is
    begin
        Spinlocks.exitCriticalSection (mapTabLock);
    end unlockMapTable;

    procedure lockAdoptTable is
    begin
        Spinlocks.enterCriticalSection (adpTabLock);
    end lockAdoptTable;

    procedure unlockAdoptTable is
    begin
        Spinlocks.exitCriticalSection (adpTabLock);
    end unlockAdoptTable;

    package Table is new Object_Table
      (Element          => Kernel_Object,
       Max_Id           => Max_Objects,
       Entries_Per_Page => Entries_Per_Page,
       Reserved_Last    => 0,
       Generation_Limit => MO.Table_Generation_Limit,
       Reset            => resetRecord,
       Alloc_Page       => allocPage,
       Free_Page        => freeTablePage,
       Lock             => lockTable,
       Unlock           => unlockTable);

    package Map_Table is new Object_Table
      (Element          => Kernel_Mapping,
       Max_Id           => Max_Mappings,
       Entries_Per_Page => Map_Entries_Per_Page,
       Reserved_Last    => 0,
       Generation_Limit => Unsigned_32'Last - 1,
       Reset            => resetMapping,
       Alloc_Page       => allocMapPage,
       Free_Page        => freeTablePage,
       Lock             => lockMapTable,
       Unlock           => unlockMapTable);

    package Adopt_Table is new Object_Table
      (Element          => Kernel_Adoption,
       Max_Id           => Max_Adoptions,
       Entries_Per_Page => Adopt_Entries_Per_Page,
       Reserved_Last    => 0,
       Generation_Limit => Unsigned_32'Last - 1,
       Reset            => resetAdoption,
       Alloc_Page       => allocAdoptPage,
       Free_Page        => freeTablePage,
       Lock             => lockAdoptTable,
       Unlock           => unlockAdoptTable);

    procedure Setup is
        Zero_Handle : Process_Frames.Process_Frame;
    begin
        Spinlocks.Initialize (objectsLock, tableLockName'Access);
        Spinlocks.Initialize (mapTabLock, mapTabLockName'Access);
        Spinlocks.Initialize (adpTabLock, adpTabLockName'Access);
        Spinlocks.Initialize (ownersLock, ownersLockName'Access);
        Table.Initialize;
        Map_Table.Initialize;
        Adopt_Table.Initialize;
        -- From the process pool (KERN-014): already zeroed and outside the
        -- kernel's linear map.
        Process_Pool.Alloc_Frame (Zero_Handle);
        if not Process_Frames.Is_Frame (Zero_Handle) then
            raise ProcessException with "Memory objects: failed to allocate zero frame";
        end if;
        zeroFrame := Virtmem.PhysAddress (Process_Frames.Base (Zero_Handle));
    end Setup;

    procedure Quiescent (cpu : Natural) is
        idx : constant Quiescent_Reclamation.CPU_Index := Quiescent_Reclamation.CPU_Index (cpu);
    begin
        Table.Quiescent (idx);
        Map_Table.Quiescent (idx);
        Adopt_Table.Quiescent (idx);
    end Quiescent;

    procedure Reclaim is
    begin
        Table.Reclaim (cpuOnline);
        Map_Table.Reclaim (cpuOnline);
        Adopt_Table.Reclaim (cpuOnline);
    end Reclaim;

    ---------------------------------------------------------------------------
    -- Records and lists
    ---------------------------------------------------------------------------
    function slot (id : Unsigned_64) return Table.Element_Ref is
      (Table.Lookup (if id in 1 .. Max_Objects then Table.Id (id) else 0));

    function recordOf (id : Object_Id) return Table.Element_Ref is
      (Table.Lookup (Table.Id (id)));

    function mapRecord (id : Mapping_Id) return Map_Table.Element_Ref is
      (Map_Table.Lookup (Map_Table.Id (id)));

    function adoptRecord (id : Adoption_Id) return Adopt_Table.Element_Ref is
      (Adopt_Table.Lookup (Adopt_Table.Id (id)));

    function names (E : Kernel_Object; gen : Unsigned_32) return Boolean is
      (E.Phase = Active and then not E.Obj.Released and then E.Life /= 0
       and then gen >= E.Life);

    function counted (E : Kernel_Object; L : List_Kind) return Boolean is
      (L = Created or else (L = Running and then E.Phase = Building));

    procedure linkLocked (id : Object_Id; E : in out Kernel_Object;
                          owner : List_Owner_PID; L : Listed) is
    begin
        E.Owner := owner;
        E.List := L;
        E.Prev := No_Object;
        E.Next := heads (owner, L);
        if E.Next /= No_Object then
            recordOf (E.Next).E.Prev := id;
        end if;
        heads (owner, L) := id;
        E.Counts := counted (E, L);
        if E.Counts then
            createdCount (owner) := createdCount (owner) + 1;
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
        E.Owner := Reaper_Owner;
        E.Prev := No_Object;
        E.Next := No_Object;
    end unlinkLocked;

    procedure moveTo (id : Object_Id; E : in out Kernel_Object;
                      owner : List_Owner_PID; L : Listed) is
    begin
        Spinlocks.enterCriticalSection (ownersLock);
        unlinkLocked (E);
        linkLocked (id, E, owner, L);
        Spinlocks.exitCriticalSection (ownersLock);
    end moveTo;

    function headOf (owner : List_Owner_PID; L : Listed) return Object_Id is
        id : Object_Id;
    begin
        Spinlocks.enterCriticalSection (ownersLock);
        id := heads (owner, L);
        Spinlocks.exitCriticalSection (ownersLock);
        return id;
    end headOf;

    -- Holder mapping list helpers (under ownersLock).
    procedure linkHolderMappingLocked (mid : Mapping_Id; M : in out Kernel_Mapping;
                                       holder : Holder_PID) is
    begin
        M.Holder_Prev := No_Mapping;
        M.Holder_Next := holderMappings (holder);
        if M.Holder_Next /= No_Mapping then
            mapRecord (M.Holder_Next).E.Holder_Prev := mid;
        end if;
        holderMappings (holder) := mid;
    end linkHolderMappingLocked;

    procedure unlinkHolderMappingLocked (mid : Mapping_Id; M : in out Kernel_Mapping;
                                         holder : Holder_PID) is
    begin
        if M.Holder_Prev /= No_Mapping then
            mapRecord (M.Holder_Prev).E.Holder_Next := M.Holder_Next;
        elsif holderMappings (holder) = mid then
            holderMappings (holder) := M.Holder_Next;
        end if;
        if M.Holder_Next /= No_Mapping then
            mapRecord (M.Holder_Next).E.Holder_Prev := M.Holder_Prev;
        end if;
        M.Holder_Prev := No_Mapping;
        M.Holder_Next := No_Mapping;
    end unlinkHolderMappingLocked;

    -- Object attached mapping list helpers (under E.Lock).
    procedure linkObjMappingLocked (E : in out Kernel_Object; mid : Mapping_Id;
                                    M : in out Kernel_Mapping) is
    begin
        M.Obj_Prev := No_Mapping;
        M.Obj_Next := E.Mappings_Head;
        if M.Obj_Next /= No_Mapping then
            mapRecord (M.Obj_Next).E.Obj_Prev := mid;
        end if;
        E.Mappings_Head := mid;
    end linkObjMappingLocked;

    procedure unlinkObjMappingLocked (E : in out Kernel_Object; mid : Mapping_Id;
                                      M : in out Kernel_Mapping) is
    begin
        if M.Obj_Prev /= No_Mapping then
            mapRecord (M.Obj_Prev).E.Obj_Next := M.Obj_Next;
        elsif E.Mappings_Head = mid then
            E.Mappings_Head := M.Obj_Next;
        end if;
        if M.Obj_Next /= No_Mapping then
            mapRecord (M.Obj_Next).E.Obj_Prev := M.Obj_Prev;
        end if;
        M.Obj_Prev := No_Mapping;
        M.Obj_Next := No_Mapping;
    end unlinkObjMappingLocked;

    -- Adoption list helpers (under ownersLock).
    procedure linkAdoptionLocked (aid : Adoption_Id; A : in out Kernel_Adoption;
                                  head : in out Adoption_Id) is
    begin
        A.Prev := No_Adoption;
        A.Next := head;
        if A.Next /= No_Adoption then
            adoptRecord (A.Next).E.Prev := aid;
        end if;
        head := aid;
    end linkAdoptionLocked;

    procedure unlinkAdoptionLocked (aid : Adoption_Id; A : in out Kernel_Adoption;
                                    head : in out Adoption_Id) is
    begin
        if A.Prev /= No_Adoption then
            adoptRecord (A.Prev).E.Next := A.Next;
        elsif head = aid then
            head := A.Next;
        end if;
        if A.Next /= No_Adoption then
            adoptRecord (A.Next).E.Prev := A.Prev;
        end if;
        A.Prev := No_Adoption;
        A.Next := No_Adoption;
    end unlinkAdoptionLocked;

    function findAdoptionLocked (pid : ProcessID; handleWord : Unsigned_64) return Adoption_Id is
        cur : Adoption_Id := holderAdoptions (pid);
    begin
        while cur /= No_Adoption loop
            declare
                A : Kernel_Adoption renames adoptRecord (cur).E.all;
            begin
                if A.Handle_Word = handleWord then
                    return cur;
                end if;
                cur := A.Next;
            end;
        end loop;
        return No_Adoption;
    end findAdoptionLocked;

    procedure advanced (id : Object_Id) is
        saturated : Boolean;
    begin
        Table.Invalidate (Table.Id (id), saturated);
        if saturated then
            TextIO.println ("memory objects: object" & id'Image & " ledger saturated at End");
        end if;
    end advanced;

    procedure memoryFence with Inline is
    begin
        x86.memoryFence;
    end memoryFence;

    ---------------------------------------------------------------------------
    -- Frames & Page-Table Helpers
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

    function metaFor (pages : MO.Page_Count) return Unsigned_64 is
      (Unsigned_64 (leavesFor (pages)) + 1);

    function totalFor (pages : MO.Page_Count) return Unsigned_64 is
      (Unsigned_64 (pages) + metaFor (pages));

    -- Kernel-mapped metadata page (index root or leaf Frame_Table) charged to E.
    function Fresh_Meta (E : in out Kernel_Object) return Virtmem.PhysAddress is
        Frame  : Virtmem.PhysAddress;
        Bound  : Boolean;
        Ignore : System.Address;
    begin
        BuddyAllocator.allocFrame (Frame);
        if Frame = 0 then
            return 0;
        end if;
        Ignore := Util.memset (Virtmem.P2Va (Frame), 0, MA.Page_Bytes);
        BuddyAllocator.bindKernelFrameCharge (Frame, E.Charge, Bound);
        if not Bound then
            BuddyAllocator.freeFrame (Frame);
            return 0;
        end if;
        E.Unbound := E.Unbound - 1;
        return Frame;
    end Fresh_Meta;

    -- User payload frame charged to E: from Process_Pool (already zeroed and
    -- detached from the kernel's linear map, KERN-014).
    function Fresh_Data (E : in out Kernel_Object) return Process_Frames.Process_Frame is
        Pool_Frame : Process_Frames.Process_Frame;
        Bound      : Boolean;
    begin
        Process_Pool.Alloc_Frame (Pool_Frame);
        if not Process_Frames.Is_Frame (Pool_Frame) then
            return Process_Frames.No_Frame;
        end if;
        BuddyAllocator.bindKernelFrameCharge
          (Virtmem.PhysAddress (Process_Frames.Base (Pool_Frame)), E.Charge, Bound);
        if not Bound then
            Process_Pool.Free_Frame (Pool_Frame);
            return Process_Frames.No_Frame;
        end if;
        E.Unbound := E.Unbound - 1;
        return Pool_Frame;
    end Fresh_Data;

    -- Allocate one zeroed page-table frame charged to M's PT_Charge.
    function freshPT (M : in out Kernel_Mapping) return Virtmem.PhysAddress is
        f : Virtmem.PhysAddress;
        bound : Boolean;
        ignore : System.Address;
    begin
        if M.PT_Unbound = 0 then
            return 0;
        end if;
        BuddyAllocator.allocFrame (f);
        if f = 0 then
            return 0;
        end if;
        ignore := Util.memset (Virtmem.P2Va (f), 0, MA.Page_Bytes);
        BuddyAllocator.bindKernelFrameCharge (f, M.PT_Charge, bound);
        if not bound then
            BuddyAllocator.freeFrame (f);
            return 0;
        end if;
        M.PT_Unbound := M.PT_Unbound - 1;
        return f;
    end freshPT;

    -- Ensure P3 and P2 tables exist in P4 for virtual address va, returning
    -- the P2 physical address (0 on allocation failure). Caller holds
    -- addressSpaceLock (holder).
    function ensureP2 (p4 : in out Virtmem.P4; M : in out Kernel_Mapping;
                       va : Unsigned_64) return Virtmem.PhysAddress is
        vaddr : constant Virtmem.VirtAddress := Virtmem.VirtAddress (va);
        p4Idx : constant Virtmem.PageTableIndex := Virtmem.getP4Index (vaddr);
        p3Idx : constant Virtmem.PageTableIndex := Virtmem.getP3Index (vaddr);
        p3Phys, p2Phys : Virtmem.PhysAddress;
    begin
        if Virtmem.isTable (p4 (p4Idx)) then
            p3Phys := Virtmem.PFNToAddr (p4 (p4Idx).pgNum);
        else
            p3Phys := freshPT (M);
            if p3Phys = 0 then
                return 0;
            end if;
            p4 (p4Idx) := Virtmem.makeTablePTE (Virtmem.addrToPFN (p3Phys));
        end if;
        declare
            p3 : Virtmem.P3 with Import, Address => Virtmem.P2Va (p3Phys);
        begin
            if Virtmem.isTable (p3 (p3Idx)) then
                p2Phys := Virtmem.PFNToAddr (p3 (p3Idx).pgNum);
            else
                p2Phys := freshPT (M);
                if p2Phys = 0 then
                    return 0;
                end if;
                p3 (p3Idx) := Virtmem.makeTablePTE (Virtmem.addrToPFN (p2Phys));
            end if;
        end;
        return p2Phys;
    end ensureP2;

    -- Clear the P2 entry covering va (2 MiB chunk). Caller holds addressSpaceLock.
    procedure clearP2Entry (p4 : in out Virtmem.P4; va : Unsigned_64) is
        vaddr : constant Virtmem.VirtAddress := Virtmem.VirtAddress (va);
        p4Idx : constant Virtmem.PageTableIndex := Virtmem.getP4Index (vaddr);
        p3Idx : constant Virtmem.PageTableIndex := Virtmem.getP3Index (vaddr);
        p2Idx : constant Virtmem.PageTableIndex := Virtmem.getP2Index (vaddr);
    begin
        if not Virtmem.isTable (p4 (p4Idx)) then
            return;
        end if;
        declare
            p3 : Virtmem.P3 with Import, Address => Virtmem.P2Va (Virtmem.PFNToAddr (p4 (p4Idx).pgNum));
        begin
            if not Virtmem.isTable (p3 (p3Idx)) then
                return;
            end if;
            declare
                p2 : Virtmem.P2 with Import, Address => Virtmem.P2Va (Virtmem.PFNToAddr (p3 (p3Idx).pgNum));
            begin
                p2 (p2Idx) := Virtmem.EMPTY_PTE;
            end;
        end;
    end clearP2Entry;

    function build (E : in out Kernel_Object; pages : MO.Page_Count) return Boolean is
        Pace       : Interrupt_Windows.Pace := Interrupt_Windows.Start;
        Meta_Frame : Virtmem.PhysAddress;
        Data_Frame : Process_Frames.Process_Frame;
    begin
        -- Pre-launder or grow Process_Pool in bulk before allocating payload
        -- frames (no lock held here).
        Process_Pool.Prepare (pages);
        E.Two_Level := pages > MO.Index_Entries;
        Meta_Frame := Fresh_Meta (E);
        if Meta_Frame = 0 then
            return False;
        end if;
        E.Index := Meta_Frame;
        for P in 0 .. pages - 1 loop
            if E.Two_Level and then P mod MO.Index_Entries = 0 then
                Meta_Frame := Fresh_Meta (E);
                if Meta_Frame = 0 then
                    return False;
                end if;
                setEntry (E.Index, P / MO.Index_Entries, Meta_Frame);
                E.Leaves := E.Leaves + 1;
            end if;
            Data_Frame := Fresh_Data (E);
            if not Process_Frames.Is_Frame (Data_Frame) then
                return False;
            end if;
            setEntry ((if E.Two_Level then entryOf (E.Index, P / MO.Index_Entries) else E.Index),
                      P mod MO.Index_Entries,
                      Virtmem.PhysAddress (Process_Frames.Base (Data_Frame)));
            E.Built := P + 1;
            Interrupt_Windows.Point (Pace);
        end loop;
        return True;
    end build;

    function buildPinned (caller : ProcessID; E : in out Kernel_Object;
                          baseVA : Unsigned_64; pages : MO.Page_Count;
                          writable : Boolean;
                          why : out MA.Outcome) return Boolean is
        use type Image_Shares.Share;
        pace : Interrupt_Windows.Pace := Interrupt_Windows.Start;
        f, phys : Virtmem.PhysAddress;
        va : Unsigned_64;
        ok : Boolean;
    begin
        why := MA.No_Memory;
        if writable then
            --  A writable wrap can mutate backing pages through another VA;
            --  invalidate any kernel read-only immutability seal on the range.
            Owned_Memory.Invalidate_Seal
              (caller, baseVA, Unsigned_64 (pages) * MA.Page_Bytes);
        end if;
        E.Two_Level := pages > MO.Index_Entries;
        E.Pinned := True;
        f := Fresh_Meta (E);
        if f = 0 then
            return False;
        end if;
        E.Index := f;
        for p in 0 .. pages - 1 loop
            if E.Two_Level and then p mod MO.Index_Entries = 0 then
                f := Fresh_Meta (E);
                if f = 0 then
                    return False;
                end if;
                setEntry (E.Index, p / MO.Index_Entries, f);
                E.Leaves := E.Leaves + 1;
            end if;
            va := baseVA + Unsigned_64 (p) * MA.Page_Bytes;
            ok := False;
            lockAddressSpace (caller);
            phys := Virtmem.tableWalk
              (Virtmem.VirtAddress (va),
               addrtab (caller), Allow_Big => True);
            if phys /= 0 then
                BuddyAllocator.pinOwnedFrame
                  (phys, BuddyAllocator.Frame_Owner (caller), ok);
                --  Read-only wrap may also pin frames from caller's shared
                --  read-only ELF image segments (e.g. .eh_frame for debuggers).
                if not ok and then not writable then
                    declare
                        S : constant Image_Shares.Share := proctab (caller).imageShare;
                        imgPage : Image_Shares.Page_Index;
                        inside  : Boolean;
                    begin
                        if S /= Image_Shares.No_Share then
                            Image_Shares.Page_Of (S, va, imgPage, inside);
                            if inside then
                                Image_Shares.Pin_View (S, imgPage, phys, ok);
                            end if;
                        end if;
                    end;
                end if;
            elsif not writable then
                --  KERN-006 layer 2: demand-mapped shared read-only ELF pages
                --  may not be wired into caller's page table yet; resolve and
                --  pin directly from the caller's Image_Share.
                declare
                    S : constant Image_Shares.Share := proctab (caller).imageShare;
                    imgPage : Image_Shares.Page_Index;
                    inside  : Boolean;
                begin
                    if S /= Image_Shares.No_Share then
                        Image_Shares.Page_Of (S, va, imgPage, inside);
                        if inside then
                            phys := Image_Shares.Frame (S, imgPage);
                            if phys /= 0 then
                                Image_Shares.Pin_View (S, imgPage, phys, ok);
                            end if;
                        end if;
                    end if;
                end;
            end if;
            unlockAddressSpace (caller);
            if not ok and then phys = 0 then
                --  Demand-zero Owned_Memory pages (mmap MAP_ANONYMOUS) may not
                --  have been touched yet when shared via Wrap_Owned_Label.
                --  Materialize under the proper lock order and pin the frame.
                declare
                    use type Owned_Memory.Fault_Decision;
                    ownedDec : Owned_Memory.Fault_Decision;
                    ownedRes : Page_Allocation_Result;
                begin
                    Owned_Memory.Try_Fault_Page
                      (PID      => caller,
                       Addr     => va,
                       Write    => writable,
                       Execute  => False,
                       Decision => ownedDec,
                       Result   => ownedRes);
                    if ownedDec = Owned_Memory.Mapped then
                        lockAddressSpace (caller);
                        phys := Virtmem.tableWalk
                          (Virtmem.VirtAddress (va),
                           addrtab (caller), Allow_Big => True);
                        if phys /= 0 then
                            BuddyAllocator.pinOwnedFrame
                              (phys, BuddyAllocator.Frame_Owner (caller), ok);
                        end if;
                        unlockAddressSpace (caller);
                    end if;
                end;
            end if;
            if not ok then
                why := MA.Rights_Refused;
                return False;
            end if;
            setEntry ((if E.Two_Level then entryOf (E.Index, p / MO.Index_Entries) else E.Index),
                      p mod MO.Index_Entries, phys);
            E.Built := p + 1;
            Interrupt_Windows.Point (pace);
        end loop;
        return True;
    end buildPinned;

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
            if E.Pinned then
                declare
                    released : Boolean;
                begin
                    BuddyAllocator.unpinFrame (frameAt (E, E.Built - 1), released);
                    if not released then
                        raise ProcessException with "Memory object pinned frame unpin failed";
                    end if;
                end;
            else
                BuddyAllocator.freeFrame (frameAt (E, E.Built - 1));
                freed := freed + 1;
            end if;
            E.Built := E.Built - 1;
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

    All_Frames : constant Natural := Natural'Last;

    procedure retire (id : Object_Id; E : in out Kernel_Object) is
    begin
        Spinlocks.enterCriticalSection (E.Lock);
        Spinlocks.enterCriticalSection (ownersLock);
        unlinkLocked (E);
        if E.Pinned then
            if pinnedActive (E.Creator) > 0 then
                pinnedActive (E.Creator) := pinnedActive (E.Creator) - 1;
            end if;
            E.Pinned := False;
        end if;
        Spinlocks.exitCriticalSection (ownersLock);
        E.Phase := Unused;
        E.Life := 0;
        Spinlocks.exitCriticalSection (E.Lock);
        Table.Release (Table.Id (id));
    end retire;

    procedure finish (id : Object_Id; freed : in out Natural) is
        R : constant Table.Element_Ref := recordOf (id);
        done : Boolean;
    begin
        freeFrames (R.E.all, freed, All_Frames, done);
        retire (id, R.E.all);
    end finish;

    procedure abandonLocked (id : Object_Id; E : in out Kernel_Object;
                             owner : List_Owner_PID) is
        r : MO.Close_Result;
    begin
        MO.Close (E.Obj, E.Obj.Gen, E.Obj.Writers > 0, False, r);
        Spinlocks.enterCriticalSection (ownersLock);
        unlinkLocked (E);
        E.Phase := Freeing;
        linkLocked (id, E, owner, Running);
        Spinlocks.exitCriticalSection (ownersLock);
    end abandonLocked;

    ---------------------------------------------------------------------------
    -- Reaper forward declarations
    ---------------------------------------------------------------------------
    Reap_Budget_Frames : constant := 4096;
    reaperQueued     : Natural := 0 with Volatile;
    reaperFreeBefore : Natural := 0;
    reaperFreed      : Natural := 0;

    procedure toReaper (exiting : Valid_Exiting_PID; id : Object_Id;
                        deferred : in out Boolean);

    ---------------------------------------------------------------------------
    -- Mapping retirement (Clear / Swap, TLB round, Finalize, cleanup)
    ---------------------------------------------------------------------------
    -- Mark all attached older-generation mappings of E (E.Lock held!).
    procedure markAttachedLocked (E : in out Kernel_Object; ownMid : Mapping_Id) is
        cur : Mapping_Id := E.Mappings_Head;
        markedNow : Boolean;
    begin
        while cur /= No_Mapping loop
            declare
                MR : constant Map_Table.Element_Ref := mapRecord (cur);
                next : constant Mapping_Id := MR.E.Obj_Next;
            begin
                MO.Mark (E.Obj, MR.E.M, Own => (cur = ownMid), Marked_Now => markedNow);
                cur := next;
            end;
        end loop;
    end markAttachedLocked;

    -- Finish retirement of one mapping (Clear or Swap pass, covering TLB
    -- round, Finalize, and cleanup of P1s/Roster/PT_Unbound/window/record).
    -- No lock held on entry.
    procedure retireMapping (mid : Mapping_Id; life : Unsigned_32; holder : Holder_PID;
                             deliverClear, deliverMark : Boolean;
                             target : Reclaim_Target;
                             deferred : in out Boolean) is
        MR : constant Map_Table.Element_Ref := mapRecord (mid);
        holderPid : constant ProcessID := ProcessID (holder);
        pace : Interrupt_Windows.Pace := Interrupt_Windows.Start;
        edited, completed : Unsigned_64 := 0;
        prog : MO.Progress;
        st : Map_Rec_State;
        objId : Object_Id;
        fRes : MO.Finalize_Result;
        releaseObj, endedRelease : Boolean := False;
        doCleanup : Boolean := False;
        roster : Virtmem.PhysAddress := 0;
        installedChunks : Natural := 0;
        ptCharge, ptUnbound : Unsigned_64 := 0;
        cancelled : Boolean;
    begin
        if Map_Table.Is_Absent (MR) or else holder = No_Holder then
            return;
        end if;

        -- Step A: deliver requested pass under addressSpaceLock (holder).
        lockAddressSpace (holderPid);
        if MR.E.Life /= life or else MR.E.Holder /= holder
          or else MR.E.State not in Mapped | Rehomed
        then
            unlockAddressSpace (holderPid);
            return;
        end if;
        if deliverClear then
            MO.Deliver_Unmap (MR.E.P);
        end if;
        if deliverMark then
            MO.Deliver_Mark (MR.E.P);
        end if;
        unlockAddressSpace (holderPid);

        <<Run_Pass>>
        -- Step B: edit PTEs chunk by chunk.
        loop
            lockAddressSpace (holderPid);
            if MR.E.Life /= life or else MR.E.Holder /= holder
              or else MR.E.State not in Mapped | Rehomed
            then
                unlockAddressSpace (holderPid);
                return;
            end if;
            if MR.E.P.Pass = MO.None then
                unlockAddressSpace (holderPid);
                return;
            end if;
            if MO.Pass_Done (MR.E.P) then
                edited := MR.E.P.Edited;
                unlockAddressSpace (holderPid);
                exit;
            end if;
            declare
                first, count : MO.Page_Total;
            begin
                if MR.E.P.Cursor = MR.E.P.Installed then
                    -- Swap pass finished with Unmap_After: advance to Clear pass.
                    MO.Retire_Chunk (MR.E.P, MO.Map_Batch_Pages, MR.E.P.Edited, first, count);
                    unlockAddressSpace (holderPid);
                else
                    declare
                        chunkIdx : constant Natural := MR.E.P.Cursor / MO.Map_Batch_Pages;
                        va : constant Unsigned_64 :=
                          MR.E.Base_VA + Unsigned_64 (MR.E.P.Cursor) * MA.Page_Bytes;
                        k : constant MO.Chunk :=
                          Natural'Min (MO.Map_Batch_Pages, MR.E.P.Installed - MR.E.P.Cursor);
                        begun : Unsigned_64;
                    begin
                        if MR.E.P.Pass = MO.Clear then
                            clearP2Entry (addrtab (holderPid), va);
                        else
                            -- Swap: overwrite P1 entries with read-only zero frame.
                            declare
                                p1Phys : constant Virtmem.PhysAddress :=
                                  entryOf (MR.E.Roster, chunkIdx);
                                p1 : Virtmem.P1 with Import, Address => Virtmem.P2Va (p1Phys);
                                zPTE : constant Virtmem.PageTableEntry :=
                                  Virtmem.makePTE (Virtmem.addrToPFN (zeroFrame),
                                                   Virtmem.PG_USERDATARO);
                            begin
                                for i in 0 .. k - 1 loop
                                    p1 (Virtmem.PageTableIndex (i)) := zPTE;
                                end loop;
                            end;
                        end if;
                        memoryFence;
                        begun := TLB_Shootdown.Rounds_Begun;
                        if begun < MR.E.P.Edited then
                            begun := MR.E.P.Edited;
                        end if;
                        MO.Retire_Chunk (MR.E.P, k, begun, first, count);
                    end;
                    unlockAddressSpace (holderPid);
                    Interrupt_Windows.Point (pace);
                end if;
            end;
        end loop;

        <<Cover_Round>>
        -- Step C: ensure a covering TLB round has completed (MO-9).
        completed := TLB_Shootdown.Rounds_Completed;
        if completed <= edited then
            TLB_Shootdown.Invalidate_All;
            completed := TLB_Shootdown.Rounds_Completed;
        end if;

        -- Step D: Finalize (separating addressSpaceLock and E.Lock).
        lockAddressSpace (holderPid);
        if MR.E.Life /= life or else MR.E.Holder /= holder
          or else MR.E.State not in Mapped | Rehomed
        then
            unlockAddressSpace (holderPid);
            return;
        end if;
        if not MO.Pass_Done (MR.E.P) then
            unlockAddressSpace (holderPid);
            goto Run_Pass;
        end if;
        if not MO.Covered (MR.E.P, completed) then
            edited := MR.E.P.Edited;
            unlockAddressSpace (holderPid);
            goto Cover_Round;
        end if;
        prog := MR.E.P;
        st := MR.E.State;
        objId := MR.E.Object;
        if st = Rehomed then
            MO.Finalize_Rehomed (MR.E.M, prog, completed, fRes);
            if fRes = MO.Gone_Now then
                roster := MR.E.Roster;
                installedChunks :=
                  (if prog.Installed > 0
                   then (prog.Installed + MO.Map_Batch_Pages - 1) / MO.Map_Batch_Pages
                   else 0);
                ptCharge := MR.E.PT_Charge;
                ptUnbound := MR.E.PT_Unbound;
                MR.E.PT_Unbound := 0;
                MR.E.Roster := 0;
                MR.E.State := Free;
                MR.E.Life := 0;
                Grant_Windows.Release_Run (holderWindows (holder), MR.E.First_Win, MR.E.Win_Count);
                doCleanup := True;
            end if;
            unlockAddressSpace (holderPid);
        else
            unlockAddressSpace (holderPid);
            declare
                ER : constant Table.Element_Ref := recordOf (objId);
            begin
                if Table.Is_Absent (ER) then
                    return;
                end if;
                fRes := MO.Already_Final;
                releaseObj := False;
                Spinlocks.enterCriticalSection (ER.E.Lock);
                if MR.E.Life = life and then MR.E.State = Mapped and then MR.E.Object = objId then
                    MO.Finalize (ER.E.Obj, MR.E.M, prog, completed, fRes, releaseObj);
                    if fRes in MO.Rehomed | MO.Gone_Now then
                        unlinkObjMappingLocked (ER.E.all, mid, MR.E.all);
                        if ER.E.Obj.State = MO.Ending and then ER.E.Obj.Retiring_Marked = 0 then
                            MO.Finish_Ending (ER.E.Obj);
                            if not releaseObj then
                                MO.Release_Ended (ER.E.Obj, endedRelease);
                                releaseObj := endedRelease;
                            end if;
                        end if;
                        if releaseObj then
                            ER.E.Phase := Freeing;
                            if target.For_Reaper and then not ER.E.Pinned then
                                moveTo (objId, ER.E.all, Reaper_Owner, Running);
                            elsif target.For_Reaper then
                                moveTo (objId, ER.E.all, List_Owner_PID (target.Exiting), Running);
                            else
                                moveTo (objId, ER.E.all, target.Pending_Owner, Pending);
                            end if;
                        end if;
                        MR.E.Object := No_Object;
                        if fRes = MO.Rehomed then
                            MR.E.State := Rehomed;
                        else
                            MR.E.State := Cleaning;
                        end if;
                    end if;
                end if;
                Spinlocks.exitCriticalSection (ER.E.Lock);
            end;
            if releaseObj and then target.For_Reaper then
                toReaper (target.Exiting, objId, deferred);
            end if;
            if fRes = MO.Rehomed then
                -- Check if Unmap arrived while finalizing the swap pass.
                lockAddressSpace (holderPid);
                if MR.E.Life = life and then MR.E.Holder = holder
                  and then MR.E.State = Rehomed and then MR.E.P.Unmap_After
                then
                    unlockAddressSpace (holderPid);
                    goto Run_Pass;
                end if;
                unlockAddressSpace (holderPid);
                return;
            elsif fRes = MO.Gone_Now then
                lockAddressSpace (holderPid);
                if MR.E.Life = life and then MR.E.State = Cleaning then
                    roster := MR.E.Roster;
                    installedChunks :=
                      (if MR.E.P.Installed > 0
                       then (MR.E.P.Installed + MO.Map_Batch_Pages - 1) / MO.Map_Batch_Pages
                       else 0);
                    ptCharge := MR.E.PT_Charge;
                    ptUnbound := MR.E.PT_Unbound;
                    MR.E.PT_Unbound := 0;
                    MR.E.Roster := 0;
                    MR.E.State := Free;
                    MR.E.Life := 0;
                    Grant_Windows.Release_Run
                      (holderWindows (holder), MR.E.First_Win, MR.E.Win_Count);
                    doCleanup := True;
                end if;
                unlockAddressSpace (holderPid);
            end if;
        end if;

        -- Step E: free P1s, Roster, leftover PT_Unbound, unlink & release record
        -- in one uninterruptible stretch (no window between State := Free and
        -- Cancel_Unbound/Release).
        if doCleanup then
            if ptUnbound > 0 then
                Memory_Accounting.Cancel_Unbound (ptCharge, ptUnbound, cancelled);
                if not cancelled then
                    raise ProcessException with "Memory mapping charge rollback failed";
                end if;
            end if;
            if roster /= 0 then
                for c in 0 .. installedChunks - 1 loop
                    declare
                        p1Phys : constant Virtmem.PhysAddress := entryOf (roster, c);
                    begin
                        if p1Phys /= 0 then
                            BuddyAllocator.freeFrame (p1Phys);
                        end if;
                    end;
                end loop;
                BuddyAllocator.freeFrame (roster);
            end if;
            Spinlocks.enterCriticalSection (ownersLock);
            unlinkHolderMappingLocked (mid, MR.E.all, holder);
            Spinlocks.exitCriticalSection (ownersLock);
            Map_Table.Release (Map_Table.Id (mid));
        end if;
    end retireMapping;

    -- Swap-retire every marked mapping currently attached to object id.
    -- No lock held on entry.
    procedure retireMarkedOnObject (id : Object_Id; target : Reclaim_Target;
                                    deferred : in out Boolean) is
        ER : constant Table.Element_Ref := recordOf (id);
        targetMid : Mapping_Id;
        targetLife : Unsigned_32;
        targetHolder : Holder_PID;
    begin
        if Table.Is_Absent (ER) then
            return;
        end if;
        loop
            targetMid := No_Mapping;
            targetLife := 0;
            targetHolder := No_Holder;
            Spinlocks.enterCriticalSection (ER.E.Lock);
            declare
                cur : Mapping_Id := ER.E.Mappings_Head;
            begin
                while cur /= No_Mapping loop
                    declare
                        MR : constant Map_Table.Element_Ref := mapRecord (cur);
                    begin
                        if MR.E.State = Mapped and then MR.E.M.Marked then
                            targetMid := cur;
                            targetLife := MR.E.Life;
                            targetHolder := MR.E.Holder;
                            exit;
                        end if;
                        cur := MR.E.Obj_Next;
                    end;
                end loop;
            end;
            Spinlocks.exitCriticalSection (ER.E.Lock);
            exit when targetMid = No_Mapping;
            retireMapping (targetMid, targetLife, targetHolder,
                           deliverClear => False, deliverMark => True,
                           target => target, deferred => deferred);
        end loop;
    end retireMarkedOnObject;

    -- Refund all pending-refund adoption records queued for pid.
    procedure drainPendingAdoptions (pid : ProcessID) is
        aid : Adoption_Id;
        charge : Unsigned_64;
        pages : MO.Page_Count;
        payer : ProcessID;
        cancelled : Boolean;
    begin
        loop
            Spinlocks.enterCriticalSection (ownersLock);
            aid := pendingRefundAdoptions (pid);
            if aid /= No_Adoption then
                declare
                    A : Kernel_Adoption renames adoptRecord (aid).E.all;
                begin
                    unlinkAdoptionLocked (aid, A, pendingRefundAdoptions (pid));
                    charge := A.Charge;
                    pages := A.Pages;
                    payer := A.Payer;
                    A.Charge := 0;
                    A.Holder := NO_PROCESS;
                    A.Payer := NO_PROCESS;
                    if payer /= NO_PROCESS and then adoptedChargedCount (payer) > 0 then
                        adoptedChargedCount (payer) := adoptedChargedCount (payer) - 1;
                    end if;
                end;
            end if;
            Spinlocks.exitCriticalSection (ownersLock);
            exit when aid = No_Adoption;
            if charge /= 0 then
                Memory_Accounting.Cancel_Unbound (charge, Unsigned_64 (pages), cancelled);
                if not cancelled then
                    raise ProcessException with "Memory object adoption refund failed";
                end if;
            end if;
            Adopt_Table.Release (Adopt_Table.Id (aid));
        end loop;
    end drainPendingAdoptions;

    -- Retire any detached mappings left on holder's list after Close.
    procedure drainDetachedMappings (holder : Holder_PID; target : Reclaim_Target;
                                     deferred : in out Boolean) is
        mid : Mapping_Id;
        life : Unsigned_32;
    begin
        loop
            mid := No_Mapping;
            life := 0;
            Spinlocks.enterCriticalSection (ownersLock);
            declare
                cur : Mapping_Id := holderMappings (holder);
            begin
                while cur /= No_Mapping loop
                    declare
                        M : Kernel_Mapping renames mapRecord (cur).E.all;
                    begin
                        if M.Detached_Pending and then M.State in Mapped | Rehomed then
                            mid := cur;
                            life := M.Life;
                            M.Detached_Pending := False;
                            exit;
                        end if;
                        cur := M.Holder_Next;
                    end;
                end loop;
            end;
            Spinlocks.exitCriticalSection (ownersLock);
            exit when mid = No_Mapping;
            retireMapping (mid, life, holder,
                           deliverClear => True, deliverMark => False,
                           target => target, deferred => deferred);
        end loop;
    end drainDetachedMappings;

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

    function wellFormed (request : Message; words : Natural) return Boolean is
      (Natural (request.tag.length) = words
       and then (for all i in words .. MA.Reply_Words - 1 => request.words (i) = 0));

    ---------------------------------------------------------------------------
    -- Create
    ---------------------------------------------------------------------------
    procedure Create_Call (caller : ProcessID; cap : Capabilities.Capability;
                           request : Message; reply : out Message)
    is
        isWrap     : constant Boolean := Unsigned_64 (request.tag.label) = MA.Wrap_Owned_Label;
        pagesWord  : constant Unsigned_64 := request.words (MA.Pages_Word);
        rightsWord : constant Unsigned_64 := request.words (MA.Rights_Word);
        thirdWord  : constant Unsigned_64 := request.words (MA.Authority_Word);
        rights : Caps.CapabilityRights := Caps.NO_RIGHTS;
        pages : MO.Page_Count;
        raw : Table.Id := 0;
        id : Object_Id;
        gen : Unsigned_32 := 0;
        made : MO.Create_Result := MO.Generation_Exhausted;
        full, reserved : Boolean;
        word : Unsigned_64;
        Attempts : constant := 2;
        User_Limit : constant Unsigned_64 := 16#0000_7FFF_FFFF_F000#;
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
          or else (not isWrap and then thirdWord /= 0)
          or else (isWrap and then
                     ((thirdWord and 16#FFF#) /= 0
                      or else thirdWord < MA.Page_Bytes
                      or else thirdWord > User_Limit
                      or else pagesWord * MA.Page_Bytes > User_Limit - thirdWord))
        then
            answer (reply, MA.Malformed);
            return;
        end if;
        -- Until Seal and the code-object authority (S3a path 5).
        if (rightsWord and MA.Right_Execute) /= 0 then
            answer (reply, MA.Not_Authorized);
            return;
        end if;
        -- A root must be readable.
        if (rightsWord and MA.Right_Read) = 0 then
            answer (reply, MA.Rights_Refused);
            return;
        end if;
        pages := MO.Page_Count (pagesWord);
        rights (Caps.RIGHT_READ) := True;
        rights (Caps.RIGHT_WRITE) := (rightsWord and MA.Right_Write) /= 0;
        rights (Caps.RIGHT_GRANT) := (rightsWord and MA.Right_Grant) /= 0;
        rights (Caps.RIGHT_REVOKE) := True;

        for attempt in 1 .. Attempts loop
            Table.Allocate (raw);
            if raw = 0 then
                answer (reply, MA.No_Memory);
                return;
            end if;
            gen := Unsigned_32 (Table.Generation_Of (raw)) + 1;
            declare
                E : Kernel_Object renames Table.Lookup (raw).E.all;
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                MO.Create (E.Obj, gen, pages, rights, made);
                full := False;
                if made = MO.Created then
                    Spinlocks.enterCriticalSection (ownersLock);
                    full := createdCount (List_Owner_PID (caller)) >= MA.Per_Process_Objects;
                    if not full then
                        E.Life := gen;
                        E.Phase := Building;
                        E.Creator := Creator_PID (caller);
                        E.Mappings_Head := No_Mapping;
                        E.Index := 0;
                        E.Two_Level := False;
                        E.Pinned := isWrap;
                        if isWrap then
                            pinnedActive (Creator_PID (caller)) :=
                              pinnedActive (Creator_PID (caller)) + 1;
                        end if;
                        E.Built := 0;
                        E.Leaves := 0;
                        E.Charge := 0;
                        E.Unbound := 0;
                        E.Owner_Domain := Domains.Slot_Of (caller);
                        E.Owner_Epoch := Domains.Current_Epoch (E.Owner_Domain);
                        linkLocked (Object_Id (raw), E, List_Owner_PID (caller), Running);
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
            needCharge : constant Unsigned_64 :=
              (if isWrap then metaFor (pages) else totalFor (pages));
            builtOK : Boolean := False;
            published : Boolean := False;
            ignoreFreed : Natural := 0;
        begin
            Memory_Accounting.Reserve
              (proctab (caller).memoryAccount, Process_Memory_Budget.Ordinary,
               needCharge, E.Charge, reserved);
            if reserved then
                E.Unbound := needCharge;
                if isWrap then
                    builtOK := buildPinned (caller, E, thirdWord, pages, rights (Caps.RIGHT_WRITE), why);
                else
                    builtOK := build (E, pages);
                end if;
                if builtOK then
                    Spinlocks.enterCriticalSection (tableLock (caller));
                    Spinlocks.enterCriticalSection (E.Lock);
                    if Domains.Is_Domain_Live (E.Owner_Domain, E.Owner_Epoch) then
                        Process_Capabilities.Insert
                          (proctab (caller).caps,
                           (capType      => Caps.CAP_MEMORY,
                            rights       => rights,
                            authorityTag => Caps.NO_AUTHORITY_TAG,
                            object       => (ref => Unsigned_64 (id), param => 0),
                            gen          => gen), word);
                        published := Capability_ABI.Is_Handle_Word (word);
                        if published then
                            Spinlocks.enterCriticalSection (ownersLock);
                            unlinkLocked (E);
                            E.Phase := Active;
                            linkLocked (id, E, List_Owner_PID (caller), Created);
                            Spinlocks.exitCriticalSection (ownersLock);
                        end if;
                    else
                        published := False;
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
            Spinlocks.enterCriticalSection (E.Lock);
            abandonLocked (id, E, List_Owner_PID (caller));
            Spinlocks.exitCriticalSection (E.Lock);
            finish (id, ignoreFreed);
            answer (reply, why);
        end;
    end Create_Call;

    ---------------------------------------------------------------------------
    -- Describe, Map, Unmap, Revoke, Adopt, Unadopt
    ---------------------------------------------------------------------------
    function stateOf (S : MO.Object_State) return MA.Object_State is
      (case S is
         when MO.Live        => MA.Live,
         when MO.Ending      => MA.Ending,
         when MO.Ended       => MA.Ended,
         when MO.Quarantined => MA.Quarantined);

    function modeWordOf (M : MO.Mapping_Mode) return Unsigned_64 is
      (case M is
         when MO.Map_Read         => MA.Map_Read,
         when MO.Map_Read_Write   => MA.Map_Read_Write,
         when MO.Map_Read_Execute => MA.Map_Read_Execute);

    function phaseWordOf (P : MO.Mapping_Phase) return Unsigned_64 is
      (case P is
         when MO.Installing   => Unsigned_64 (MA.Mapping_Phase'Enum_Rep (MA.Installing)),
         when MO.Live_Mapping => Unsigned_64 (MA.Mapping_Phase'Enum_Rep (MA.Live)),
         when MO.Retiring     => Unsigned_64 (MA.Mapping_Phase'Enum_Rep (MA.Retiring)),
         when MO.Swapped      => Unsigned_64 (MA.Mapping_Phase'Enum_Rep (MA.Live)),
         when MO.Gone         => 0);

    function bit (b : Boolean; flag : Unsigned_64) return Unsigned_64 is
      (if b then flag else 0);

    function count (n : MO.Reference_Count) return Unsigned_64 is (Unsigned_64 (n));

    procedure doDescribe (caller : ProcessID; cap : Capabilities.Capability;
                          request : Message; reply : out Message) is
        view : constant Unsigned_64 := request.words (MA.View_Word);
        holder : constant Holder_PID := Holder_PID (caller);
        capObj : constant Object_Id :=
          (if cap.object.ref in 1 .. Max_Objects then Object_Id (cap.object.ref) else No_Object);
        O : MO.Object;
        same : Boolean;
        mapVA, mapBits : Unsigned_64 := 0;
        mSlot : constant MO.Mapping_Slot := MO.Mapping_Of (cap);
    begin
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
            if mSlot /= MO.No_Mapping_Slot and then Natural (mSlot) <= Max_Mappings then
                declare
                    MR : constant Map_Table.Element_Ref := mapRecord (Mapping_Id (mSlot));
                begin
                    if not Map_Table.Is_Absent (MR)
                      and then MR.E.Holder = holder
                      and then MR.E.M.Holder = MO.Holder_Id (caller)
                      and then MR.E.M.Gen = cap.gen
                      and then MR.E.Life /= 0
                      and then MR.E.State in Mapped | Rehomed
                      and then (MR.E.State = Rehomed or else MR.E.Object = capObj)
                    then
                        mapVA := MR.E.Base_VA;
                        mapBits :=
                          (if MR.E.State = Rehomed
                           then MA.Map_Read * 2 ** MA.Mapping_Mode_Shift
                           else modeWordOf (MR.E.M.Mode) * 2 ** MA.Mapping_Mode_Shift)
                          + phaseWordOf (MR.E.M.Phase) * 2 ** MA.Mapping_Phase_Shift;
                    end if;
                end;
            end if;
            Spinlocks.exitCriticalSection (R.E.Lock);
        end;
        if not same then
            answer (reply, MA.Ended);
        elsif view = MA.Handle_View then
            answer (reply, MA.Done,
                    MA.Pair (Unsigned_64 (O.Pages), MO.Adopted_Pages (cap)),
                    mapVA,
                    MA.Pair (bit (cap.rights (Caps.RIGHT_READ), MA.Describe_Read)
                             + bit (cap.rights (Caps.RIGHT_WRITE), MA.Describe_Write)
                             + bit (cap.rights (Caps.RIGHT_EXECUTE), MA.Describe_Execute)
                             + bit (cap.rights (Caps.RIGHT_GRANT), MA.Describe_Grant)
                             + bit (cap.rights (Caps.RIGHT_REVOKE), MA.Describe_Revoke)
                             + bit (MO.Current (O, cap.gen), MA.Describe_Current)
                             + bit (O.Sealed, MA.Describe_Sealed)
                             + bit (O.Creator_Live, MA.Describe_Creator_Live)
                             + Unsigned_64 (MA.Object_State'Enum_Rep (stateOf (O.State)))
                               * 2 ** MA.State_Shift
                             + mapBits,
                             count (O.Retiring_Marked)));
        else
            answer (reply, MA.Done,
                    MA.Pair (count (O.Handles), count (O.Writers)),
                    MA.Pair (count (O.Adopters), count (O.Attached)),
                    MA.Pair (count (O.Writable_Attached), count (O.Exec_Attached)));
        end if;
    end doDescribe;

    procedure doMap (caller : ProcessID; handle : Unsigned_64; cap : Capabilities.Capability;
                     request : Message; reply : out Message) is
        modeWord : constant Unsigned_64 := request.words (MA.Mode_Word);
        binding  : constant Unsigned_64 := request.words (MA.Binding_Word);
        mode : MO.Mapping_Mode;
        pteFlags : Unsigned_64;
        id : Object_Id;
        pages : MO.Page_Count := 1;
        same : Boolean := False;
        rawMap : Map_Table.Id := 0;
        mid : Mapping_Id;
        life : Unsigned_32;
        winCount : Grant_Windows.Run_Length;
        firstWin : Grant_Windows.Window;
        winFound, reserved, bound : Boolean := False;
        baseVA, need, ptCharge : Unsigned_64 := 0;
        roster : Virtmem.PhysAddress := 0;
        ignore : System.Address;
        cancelled : Boolean;
        ignoreDef : Boolean := False;
    begin
        if not wellFormed (request, MA.Map_Words) or else binding /= 0 then
            answer (reply, MA.Malformed);
            return;
        end if;
        if modeWord = MA.Map_Read then
            mode := MO.Map_Read;
            pteFlags := Virtmem.PG_USERDATARO;
        elsif modeWord = MA.Map_Read_Write then
            mode := MO.Map_Read_Write;
            pteFlags := Virtmem.PG_USERDATA;
        elsif modeWord = MA.Map_Read_Execute then
            mode := MO.Map_Read_Execute;
            pteFlags := Virtmem.PG_USERCODE;
        else
            answer (reply, MA.Malformed);
            return;
        end if;

        if cap.object.ref not in 1 .. Max_Objects then
            answer (reply, MA.Ended);
            return;
        end if;
        id := Object_Id (cap.object.ref);
        declare
            R : constant Table.Element_Ref := recordOf (id);
        begin
            if Table.Is_Absent (R) then
                answer (reply, MA.Ended);
                return;
            end if;
            Spinlocks.enterCriticalSection (R.E.Lock);
            same := names (R.E.all, cap.gen);
            if same then
                pages := R.E.Obj.Pages;
            end if;
            Spinlocks.exitCriticalSection (R.E.Lock);
        end;
        if not same then
            answer (reply, MA.Ended);
            return;
        end if;

        -- T1_Prepare: allocate record, window run, PT charge, roster, and
        -- link onto holderMappings (caller) in one stretch (W12(d)).
        Map_Table.Allocate (rawMap);
        if rawMap = 0 then
            answer (reply, MA.No_Memory);
            return;
        end if;
        mid := Mapping_Id (rawMap);
        life := Unsigned_32 (Map_Table.Generation_Of (rawMap)) + 1;
        winCount := MW.Windows_For (pages);

        lockAddressSpace (caller);
        Grant_Windows.Allocate_Run (holderWindows (Holder_PID (caller)), winCount, firstWin, winFound);
        unlockAddressSpace (caller);
        if not winFound then
            Map_Table.Release (rawMap);
            answer (reply, MA.No_Memory);
            return;
        end if;
        baseVA := MW.Window_Address (firstWin);
        need := MW.Need (firstWin, pages);

        Memory_Accounting.Reserve
          (proctab (caller).memoryAccount, Process_Memory_Budget.Ordinary,
           need, ptCharge, reserved);
        if not reserved then
            lockAddressSpace (caller);
            Grant_Windows.Release_Run (holderWindows (Holder_PID (caller)), firstWin, winCount);
            unlockAddressSpace (caller);
            Map_Table.Release (rawMap);
            answer (reply, MA.Quota);
            return;
        end if;

        BuddyAllocator.allocFrame (roster);
        if roster /= 0 then
            ignore := Util.memset (Virtmem.P2Va (roster), 0, MA.Page_Bytes);
            BuddyAllocator.bindKernelFrameCharge (roster, ptCharge, bound);
            if not bound then
                BuddyAllocator.freeFrame (roster);
                roster := 0;
            end if;
        end if;
        if roster = 0 then
            Memory_Accounting.Cancel_Unbound (ptCharge, need, cancelled);
            lockAddressSpace (caller);
            Grant_Windows.Release_Run (holderWindows (Holder_PID (caller)), firstWin, winCount);
            unlockAddressSpace (caller);
            Map_Table.Release (rawMap);
            answer (reply, MA.No_Memory);
            return;
        end if;

        declare
            MR : Kernel_Mapping renames mapRecord (mid).E.all;
            ER : Kernel_Object renames recordOf (id).E.all;
            found : Process_Capabilities.Found;
            mapRes : MO.Map_Result := MO.Stale;
            holdOutcome : MA.Outcome := MA.Ended;
            mappedOK : Boolean := False;
        begin
            MR.Life := life;
            MR.State := Preparing;
            MR.Holder := Holder_PID (caller);
            MR.Object := id;
            MR.Detached_Pending := False;
            MR.First_Win := firstWin;
            MR.Win_Count := winCount;
            MR.Base_VA := baseVA;
            MR.PT_Charge := ptCharge;
            MR.PT_Unbound := need - 1;
            MR.Roster := roster;
            MR.P := (Pages => pages, others => <>);
            MR.Obj_Prev := No_Mapping;
            MR.Obj_Next := No_Mapping;

            Spinlocks.enterCriticalSection (ownersLock);
            linkHolderMappingLocked (mid, MR, Holder_PID (caller));
            Spinlocks.exitCriticalSection (ownersLock);

            -- T1_Hold: tableLock (caller) -> E.Lock.
            Spinlocks.enterCriticalSection (tableLock (caller));
            found := Process_Capabilities.Find_Any (proctab (caller).caps, handle);
            if not found.OK or else found.Cap.capType /= Caps.CAP_MEMORY
              or else found.Cap.object.ref /= Unsigned_64 (id)
            then
                holdOutcome := MA.Not_Memory;
            elsif MO.Mapping_Of (found.Cap) /= MO.No_Mapping_Slot then
                holdOutcome := MA.Already_Mapped;
            else
                Spinlocks.enterCriticalSection (ER.Lock);
                if not names (ER, found.Cap.gen) then
                    holdOutcome := MA.Ended;
                else
                    MO.Map_Begin (ER.Obj, found.Cap.gen, found.Cap.rights, mode,
                                  MO.Holder_Id (caller), MR.M, mapRes);
                    case mapRes is
                        when MO.Mapped =>
                            linkObjMappingLocked (ER, mid, MR);
                            MR.State := Mapped;
                            In_Place.Map (proctab (caller).caps, found.Handle,
                                          MO.Mapping_Slot (mid));
                            mappedOK := True;
                        when MO.Stale =>
                            holdOutcome := MA.Ended;
                        when MO.Rights_Refused | MO.Sealed_Refused | MO.Not_Sealed =>
                            holdOutcome := MA.Rights_Refused;
                        when MO.Already_Mapped =>
                            holdOutcome := MA.Already_Mapped;
                    end case;
                end if;
                Spinlocks.exitCriticalSection (ER.Lock);
            end if;
            Spinlocks.exitCriticalSection (tableLock (caller));

            if not mappedOK then
                -- Undo Preparing cleanly in one stretch.
                declare
                    remUnbound : constant Unsigned_64 := MR.PT_Unbound;
                begin
                    lockAddressSpace (caller);
                    MR.State := Free;
                    MR.Life := 0;
                    MR.PT_Unbound := 0;
                    MR.Roster := 0;
                    Grant_Windows.Release_Run (holderWindows (Holder_PID (caller)), firstWin, winCount);
                    unlockAddressSpace (caller);
                    if remUnbound > 0 then
                        Memory_Accounting.Cancel_Unbound (ptCharge, remUnbound, cancelled);
                    end if;
                    BuddyAllocator.freeFrame (roster);
                    Spinlocks.enterCriticalSection (ownersLock);
                    unlinkHolderMappingLocked (mid, MR, Holder_PID (caller));
                    Spinlocks.exitCriticalSection (ownersLock);
                    Map_Table.Release (rawMap);
                    answer (reply, holdOutcome);
                    return;
                end;
            end if;

            -- T1_Chunk loop: install 512-page chunks (one exclusive P1 per chunk).
            declare
                pace : Interrupt_Windows.Pace := Interrupt_Windows.Start;
                allocFailed : Boolean := False;
                stopped : Boolean := False;
            begin
                loop
                    lockAddressSpace (caller);
                    if MR.Life /= life or else MR.State /= Mapped or else MR.P.Pass /= MO.None then
                        stopped := True;
                        unlockAddressSpace (caller);
                        exit;
                    end if;
                    if MR.P.Installed >= pages then
                        unlockAddressSpace (caller);
                        exit;
                    end if;
                    declare
                        first : constant MO.Page_Total := MR.P.Installed;
                        k : constant MO.Chunk := Natural'Min (MO.Map_Batch_Pages, pages - first);
                        chunkIdx : constant Natural := first / MO.Map_Batch_Pages;
                        va : constant Unsigned_64 :=
                          baseVA + Unsigned_64 (first) * MA.Page_Bytes;
                        p2Phys, p1Phys : Virtmem.PhysAddress;
                        outFirst, outCount : MO.Page_Total;
                    begin
                        p2Phys := ensureP2 (addrtab (caller), MR, va);
                        if p2Phys = 0 then
                            allocFailed := True;
                        else
                            p1Phys := freshPT (MR);
                            if p1Phys = 0 then
                                allocFailed := True;
                            else
                                declare
                                    p1 : Virtmem.P1 with Import, Address => Virtmem.P2Va (p1Phys);
                                    p2 : Virtmem.P2 with Import, Address => Virtmem.P2Va (p2Phys);
                                    p2Idx : constant Virtmem.PageTableIndex :=
                                      Virtmem.getP2Index (Virtmem.VirtAddress (va));
                                begin
                                    for i in 0 .. k - 1 loop
                                        p1 (Virtmem.PageTableIndex (i)) :=
                                          Virtmem.makePTE
                                            (Virtmem.addrToPFN (frameAt (ER, first + i)), pteFlags);
                                    end loop;
                                    setEntry (MR.Roster, chunkIdx, p1Phys);
                                    p2 (p2Idx) :=
                                      Virtmem.makeTablePTE
                                        (Virtmem.addrToPFN (p1Phys));
                                    MO.Install_Chunk (MR.P, k, outFirst, outCount, stopped);
                                end;
                            end if;
                        end if;
                    end;
                    unlockAddressSpace (caller);
                    exit when allocFailed or else stopped;
                    Interrupt_Windows.Point (pace);
                end loop;

                if allocFailed then
                    -- T1_Rollback (W11(e)): unmap ONLY if handle still names this life.
                    declare
                        doRetire : Boolean := False;
                    begin
                        Spinlocks.enterCriticalSection (tableLock (caller));
                        found := Process_Capabilities.Find_Any (proctab (caller).caps, handle);
                        Spinlocks.enterCriticalSection (ER.Lock);
                        if found.OK and then found.Cap.capType = Caps.CAP_MEMORY
                          and then MO.Mapping_Of (found.Cap) = MO.Mapping_Slot (mid)
                          and then MR.Life = life and then MR.State = Mapped
                        then
                            In_Place.Unmap (proctab (caller).caps, found.Handle);
                            MO.Detach (MR.M, Closed => False);
                            doRetire := True;
                        end if;
                        Spinlocks.exitCriticalSection (ER.Lock);
                        Spinlocks.exitCriticalSection (tableLock (caller));
                        if doRetire then
                            retireMapping (mid, life, Holder_PID (caller),
                                           deliverClear => True, deliverMark => False,
                                           target => (For_Reaper => False,
                                                      Pending_Owner => List_Owner_PID (caller)),
                                           deferred => ignoreDef);
                        end if;
                        answer (reply, MA.No_Memory);
                        return;
                    end;
                end if;

                -- T1_Done (W11(c), W11(d)): mark Live if still same life and not
                -- detached/marked; claim leftover PT_Unbound once.
                declare
                    stillLive : Boolean := False;
                    wasMarked, wasDetached, wasRehomed : Boolean := False;
                    leftover : Unsigned_64 := 0;
                begin
                    Spinlocks.enterCriticalSection (ER.Lock);
                    if MR.Life = life and then MR.State = Mapped then
                        MO.Map_Done (MR.M);
                        stillLive := (MR.M.Phase = MO.Live_Mapping);
                        wasMarked := MR.M.Marked;
                        wasDetached := MR.M.Detached;
                    elsif MR.Life = life and then MR.State = Rehomed then
                        wasRehomed := True;
                    end if;
                    Spinlocks.exitCriticalSection (ER.Lock);

                    if stillLive then
                        lockAddressSpace (caller);
                        if MR.Life = life and then MR.State = Mapped then
                            leftover := MR.PT_Unbound;
                            MR.PT_Unbound := 0;
                        end if;
                        unlockAddressSpace (caller);
                        if leftover > 0 then
                            Memory_Accounting.Cancel_Unbound (ptCharge, leftover, cancelled);
                            if not cancelled then
                                raise ProcessException with "Memory mapping leftover cancel failed";
                            end if;
                        end if;
                        answer (reply, MA.Done, baseVA);
                    else
                        -- Concurrent Unmap/Close/Revoke raced during install.
                        -- A Rehomed record has already been detached from its
                        -- object; clear the handle before retiring it so no
                        -- stale mapping slot survives reuse.
                        if wasRehomed then
                            Spinlocks.enterCriticalSection (tableLock (caller));
                            found := Process_Capabilities.Find_Any
                              (proctab (caller).caps, handle);
                            if found.OK and then found.Cap.capType = Caps.CAP_MEMORY
                              and then MO.Mapping_Of (found.Cap) = MO.Mapping_Slot (mid)
                              and then found.Cap.object.ref = Unsigned_64 (id)
                              and then MR.Life = life and then MR.State = Rehomed
                            then
                                In_Place.Unmap (proctab (caller).caps, found.Handle);
                            end if;
                            Spinlocks.exitCriticalSection (tableLock (caller));
                        end if;
                        retireMapping (mid, life, Holder_PID (caller),
                                       deliverClear => wasRehomed or else
                                         (not wasMarked) or else wasDetached,
                                       deliverMark  => (not wasRehomed) and then wasMarked,
                                       target => (For_Reaper => False,
                                                  Pending_Owner => List_Owner_PID (caller)),
                                       deferred => ignoreDef);
                        Drain (caller);
                        answer (reply, MA.Done, baseVA);
                    end if;
                end;
            end;
        end;
    end doMap;

    procedure doUnmap (caller : ProcessID; handle : Unsigned_64;
                       request : Message; reply : out Message) is
        found : Process_Capabilities.Found;
        slotId : MO.Mapping_Slot;
        mid : Mapping_Id := No_Mapping;
        life : Unsigned_32 := 0;
        doRetire : Boolean := False;
        ignoreDef : Boolean := False;
    begin
        if not wellFormed (request, MA.Unmap_Words) then
            answer (reply, MA.Malformed);
            return;
        end if;
        Spinlocks.enterCriticalSection (tableLock (caller));
        found := Process_Capabilities.Find_Any (proctab (caller).caps, handle);
        if not found.OK or else found.Cap.capType /= Caps.CAP_MEMORY then
            Spinlocks.exitCriticalSection (tableLock (caller));
            answer (reply, MA.Not_Memory);
            return;
        end if;
        slotId := MO.Mapping_Of (found.Cap);
        if slotId = MO.No_Mapping_Slot or else Natural (slotId) > Max_Mappings then
            Spinlocks.exitCriticalSection (tableLock (caller));
            answer (reply, MA.Not_Mapped);
            return;
        end if;
        mid := Mapping_Id (slotId);
        declare
            MR : constant Map_Table.Element_Ref := mapRecord (mid);
            objId : constant Object_Id :=
              (if found.Cap.object.ref in 1 .. Max_Objects then
                  Object_Id (found.Cap.object.ref) else No_Object);
            holder : constant Holder_PID := Holder_PID (caller);
            owns : constant Boolean :=
              not Map_Table.Is_Absent (MR)
              and then objId /= No_Object
              and then MR.E.Holder = holder
              and then MR.E.M.Holder = MO.Holder_Id (caller)
              and then MR.E.M.Gen = found.Cap.gen
              and then MR.E.Life /= 0
              and then MR.E.Life =
                Unsigned_32 (Map_Table.Generation_Of (Map_Table.Id (mid))) + 1
              and then (MR.E.State = Rehomed or else MR.E.Object = objId);
        begin
            if owns and then MR.E.State = Mapped then
                declare
                    ER : constant Table.Element_Ref := recordOf (objId);
                begin
                    if not Table.Is_Absent (ER) then
                        Spinlocks.enterCriticalSection (ER.E.Lock);
                        -- W11(a): clear handle slot and Detach in ONE hold!
                        if MR.E.Holder = holder and then MR.E.Object = objId
                          and then MR.E.M.Holder = MO.Holder_Id (caller)
                          and then MR.E.M.Gen = found.Cap.gen
                          and then MR.E.Life /= 0 and then MR.E.State = Mapped
                        then
                            In_Place.Unmap (proctab (caller).caps, found.Handle);
                            life := MR.E.Life;
                            MO.Detach (MR.E.M, Closed => False);
                            doRetire := True;
                        elsif MR.E.Holder = holder
                          and then MR.E.M.Holder = MO.Holder_Id (caller)
                          and then MR.E.M.Gen = found.Cap.gen
                          and then MR.E.Life /= 0 and then MR.E.State = Rehomed
                        then
                            -- Concurrent doRevoke rehomed the mapping before we took ER.E.Lock.
                            In_Place.Unmap (proctab (caller).caps, found.Handle);
                            life := MR.E.Life;
                            doRetire := True;
                        else
                            In_Place.Unmap (proctab (caller).caps, found.Handle);
                        end if;
                        Spinlocks.exitCriticalSection (ER.E.Lock);
                    else
                        In_Place.Unmap (proctab (caller).caps, found.Handle);
                    end if;
                end;
            elsif owns and then MR.E.State = Rehomed then
                In_Place.Unmap (proctab (caller).caps, found.Handle);
                life := MR.E.Life;
                doRetire := True;
            else
                In_Place.Unmap (proctab (caller).caps, found.Handle);
            end if;
        end;
        Spinlocks.exitCriticalSection (tableLock (caller));

        if doRetire then
            retireMapping (mid, life, Holder_PID (caller),
                           deliverClear => True, deliverMark => False,
                           target => (For_Reaper => False,
                                      Pending_Owner => List_Owner_PID (caller)),
                           deferred => ignoreDef);
            Drain (caller);
        end if;
        answer (reply, MA.Done);
    end doUnmap;

    procedure doRevoke (caller : ProcessID; handle : Unsigned_64; cap : Capabilities.Capability;
                        request : Message; reply : out Message) is
        id : Object_Id;
        found : Process_Capabilities.Found;
        revRes : MO.Revoke_Result := MO.Stale;
        beganEnding, release : Boolean := False;
        ignoreDef : Boolean := False;
    begin
        if not wellFormed (request, MA.Revoke_Words) then
            answer (reply, MA.Malformed);
            return;
        end if;
        if cap.object.ref not in 1 .. Max_Objects then
            answer (reply, MA.Ended);
            return;
        end if;
        id := Object_Id (cap.object.ref);
        declare
            ER : constant Table.Element_Ref := recordOf (id);
        begin
            if Table.Is_Absent (ER) then
                answer (reply, MA.Ended);
                return;
            end if;
            Spinlocks.enterCriticalSection (tableLock (caller));
            found := Process_Capabilities.Find_Any (proctab (caller).caps, handle);
            if not found.OK or else found.Cap.capType /= Caps.CAP_MEMORY
              or else found.Cap.object.ref /= Unsigned_64 (id)
            then
                Spinlocks.exitCriticalSection (tableLock (caller));
                answer (reply, MA.Not_Memory);
                return;
            end if;
            Spinlocks.enterCriticalSection (ER.E.Lock);
            if not names (ER.E.all, found.Cap.gen) then
                revRes := MO.Stale;
            else
                In_Place.Revoke (ER.E.Obj, proctab (caller).caps, found.Handle,
                                 revRes, beganEnding);
                if revRes = MO.Revoked then
                    advanced (id);
                    declare
                        ownSlot : constant MO.Mapping_Slot := MO.Mapping_Of (found.Cap);
                        ownMid : Mapping_Id := No_Mapping;
                    begin
                        if not beganEnding and then ownSlot /= MO.No_Mapping_Slot
                          and then Natural (ownSlot) <= Max_Mappings
                        then
                            declare
                                candidate : constant Mapping_Id := Mapping_Id (ownSlot);
                                MR : constant Map_Table.Element_Ref := mapRecord (candidate);
                            begin
                                if not Map_Table.Is_Absent (MR)
                                  and then MR.E.Holder = Holder_PID (caller)
                                  and then MR.E.Object = id
                                  and then MR.E.M.Holder = MO.Holder_Id (caller)
                                  and then MR.E.M.Gen = found.Cap.gen
                                  and then MR.E.Life /= 0
                                  and then MR.E.Life =
                                    Unsigned_32 (Map_Table.Generation_Of
                                      (Map_Table.Id (candidate))) + 1
                                  and then MR.E.State = Mapped
                                then
                                    ownMid := candidate;
                                    MO.Restamp_Own (ER.E.Obj, MR.E.M);
                                end if;
                            end;
                        end if;
                        markAttachedLocked (ER.E.all, ownMid);
                    end;
                    if beganEnding and then ER.E.Obj.Retiring_Marked = 0 then
                        MO.Finish_Ending (ER.E.Obj);
                        MO.Release_Ended (ER.E.Obj, release);
                        if release then
                            ER.E.Phase := Freeing;
                            moveTo (id, ER.E.all, List_Owner_PID (caller), Pending);
                        end if;
                    end if;
                end if;
            end if;
            Spinlocks.exitCriticalSection (ER.E.Lock);
            Spinlocks.exitCriticalSection (tableLock (caller));
        end;

        case revRes is
            when MO.Revoked =>
                retireMarkedOnObject (id,
                                      target => (For_Reaper => False,
                                                 Pending_Owner => List_Owner_PID (caller)),
                                      deferred => ignoreDef);
                Drain (caller);
                answer (reply, MA.Done);
            when MO.Stale =>
                answer (reply, MA.Ended);
            when MO.Rights_Refused =>
                answer (reply, MA.Rights_Refused);
            when MO.Epoch_Exhausted =>
                answer (reply, MA.Epoch_Exhausted);
        end case;
    end doRevoke;

    procedure doAdopt (caller : ProcessID; handle : Unsigned_64; cap : Capabilities.Capability;
                       request : Message; reply : out Message) is
        id : Object_Id;
        pages : MO.Page_Count := 1;
        same, reserved, cancelled : Boolean := False;
        charge : Unsigned_64 := 0;
        rawAdopt : Adopt_Table.Id := 0;
        found : Process_Capabilities.Found;
        adRes : MO.Adopt_Result := MO.Stale;
        outcome : MA.Outcome := MA.Ended;
    begin
        if not wellFormed (request, MA.Adopt_Words) then
            answer (reply, MA.Malformed);
            return;
        end if;
        if cap.object.ref not in 1 .. Max_Objects then
            answer (reply, MA.Ended);
            return;
        end if;
        id := Object_Id (cap.object.ref);
        declare
            ER : constant Table.Element_Ref := recordOf (id);
        begin
            if Table.Is_Absent (ER) then
                answer (reply, MA.Ended);
                return;
            end if;
            Spinlocks.enterCriticalSection (ER.E.Lock);
            same := names (ER.E.all, cap.gen);
            if same then
                if ER.E.Pinned then
                    Spinlocks.exitCriticalSection (ER.E.Lock);
                    answer (reply, MA.Rights_Refused);
                    return;
                end if;
                pages := ER.E.Obj.Pages;
            end if;
            Spinlocks.exitCriticalSection (ER.E.Lock);
        end;
        if not same then
            answer (reply, MA.Ended);
            return;
        end if;

        Memory_Accounting.Reserve
          (proctab (caller).memoryAccount, Process_Memory_Budget.Ordinary,
           Unsigned_64 (pages), charge, reserved);
        if not reserved then
            answer (reply, MA.Quota);
            return;
        end if;
        Adopt_Table.Allocate (rawAdopt);
        if rawAdopt = 0 then
            Memory_Accounting.Cancel_Unbound (charge, Unsigned_64 (pages), cancelled);
            answer (reply, MA.No_Memory);
            return;
        end if;

        declare
            ER : Kernel_Object renames recordOf (id).E.all;
            AR : Kernel_Adoption renames adoptRecord (Adoption_Id (rawAdopt)).E.all;
        begin
            Spinlocks.enterCriticalSection (tableLock (caller));
            found := Process_Capabilities.Find_Any (proctab (caller).caps, handle);
            if not found.OK or else found.Cap.capType /= Caps.CAP_MEMORY
              or else found.Cap.object.ref /= Unsigned_64 (id)
            then
                outcome := MA.Not_Memory;
            else
                Spinlocks.enterCriticalSection (ER.Lock);
                if not names (ER, found.Cap.gen) then
                    outcome := MA.Ended;
                else
                    MO.Adopt (ER.Obj, found.Cap.gen,
                              Already  => MO.Adopted_Pages (found.Cap) > 0,
                              Reserved => True,
                              Result   => adRes);
                    case adRes is
                        when MO.Adopted =>
                            In_Place.Adopt (proctab (caller).caps, found.Handle, ER.Obj.Pages);
                            AR.Holder := caller;
                            AR.Payer := caller;
                            AR.Handle_Word := handle;
                            AR.Charge := charge;
                            AR.Pages := ER.Obj.Pages;
                            AR.Pending_Free := False;
                            Spinlocks.enterCriticalSection (ownersLock);
                            linkAdoptionLocked (Adoption_Id (rawAdopt), AR, holderAdoptions (caller));
                            adoptedChargedCount (caller) := adoptedChargedCount (caller) + 1;
                            Spinlocks.exitCriticalSection (ownersLock);
                            outcome := MA.Done;
                        when MO.Already_Adopted =>
                            outcome := MA.Already_Adopted;
                        when MO.Stale =>
                            outcome := MA.Ended;
                        when MO.Not_Reserved =>
                            outcome := MA.Quota;
                    end case;
                end if;
                Spinlocks.exitCriticalSection (ER.Lock);
            end if;
            Spinlocks.exitCriticalSection (tableLock (caller));
        end;

        if outcome /= MA.Done then
            Adopt_Table.Release (rawAdopt);
            Memory_Accounting.Cancel_Unbound (charge, Unsigned_64 (pages), cancelled);
        end if;
        answer (reply, outcome);
    end doAdopt;

    procedure doUnadopt (caller : ProcessID; handle : Unsigned_64;
                         request : Message; reply : out Message) is
        found : Process_Capabilities.Found;
        aid : Adoption_Id := No_Adoption;
        charge : Unsigned_64 := 0;
        pages : MO.Page_Count := 1;
        payer : ProcessID := NO_PROCESS;
        uRes : MO.Close_Result;
        beganEnding, endedRelease : Boolean := False;
        objId : Object_Id := No_Object;
        cancelled : Boolean;
        ignoreDef : Boolean := False;
    begin
        if not wellFormed (request, MA.Unadopt_Words) then
            answer (reply, MA.Malformed);
            return;
        end if;
        Spinlocks.enterCriticalSection (tableLock (caller));
        found := Process_Capabilities.Find_Any (proctab (caller).caps, handle);
        if not found.OK or else found.Cap.capType /= Caps.CAP_MEMORY then
            Spinlocks.exitCriticalSection (tableLock (caller));
            answer (reply, MA.Not_Memory);
            return;
        end if;
        if MO.Adopted_Pages (found.Cap) = 0 then
            Spinlocks.exitCriticalSection (tableLock (caller));
            answer (reply, MA.Not_Adopted);
            return;
        end if;
        In_Place.Unadopt (proctab (caller).caps, found.Handle);
        Spinlocks.enterCriticalSection (ownersLock);
        aid := findAdoptionLocked (caller, handle);
        if aid /= No_Adoption then
            declare
                A : Kernel_Adoption renames adoptRecord (aid).E.all;
            begin
                unlinkAdoptionLocked (aid, A, holderAdoptions (caller));
                charge := A.Charge;
                pages := A.Pages;
                payer := A.Payer;
                A.Charge := 0;
                A.Holder := NO_PROCESS;
                A.Payer := NO_PROCESS;
                if payer /= NO_PROCESS and then adoptedChargedCount (payer) > 0 then
                    adoptedChargedCount (payer) := adoptedChargedCount (payer) - 1;
                end if;
            end;
        end if;
        Spinlocks.exitCriticalSection (ownersLock);

        if found.Cap.object.ref in 1 .. Max_Objects then
            objId := Object_Id (found.Cap.object.ref);
            declare
                ER : constant Table.Element_Ref := recordOf (objId);
            begin
                if not Table.Is_Absent (ER) then
                    Spinlocks.enterCriticalSection (ER.E.Lock);
                    if names (ER.E.all, found.Cap.gen) then
                        MO.Unadopt (ER.E.Obj, found.Cap.gen, uRes);
                        beganEnding := uRes.Began_Ending;
                        if beganEnding then
                            advanced (objId);
                            markAttachedLocked (ER.E.all, No_Mapping);
                            if ER.E.Obj.Retiring_Marked = 0 then
                                MO.Finish_Ending (ER.E.Obj);
                                MO.Release_Ended (ER.E.Obj, endedRelease);
                                if endedRelease then
                                    ER.E.Phase := Freeing;
                                    moveTo (objId, ER.E.all, List_Owner_PID (caller), Pending);
                                end if;
                            end if;
                        end if;
                    end if;
                    Spinlocks.exitCriticalSection (ER.E.Lock);
                end if;
            end;
        end if;
        Spinlocks.exitCriticalSection (tableLock (caller));

        if aid /= No_Adoption then
            if charge /= 0 then
                Memory_Accounting.Cancel_Unbound (charge, Unsigned_64 (pages), cancelled);
                if not cancelled then
                    raise ProcessException with "Memory object unadopt refund failed";
                end if;
            end if;
            Adopt_Table.Release (Adopt_Table.Id (aid));
        end if;
        if beganEnding and then objId /= No_Object then
            retireMarkedOnObject (objId,
                                  target => (For_Reaper => False,
                                             Pending_Owner => List_Owner_PID (caller)),
                                  deferred => ignoreDef);
        end if;
        Drain (caller);
        answer (reply, MA.Done);
    end doUnadopt;

    procedure Call (caller : ProcessID; handle : Unsigned_64; cap : Capabilities.Capability;
                    request : Message; reply : out Message)
    is
        label : constant Unsigned_64 := Unsigned_64 (request.tag.label);
    begin
        case label is
            when MA.Describe_Label => doDescribe (caller, cap, request, reply);
            when MA.Map_Label      => doMap (caller, handle, cap, request, reply);
            when MA.Unmap_Label    => doUnmap (caller, handle, request, reply);
            when MA.Revoke_Label   => doRevoke (caller, handle, cap, request, reply);
            when MA.Adopt_Label    => doAdopt (caller, handle, cap, request, reply);
            when MA.Unadopt_Label  => doUnadopt (caller, handle, request, reply);
            when others            => answer (reply, MA.Unknown_Operation);
        end case;
    end Call;

    ---------------------------------------------------------------------------
    -- Copy / Move hooks (under tableLock(s))
    ---------------------------------------------------------------------------
    procedure Copy_Counted_Locked (cap : Capabilities.Capability) is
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
            Spinlocks.enterCriticalSection (R.E.Lock);
            if names (R.E.all, cap.gen) then
                MO.Copy_Counted (R.E.Obj, cap.gen, cap.rights (Caps.RIGHT_WRITE));
            end if;
            Spinlocks.exitCriticalSection (R.E.Lock);
        end;
    end Copy_Counted_Locked;

    procedure Moved_Locked (fromPid, toPid : ProcessID;
                            oldHandle, newHandle : Unsigned_64;
                            cap : Capabilities.Capability) is
        aid : Adoption_Id;
    begin
        if cap.capType /= Caps.CAP_MEMORY or else MO.Adopted_Pages (cap) = 0 then
            return;
        end if;
        Spinlocks.enterCriticalSection (ownersLock);
        aid := findAdoptionLocked (fromPid, oldHandle);
        if aid /= No_Adoption then
            declare
                A : Kernel_Adoption renames adoptRecord (aid).E.all;
            begin
                unlinkAdoptionLocked (aid, A, holderAdoptions (fromPid));
                A.Holder := toPid;
                A.Handle_Word := newHandle;
                linkAdoptionLocked (aid, A, holderAdoptions (toPid));
            end;
        end if;
        Spinlocks.exitCriticalSection (ownersLock);
    end Moved_Locked;

    ---------------------------------------------------------------------------
    -- Close and exit
    ---------------------------------------------------------------------------
    procedure Closed_Locked (pid : ProcessID; handle : Unsigned_64;
                             cap : Capabilities.Capability) is
        mSlot : constant MO.Mapping_Slot := MO.Mapping_Of (cap);
        aid : Adoption_Id;
    begin
        if cap.capType /= Caps.CAP_MEMORY then
            return;
        end if;

        -- Queue adoption charge refund if adopted.
        if MO.Adopted_Pages (cap) > 0 then
            Spinlocks.enterCriticalSection (ownersLock);
            aid := findAdoptionLocked (pid, handle);
            if aid /= No_Adoption then
                declare
                    A : Kernel_Adoption renames adoptRecord (aid).E.all;
                begin
                    unlinkAdoptionLocked (aid, A, holderAdoptions (pid));
                    A.Pending_Free := True;
                    linkAdoptionLocked (aid, A, pendingRefundAdoptions (pid));
                end;
            end if;
            Spinlocks.exitCriticalSection (ownersLock);
        end if;

        -- Detach any mapping bound to this handle.
        if mSlot /= MO.No_Mapping_Slot and then Natural (mSlot) <= Max_Mappings then
            declare
                mid : constant Mapping_Id := Mapping_Id (mSlot);
                MR : constant Map_Table.Element_Ref := mapRecord (mid);
                objId : constant Object_Id :=
                  (if cap.object.ref in 1 .. Max_Objects then
                      Object_Id (cap.object.ref) else No_Object);
            begin
                if not Map_Table.Is_Absent (MR)
                  and then MR.E.Holder = Holder_PID (pid)
                  and then MR.E.M.Holder = MO.Holder_Id (pid)
                  and then MR.E.M.Gen = cap.gen
                  and then MR.E.Life /= 0
                  and then MR.E.Life =
                    Unsigned_32 (Map_Table.Generation_Of (Map_Table.Id (mid))) + 1
                  and then (MR.E.State = Rehomed
                            or else (objId /= No_Object and then MR.E.Object = objId))
                then
                    if MR.E.State = Mapped and then objId /= No_Object then
                        declare
                            ER : constant Table.Element_Ref := recordOf (objId);
                        begin
                            if not Table.Is_Absent (ER) then
                                Spinlocks.enterCriticalSection (ER.E.Lock);
                                if MR.E.Holder = Holder_PID (pid)
                                  and then MR.E.Object = objId
                                  and then MR.E.M.Holder = MO.Holder_Id (pid)
                                  and then MR.E.M.Gen = cap.gen
                                  and then MR.E.Life /= 0
                                  and then MR.E.State = Mapped
                                then
                                    MO.Detach (MR.E.M, Closed => True);
                                end if;
                                Spinlocks.exitCriticalSection (ER.E.Lock);
                            end if;
                        end;
                    end if;
                    Spinlocks.enterCriticalSection (ownersLock);
                    MR.E.Detached_Pending := True;
                    Spinlocks.exitCriticalSection (ownersLock);
                end if;
            end;
        end if;

        if cap.object.ref not in 1 .. Max_Objects then
            return;
        end if;
        declare
            id : constant Object_Id := Object_Id (cap.object.ref);
            R : constant Table.Element_Ref := recordOf (id);
            result : MO.Close_Result;
            ended, release : Boolean := False;
        begin
            if Table.Is_Absent (R) then
                return;
            end if;
            Spinlocks.enterCriticalSection (R.E.Lock);
            if names (R.E.all, cap.gen) then
                MO.Close (R.E.Obj, cap.gen, cap.rights (Caps.RIGHT_WRITE),
                          MO.Adopted_Pages (cap) > 0, result);
                release := result.Release;
                if result.Began_Ending then
                    advanced (id);
                    markAttachedLocked (R.E.all, No_Mapping);
                    if not result.Release and then R.E.Obj.Retiring_Marked = 0 then
                        MO.Finish_Ending (R.E.Obj);
                        MO.Release_Ended (R.E.Obj, ended);
                        release := ended;
                    end if;
                end if;
                if release then
                    R.E.Phase := Freeing;
                    moveTo (id, R.E.all, List_Owner_PID (pid), Pending);
                elsif result.Began_Ending and then R.E.Obj.Retiring_Marked > 0 then
                    moveTo (id, R.E.all, List_Owner_PID (pid), Ending_Swap);
                end if;
            end if;
            Spinlocks.exitCriticalSection (R.E.Lock);
        end;
    end Closed_Locked;

    function claim (owner : List_Owner_PID; L : Listed) return Object_Id is
        id : Object_Id;
        claimed : Boolean := False;
    begin
        loop
            id := headOf (owner, L);
            exit when id = No_Object;
            declare
                R : constant Table.Element_Ref := recordOf (id);
                E : Kernel_Object renames R.E.all;
            begin
                if Table.Is_Absent (R) then
                    goto Again;
                end if;
                Spinlocks.enterCriticalSection (E.Lock);
                Spinlocks.enterCriticalSection (ownersLock);
                if E.List = L and then E.Owner = owner then
                    unlinkLocked (E);
                    linkLocked (id, E, owner, Running);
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

    procedure drainCounting (owner : List_Owner_PID; freed : in out Natural) is
        id : Object_Id;
    begin
        if owner = Reaper_Owner then
            return;
        end if;
        loop
            id := claim (owner, Pending);
            exit when id = No_Object;
            finish (id, freed);
        end loop;
    end drainCounting;

    procedure drainEndingSwaps (owner : List_Owner_PID; target : Reclaim_Target;
                                deferred : in out Boolean) is
        id : Object_Id;
    begin
        loop
            Spinlocks.enterCriticalSection (ownersLock);
            id := heads (owner, Ending_Swap);
            if id /= No_Object then
                unlinkLocked (recordOf (id).E.all);
            end if;
            Spinlocks.exitCriticalSection (ownersLock);
            exit when id = No_Object;
            retireMarkedOnObject (id, target => target, deferred => deferred);
        end loop;
    end drainEndingSwaps;

    procedure Drain (pid : ProcessID) is
        ignoreFreed : Natural := 0;
        ignoreDef : Boolean := False;
        localTarget : constant Reclaim_Target :=
          (For_Reaper => False, Pending_Owner => List_Owner_PID (pid));
    begin
        if pid = NO_PROCESS then
            return;
        end if;
        drainDetachedMappings (Holder_PID (pid), target => localTarget, deferred => ignoreDef);
        drainEndingSwaps (List_Owner_PID (pid), target => localTarget, deferred => ignoreDef);
        drainPendingAdoptions (pid);
        drainCounting (List_Owner_PID (pid), ignoreFreed);
    end Drain;

    resumedLine : constant String := "memory objects: exit resumed an in-flight ";

    function framesHeld return Natural is
        total : Natural := 0;
    begin
        for i in 1 .. Table.High_Water loop
            declare
                R : constant Table.Element_Ref := Table.Lookup (i);
            begin
                if not Table.Is_Absent (R) then
                    total := total + (if R.E.Pinned then 0 else R.E.Built)
                             + R.E.Leaves + (if R.E.Index /= 0 then 1 else 0);
                end if;
            end;
        end loop;
        return total;
    end framesHeld;

    ---------------------------------------------------------------------------
    -- The reaper
    ---------------------------------------------------------------------------
    procedure toReaper (exiting : Valid_Exiting_PID; id : Object_Id;
                        deferred : in out Boolean) is
        E : Kernel_Object renames recordOf (id).E.all;
        Is_Pinned : Boolean;
        Ignore_Freed : Natural := 0;
    begin
        Spinlocks.enterCriticalSection (E.Lock);
        Is_Pinned := E.Pinned;
        if Is_Pinned then
            MO.Note_Exit_Accounting
              (O        => E.Obj,
               Creator  => MO.Creator_Id (E.Creator),
               Exiting  => MO.Valid_Exiting_Id (exiting),
               Mode     => MO.Sync_Freeing,
               Deferred => deferred);
            Spinlocks.exitCriticalSection (E.Lock);
            --  Pinned (DMA-wrapping) objects must release every frame pin
            --  synchronously before DMA retirement frees the underlying block.
            finish (id, Ignore_Freed);
            return;
        end if;
        MO.Note_Exit_Accounting
          (O        => E.Obj,
           Creator  => MO.Creator_Id (E.Creator),
           Exiting  => MO.Valid_Exiting_Id (exiting),
           Mode     => MO.Async_Reaper,
           Deferred => deferred);
        moveTo (id, E, Reaper_Owner, Pending);
        Spinlocks.exitCriticalSection (E.Lock);
        if reaperQueued = 0 then
            reaperFreeBefore := BuddyAllocator.getFreeFrames;
            reaperFreed := 0;
        end if;
        reaperQueued := reaperQueued + 1;
    end toReaper;

    procedure pendingToReaper (exiting : Valid_Exiting_PID; deferred : in out Boolean) is
        id : Object_Id;
        owner : constant List_Owner_PID := List_Owner_PID (exiting);
    begin
        loop
            id := claim (owner, Pending);
            exit when id = No_Object;
            toReaper (exiting, id, deferred);
        end loop;
    end pendingToReaper;

    function Reap_Pending return Boolean is (reaperQueued > 0);

    function Pinned_Active (pid : ProcessID) return Boolean is
        active : Boolean;
    begin
        if pid = NO_PROCESS then
            return False;
        end if;
        Spinlocks.enterCriticalSection (ownersLock);
        active := pinnedActive (Creator_PID (pid)) > 0;
        Spinlocks.exitCriticalSection (ownersLock);
        return active;
    end Pinned_Active;

    procedure Reap_Chunk is
        id : Object_Id := headOf (Reaper_Owner, Running);
        done : Boolean;
    begin
        if id = No_Object then
            id := claim (Reaper_Owner, Pending);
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

    procedure createdExit (exiting : Valid_Exiting_PID; id : Object_Id; E : in out Kernel_Object;
                           deferred : in out Boolean) is
        owner : constant List_Owner_PID := List_Owner_PID (exiting);
        began, ended : Boolean := False;
        release, isPinned : Boolean := False;
        ignoreFreed : Natural := 0;
    begin
        Spinlocks.enterCriticalSection (E.Lock);
        if E.List = Created and then E.Owner = owner then
            isPinned := E.Pinned;
            Spinlocks.enterCriticalSection (ownersLock);
            unlinkLocked (E);
            Spinlocks.exitCriticalSection (ownersLock);
            MO.Creator_Exit (E.Obj, began);
            if began then
                advanced (id);
                markAttachedLocked (E, No_Mapping);
                if E.Obj.Retiring_Marked = 0 then
                    MO.Finish_Ending (E.Obj);
                    MO.Release_Ended (E.Obj, ended);
                    release := ended;
                end if;
            end if;
            if release then
                E.Phase := Freeing;
                moveTo (id, E, owner, Running);
            end if;
            -- MO-9: record deferred accounting statically under E.Lock for
            -- every creator-exit outcome (Not_Freeing / Sync_Freeing / Async_Reaper).
            MO.Note_Exit_Accounting
              (O        => E.Obj,
               Creator  => MO.Creator_Id (E.Creator),
               Exiting  => MO.Valid_Exiting_Id (exiting),
               Mode     => (if not release then MO.Not_Freeing
                            elsif isPinned then MO.Sync_Freeing
                            else MO.Async_Reaper),
               Deferred => deferred);
        end if;
        Spinlocks.exitCriticalSection (E.Lock);
        if began and then not release then
            -- Swap-retire any peers' attached mappings; for pinned (DMA)
            -- objects finish synchronously so pins are gone before DMA teardown.
            if isPinned then
                retireMarkedOnObject (id,
                                      target => (For_Reaper => False, Pending_Owner => owner),
                                      deferred => deferred);
                drainCounting (owner, ignoreFreed);
            else
                retireMarkedOnObject (id,
                                      target => (For_Reaper => True, Exiting => exiting),
                                      deferred => deferred);
            end if;
        elsif release then
            if isPinned then
                finish (id, ignoreFreed);
            else
                toReaper (exiting, id, deferred);
            end if;
        end if;
    end createdExit;

    procedure Release_Held (pid : ProcessID; deferred : out Boolean) is
        use type Tables.Slot_Count;
        Chunk : constant := 16;
        id : Object_Id;
        cursor : Tables.Slot_Count := 0;
        high : Tables.Slot_Count;
        closed : Natural;
        item, removed : Caps.Capability;
        handleWord, word : Unsigned_64;
    begin
        deferred := False;
        if pid = NO_PROCESS then
            return;
        end if;
        declare
            exiting : constant Valid_Exiting_PID := Exiting_PID (pid);
            owner   : constant List_Owner_PID := List_Owner_PID (pid);
            holder  : constant Holder_PID := Holder_PID (pid);
            reaperTarget : constant Reclaim_Target :=
              (For_Reaper => True, Exiting => exiting);
        begin
        -- (1) In-flight Building or Freeing object records to the reaper.
        loop
            id := headOf (owner, Running);
            if id = No_Object then
                id := claim (owner, Pending);
            end if;
            exit when id = No_Object;
            declare
                E : Kernel_Object renames recordOf (id).E.all;
                wasBuilding : Boolean;
            begin
                Spinlocks.enterCriticalSection (E.Lock);
                wasBuilding := E.Phase = Building;
                if wasBuilding then
                    abandonLocked (id, E, owner);
                end if;
                Spinlocks.exitCriticalSection (E.Lock);
                TextIO.println (resumedLine & (if wasBuilding then "create" else "release"));
            end;
            toReaper (exiting, id, deferred);
        end loop;

        -- (2) Close every CAP_MEMORY handle in pid's table.
        loop
            closed := 0;
            Spinlocks.enterCriticalSection (tableLock (pid));
            high := Tables.High_Water (proctab (pid).caps);
            while cursor < high and then closed < Chunk loop
                if Tables.Is_Live_At (proctab (pid).caps, cursor) then
                    item := Tables.Item_At (proctab (pid).caps, cursor);
                    if item.capType = Caps.CAP_MEMORY then
                        handleWord :=
                          Tables.To_Word (Tables.Handle_At (proctab (pid).caps, cursor));
                        Process_Capabilities.Close
                          (proctab (pid).caps, handleWord, removed, word);
                        if word = 0 then
                            Closed_Locked (pid, handleWord, removed);
                        end if;
                        closed := closed + 1;
                    end if;
                end if;
                cursor := cursor + 1;
            end loop;
            Spinlocks.exitCriticalSection (tableLock (pid));
            drainEndingSwaps (owner, target => reaperTarget, deferred => deferred);
            pendingToReaper (exiting, deferred);
            exit when cursor >= high;
        end loop;

        -- (2m) Takeover every mapping on holderMappings (holder) BEFORE
        -- Tables.Release_All, Memory_Accounting.Close, and deleteP4 (W12).
        loop
            declare
                mid : Mapping_Id := No_Mapping;
                st : Map_Rec_State := Free;
                life : Unsigned_32 := 0;
                objId : Object_Id := No_Object;
            begin
                Spinlocks.enterCriticalSection (ownersLock);
                mid := holderMappings (holder);
                if mid /= No_Mapping then
                    declare
                        M : Kernel_Mapping renames mapRecord (mid).E.all;
                    begin
                        st := M.State;
                        life := M.Life;
                        objId := M.Object;
                    end;
                end if;
                Spinlocks.exitCriticalSection (ownersLock);
                exit when mid = No_Mapping;

                if st = Preparing then
                    declare
                        MR : Kernel_Mapping renames mapRecord (mid).E.all;
                        roster : Virtmem.PhysAddress;
                        ptCharge, ptUnbound : Unsigned_64;
                        cancelled : Boolean;
                    begin
                        lockAddressSpace (pid);
                        roster := MR.Roster;
                        ptCharge := MR.PT_Charge;
                        ptUnbound := MR.PT_Unbound;
                        MR.Roster := 0;
                        MR.PT_Unbound := 0;
                        MR.State := Free;
                        MR.Life := 0;
                        Grant_Windows.Release_Run (holderWindows (holder), MR.First_Win, MR.Win_Count);
                        unlockAddressSpace (pid);
                        if ptUnbound > 0 then
                            Memory_Accounting.Cancel_Unbound (ptCharge, ptUnbound, cancelled);
                        end if;
                        if roster /= 0 then
                            BuddyAllocator.freeFrame (roster);
                        end if;
                        Spinlocks.enterCriticalSection (ownersLock);
                        unlinkHolderMappingLocked (mid, MR, holder);
                        Spinlocks.exitCriticalSection (ownersLock);
                        Map_Table.Release (Map_Table.Id (mid));
                    end;
                elsif st in Mapped | Rehomed then
                    if st = Mapped and then objId /= No_Object then
                        declare
                            ER : constant Table.Element_Ref := recordOf (objId);
                            MR : Kernel_Mapping renames mapRecord (mid).E.all;
                        begin
                            if not Table.Is_Absent (ER) then
                                Spinlocks.enterCriticalSection (ER.E.Lock);
                                if MR.State = Mapped then
                                    MO.Detach (MR.M, Closed => True);
                                end if;
                                Spinlocks.exitCriticalSection (ER.E.Lock);
                            end if;
                        end;
                    end if;
                    retireMapping (mid, life, holder,
                                   deliverClear => True, deliverMark => False,
                                   target => reaperTarget,
                                   deferred => deferred);
                else
                    -- Free / Cleaning already handled; unlink defensively.
                    declare
                        MR : Kernel_Mapping renames mapRecord (mid).E.all;
                    begin
                        Spinlocks.enterCriticalSection (ownersLock);
                        unlinkHolderMappingLocked (mid, MR, holder);
                        Spinlocks.exitCriticalSection (ownersLock);
                    end;
                end if;
            end;
        end loop;

        -- Refund all pending adoption charges of pid (and any stray live ones).
        drainPendingAdoptions (pid);
        loop
            declare
                aid : Adoption_Id;
            begin
                Spinlocks.enterCriticalSection (ownersLock);
                aid := holderAdoptions (pid);
                if aid /= No_Adoption then
                    declare
                        A : Kernel_Adoption renames adoptRecord (aid).E.all;
                    begin
                        unlinkAdoptionLocked (aid, A, holderAdoptions (pid));
                        linkAdoptionLocked (aid, A, pendingRefundAdoptions (pid));
                    end;
                end if;
                Spinlocks.exitCriticalSection (ownersLock);
                exit when aid = No_Adoption;
            end;
        end loop;
        drainPendingAdoptions (pid);

        -- (3) Creator exit for every object on pid's Created list (MO-6).
        loop
            id := headOf (owner, Created);
            exit when id = No_Object;
            declare
                R : constant Table.Element_Ref := recordOf (id);
            begin
                if not Table.Is_Absent (R) then
                    createdExit (exiting, id, R.E.all, deferred);
                end if;
            end;
        end loop;

        -- Verify no window or creation leak.
        lockAddressSpace (pid);
        if not Grant_Windows.Is_Empty (holderWindows (holder)) then
            TextIO.println ("TEARDOWN-CHARGE-LEAK: pid" & pid'Image & " memory mapping windows");
            holderWindows (holder) := Grant_Windows.Empty;
        end if;
        unlockAddressSpace (pid);

        Spinlocks.enterCriticalSection (ownersLock);
        if adoptedChargedCount (pid) > 0 then
            deferred := True;
        end if;
        if createdCount (owner) /= 0 then
            TextIO.println ("TEARDOWN-CHARGE-LEAK: pid" & pid'Image & " memory objects"
                            & createdCount (owner)'Image);
            createdCount (owner) := 0;
        end if;
        Spinlocks.exitCriticalSection (ownersLock);
        end;
    end Release_Held;

    procedure Membrane_Info
      (cap              : Capabilities.Capability;
       live             : out Boolean;
       owner_domain     : out Trust_Domains.Domain_Slot;
       owner_epoch      : out Trust_Domains.Domain_Epoch;
       sealed_export_ro : out Boolean)
    is
        id : constant Object_Id :=
          (if cap.object.ref <= Unsigned_64 (Object_Id'Last)
           then Object_Id (cap.object.ref) else No_Object);
    begin
        live := False;
        owner_domain := Trust_Domains.System_Domain_Slot;
        owner_epoch := 1;
        sealed_export_ro := False;
        if cap.capType /= Caps.CAP_MEMORY or else id = No_Object then
            return;
        end if;
        declare
            R : constant Table.Element_Ref := recordOf (id);
        begin
            if Table.Is_Absent (R) then
                return;
            end if;
            Spinlocks.enterCriticalSection (R.E.Lock);
            if R.E.Phase = Active and then MO.Current (R.E.Obj, cap.gen) then
                live := True;
                owner_domain := R.E.Owner_Domain;
                owner_epoch := R.E.Owner_Epoch;
                sealed_export_ro := R.E.Obj.Sealed;
            end if;
            Spinlocks.exitCriticalSection (R.E.Lock);
        end;
    end Membrane_Info;

    procedure End_Domain_Objects
      (caller   : ProcessID;
       affected : Trust_Domains.Subtree_Mask)
    is
        owner          : constant List_Owner_PID := List_Owner_PID (caller);
        ignoreDeferred : Boolean := False;
        ignoreFreed    : Natural := 0;
    begin
        for id in Object_Id range 1 .. Max_Objects loop
            declare
                R : constant Table.Element_Ref := recordOf (id);
            begin
                if not Table.Is_Absent (R) then
                    declare
                        E       : Kernel_Object renames R.E.all;
                        began   : Boolean := False;
                        ended   : Boolean := False;
                        release : Boolean := False;
                    begin
                        Spinlocks.enterCriticalSection (E.Lock);
                        if E.Phase = Active and then affected (E.Owner_Domain) then
                            MO.End_For_Domain_Teardown (E.Obj, began);
                            if began then
                                advanced (id);
                                markAttachedLocked (E, No_Mapping);
                                if E.Obj.Retiring_Marked = 0 then
                                    MO.Finish_Ending (E.Obj);
                                    MO.Release_Ended (E.Obj, ended);
                                    release := ended;
                                end if;
                                if release then
                                    Spinlocks.enterCriticalSection (ownersLock);
                                    if E.List /= No_List then
                                        unlinkLocked (E);
                                    end if;
                                    E.Phase := Freeing;
                                    linkLocked (id, E, owner, Running);
                                    Spinlocks.exitCriticalSection (ownersLock);
                                end if;
                            end if;
                        end if;
                        Spinlocks.exitCriticalSection (E.Lock);

                        if began and then not release then
                            retireMarkedOnObject
                              (id,
                               target   => (For_Reaper => False, Pending_Owner => owner),
                               deferred => ignoreDeferred);
                            drainCounting (owner, ignoreFreed);
                        elsif release then
                            finish (id, ignoreFreed);
                        end if;
                    end;
                end if;
            end;
        end loop;
    end End_Domain_Objects;

    type Created_Count_Array is array (List_Owner_PID) of Natural;
    type Pinned_Active_Array is array (Creator_PID) of Natural;
    type Holder_Windows_Array is array (Holder_PID) of Grant_Windows.Window_Set;
    type Holder_Mappings_Array is array (Holder_PID) of Mapping_Id;
    type Holder_Adoptions_Array is array (ProcessID) of Adoption_Id;
    type Adopted_Charged_Array is array (ProcessID) of Natural;

    type Mem_Obj_Extra_Wire is record
        W_Zero_Frame        : Unsigned_64;
        W_Heads             : List_Heads;
        W_Created_Count     : Created_Count_Array;
        W_Pinned_Active     : Pinned_Active_Array;
        W_Holder_Windows    : Holder_Windows_Array;
        W_Holder_Mappings   : Holder_Mappings_Array;
        W_Holder_Adoptions  : Holder_Adoptions_Array;
        W_Pending_Refunds   : Holder_Adoptions_Array;
        W_Adopted_Charged   : Adopted_Charged_Array;
    end record;

    ---------------------------------------------------------------------------
    -- Copy_Out: copy bytes from a caller's readable Live CAP_MEMORY handle
    -- into a contiguous kernel buffer (used by Kernel_Upgrade.Call Stage).
    ---------------------------------------------------------------------------
    procedure Copy_Out
      (Caller : ProcessID;
       Handle : Unsigned_64;
       Dest   : System.Address;
       Bytes  : Unsigned_64;
       OK     : out Boolean)
    is
        Found  : Process_Capabilities.Found;
        Copied : Unsigned_64 := 0;
        Page   : Natural := 0;
    begin
        OK := False;
        if Dest = System.Null_Address or else Bytes = 0 then
            return;
        end if;

        Spinlocks.enterCriticalSection (tableLock (Caller));
        Found := Process_Capabilities.Find_Any (proctab (Caller).caps, Handle);
        Spinlocks.exitCriticalSection (tableLock (Caller));

        if not Found.OK
          or else Found.Cap.capType /= Caps.CAP_MEMORY
          or else not Found.Cap.rights (Caps.RIGHT_READ)
          or else Found.Cap.object.ref not in 1 .. Max_Objects
        then
            return;
        end if;

        declare
            R : constant Table.Element_Ref := slot (Found.Cap.object.ref);
        begin
            if Table.Is_Absent (R) then
                return;
            end if;
            Spinlocks.enterCriticalSection (R.E.Lock);
            if names (R.E.all, Found.Cap.gen)
              and then R.E.Obj.State = MO.Live
              and then Bytes <= Unsigned_64 (R.E.Built) * Unsigned_64 (Virtmem.PAGE_SIZE)
            then
                while Copied < Bytes loop
                    declare
                        Take     : constant Unsigned_64 :=
                          Unsigned_64'Min (Unsigned_64 (Virtmem.PAGE_SIZE), Bytes - Copied);
                        Src_Phys : constant Virtmem.PhysAddress := frameAt (R.E.all, Page);
                        Where    : System.Address;
                    begin
                        Kernel_Window.Open
                          (Process_Frames.Make (Unsigned_64 (Src_Phys)), Where);
                        Util.memCopy
                          (dest => Dest + Storage_Offset (Copied),
                           src  => Where,
                           len  => Storage_Count (Take));
                        Kernel_Window.Close;
                        Copied := Copied + Take;
                        Page   := Page + 1;
                    end;
                end loop;
                OK := True;
            end if;
            Spinlocks.exitCriticalSection (R.E.Lock);
        end;
    end Copy_Out;

    function Round_Up_8 (N : Unsigned_64) return Unsigned_64 is
      (((N + 7) / 8) * 8);

    function Hot_Swap_State_Bytes return Unsigned_64 is
      (Round_Up_8 (Table.Hot_Swap_State_Bytes) +
       Round_Up_8 (Map_Table.Hot_Swap_State_Bytes) +
       Round_Up_8 (Adopt_Table.Hot_Swap_State_Bytes) +
       Round_Up_8 (Unsigned_64 (Mem_Obj_Extra_Wire'Size / System.Storage_Unit)));

    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64)
    is
        Need   : constant Unsigned_64 := Hot_Swap_State_Bytes;
        Off_1  : constant Unsigned_64 := Round_Up_8 (Table.Hot_Swap_State_Bytes);
        Off_2  : constant Unsigned_64 := Off_1 + Round_Up_8 (Map_Table.Hot_Swap_State_Bytes);
        Off_3  : constant Unsigned_64 := Off_2 + Round_Up_8 (Adopt_Table.Hot_Swap_State_Bytes);
        W1, W2, W3 : Unsigned_64 := 0;
    begin
        Written := 0;
        if Dest = System.Null_Address or else Max_Bytes < Need then
            return;
        end if;
        Table.Export_Hot_Swap_State (Dest, Off_1, W1);
        Map_Table.Export_Hot_Swap_State (Dest + Storage_Offset (Off_1), Off_2 - Off_1, W2);
        Adopt_Table.Export_Hot_Swap_State (Dest + Storage_Offset (Off_2), Off_3 - Off_2, W3);
        if W1 = 0 or else W2 = 0 or else W3 = 0 then
            return;
        end if;
        declare
            Wire : Mem_Obj_Extra_Wire
              with Import, Address => Dest + Storage_Offset (Off_3);
        begin
            Wire.W_Zero_Frame := Unsigned_64 (zeroFrame);
            Wire.W_Heads      := heads;
            for P in List_Owner_PID loop
                Wire.W_Created_Count (P) := createdCount (P);
            end loop;
            for P in Creator_PID loop
                Wire.W_Pinned_Active (P) := pinnedActive (P);
            end loop;
            for P in Holder_PID loop
                Wire.W_Holder_Windows (P)  := holderWindows (P);
                Wire.W_Holder_Mappings (P) := holderMappings (P);
            end loop;
            for P in ProcessID loop
                Wire.W_Holder_Adoptions (P) := holderAdoptions (P);
                Wire.W_Pending_Refunds (P)  := pendingRefundAdoptions (P);
                Wire.W_Adopted_Charged (P)  := adoptedChargedCount (P);
            end loop;
        end;
        Written := Need;
    end Export_Hot_Swap_State;

    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean)
    is
        B1    : constant Unsigned_64 := Table.Hot_Swap_State_Bytes;
        B2    : constant Unsigned_64 := Map_Table.Hot_Swap_State_Bytes;
        B3    : constant Unsigned_64 := Adopt_Table.Hot_Swap_State_Bytes;
        Off_1 : constant Unsigned_64 := Round_Up_8 (B1);
        Off_2 : constant Unsigned_64 := Off_1 + Round_Up_8 (B2);
        Off_3 : constant Unsigned_64 := Off_2 + Round_Up_8 (B3);
        OK1, OK2, OK3 : Boolean := False;
    begin
        OK := False;
        if Src = System.Null_Address or else Bytes /= Hot_Swap_State_Bytes then
            return;
        end if;
        Spinlocks.Initialize (objectsLock, tableLockName'Access);
        Spinlocks.Initialize (mapTabLock, mapTabLockName'Access);
        Spinlocks.Initialize (adpTabLock, adpTabLockName'Access);
        Spinlocks.Initialize (ownersLock, ownersLockName'Access);
        Table.Adopt_Hot_Swap_State (Src, B1, OK1);
        Map_Table.Adopt_Hot_Swap_State (Src + Storage_Offset (Off_1), B2, OK2);
        Adopt_Table.Adopt_Hot_Swap_State (Src + Storage_Offset (Off_2), B3, OK3);
        if not (OK1 and then OK2 and then OK3) then
            return;
        end if;
        for id in 1 .. Table.High_Water loop
            if Table.Present (id) then
                Spinlocks.Initialize (Table.Lookup (id).E.Lock, objectLockName'Access);
            end if;
        end loop;
        declare
            Wire : Mem_Obj_Extra_Wire
              with Import, Address => Src + Storage_Offset (Off_3);
        begin
            zeroFrame := Virtmem.PhysAddress (Wire.W_Zero_Frame);
            heads     := Wire.W_Heads;
            for P in List_Owner_PID loop
                createdCount (P) := Wire.W_Created_Count (P);
            end loop;
            for P in Creator_PID loop
                pinnedActive (P) := Wire.W_Pinned_Active (P);
            end loop;
            for P in Holder_PID loop
                holderWindows (P)  := Wire.W_Holder_Windows (P);
                holderMappings (P) := Wire.W_Holder_Mappings (P);
            end loop;
            for P in ProcessID loop
                holderAdoptions (P)        := Wire.W_Holder_Adoptions (P);
                pendingRefundAdoptions (P) := Wire.W_Pending_Refunds (P);
                adoptedChargedCount (P)    := Wire.W_Adopted_Charged (P);
            end loop;
        end;
        OK := True;
    end Adopt_Hot_Swap_State;

end Process.Memory_Objects;
