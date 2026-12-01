with Locks;
with Interfaces;

-- Raw IRQ-masking locks, not sleeping mutexes. See docs/kernel-locking.md for
-- acquisition order, scheduler handoff, and the remaining audit obligations.
-- NMI and TLB acknowledgement service must never acquire these locks.
package Spinlocks with SPARK_Mode => On is
    SpinLockException : exception;
    type Lock_Name is access constant String;
    type Spinlock is private;

    -- Two classes of lock whose wait and hold times the kernel trace also
    -- keeps apart (Trace.EVENT_ENDPOINT_LOCK_*, EVENT_TABLE_LOCK_*): a
    -- process's endpoint (mailbox) lock and its capability-table lock.
    Endpoint_Lock_Name : constant Lock_Name;
    Table_Lock_Name    : constant Lock_Name;

    -- Unowned locks with those names: records' initial values (a lock
    -- that is published is never replaced).
    Unowned_Endpoint_Lock : constant Spinlock;
    Unowned_Table_Lock    : constant Spinlock;

    -- Initialization only: never replace/copy a published live lock.
    procedure Initialize (S : out Spinlock; Name : Lock_Name := null);

    -- Snapshots, not stable claims about a concurrently changing lock.
    function isLocked (S : Spinlock) return Boolean;
    function ownedBy (S : Spinlock; CPU : Locks.CPU_ID) return Boolean;

    -- Trusted hardware adapter. No sequential postcondition on the released
    -- word: another CPU may acquire it before exitCriticalSection returns.
    procedure enterCriticalSection (S : in out Spinlock);
    -- One attempt, including recursive ownership: failure restores the prior
    -- interrupt state and takes no lock. Intended for best-effort diagnostics.
    procedure tryEnterCriticalSection (S : in out Spinlock; Acquired : out Boolean);
    procedure exitCriticalSection (S : in out Spinlock);

private
    Endpoint_Lock_Text : aliased constant String := "endpoint";
    Table_Lock_Text    : aliased constant String := "capability table";
    Endpoint_Lock_Name : constant Lock_Name := Endpoint_Lock_Text'Access;
    Table_Lock_Name    : constant Lock_Name := Table_Lock_Text'Access;

    type Spinlock is record
        Owner : Locks.State := Locks.Unowned with Atomic;
        Name : Lock_Name := null;
        Hold_Started : Interfaces.Unsigned_64 := 0;
        Measure_Hold : Boolean := False;
    end record;

    Unowned_Endpoint_Lock : constant Spinlock := (Name => Endpoint_Lock_Name, others => <>);
    Unowned_Table_Lock    : constant Spinlock := (Name => Table_Lock_Name, others => <>);
end Spinlocks;
