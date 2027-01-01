-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2019 Jon Andrew
--
-- CuBitOS Processes
--
-- Lock ordering (acquire in this order, never reverse):
--   1. Created_Endpoints E.Lock (per-endpoint)
--   2. Process.ipcLocks(tid)    (per-thread IPC state)
--   3. Process.admissionLock    (process admission / teardown)
--   4. Process.tableLock        (capability tables)
--   2. Process.lock         (global process table)
--   3. cpuReadyLists.lock   (per-CPU scheduler)
-- A CPU's deadline heap lock (Process.Wait_Timers) comes before any object
-- lock and Process.lock.
--
-- @TODO Model lock ordering in SPARK to get formal guarantees of correctness.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Debug_Sessions;
with System.Machine_Code;
with Ada.Unchecked_Conversion;
with Address_Space_Tags;
with TLB_Context;
with Syscall_Census;

with BuddyAllocator;
with Modules;
with Boot_Timeline;
with Clock_Page;
with Kernel_Log;
with Process_Stops;
with Publication_Pages;
with Cpu_Times_Page;
with CPU_Times_Publication;
with Memory_Accounting;
with Process_Memory_Budget;
with Build;
with Trace;
with Interrupt_Windows;
with Latency_Contract_ABI;
with Interrupt_Lines;
with Device_Interrupts;
with DMA_Remapping;
with Platform_Pool;
with Device_Memory_Diagnostics;
with Device_Memory_Publication;
with InterruptNumbers;
with IPC_Labels;
with IPI;
with ELF_Admission;
with Interrupt_State;
with Locks;
with Mem_mgr;
with Page_Admission;
with Image_Share_Policy;
with User_Page_Walk;
with PerCPUData;
with Process.Charges;
with Process.Notifications;
with Process.Created_Endpoints;
with Process.Domains;
with Process.Memory_Objects;
with Process.Private_Futex;
with Process.Wait_Timers;
with VM_Objects;
with Process.DMA;
with Process.Reports;
with Process.Teardown;
with Process.Owned_Memory;
with Process.User_Memory;
with Kernel_Window;
with Process_Pool;
with Process.Queues;
with Scheduler;
with Scheduler_Timing;
with Scheduler_Alarm;
with Process_Arch;
with SlabAllocator;
with TextIO; use TextIO;
with x86;

-- Ada implementation: custom storage, address overlays or live context state.
-- Only separately annotated SPARK policy/state routines carry proof obligations.
package body Process is

    ipcLockName : aliased String := "thread-ipc";

    -- Each PID's page tables load under their own tag (PID + 1); tag 0 is
    -- the kernel's.
    pragma Compile_Time_Error
        (ProcessID'Last + 1 > TLB_Context.Slot_Tags,
         "every PID needs its own address-space tag");

    function tagOf (pid : ProcessID) return TLB_Context.Slot_Tag is
        (TLB_Context.Slot_Tag'First + pid);

    use type Scheduling_Shadow.Health;
    -- Separate aligned CPU-local metadata avoids changing assembly-visible
    -- PerCPUData offsets. All reads/writes use the existing Process.lock.
    type Switch_Reason is (Relinquish, Quantum_Expired, Awakened_Peer, Higher_Priority);
    -- Times: this CPU's record in the CPU-times publication (the kernel's
    -- copy, written through to the page at each boundary); Memory_Due:
    -- when this CPU next refreshes the published free memory (TSC).
    type CPU_Accounting_Record is record
        Clock : Accounting.Clock_State;
        Scheduler_Time : Accounting.Totals;
        Shadow : Scheduling_Shadow.CPU_State;
        Turn : Scheduling_Turns.State;
        Reason : Switch_Reason := Relinquish;
        Times : CPU_Times_Publication.Fields;
        Memory_Due : Unsigned_64 := 0;
    end record with Alignment => 64;
    cpuAccounting : array (0 .. Config.MAX_CPUS - 1) of CPU_Accounting_Record;

    ---------------------------------------------------------------------------
    -- Virtual deadlines (docs/scheduler.md, Virtual_Deadlines)
    ---------------------------------------------------------------------------
    function ticksOf (Microseconds : Unsigned_64) return Unsigned_64 is
      (if Time.tscPerDuration = 0 then 1
       elsif Microseconds > Unsigned_64'Last / Time.tscPerDuration then Unsigned_64'Last
       else Time.tscPerDuration * Microseconds);

    function sliceTicks return Virtual_Deadlines.Slice_Length is
      (Virtual_Deadlines.Slice_Length'Min
         (Virtual_Deadlines.Maximum_Slice,
          Unsigned_64'Max (1, ticksOf (Scheduler_Timing.Quantum_Microseconds))));

    function minimumDispatchTicks return Unsigned_64 is
      (ticksOf (Scheduler_Timing.Minimum_Dispatch_Microseconds));

    function marginTicks return Unsigned_64 is
      (ticksOf (Scheduler_Timing.Preempt_Margin_Microseconds));

    function nowDeadline return Virtual_Deadlines.Deadline is
      (Unsigned_64'Min (x86.rdtsc, Virtual_Deadlines.Deadline'Last));

    -- Run keys have three bands:
    --   Band 0 (0 .. URGENT_BAND - 1): eligible real-time threads (EDF).
    --   Band 1 (URGENT_BAND .. NORMAL_BAND - 1): bounded urgent turns lent by
    --     an admitted REALTIME or INTERACTIVE holder's budget ledger, so input
    --     and display chains preempt even lagging CPU-bound threads.
    --   Band 2 (NORMAL_BAND .. Idle_Key - 1): ordinary virtual-deadline threads.
    URGENT_BAND : constant Unsigned_64 := 2 ** 61;
    NORMAL_BAND : constant Unsigned_64 := 2 ** 62;
    use type Scheduling_Budgets.Time_Units;

    -- The budget ledger's clock: microseconds from the TSC (cheap to read).
    function ledgerNow return Scheduling_Budgets.Time_Units is
      (if Time.tscPerDuration = 0 then 0
       else Scheduling_Budgets.Time_Units
              (Unsigned_64'Min (x86.rdtsc / Time.tscPerDuration,
                                Unsigned_64 (Scheduling_Budgets.Time_Units'Last))));

    -- Real time while budget and switches remain this period, with a guard
    -- left so the budget stop lands before an overrun.
    -- An INTERACTIVE reservation's budget pays only for the urgent turns
    -- it lends (lendUrgency); the holder itself runs by ordinary deadline.
    function realtimeEligible (tid : ThreadID) return Boolean is
      (threadtab (tid).rtAdmitted and then
       threadtab (tid).latency.class = LATENCY_REALTIME and then
       Scheduling_Budgets.Eligible (threadtab (tid).rtLedger) and then
       Scheduling_Budgets.Remaining (threadtab (tid).rtLedger) >
         Scheduler_Timing.Realtime_Guard_Microseconds);

    function realtimeKey (tid : ThreadID) return Unsigned_64 is
        window : constant Unsigned_64 :=
          Unsigned_64 (Scheduling_Budgets.Window (threadtab (tid).rtLedger));
        now : constant Unsigned_64 := Unsigned_64 (ledgerNow);
    begin
        return Unsigned_64'Min
          (URGENT_BAND - 1, (now / window + 1) * window * Time.tscPerDuration);
    end realtimeKey;

    function runKeyOf (tid : ThreadID) return Unsigned_64 is
      (if threadtab (tid).idle then Virtual_Deadlines.Idle_Key
       elsif realtimeEligible (tid) then realtimeKey (tid)
       elsif threadtab (tid).loanLender /= NO_THREAD then URGENT_BAND + Unsigned_64'Min
              (threadtab (tid).loanDeadline, NORMAL_BAND - 1 - URGENT_BAND)
       else NORMAL_BAND + Unsigned_64'Min
              (threadtab (tid).runDeadline, Virtual_Deadlines.Idle_Key - 1 - NORMAL_BAND));

    -- Account an admitted thread's ledger up to now; Running tells whether
    -- it runs from now on.
    procedure accountRealtime (tid : ThreadID; Running : Boolean) is
        now : constant Scheduling_Budgets.Time_Units := ledgerNow;
        ignore : Scheduling_Budgets.Update_Result;
    begin
        if threadtab (tid).rtAdmitted then
            -- Charge the interval just past, then run on in the ledger only
            -- while still in the real-time band.
            Scheduling_Budgets.Account
              (threadtab (tid).rtLedger, now, Running, ignore);
            if Running and then not realtimeEligible (tid) then
                Scheduling_Budgets.Account
                  (threadtab (tid).rtLedger, now, False, ignore);
            end if;
        end if;
    end accountRealtime;

    -- While a real-time thread runs in its band, stop it at its guard.
    procedure armRealtimeAlarm (tid : ThreadID) is
        left : Scheduling_Budgets.Time_Units;
    begin
        if Build.OneShot_Scheduling and then realtimeEligible (tid) then
            left := Scheduling_Budgets.Remaining (threadtab (tid).rtLedger) -
                    Scheduler_Timing.Realtime_Guard_Microseconds;
            Scheduler_Alarm.Request_Earlier
              (Scheduler_Alarm.Delay_Microseconds
                 (Scheduling_Budgets.Time_Units'Max
                    (1, Scheduling_Budgets.Time_Units'Min (1_000, left))));
        end if;
    end armRealtimeAlarm;

    -- A fresh slice, and the deadline it sets.
    procedure refillSlice (tid : ThreadID) is
    begin
        threadtab (tid).savedTurn := Scheduling_Turns.Fresh (sliceTicks);
        threadtab (tid).runDeadline :=
          Virtual_Deadlines.Refill (nowDeadline, sliceTicks);
    end refillSlice;

    -- End tid's urgent turn, whose unused part is in Turn: repay that to
    -- the lender (still the same thread, still in the window it lent from),
    -- and put tid's own slice back in Turn.
    procedure endLoan (tid : ThreadID; Turn : in out Scheduling_Turns.State) is
        lender : constant ThreadID := threadtab (tid).loanLender;
    begin
        if lender = NO_THREAD then
            return;
        end if;
        if threadtab (lender).rtAdmitted and then
           threadtab (lender).latency.class in LATENCY_INTERACTIVE | LATENCY_REALTIME and then
           threadGenerationOf (lender) = threadtab (tid).loanGeneration and then
           threadtab (tid).loanAmount > 0 and then
           Time.tscPerDuration > 0
        then
            Scheduling_Budgets.Repay
              (threadtab (lender).rtLedger,
               Scheduling_Budgets.Time_Units
                 (Unsigned_64'Min
                    (Scheduling_Turns.Remaining (Turn) / Time.tscPerDuration,
                     Unsigned_64 (threadtab (tid).loanAmount))),
               threadtab (tid).loanWindow);
        end if;
        threadtab (tid).loanLender := NO_THREAD;
        threadtab (tid).loanAmount := 0;
        Scheduling_Turns.Move (threadtab (tid).loanOwnTurn, Turn);
    end endLoan;

    procedure lendUrgency (wakee : ThreadID; input : Boolean := False) is
        lender   : constant ThreadID := PerCPUData.getCurrentThread;
        amount   : Scheduling_Budgets.Time_Units;
        left     : Scheduling_Budgets.Time_Units;
        accepted : Boolean;
    begin
        if lender = NO_THREAD or else lender = wakee or else
           not threadtab (lender).rtAdmitted or else
           threadtab (lender).latency.class not in LATENCY_INTERACTIVE | LATENCY_REALTIME or else
           (Latency_Contract_ABI.Input_Only (Unsigned_64 (threadtab (lender).latency.flags))
            and then not input) or else
           threadtab (wakee).idle or else
           threadtab (wakee).loanLender /= NO_THREAD or else
           realtimeEligible (wakee) or else
           Time.tscPerDuration = 0
        then
            return;
        end if;
        -- Bring the lender's ledger to this window (it is running: the
        -- waker in its system call). For REALTIME lenders, keep their own
        -- guard reserve so lending never pushes the lender into overrun.
        accountRealtime (lender, Running => True);
        if threadtab (lender).latency.class = LATENCY_REALTIME then
            left := Scheduling_Budgets.Remaining (threadtab (lender).rtLedger);
            if left <= Scheduler_Timing.Realtime_Guard_Microseconds then
                return;
            end if;
            amount := Scheduling_Budgets.Time_Units'Min
              (Scheduler_Timing.Urgent_Turn_Microseconds,
               left - Scheduler_Timing.Realtime_Guard_Microseconds);
            if amount < Scheduler_Timing.Minimum_Dispatch_Microseconds then
                return;
            end if;
        else
            amount := Scheduler_Timing.Urgent_Turn_Microseconds;
        end if;
        Scheduling_Budgets.Lend (threadtab (lender).rtLedger, amount, accepted);
        if accepted then
            threadtab (wakee).loanLender := lender;
            threadtab (wakee).loanGeneration := threadGenerationOf (lender);
            threadtab (wakee).loanWindow :=
              Scheduling_Budgets.Window_Index (threadtab (lender).rtLedger);
            threadtab (wakee).loanAmount := amount;
            threadtab (wakee).loanDeadline := nowDeadline;
            Scheduling_Turns.Move (threadtab (wakee).savedTurn, threadtab (wakee).loanOwnTurn);
            threadtab (wakee).savedTurn :=
              Scheduling_Turns.Fresh (ticksOf (Unsigned_64 (amount)));
            if threadtab (lender).latency.class = LATENCY_REALTIME then
                armRealtimeAlarm (lender);
            end if;
        end if;
    end lendUrgency;

    -- While others wait on this CPU, end the running thread's slice on time.
    procedure armSliceAlarm is
        Turn : constant Unsigned_64 := Scheduling_Turns.Remaining
          (cpuAccounting (PerCPUData.getCPUNumber).Turn);
    begin
        if Time.tscPerDuration > 0 and then Turn > 0 and then
          Queues.headKey (cpuReadyLists (PerCPUData.getCPUNumber)) /=
            Virtual_Deadlines.Idle_Key
        then
            declare
                Delay_Us : Unsigned_64 := Turn / Time.tscPerDuration;
            begin
                if Turn mod Time.tscPerDuration /= 0 then Delay_Us := Delay_Us + 1; end if;
                Scheduler_Alarm.Request_Earlier
                  (Scheduler_Alarm.Delay_Microseconds (Unsigned_64'Min (1_000, Delay_Us)));
            end;
        end if;
    end armSliceAlarm;

    procedure accountBoundary
      (From_PID, To_PID : ThreadID; Boundary : Accounting_Boundary)
    is
        package CTP renames CPU_Times_Publication;
        CPU_Number : constant Natural := PerCPUData.getCPUNumber;
        CPU : CPU_Accounting_Record renames cpuAccounting (CPU_Number);
        C : Accounting.Charge;
        -- Direct IPC handoffs run under Process.lock after XSAVEOPT/CR3/XRSTOR
        -- (already serialized); skip the double LFENCE around RDTSC.
        Now : constant Unsigned_64 :=
          (if Boundary = IPC_Handoff then x86.rdtsc else x86.readOrderedTSC);
        -- Idle threads have the reserved idle PIDs' numbers.
        function Idle_Thread (PID : ThreadID) return Boolean is
          (Natural (PID) in Config.IDLE_PID_BASE .. Config.IDLE_PID_BASE + Config.MAX_SMP_CPUS - 1);
        function Observed (PID : ThreadID) return Boolean is
          (PID /= NO_THREAD and then not Idle_Thread (PID));
        -- What a CPU-times interval is: the scheduler between threads, the
        -- idle thread, or any other thread.
        function Category (PID : ThreadID) return CTP.Charged_State is
          (if PID = NO_THREAD then CTP.Scheduling
           elsif Idle_Thread (PID) then CTP.Idle
           else CTP.Running);
    begin
        Accounting.Transition
          (CPU.Clock, From_PID, To_PID, Now, C);
        -- The CPU-times publication (KERN-002): the same interval, by
        -- category; a faulted clock stops this CPU's counters.
        if C.Accepted then
            CPU.Times := CTP.Accounted
              (CPU.Times, Category (C.Charged_Owner), C.Ticks, Category (To_PID), Now,
               Started => Boundary in Scheduler_Start | IPC_Handoff);
        else
            CPU.Times := CTP.Stopped (CPU.Times, Now);
        end if;
        Cpu_Times_Page.Write (CPU_Number, CPU.Times);
        if Now >= CPU.Memory_Due then
            CPU.Memory_Due := CTP.Saturating_Add (Now, ticksOf (CTP.Memory_Refresh_Microseconds));
            declare
                Free : constant Unsigned_64 := Unsigned_64 (BuddyAllocator.getFreeBytes);
            begin
                Cpu_Times_Page.Set_Free_Memory (Free);
                Publication_Pages.Set_Free_Memory (Free);
            end;
        end if;
        if C.Accepted then
            if C.Charged_Owner = NO_THREAD then
                Accounting.Add_Time (CPU.Scheduler_Time, C.Ticks);
            else
                Accounting.Add_Time (threadtab (C.Charged_Owner).execution, C.Ticks);
                Scheduling_Turns.Charge (CPU.Turn, C.Ticks);
            end if;
            case Boundary is
                when Scheduler_Start =>
                    CPU.Reason := Relinquish;
                    -- The slice left from before a sleep or preemption, or a
                    -- fresh one with a new deadline.
                    if Scheduling_Turns.Remaining (threadtab (To_PID).savedTurn) = 0 then
                        refillSlice (To_PID);
                        Scheduling_Turns.Count (threadtab (To_PID).turnCounters,
                          Scheduling_Turns.Fresh_Dispatch);
                    else
                        Scheduling_Turns.Count (threadtab (To_PID).turnCounters,
                          Scheduling_Turns.Resumed_Dispatch);
                    end if;
                    Scheduling_Turns.Move (threadtab (To_PID).savedTurn, CPU.Turn);
                    Scheduling_Turns.Charge (CPU.Turn, minimumDispatchTicks);
                    if threadtab (To_PID).rtAdmitted then
                        declare
                            accepted : Boolean;
                        begin
                            Scheduling_Budgets.Claim_Dispatch
                              (threadtab (To_PID).rtLedger, accepted);
                        end;
                        accountRealtime (To_PID, Running => True);
                    end if;
                    Accounting.Dispatch (threadtab (To_PID).execution, Accounting.Scheduled);
                when IPC_Handoff =>
                    Trace.Emit (Trace.EVENT_IPC_HANDOFF,
                      Unsigned_64(From_PID), Unsigned_64(To_PID));
                    Accounting.Dispatch (threadtab (To_PID).execution, Accounting.Direct_IPC);
                    -- The CPU's turn runs on into the thread switched to,
                    -- except an urgent one: a loan ends as its thread
                    -- blocks here, and a thread lent one runs that, while
                    -- the switching thread keeps its own slice.
                    endLoan (From_PID, CPU.Turn);
                    if threadtab (To_PID).loanLender /= NO_THREAD then
                        Scheduling_Turns.Move (CPU.Turn, threadtab (From_PID).savedTurn);
                        Scheduling_Turns.Move (threadtab (To_PID).savedTurn, CPU.Turn);
                    end if;
                    accountRealtime (From_PID, Running => False);
                    accountRealtime (To_PID, Running => True);
                when Scheduler_Stop =>
                    Scheduling_Turns.Count (threadtab (From_PID).turnCounters,
                      (case CPU.Reason is
                         when Higher_Priority => Scheduling_Turns.Higher_Preemption,
                         when Quantum_Expired => Scheduling_Turns.Quantum_Rotation,
                         when Awakened_Peer => Scheduling_Turns.Wake_Rotation,
                         when Relinquish => Scheduling_Turns.Relinquishment));
                    -- The slice left is kept across sleeps too; a used-up
                    -- slice is refilled now, moving the deadline on before
                    -- the thread rejoins a ready list.
                    Scheduling_Turns.Move (CPU.Turn, threadtab (From_PID).savedTurn);
                    -- An urgent turn ends when used up or when its thread
                    -- blocks; a preempted thread keeps the rest of it.
                    if threadtab (From_PID).loanLender /= NO_THREAD and then
                      (Scheduling_Turns.Remaining (threadtab (From_PID).savedTurn) = 0 or else
                       threadtab (From_PID).state not in READY | RUNNING)
                    then
                        endLoan (From_PID, threadtab (From_PID).savedTurn);
                    end if;
                    if Scheduling_Turns.Remaining (threadtab (From_PID).savedTurn) = 0 then
                        refillSlice (From_PID);
                    end if;
                    accountRealtime (From_PID, Running => False);
                when Accounting_Checkpoint =>
                    -- An urgent turn used up while running: on with its
                    -- own slice and key.
                    if threadtab (From_PID).loanLender /= NO_THREAD and then
                       Scheduling_Turns.Remaining (CPU.Turn) = 0
                    then
                        endLoan (From_PID, CPU.Turn);
                        cpuRunningKey (CPU_Number) := runKeyOf (From_PID);
                    end if;
                    accountRealtime (From_PID, Running => True);
            end case;
            if Build.OneShot_Scheduling and then To_PID /= NO_THREAD then
                armSliceAlarm;
                armRealtimeAlarm (To_PID);
            end if;
            if Build.Observe_Scheduling_Budgets then
                if Now > Unsigned_64 (Scheduling_Shadow.Budgets.Time_Units'Last) or else
                   Time.tscPerDuration = 0 or else
                   Time.tscPerDuration > Unsigned_64 (Scheduling_Shadow.Tick_Rate'Last)
                then
                    Scheduling_Shadow.Invalidate (CPU.Shadow);
                else
                    declare
                        Stamp : constant Scheduling_Shadow.Budgets.Time_Units :=
                          Scheduling_Shadow.Budgets.Time_Units (Now);
                    begin
                        if not Scheduling_Shadow.Initialized (CPU.Shadow) and then
                           Scheduling_Shadow.Status (CPU.Shadow) = Scheduling_Shadow.Healthy
                        then
                            Scheduling_Shadow.Initialize
                              (CPU.Shadow, Scheduling_Shadow.Tick_Rate (Time.tscPerDuration), Stamp);
                        end if;
                        if Boundary = Accounting_Checkpoint then
                            if Observed (From_PID) then
                                Scheduling_Shadow.Observe
                                  (CPU.Shadow, threadtab (From_PID).shadow, Stamp,
                                   Scheduling_Shadow.Continue_Execution);
                            end if;
                        else
                            if Observed (From_PID) then
                                Scheduling_Shadow.Observe
                                  (CPU.Shadow, threadtab (From_PID).shadow, Stamp, Scheduling_Shadow.Stop);
                            end if;
                            if Observed (To_PID) then
                                Scheduling_Shadow.Observe
                                  (CPU.Shadow, threadtab (To_PID).shadow, Stamp, Scheduling_Shadow.Dispatch);
                            end if;
                        end if;
                    end;
                end if;
            end if;
        else
            CPU.Turn := Scheduling_Turns.Empty;
            if From_PID /= NO_THREAD then
                threadtab (From_PID).savedTurn := Scheduling_Turns.Empty;
            end if;
            if To_PID /= NO_THREAD then
                threadtab (To_PID).savedTurn := Scheduling_Turns.Empty;
            end if;
            if Build.Observe_Scheduling_Budgets then
                Scheduling_Shadow.Invalidate (CPU.Shadow);
            end if;
        end if;
    end accountBoundary;

    procedure printOwnAccounting is
        PID : constant ProcessID := PerCPUData.getCurrentPID;
        me : constant ThreadID := PerCPUData.getCurrentThread;
        CPU : constant Natural := PerCPUData.getCPUNumber;
        Snapshot : Accounting.Totals;
        Condition : Accounting.Health;
        Shadow : Scheduling_Shadow.Snapshot;
        Shadow_Health : Scheduling_Shadow.Health;
        Generation : Capabilities.Generation;
        Turns : Scheduling_Turns.Counters;
    begin
        Spinlocks.enterCriticalSection (lock);
        accountBoundary (PerCPUData.getCurrentThread, PerCPUData.getCurrentThread, Accounting_Checkpoint);
        Snapshot := threadtab (me).execution;
        Turns := threadtab (me).turnCounters;
        Condition := Accounting.Status (cpuAccounting(CPU).Clock);
        if Build.Observe_Scheduling_Budgets then
            Shadow := Scheduling_Shadow.Inspect (threadtab (me).shadow);
            Shadow_Health := Scheduling_Shadow.Status (cpuAccounting(CPU).Shadow);
            Generation := generationOf (PID);
        end if;
        Spinlocks.exitCriticalSection (lock);
        -- No global process enumeration or new authority granted by this
        -- diagnostic. These are lifetime totals, independent of Trace.Reset.
        println ("ACCOUNTING: pid=" & PID'Image &
          " cpu=" & CPU'Image &
          " residency_ticks=" & Snapshot.Residency_Ticks'Image &
          " scheduled=" & Snapshot.Scheduled_Dispatches'Image &
          " direct=" & Snapshot.Direct_Dispatches'Image &
          " fault=" & Natural'Image (Accounting.Health'Pos (Condition)) &
          " saturated=" & Natural'Image (Boolean'Pos (Snapshot.Saturated)));
        println ("TURNS: pid=" & PID'Image &
          " fresh=" & Turns(Scheduling_Turns.Fresh_Dispatch)'Image &
          " resumed=" & Turns(Scheduling_Turns.Resumed_Dispatch)'Image &
          " higher=" & Turns(Scheduling_Turns.Higher_Preemption)'Image &
          " quantum=" & Turns(Scheduling_Turns.Quantum_Rotation)'Image &
          " wake=" & Turns(Scheduling_Turns.Wake_Rotation)'Image &
          " relinquish=" & Turns(Scheduling_Turns.Relinquishment)'Image &
          " timer_opportunities=" & Turns(Scheduling_Turns.Timer_Opportunity)'Image);
        if Build.Observe_Scheduling_Budgets then
            println ("SHADOW-BUDGET: mode=demand-only pid=" & PID'Image &
              " cpu=" & CPU'Image & " generation=" & Generation'Image &
              " charged_ticks=" & Shadow.Totals.Charged_Ticks'Image &
              " dispatches=" & Shadow.Totals.Dispatches'Image &
              " denied=" & Shadow.Totals.Denied'Image &
              " checkpoints=" & Shadow.Totals.Checkpoints'Image &
              " remaining_ticks=" & Shadow.Remaining'Image &
              " credits=" & Shadow.Credits'Image &
              " overrun=" & Natural'Image (Boolean'Pos (Shadow.Overrun)) &
              " fault=" & Natural'Image (Scheduling_Shadow.Health'Pos (Shadow_Health)) &
              " saturated=" & Natural'Image (Boolean'Pos (Shadow.Totals.Saturated)));
        end if;
    end printOwnAccounting;

    ReaperPID : ProcessID := NO_PROCESS;
    procedure retirementWorker with No_Return;
    procedure reclaimProcess (pid : ProcessID);

    procedure wakeReaper is
    begin
        if ReaperPID /= NO_PROCESS and then threadOf (ReaperPID).state = SUSPENDED then
            ready (mainThreadOf (ReaperPID));
        end if;
    end wakeReaper;

    procedure notifyDMAWork is
    begin
        Spinlocks.enterCriticalSection (lock);
        wakeReaper;
        Spinlocks.exitCriticalSection (lock);
    end notifyDMAWork;

    procedure publish (pid : ProcessID) is
    begin
        Spinlocks.enterCriticalSection (admissionLock (pid));
        Spinlocks.enterCriticalSection (lock);
        proctab(pid).admitted := True;
        Reports.openReports (pid);
        Spinlocks.exitCriticalSection (lock);
        Spinlocks.exitCriticalSection (admissionLock (pid));
    end publish;

    -- KERN-006: the process's charge for its shared image pages (before its
    -- account closes), and its use of the image (after its page tables go).
    procedure forgetImageCharge (pid : ProcessID) is
        cancelled : Boolean;
    begin
        if proctab(pid).imageSharedPages /= 0 then
            Memory_Accounting.Cancel_Unbound
              (proctab(pid).imageCharge, proctab(pid).imageSharedPages, cancelled);
            if not cancelled then raise ProcessException with "Image charge cancel failed"; end if;
            proctab(pid).imageCharge := 0;
            proctab(pid).imageSharedPages := 0;
        end if;
    end forgetImageCharge;

    procedure forgetImageShare (pid : ProcessID) is
        use type Image_Shares.Share;
    begin
        if proctab(pid).imageShare /= Image_Shares.No_Share then
            Image_Shares.Release (proctab(pid).imageShare);
            proctab(pid).imageShare := Image_Shares.No_Share;
        end if;
    end forgetImageShare;

    procedure discardUnpublished (pid : ProcessID) is
        procedure deleteP4 is new Virtmem.deleteP4 (BuddyAllocator.freeFrame);
        procedure zeroize is new Virtmem.zeroize (Virtmem.P4);
    begin
        if pid = NO_PROCESS or else proctab(pid).admitted or else
          threadOf (pid).state /= SUSPENDED then
            raise ProcessException with "Invalid unpublished-process rollback";
        end if;
        -- No CPU has used this address space, and no endpoint has been opened.
        -- This is distinct from reclaimProcess's live-process retirement path.
        if proctab(pid).pgTable /= NO_PROCESS then
            Modules.Forget_Process (pid);
            Mem_mgr.unmapKernelMemFromProcess (addrtab(pid));
            deleteP4 (addrtab(pid));
            Readiness_Pages.Release (proctab(pid).readinessFrame,
                                     proctab(pid).threadCountFrames);
            zeroize (addrtab(pid));
            proctab(pid).pgTable := NO_PROCESS;
        end if;
        -- Its shared image's frames: its tables reach them no more.
        forgetImageShare (pid);
        while proctab(pid).frames.length > 0 loop
            BuddyAllocator.freeFrame (FrameLists.front (proctab(pid).frames));
            FrameLists.popFront (proctab(pid).frames);
        end loop;
        FrameLists.delete (proctab(pid).frames);
        if threadOf (pid).guardPage /= 0 then
            Mem_mgr.removeGuardPage (threadOf (pid).guardPage);
            BuddyAllocator.free (KERNEL_BLOCK_ORDER, Virtmem.P2Va (threadOf (pid).guardPage));
            threadOf (pid).guardPage := 0;
        end if;
        threadOf (pid).kernelStack := null;
        threadOf (pid).kernelStackTop := System.Null_Address;
        threadOf (pid).context := System.Null_Address;
        threadOf (pid).fpu := System.Null_Address;
        -- Before the table and account go: end its own created endpoint (if
        -- create reached that step) so its charge comes back.
        Created_Endpoints.Release_Held (pid);
        -- Before the account closes: the refund goes to it.
        Spinlocks.enterCriticalSection (tableLock (pid));
        Process_Capabilities.Tables.Release_All (proctab(pid).caps);
        Spinlocks.exitCriticalSection (tableLock (pid));
        forgetImageCharge (pid);
        threadOf (pid).state := INVALID;
        -- No access to this slot after returning its PID to the allocator.
        if proctab(pid).memoryAccount /= 0 then
            declare
                closed : Boolean;
            begin
                Memory_Accounting.Close (proctab(pid).memoryAccount, closed);
                if not closed then raise ProcessException with "Account rollback failed"; end if;
                proctab(pid).memoryAccount := 0;
            end;
        end if;
        PIDTracker.freePID (pid);
    end discardUnpublished;

    procedure noteContextStarted (tid : ThreadID) is
        OK : Boolean;
    begin
        Process_Lifetime.Enter_CPU (threadtab (tid).lifetime, OK);
        if not OK then
            raise ProcessException with "Dispatch of executing or retiring process";
        end if;
    end noteContextStarted;

    procedure noteContextStopped (tid : ThreadID) is
        OK : Boolean;
    begin
        Process_Lifetime.Leave_CPU (threadtab (tid).lifetime, OK);
        if not OK then
            raise ProcessException with "Context stop without execution presence";
        end if;
        if Process_Lifetime.Can_Reap (threadtab (tid).lifetime) then
            wakeReaper;
        end if;
    end noteContextStopped;

    procedure checkTermination is
        pid : constant ProcessID := PerCPUData.getCurrentPID;
        me : constant ThreadID := PerCPUData.getCurrentThread;
    begin
        if pid /= NO_PROCESS and then
           Process_Lifetime.Closing (threadtab (me).lifetime)
        then
            Spinlocks.enterCriticalSection (lock);
            Scheduler.enter;
            raise ProcessException with "Retired context resumed";
        end if;
    end checkTermination;

    ---------------------------------------------------------------------------
    -- initializeFPUState
    -- Construct the architectural reset state expected by FXRSTOR. Keeping a
    -- valid image for every user process prevents first-use state inheritance.
    ---------------------------------------------------------------------------
    --  How user FP/SIMD state is saved: XSAVEOPT (skips untouched and
    --  unchanged components) when boot.asm enabled XSAVE and the CPU has it,
    --  else XSAVE, else FXSAVE (x87 and SSE only). Chosen once in setup.
    use type Process_Arch.FPU_Save_Kind;
    saveWith : Process_Arch.FPU_Save_Kind := Process_Arch.Use_FXSAVE;

    procedure aarch64ProcessStart
      with Export => True, Convention => C,
           External_Name => "aarch64_process_start";

    ---------------------------------------------------------------------------
    -- setup
    ---------------------------------------------------------------------------
    addressSpaceLockName : aliased String := "address space";

    -- Threads other than main threads, system-wide (Process.lock). Capped
    -- so that thread creation can never take the thread IDs every process
    -- needs for its main thread: 255 stay available for those, above the
    -- reserved range.
    MAX_EXTRA_THREADS : constant Natural :=
      Natural (ThreadID'Last) - 15 - Natural (ProcessID'Last);
    extraThreads : Natural := 0;
    threadTableLockName : aliased String := "thread table";
    threadTableLock : Spinlocks.Spinlock;

    processTableLockName : aliased String := "process table";
    processTableLock : Spinlocks.Spinlock;

    procedure setup is
        accountingReady : Boolean;
    begin
        Memory_Accounting.Initialize (accountingReady);
        if not accountingReady then
            raise ProcessException with "Memory accounting initialization failed";
        end if;
        -- Before AP startup / publication; never reinitialize live locks.
        Spinlocks.Initialize (lock, lockname'Access);
        Spinlocks.Initialize (grantLock, grantLockName'Access);
        Spinlocks.Initialize (processTableLock, processTableLockName'Access);
        Spinlocks.Initialize (threadTableLock, threadTableLockName'Access);
        for t in ThreadID loop
            Spinlocks.Initialize (ipcLocks (t), ipcLockName'Access);
        end loop;
        Process_Table.Initialize;
        Thread_Table.Initialize;
        Charges.Setup;
        Notifications.Setup;
        Domains.Setup;
        Created_Endpoints.Setup;
        Memory_Objects.Setup;
        saveWith := Process_Arch.Detect_FPU_Save;
        TextIO.println (Process_Arch.FPU_Save_Banner (saveWith));
        TextIO.enableOutputLocking;
        Kernel_Log.Enable_Locking;
        Kernel_Log.Use_Clock (Time.msTicks'Address);
        -- ProcList.setup (allProcs, Config.MAX_PROCESSES);
        FrameLists.setup (Config.MAX_PROCESSES * Config.PAGES_PER_PROCESS);
        -- MsgQueue.setup (Config.MAX_PROCESSES);
    end setup;


    ---------------------------------------------------------------------------
    -- createKernelThread
    ---------------------------------------------------------------------------
    function createKernelThread (procStart  : in System.Address;
                                 name       : in ProcessName;
                                 pid        : in ProcessID;
                                 idle       : in Boolean) return ProcessID
    is
        newPID : ProcessID;
    begin
        if pid = NO_PROCESS then
            PIDTracker.allocPID (newPID);
            if newPID = NO_PROCESS then
                raise ProcessException with "createKernelThread: no free PID";
            end if;
        else
            PIDTracker.allocSpecificPID (pid);
            newPID := pid;
        end if;

        declare
            proc : Process renames proctab(newPID).E.all;
            thr  : Thread renames threadOf(newPID).E.all;
        begin
            proc.pid      := newPID;
            proc.ppid     := newPID;
            proc.admitted := True;
            proc.name     := name;
            thr.mode      := KERNEL;
            thr.state     := SUSPENDED;
            thr.idle      := idle;

            -- One 4-page block: guard, kernel stack, FP/SIMD state page.
            allocGuardedStack : declare
                function toKStackPtr is new Ada.Unchecked_Conversion
                    (System.Address, ProcessKernelStackPtr);
                baseVirt : System.Address;
            begin
                BuddyAllocator.alloc (KERNEL_BLOCK_ORDER, baseVirt);
                if baseVirt = BuddyAllocator.NO_BLOCK_AVAILABLE then
                    raise ProcessException with
                        "Unable to allocate kernel stack + guard page";
                end if;
                thr.guardPage   := Virtmem.V2P (baseVirt);
                thr.kernelStack :=
                    toKStackPtr (baseVirt + Virtmem.PAGE_SIZE);
                thr.kernelStack.canary := KSTACK_CANARY;
                -- Unmap the guard page so overflow triggers a page fault
                Mem_mgr.createGuardPage (thr.guardPage);
            end allocGuardedStack;
            thr.kernelStackTop := thr.kernelStack.all'Address + ProcessKernelStack'Size / 8;

            thr.kernelStack.filler := [others => 0];

            thr.kernelStack.interruptFrame := (
                    interruptNumber => 0,
                    rip             => procStart,
                    rsp             => thr.kernelStackTop,
                    rflags          => Process_Arch.Kernel_Flags,
                    cs              => Process_Arch.Kernel_CS,
                    ss              => Process_Arch.Kernel_SS,
                    others          => 0
                );

            Process_Arch.Setup_Initial_Switch_Context
              (thr, start'Address, interruptReturn'Address);
        end;
        return newPID;
    end createKernelThread;

    ---------------------------------------------------------------------------
    -- startKernelThread
    ---------------------------------------------------------------------------
    procedure startKernelThread (procStart  : in System.Address;
                                 name       : in ProcessName;
                                 pid        : in ProcessID;
                                 idle       : in Boolean := False;
                                 homeCPU    : in Natural := 0)
    is
        newPID : constant ProcessID :=
          createKernelThread (procStart, name, pid, idle);
    begin
        threadOf(newPID).cpu := homeCPU;
        threadOf(newPID).pinned := True;
        resume (newPID);
    end startKernelThread;

    -- Boot-only, like startKernelThread: never the kernel stack of a
    -- retiring application.
    procedure startReaper is
        newPID : constant ProcessID := createKernelThread
          (retirementWorker'Address, "Reaper          ", NO_PROCESS, idle => False);
    begin
        threadOf(newPID).cpu := 0;
        threadOf(newPID).pinned := True;
        ReaperPID := newPID;
        resume (newPID);
    end startReaper;

    procedure startWorker (procStart : System.Address; name : ProcessName) is
        newPID : constant ProcessID := createKernelThread
          (procStart, name, NO_PROCESS, idle => False);
    begin
        threadOf(newPID).cpu := 0;
        threadOf(newPID).pinned := True;
        resume (newPID);
    end startWorker;

    ---------------------------------------------------------------------------
    -- publishOwnedBytes
    ---------------------------------------------------------------------------
    procedure publishOwnedBytes (pid : ProcessID) is
    begin
        Readiness_Pages.Set_Owned
          (proctab(pid).readinessFrame,
           Unsigned_64 (proctab(pid).frames.length) * Unsigned_64 (Virtmem.PAGE_SIZE));
    end publishOwnedBytes;

    ---------------------------------------------------------------------------
    -- tryAddPage
    -- Allocate a page of memory for a process or thread's parent process, map
    -- at the specified address and adds the memory to the process or thread's
    -- parent process frame list so it will be freed on exit.
    ---------------------------------------------------------------------------
    procedure tryAddPage
      (proc : in out Process; mapTo : System.Address;
       frame : out Process_Frames.Process_Frame;
       result : out Page_Allocation_Result;
       flags : Unsigned_64 := Virtmem.PG_USERDATA)
    is
        newFrame : Virtmem.PhysAddress;
        outcome : Page_Allocation.Result;
        frameOwner : constant ProcessID := proc.pid;
        frames : FrameLists.List renames proctab(frameOwner).frames;
        charge : Unsigned_64;
        reserved, handedOff, cancelled : Boolean := False;

        procedure mapPage is new Virtmem.mapPage (BuddyAllocator.allocFrame);

        procedure Track (Frame : Virtmem.PhysAddress; Accepted : out Boolean) is
        begin
            FrameLists.tryInsertFront (frames, Frame, Accepted);
        end Track;
        procedure Forget is
        begin
            FrameLists.popFront (frames);
        end Forget;
        procedure Claim (Frame : Virtmem.PhysAddress; Accepted : out Boolean) is
        begin
            BuddyAllocator.claimChargedUserFrame
              (Frame, BuddyAllocator.Frame_Owner (frameOwner), charge, Accepted);
            handedOff := Accepted;
        end Claim;
        procedure Map (Frame : Virtmem.PhysAddress; Accepted : out Boolean) is
        begin
            mapPage (Frame, To_Integer (mapTo), flags, addrtab(proc.pgTable), Accepted);
        end Map;
        procedure Alloc_Pool_Frame (Candidate : out Virtmem.PhysAddress) is
            Pool_Frame : Process_Frames.Process_Frame;
        begin
            Process_Pool.Alloc_Frame (Pool_Frame);
            Candidate := Virtmem.PhysAddress (Process_Frames.Base (Pool_Frame));
        end Alloc_Pool_Frame;
        -- From the process pool, outside the kernel's linear map, zeroed
        -- through this CPU's window before any mapping can show it (KERN-014).
        procedure Acquire is new Page_Allocation.Acquire
          (Virtmem.PhysAddress, Alloc_Pool_Frame, BuddyAllocator.freeFrame,
           Track, Forget, Claim, Map);
    begin
        frame := Process_Frames.No_Frame;
        if frames.length >= frames.capacity then
            result := Frame_Tracking_Full;
            return;
        elsif Virtmem.tableWalk
          (To_Integer (mapTo), addrtab(proc.pgTable), Allow_Big => True) /= 0 then
            result := Mapping_Already_Present;
            return;
        end if;
        Memory_Accounting.Reserve (proctab(frameOwner).memoryAccount,
          Process_Memory_Budget.Ordinary, 1, charge, reserved);
        if not reserved then
            result := Frame_Quota_Full;
            return;
        end if;
        Acquire (newFrame, outcome);
        publishOwnedBytes (frameOwner);
        result := Page_Allocation_Result (outcome);
        if result /= Page_Added and then not handedOff then
            Memory_Accounting.Cancel_Unbound (charge, 1, cancelled);
            if not cancelled then raise ProcessException with "Page charge rollback failed"; end if;
        end if;
        if result = Page_Added then
            frame := Process_Frames.Make (Unsigned_64 (newFrame));
        end if;
    end tryAddPage;

    ---------------------------------------------------------------------------
    -- create
    -- Writes directly to proctab(pid) to avoid 12KB stack allocation.
    ---------------------------------------------------------------------------
    ---------------------------------------------------------------------------
    -- allocGuardedKernelStack
    -- One 4-page block: an unmapped guard, the kernel stack (2 pages) and the
    -- thread's FP/SIMD state page.
    ---------------------------------------------------------------------------
    procedure allocGuardedKernelStack (tid : ThreadID; ok : out Boolean) is
        function toKStackPtr is new Ada.Unchecked_Conversion
            (System.Address, ProcessKernelStackPtr);
        baseVirt : System.Address;
        guarded : Boolean;
    begin
        ok := False;
        BuddyAllocator.alloc (KERNEL_BLOCK_ORDER, baseVirt);
        if baseVirt = BuddyAllocator.NO_BLOCK_AVAILABLE then
            return;
        end if;
        Mem_mgr.tryCreateGuardPage (Virtmem.V2P (baseVirt), guarded);
        if not guarded then
            BuddyAllocator.free (KERNEL_BLOCK_ORDER, baseVirt);
            return;
        end if;
        threadtab (tid).guardPage   := Virtmem.V2P (baseVirt);
        threadtab (tid).kernelStack :=
            toKStackPtr (baseVirt + Virtmem.PAGE_SIZE);
        threadtab (tid).kernelStack.canary := KSTACK_CANARY;
        threadtab (tid).kernelStackTop :=
            threadtab (tid).kernelStack.all'Address + ProcessKernelStack'Size / 8;
        ok := True;
    end allocGuardedKernelStack;

    --  SEC-029.6: Volatile 64-bit zeroization with compiler barrier so -O2
    --  cannot dead-store-eliminate scrubbing of XSAVE/FPU state, kernel stacks,
    --  or retiring user physical frames before returning memory to BuddyAllocator.
    procedure Scrub_Volatile_Words (Addr : System.Address; Word_Count : Natural) is
       type Word_Buf is array (0 .. Word_Count - 1) of Unsigned_64
         with Volatile_Components;
       Buf : Word_Buf with Import, Address => Addr;
    begin
       if Addr = System.Null_Address or else Word_Count = 0 then
          return;
       end if;
       for I in Buf'Range loop
          Buf (I) := 0;
       end loop;
       System.Machine_Code.Asm
         ("", Clobber => "memory", Volatile => True);
    end Scrub_Volatile_Words;

    -- Release a kernel stack from allocGuardedKernelStack.
    procedure freeGuardedKernelStack (tid : ThreadID) is
    begin
        --  Zeroize XSAVE/FPU save area (AES-NI XMM/YMM registers) and kernel
        --  stack BEFORE returning pages to the buddy allocator.
        if threadtab (tid).fpu /= System.Null_Address then
            Scrub_Volatile_Words (threadtab (tid).fpu, XSAVE_AREA_BYTES / 8);
        end if;
        if threadtab (tid).kernelStack /= null then
            Scrub_Volatile_Words
              (threadtab (tid).kernelStack.all'Address,
               (ProcessKernelStack'Size / 8) / 8);
        end if;
        if threadtab (tid).guardPage /= 0 then
            Mem_mgr.removeGuardPage (threadtab (tid).guardPage);
            BuddyAllocator.free (KERNEL_BLOCK_ORDER, Virtmem.P2Va (threadtab (tid).guardPage));
            threadtab (tid).guardPage := 0;
        end if;
        threadtab (tid).kernelStack := null;
        threadtab (tid).kernelStackTop := System.Null_Address;
        threadtab (tid).context := System.Null_Address;
        threadtab (tid).fpu := System.Null_Address;
    end freeGuardedKernelStack;

    ---------------------------------------------------------------------------
    -- initializeUserEntry
    -- Build a user thread's first kernel stack: a clean FPU image, and an
    -- interrupt frame so the first dispatch enters user mode at entry with
    -- the given stack and first argument (RDI) through start and IRETQ.
    ---------------------------------------------------------------------------
    procedure initializeUserEntry (tid      : ThreadID;
                                   entryPoint : System.Address;
                                   userRSP  : System.Address;
                                   argument : Unsigned_64;
                                   second   : Unsigned_64 := 0) is
    begin
        --  The state page follows the kernel stack in the thread's block.
        initializeState : declare
            area : FPUState with Import, Address =>
                threadtab (tid).kernelStack.all'Address +
                Storage_Offset (KERNEL_STACK_PAGES * Virtmem.PAGE_SIZE);
        begin
            Process_Arch.Initialize_FPU_State (area);
            threadtab (tid).fpu := area'Address;
        end initializeState;
        threadtab (tid).kernelStack.filler := [others => 0];

        -- Tagged as a first frame, so a debugger can tell it from an
        -- interrupt or a system call frame (Debug_Sessions, DBG-001).
        threadtab (tid).kernelStack.interruptFrame := (
                interruptNumber => 0,
                errorCode       => Stackframe.Initial_Frame_Tag,
                rip             => entryPoint,
                rsp             => userRSP,
                rdi             => argument,
                rsi             => second,
                rflags          => Process_Arch.User_Flags,
                cs              => Process_Arch.User_CS,
                ss              => Process_Arch.User_SS,
                others          => 0);

        Process_Arch.Setup_Initial_Switch_Context
          (threadtab (tid).E.all, start'Address, interruptReturn'Address);
    end initializeUserEntry;

    function create (procStart    : in System.Address;
                     ppid         : in ProcessID;
                     name         : in ProcessName;
                     procStack    : in System.Address;
                     stackSize    : in UserStackSize;
                     imageFrames  : in Natural;
                     handleLimit  : in Process_Capabilities.Tables.Handle_Limit;
                     requestedPID : in ProcessID := NO_PROCESS) return ProcessID

    is
        pid : ProcessID;
        reserved : Boolean;
        stackFrame : Process_Frames.Process_Frame;
        allocation : Page_Allocation_Result;

        procedure zeroize is new Virtmem.zeroize (Virtmem.P4);
        frameCapacity : constant Natural := ELF_Admission.Frame_Capacity
          (imageFrames, Positive (stackSize / Virtmem.PAGE_SIZE), INITIAL_HEAP_FRAME_HEADROOM);
    begin
        if frameCapacity = 0 then return NO_PROCESS; end if;
        if To_Integer (procStack) > To_Integer (PROCESS_STACK_TOP_VIRT) or else
          To_Integer (procStack) < Integer_Address (stackSize) or else
          To_Integer (procStack) mod Virtmem.PAGE_SIZE /= 0 or else
          stackSize mod Virtmem.PAGE_SIZE /= 0 then
            return NO_PROCESS;
        end if;
        if requestedPID /= NO_PROCESS then
            PIDTracker.tryAllocSpecificPID (requestedPID, reserved);
            if not reserved then return NO_PROCESS; end if;
            pid := requestedPID;
        else
            PIDTracker.allocPID (pid);
        end if;

        -- sanity checks
        if pid = 0 then
            return NO_PROCESS;
        end if;

        -- Clear the proctab entry before populating fields. The entry may
        -- contain stale data from a previously killed process. Preserve the
        -- capability generation counter so recycled PIDs don't reset to
        -- INITIAL_GENERATION (which would let stale caps pass gen checks).
        declare
            ignore   : System.Address;
        begin

            -- The table reset both records at allocation; reset again in
            -- case this PID's records were reserved without it.
            declare
                mainThread : constant ThreadID := proctab(pid).mainThread;
            begin
                resetProcessRecord (proctab(pid).E.all);
                proctab(pid).mainThread := mainThread;
                resetThreadRecord (threadOf(pid).E.all);
                threadOf(pid).process := pid;
            end;
            threadOf (pid).lifetime := Process_Lifetime.Initial_State;
            threadOf (pid).execution := (others => <>);
            threadOf (pid).savedTurn := Scheduling_Turns.Empty;
            threadOf (pid).turnCounters := [others => 0];
            threadOf (pid).shadow := Scheduling_Shadow.Empty_Reservation;
            proctab(pid).admitted := False;
            -- Grant records live outside this memset-reset process record,
            -- in the global grant table, each with its own generation.
        end;

        proctab(pid).pid          := pid;
        proctab(pid).ppid         := ppid;
        proctab(pid).threadCount  := 1;
        proctab(pid).svpid        := ppid;
        if ppid /= NO_PROCESS then
            proctab(pid).parentGeneration := generationOf (ppid);
        end if;
        proctab(pid).name         := name;
        -- The record was zeroed: set the launch state explicitly.
        proctab(pid).launch       := Process_Launch.Unstarted;
        proctab(pid).termination  := (kind => Process_Launch.Stopped, code => 0);
        threadOf (pid).mode         := USER;
        threadOf (pid).state        := SUSPENDED;
        Memory_Accounting.Open (proctab(pid).memoryAccount, reserved);
        if not reserved then
            discardUnpublished (pid);
            return NO_PROCESS;
        end if;
        threadOf (pid).latency      :=
            (class    => LATENCY_NORMAL,
             periodUs => 0,
             budgetUs => 0,
             flags    => 0);
        proctab(pid).stackTop     := procStack;
        proctab(pid).stackBottom  := procStack - stackSize;
        proctab(pid).stackSize    := stackSize;

        -- heap can't be calculated until the image segments are added to this
        -- process, so set to non-canonical address to start
        proctab(pid).heapStart    := BAD_HEAP_ADDRESS;

        -- istart must be max so addSegmentToProcess can compare/update
        proctab(pid).istart       := To_Address (16#FFFF_FFFF_FFFF_FFFF#);

        -- Allocate 2 contiguous pages: guard (lower) + stack (upper)
        declare
            stacked : Boolean;
        begin
            allocGuardedKernelStack (mainThreadOf (pid), stacked);
            if not stacked then
                discardUnpublished (pid);
                return NO_PROCESS;
            end if;
        end;

        FrameLists.create
            (proctab(pid).frames, frameCapacity);

        initializeUserEntry (mainThreadOf (pid), procStart,
                             proctab(pid).stackTop, 0);

        -- Set up the address space and handle table.
        proctab(pid).pgTable := pid;
        proctab(pid).eventWakePending := False;
        proctab(pid).activityWakePending := False;
        proctab(pid).Activity_Wake_Badges := 0;
        proctab(pid).undelivered := 0;
        proctab(pid).undeliveredLines := Undelivered_Reports.Closed;

        -- The handle table (CAP-002): charged to this process's account,
        -- with the limit its spawner asked for. It starts with the process's
        -- own created endpoint (receive right + self-send) and process
        -- capability only; everything else is installed by its spawner
        -- (a CSPACE, before it first runs) or given in replies it asked for.
        declare
            -- Self inspection/termination only: EXECUTE, GRANT and REVOKE
            -- are absent, so a process cannot spawn or construct authority
            -- merely because it can control its own lifecycle.
            selfProcess : constant Capabilities.Capability :=
              (capType  => Capabilities.CAP_PROCESS,
               rights   => Capabilities.READ_WRITE,
               authorityTag => Capabilities.NO_AUTHORITY_TAG,
               object   => (ref => Unsigned_64 (pid), param => 0),
               gen      => generationOf (pid));
            epOk : Boolean;
        begin
            Process_Capabilities.Tables.Configure
              (proctab(pid).caps, proctab(pid).memoryAccount, handleLimit);
            Created_Endpoints.Create_Own_Endpoint (pid, epOk);
            if not epOk then
                discardUnpublished (pid);
                return NO_PROCESS;
            end if;
            Process_Capabilities.Insert
              (proctab(pid).caps, selfProcess, proctab(pid).selfProcessHandle);
            if not Capability_ABI.Is_Handle_Word (proctab(pid).selfProcessHandle) then
                discardUnpublished (pid);
                return NO_PROCESS;
            end if;
        end;

        zeroize (addrtab(pid));
        -- A new address space in this slot: no CPU may keep translations it
        -- cached under the slot's tag for an earlier one.
        TLB_Context.Begin_Life (tagOf (pid));
        Mem_mgr.mapKernelMemIntoProcess (addrtab(pid));
        -- Every process reads the clock publication at its fixed address.
        declare
            mapped : Boolean;
        begin
            Clock_Page.Map (addrtab(pid), mapped);
            -- And the system publications beside it (docs/syscall-retirement.md).
            if mapped then
                Publication_Pages.Map (addrtab(pid), mapped);
            end if;
            -- And its own readiness counters (KERN-013), identity and
            -- thread counts; the main thread counts in slot 0.
            if mapped then
                Readiness_Pages.Create
                  (addrtab(pid), Process_Identities.To_Word (identityOf (pid)),
                   proctab(pid).readinessFrame, proctab(pid).threadCountFrames);
                mapped := proctab(pid).readinessFrame /= Readiness_Pages.No_Frame;
            end if;
            if mapped then
                proctab(pid).threadSlots := Thread_Slots.Main_Only;
                threadOf (pid).countSlot := Readiness_Publication.Main_Thread_Slot;
                threadOf (pid).callCounter := Readiness_Pages.Line
                  (proctab(pid).threadCountFrames, Readiness_Publication.Main_Thread_Slot);
            end if;
            if not mapped then
                discardUnpublished (pid);
                return NO_PROCESS;
            end if;
        end;
        -- Add a page for the process' stack
        tryAddPage (proctab(pid), procStack - Virtmem.PAGE_SIZE, stackFrame, allocation);
        if allocation /= Page_Added then
            discardUnpublished (pid);
            return NO_PROCESS;
        end if;
        proctab(pid).numStackFrames := 1;

        return pid;
    end create;

    ---------------------------------------------------------------------------
    -- This is where READY processes continue executing after the scheduler
    --  puts them in the RUNNING state. Note that the scheduler acquires the
    --  proctab lock in schedule;, but we must release that lock here.
    -- @TODO annotate that a process used its full time-slice here so we can
    --  de-prioritize it.
    ---------------------------------------------------------------------------
    procedure yield
    is
    begin
        -- println ("Process.yield: acquiring proctab lock");
        Spinlocks.enterCriticalSection (lock);

        Scheduler.enter;

        -- continue execution here after context switch back to this process.
        -- println ("Process.yield: releasing proctab lock");
        Spinlocks.exitCriticalSection (lock);
    end yield;

    -- Whether the thread running on cpu should give way now: to an earlier
    -- deadline queued here (by more than the margin), or, for the idle
    -- thread, to any work here or work it could take from another CPU.
    function shouldYieldCPU (tid : ThreadID; cpu : Natural) return Boolean is
        Local : constant Unsigned_64 := Queues.headKey (cpuReadyLists (cpu));
    begin
        if threadtab (tid).idle then
            return Local /= Virtual_Deadlines.Idle_Key or else
              (Build.Work_Stealing and then stealableWorkElsewhere (cpu));
        end if;
        return Virtual_Deadlines.Preempts (Local, runKeyOf (tid), marginTicks);
    end shouldYieldCPU;

    -- An idle CPU that stays idle runs at Idle_Key. A placement elsewhere
    -- may have claimed it (placeOn sets the claimed thread's key and sends
    -- the reschedule IPI) for a thread another CPU then took; the claim
    -- must not outlive that, or every later wake here compares against
    -- the claimed key, does not preempt the idle thread and waits for the
    -- next timer tick (measured: about 1 in 100 hda.drv period interrupts
    -- waited 0.25-1.8 ms on an idle CPU). Caller holds lock.
    procedure settleIdleKey (tid : ThreadID; cpu : Natural) is
    begin
        cpuRunningKey (cpu) := Virtual_Deadlines.Settled_Key
          (Keeps_Idle => threadtab (tid).idle, Current => cpuRunningKey (cpu));
    end settleIdleKey;

    procedure serviceReschedule is
        cpuData : PerCPUData.PerCPUData with Import, Volatile,
          Address => PerCPUData.getPerCPUDataAddr;
    begin
        if not cpuData.needReschedule then return; end if;
        Spinlocks.enterCriticalSection (lock);
        cpuData.needReschedule := False;
        if cpuData.currentThread /= NO_THREAD and then
           threadtab (cpuData.currentThread).state = RUNNING and then
           shouldYieldCPU (cpuData.currentThread, cpuData.cpuNum)
        then
            cpuAccounting(cpuData.cpuNum).Reason := Higher_Priority;
            Scheduler.enter;
        elsif cpuData.currentThread /= NO_THREAD then
            settleIdleKey (cpuData.currentThread, cpuData.cpuNum);
        end if;
        Spinlocks.exitCriticalSection (lock);
    end serviceReschedule;

    procedure serviceTimerPreemption is
        PID : constant ProcessID := PerCPUData.getCurrentPID;
        me : constant ThreadID := PerCPUData.getCurrentThread;
        CPU : constant Natural := PerCPUData.getCPUNumber;
    begin
        if PID = NO_PROCESS then return; end if;
        Spinlocks.enterCriticalSection (lock);
        Scheduling_Turns.Count (threadtab (me).turnCounters, Scheduling_Turns.Timer_Opportunity);
        accountBoundary (PerCPUData.getCurrentThread, PerCPUData.getCurrentThread, Accounting_Checkpoint);
        if shouldYieldCPU (me, CPU) then
            cpuAccounting(CPU).Reason := Higher_Priority;
            Scheduler.enter;
        elsif threadtab (me).idle then
            settleIdleKey (me, CPU);
        elsif not threadtab (me).idle and then
          Scheduling_Turns.Remaining (cpuAccounting(CPU).Turn) = 0
        then
            -- Slice used up: the new deadline goes behind anything queued
            -- here that is due by then; otherwise keep running on it.
            if Queues.headKey (cpuReadyLists (CPU)) <=
              NORMAL_BAND + Virtual_Deadlines.Refill (nowDeadline, sliceTicks)
            then
                cpuAccounting(CPU).Reason := Quantum_Expired;
                Scheduler.enter;
            else
                refillSlice (me);
                Scheduling_Turns.Move (threadtab (me).savedTurn, cpuAccounting(CPU).Turn);
                cpuRunningKey (CPU) := runKeyOf (me);
            end if;
        end if;
        Spinlocks.exitCriticalSection (lock);
    end serviceTimerPreemption;

    ---------------------------------------------------------------------------
    -- ready
    -- Move a process into the ready list and change its state to READY
    ---------------------------------------------------------------------------
    function placementFor (tid : ThreadID) return Natural is
        package VD renames Virtual_Deadlines;
        Last : constant VD.CPU := VD.CPU (cpuReadyLists'Last);
        Running, Queued : VD.CPU_Keys (0 .. Last);
        Allowed : VD.CPU_Flags (0 .. Last);
    begin
        for C in cpuReadyLists'Range loop
            Running (VD.CPU (C)) := cpuRunningKey (C);
            Queued (VD.CPU (C)) := Queues.headKey (cpuReadyLists (C));
            Allowed (VD.CPU (C)) := Build.Work_Stealing and then cpuOnline (C);
        end loop;
        return Natural (VD.Place
          (Home    => VD.CPU (threadtab (tid).cpu),
           Wakee   => Unsigned_64'Min (runKeyOf (tid), VD.Deadline'Last),
           -- A thread still switching out on its CPU (woken as it blocks)
           -- must not run elsewhere before it has stopped there.
           Pinned  => threadtab (tid).pinned or else threadtab (tid).idle or else
                      Process_Lifetime.Executing (threadtab (tid).lifetime),
           Running => Running,
           Queued  => Queued,
           Allowed => Allowed,
           Margin  => marginTicks));
    end placementFor;

    -- Join cpu's ready list in deadline order; no preemption decision.
    procedure enqueueOn (tid : ThreadID; cpu : Natural) is
        ret : ThreadID;
    begin
        threadtab (tid).cpu := cpu;
        Queues.insertByKey (cpuReadyLists (cpu), tid, runKeyOf (tid), ret);
        if ret /= tid then
            raise ProcessException with "Process.enqueueOn: Error adding pid to ready list.";
        end if;
    end enqueueOn;

    procedure placeOn (tid : ThreadID; cpu : Natural) is
        pid  : constant ProcessID := processOf (tid);
        key  : constant Unsigned_64 := runKeyOf (tid);
        here : constant Natural := PerCPUData.getCPUNumber;
    begin
        if pid /= NO_PROCESS and then proctab (pid).domainFrozen
          and then not threadtab (tid).idle
        then
            threadtab (tid).state := SUSPENDED;
            threadtab (tid).frozenByDomain := True;
            return;
        end if;
        enqueueOn (tid, cpu);
        if Virtual_Deadlines.Preempts (key, cpuRunningKey (cpu), marginTicks) then
            if cpu /= here then
                -- Claimed: later placements before cpu schedules look elsewhere.
                if cpuRunningKey (cpu) = Virtual_Deadlines.Idle_Key then
                    cpuRunningKey (cpu) := key;
                end if;
                IPI.sendReschedule (cpu);
            elsif PerCPUData.getCurrentThread /= NO_THREAD then
                -- Serviced at syscall or interrupt return.
                setNeedReschedule : declare
                    cpuData : PerCPUData.PerCPUData with
                        Import, Volatile, Address => PerCPUData.getPerCPUDataAddr;
                begin
                    cpuData.needReschedule := True;
                end setNeedReschedule;
            end if;
        elsif cpu = here and then PerCPUData.getCurrentThread /= NO_THREAD and then
          Build.OneShot_Scheduling
        then
            armSliceAlarm;
        end if;
    end placeOn;

    ---------------------------------------------------------------------------
    -- ready
    -- A woken thread keeps its deadline and the rest of its slice, even a
    -- deadline already passed, and joins the ready list of the CPU where it
    -- can run soonest (placementFor).
    ---------------------------------------------------------------------------
    procedure ready (tid : ThreadID)
    is
        target : Natural;
    begin
        if threadtab (tid).state = INVALID or else
           Process_Lifetime.Closing (threadtab (tid).lifetime)
        then
            return; -- A queued notification cannot restart a retiring task.
        end if;
        -- A new budget period may have begun while it slept.
        accountRealtime (tid, Running => False);
        threadtab (tid).readyTSC := x86.rdtsc;
        threadtab (tid).queuedTSC := threadtab (tid).readyTSC;
        threadtab (tid).readiness := Awakened;
        target := placementFor (tid);
        Trace.Emit (Trace.EVENT_READY, Unsigned_64(tid), Unsigned_64(target));
        threadtab (tid).state := READY;
        placeOn (tid, target);
    end ready;


    procedure readySync (tid : ThreadID)
    is
        here : constant Natural := PerCPUData.getCPUNumber;
    begin
        if threadtab (tid).state = INVALID or else
           Process_Lifetime.Closing (threadtab (tid).lifetime)
        then
            return;
        end if;
        if threadtab (tid).pinned or else threadtab (tid).idle or else
           Process_Lifetime.Executing (threadtab (tid).lifetime) or else
           not cpuOnline (here) or else
           proctab (processOf (tid)).domainFrozen
        then
            ready (tid);
            return;
        end if;
        accountRealtime (tid, Running => False);
        if Trace.IsEnabled then
            threadtab (tid).readyTSC := x86.rdtsc;
            threadtab (tid).queuedTSC := threadtab (tid).readyTSC;
            Trace.Emit (Trace.EVENT_READY, Unsigned_64(tid), Unsigned_64(here));
        else
            threadtab (tid).readyTSC := 0;
            threadtab (tid).queuedTSC := 0;
        end if;
        threadtab (tid).readiness := Awakened;
        threadtab (tid).state := READY;
        -- Queued only: no preemption, no reschedule interrupt and no slice
        -- alarm. The waker blocks next and hands this CPU over
        -- (yieldToSyncWakee). A waker that runs on instead gives way when a
        -- timer interrupt finds the wakee due, as for any thread queued here.
        enqueueOn (tid, here);
        threadtab (PerCPUData.getCurrentThread).syncWakee := tid;
    end readySync;

    procedure yieldToSyncWakeeLocked is
        me : constant ThreadID := PerCPUData.getCurrentThread;
        here : constant Natural := PerCPUData.getCPUNumber;
        wakee : constant ThreadID := threadtab (me).syncWakee;
    begin
        threadtab (me).syncWakee := NO_THREAD;
        if wakee /= NO_THREAD and then wakee /= me and then
           threadtab (wakee).state = READY and then threadtab (wakee).cpu = here and then
           not Process_Lifetime.Closing (threadtab (wakee).lifetime) and then
           not proctab (processOf (wakee)).domainFrozen and then
           threadtab (me).state /= RUNNING and then
           Domains.Can_Schedule_On_CPU (here, processOf (wakee))
        then
            Queues.detach (cpuReadyLists (here), wakee);
            directSwitch (me, wakee);
        else
            Scheduler.enter;
        end if;
    end yieldToSyncWakeeLocked;

    procedure handoffDirectLocked (wakee : ThreadID) is
        me   : constant ThreadID := PerCPUData.getCurrentThread;
        here : constant Natural := PerCPUData.getCPUNumber;
    begin
        threadtab (me).syncWakee := NO_THREAD;
        if wakee /= NO_THREAD and then wakee /= me and then
           not threadtab (wakee).pinned and then not threadtab (wakee).idle and then
           not Process_Lifetime.Executing (threadtab (wakee).lifetime) and then
           not Process_Lifetime.Closing (threadtab (wakee).lifetime) and then
           not proctab (processOf (wakee)).domainFrozen and then
           cpuOnline (here) and then
           threadtab (me).state /= RUNNING and then
           Domains.Can_Schedule_On_CPU (here, processOf (wakee))
        then
            accountRealtime (wakee, Running => False);
            if Trace.IsEnabled then
                threadtab (wakee).readyTSC := x86.rdtsc;
                Trace.Emit (Trace.EVENT_READY, Unsigned_64 (wakee), Unsigned_64 (here));
            else
                threadtab (wakee).readyTSC := 0;
            end if;
            threadtab (wakee).cpu := here;
            directSwitch (me, wakee);
        else
            ready (wakee);
            Scheduler.enter;
        end if;
    end handoffDirectLocked;

    procedure yieldToSyncWakee is
    begin
        Spinlocks.enterCriticalSection (lock);
        yieldToSyncWakeeLocked;
        Spinlocks.exitCriticalSection (lock);
    end yieldToSyncWakee;

    function generationOf (pid : ProcessID) return Capabilities.Generation is
      (if pid = NO_PROCESS then 0
       else Capabilities.Generation (Process_Table.Generation_Of (pid)) +
            Capabilities.INITIAL_GENERATION);

    function identityOf (pid : ProcessID) return Process_Identities.Identity is
      (if pid = NO_PROCESS then Process_Identities.No_Identity
       else Process_Identities.Encode
              (Process_Identities.Slot (pid),
               Process_Identities.Generation (generationOf (pid))));

    procedure resolveIdentity (id         : Process_Identities.Identity;
                               pid        : out ProcessID;
                               generation : out Capabilities.Generation)
    is
        use Process_Identities;
        slot : constant Process_Identities.Slot := Slot_Of (id);
        candidate : ProcessID;
    begin
        pid := NO_PROCESS;
        generation := 0;
        if slot = 0 or else slot > Unsigned_64 (ProcessID'Last) then
            return;
        end if;
        candidate := ProcessID (slot);
        if not Process_Table.Present (candidate) or else
           Generation_Of (id) /= Unsigned_64 (generationOf (candidate))
        then
            return;
        end if;
        pid := candidate;
        generation := generationOf (candidate);
    end resolveIdentity;

    function processOfIdentity (id : Process_Identities.Identity) return ProcessID is
        pid : ProcessID;
        ignore : Capabilities.Generation;
    begin
        resolveIdentity (id, pid, ignore);
        return pid;
    end processOfIdentity;

    function threadGenerationOf (tid : ThreadID) return Capabilities.Generation is
      (if tid = NO_THREAD then 0
       else Capabilities.Generation (Thread_Table.Generation_Of (Natural (tid))) +
            Capabilities.INITIAL_GENERATION);

    ---------------------------------------------------------------------------
    -- Process table adapter
    ---------------------------------------------------------------------------
    procedure lockProcessTable is
    begin
        Spinlocks.enterCriticalSection (processTableLock);
    end lockProcessTable;

    procedure unlockProcessTable is
    begin
        Spinlocks.exitCriticalSection (processTableLock);
    end unlockProcessTable;

    ---------------------------------------------------------------------------
    -- Per-process state (process.ads). States : the retained records;
    -- Fresh_State : their first value, never written; Unused_State : what a
    -- slot never allocated reads (its mailbox is closed; only its lock is
    -- ever written, so it must not be Fresh_State).
    ---------------------------------------------------------------------------
    States       : Process_States.Store;
    Fresh_State  : aliased constant Process_State := (others => <>);
    Unused_State : aliased Process_State;
    stateLock    : Spinlocks.Spinlock;

    function allocateStateBlock
      (Bytes, Alignment : System.Storage_Elements.Storage_Count)
       return System.Address
    is
        Addr : System.Address;
    begin
        -- Buddy blocks are aligned to their size, at least a page.
        if Alignment > Storage_Count (Virtmem.PAGE_SIZE) then
            return System.Null_Address;
        end if;
        BuddyAllocator.alloc (BuddyAllocator.getOrder (Bytes), Addr);
        return Addr;
    end allocateStateBlock;

    procedure ensureState (pid : ProcessID; ok : out Boolean) is
        value  : Process_States.Element_Access;
        result : Process_States.Allocation_Result;
        use type Process_States.Allocation_Result;
    begin
        Spinlocks.enterCriticalSection (stateLock);
        Process_States.Ensure
          (States, pid, Fresh_State, Process_States.Maximum_Blocks, value, result);
        Spinlocks.exitCriticalSection (stateLock);
        ok := result = Process_States.Existing or else result = Process_States.Added;
    end ensureState;

    function stateOf (pid : ProcessID) return not null access Process_State is
        value : constant Process_States.Element_Access := Process_States.Find (States, pid);
        use type Process_States.Element_Access;
    begin
        if value = null then
            return Unused_State'Access;
        end if;
        return value;
    end stateOf;

    function addrtab (pid : ProcessID) return P4_Ref is
      (P => stateOf (pid).rootTable'Access);
    function admissionLock (pid : ProcessID) return Lock_Ref is
      (L => stateOf (pid).admission'Access);
    function tableLock (pid : ProcessID) return Lock_Ref is
      (L => stateOf (pid).tables'Access);
    function rootPhysical (pid : ProcessID) return Virtmem.PhysAddress is
        root : constant System.Address := stateOf (pid).rootTable'Address;
    begin
        if To_Integer (root) >= Virtmem.KERNEL_BASE then
            return Virtmem.K2P (root);
        end if;
        return Virtmem.V2P (root);
    end rootPhysical;

    procedure allocTablePage (Page_Bytes : Natural; Addr : out System.Address) is
    begin
        BuddyAllocator.alloc
          (BuddyAllocator.getOrder (Storage_Count (Page_Bytes)), Addr);
    end allocTablePage;

    procedure freeTablePage (Page_Bytes : Natural; Addr : System.Address) is
    begin
        BuddyAllocator.free
          (BuddyAllocator.getOrder (Storage_Count (Page_Bytes)), Addr);
    end freeTablePage;

    -- The creation-time zero state (see create), without any generation:
    -- generations live in the table's ledger.
    privateFutexLockName : aliased String := "private-futex";
    listSlotLockName : aliased String := "list-slots";

    procedure resetProcessRecord (P : in out Process) is
        ignore : System.Address;
    begin
        ignore := Util.memset (P'Address, 0, Process'Size / 8);
        -- The handle table's empty state is not all zeros (its free list
        -- ends are No_Link). A reset record holds no table page: Release_All
        -- ran when its process ended.
        Process_Capabilities.Tables.Clear (P.caps);
        P.admitted := False;
        P.allowOwnedExecute := False;
        P.mainThread := NO_THREAD;
        P.domainSlot := Trust_Domains.System_Domain_Slot;
        P.domainId := Domain_Identities.System_Domain;
        P.domainFrozen := False;
        -- A zeroed lock would read as held by CPU 0.
        Spinlocks.Initialize (P.addressSpaceLock, addressSpaceLockName'Access);
        Spinlocks.Initialize (P.privateFutexLock, privateFutexLockName'Access);
        Spinlocks.Initialize (P.listSlotLock, listSlotLockName'Access);
    end resetProcessRecord;

    procedure lockAddressSpace (pid : ProcessID) is
    begin
        Spinlocks.enterCriticalSection (proctab(pid).addressSpaceLock);
    end lockAddressSpace;

    procedure unlockAddressSpace (pid : ProcessID) is
    begin
        Spinlocks.exitCriticalSection (proctab(pid).addressSpaceLock);
    end unlockAddressSpace;

    procedure resetThreadRecord (T : in out Thread) is
        ignore : System.Address;
    begin
        ignore := Util.memset (T'Address, 0, Thread'Size / 8);
        T.callCounter := uncountedCalls'Address;
        T.lifetime := Process_Lifetime.Initial_State;
        T.execution := (others => <>);
        T.savedTurn := Scheduling_Turns.Empty;
        T.turnCounters := [others => 0];
        T.shadow := Scheduling_Shadow.Empty_Reservation;
        T.state := INVALID;
        T.process := NO_PROCESS;
    end resetThreadRecord;

    procedure lockThreadTable is
    begin
        Spinlocks.enterCriticalSection (threadTableLock);
    end lockThreadTable;

    procedure unlockThreadTable is
    begin
        Spinlocks.exitCriticalSection (threadTableLock);
    end unlockThreadTable;

    procedure reclaimTablePages is
    begin
        Process_Table.Reclaim (cpuOnline);
        Thread_Table.Reclaim (cpuOnline);
        Notifications.Reclaim;
        Created_Endpoints.Reclaim;
        Memory_Objects.Reclaim;
    end reclaimTablePages;

    ---------------------------------------------------------------------------
    -- stealableWorkElsewhere
    ---------------------------------------------------------------------------
    function stealableWorkElsewhere (cpu : Natural) return Boolean is
    begin
        for C in cpuReadyLists'Range loop
            if C /= cpu and then
              Queues.takeableKey (cpuReadyLists(C)) /= Virtual_Deadlines.Idle_Key
            then
                return True;
            end if;
        end loop;
        return False;
    end stealableWorkElsewhere;

    ---------------------------------------------------------------------------
    -- setLatencyContract
    ---------------------------------------------------------------------------
    procedure reserveRealtime
      (tid      : ThreadID;
       authority : Capabilities.Capability;
       budgetUs : Unsigned_32;
       periodUs : Unsigned_32;
       granted  : out Boolean)
    is
        package RA renames Realtime_Admission;
        package SB renames Scheduling_Budgets;
        covered : Boolean := False;
        onlineCPUs : Natural := 0;
        share : RA.Utilization;
    begin
        granted := False;
        -- The ledger's shape: a budget of at most half the period.
        if periodUs < 2 or else budgetUs = 0 or else
          Unsigned_64 (periodUs) > Unsigned_64 (RA.Microseconds'Last) or else
          Unsigned_64 (budgetUs) * 2 > Unsigned_64 (periodUs)
        then
            return;
        end if;
        Spinlocks.enterCriticalSection (lock);
        declare
            use type Capabilities.CapabilityType;
        begin
            -- The CAP_SCHEDULING the caller named (SET_LATENCY_CONTRACT's
            -- handle), never one found by searching its table.
            covered := authority.capType = Capabilities.CAP_SCHEDULING and then
              authority.object.ref in 1 .. Unsigned_64 (RA.Microseconds'Last) and then
              authority.object.param in 1 .. Unsigned_64 (RA.Microseconds'Last) and then
              RA.Covers (RA.Microseconds (authority.object.ref),
                         RA.Microseconds (authority.object.param),
                         RA.Microseconds (budgetUs), RA.Microseconds (periodUs));
        end;
        if covered then
            if threadtab (tid).rtAdmitted then
                RA.Release (realtimeAdmitted, threadtab (tid).rtShare);
                threadtab (tid).rtAdmitted := False;
            end if;
            for C in cpuOnline'Range loop
                if cpuOnline (C) then onlineCPUs := onlineCPUs + 1; end if;
            end loop;
            share := RA.Utilization_Of
              (RA.Microseconds (budgetUs), RA.Microseconds (periodUs));
            RA.Admit (realtimeAdmitted, share,
                      RA.CPU_Count (Natural'Max (1, Natural'Min (onlineCPUs, RA.Maximum_CPUs))),
                      granted);
            if granted then
                threadtab (tid).rtShare := share;
                threadtab (tid).rtLedger := SB.Create
                  (Budget     => SB.Allowance (budgetUs),
                   Now        => ledgerNow,
                   Dispatches => Scheduler_Timing.Realtime_Dispatches,
                   Interval   => SB.Period_Length (periodUs));
                threadtab (tid).rtAdmitted := True;
            end if;
        end if;
        Spinlocks.exitCriticalSection (lock);
    end reserveRealtime;

    procedure releaseReservation (tid : ThreadID) is
    begin
        Spinlocks.enterCriticalSection (lock);
        if threadtab (tid).rtAdmitted then
            Realtime_Admission.Release (realtimeAdmitted, threadtab (tid).rtShare);
            threadtab (tid).rtAdmitted := False;
            threadtab (tid).rtShare := 0;
        end if;
        Spinlocks.exitCriticalSection (lock);
    end releaseReservation;

    procedure setLatencyContract
        (tid      : ThreadID;
         class    : LatencyClass;
         periodUs : Unsigned_32;
         budgetUs : Unsigned_32;
         flags    : Unsigned_32)

    is
    begin
        threadtab (tid).latency :=
            (class    => class,
             periodUs => periodUs,
             budgetUs => budgetUs,
             flags    => flags);
    end setLatencyContract;


    ---------------------------------------------------------------------------
    -- suspend
    ---------------------------------------------------------------------------
    procedure suspend
    is
        me : constant ThreadID := PerCPUData.getCurrentThread;
    begin
        -- println ("Process.suspend: acquiring proctab lock");
        Spinlocks.enterCriticalSection (lock);

        -- Begin suspension and reschedule.
        threadtab (me).state := SUSPENDED;
        Scheduler.enter;

        -- Resume here when woken.
        -- Should only be woken when we can acquire the resource lock.
        -- println ("Process.suspend: releasing proctab lock");
        Spinlocks.exitCriticalSection (lock);
    end suspend;

    ---------------------------------------------------------------------------
    -- resume
    ---------------------------------------------------------------------------
    procedure resume (pid : ProcessID)
    is
        ignore : ProcessID;
    begin
        -- println ("Process.resume: acquiring proctab lock");
        Spinlocks.enterCriticalSection (lock);

        if Process_Lifetime.Closing (threadOf (pid).lifetime) then
            Spinlocks.exitCriticalSection (lock);
            return;
        end if;
        if threadOf (pid).state /= SUSPENDED then
            raise ProcessException with "Process.resume: Attempting to resume non-suspended process.";
        end if;

        ready (mainThreadOf (pid));
        Boot_Timeline.Note_Event (Natural (pid), Boot_Timeline.Resumed);

        -- println ("Process.resume: releasing proctab lock");
        Spinlocks.exitCriticalSection (lock);
    end resume;

    ---------------------------------------------------------------------------
    -- notify
    ---------------------------------------------------------------------------
    procedure notify (tid : ThreadID)
    is
        ignore : ProcessID;
    begin
        Spinlocks.enterCriticalSection (lock);

        if Process_Lifetime.Closing (threadtab (tid).lifetime) then
            Spinlocks.exitCriticalSection (lock);
            return;
        end if;
        if threadtab (tid).state = WAITINGFORREPLY or else
           threadtab (tid).state = RECEIVING
        then
            ready (tid);
        elsif threadtab (tid).state = READY or else
              threadtab (tid).state = RUNNING
        then
            --  Notification producers commonly perform a lock-free state
            --  observation before arriving here.  Another CPU may win the
            --  wakeup race before we acquire Process.lock.  Notifications
            --  are level-triggered by queued work/words, so that second wake
            --  is already satisfied and must be idempotent.
            null;
        else
            raise ProcessException with "Process.notify: process not in a waiting state.";
        end if;

        Spinlocks.exitCriticalSection (lock);
    end notify;


    procedure sleep (us : Time.Duration) is
    begin
        Wait_Timers.Sleep (ticksOf (us));
    end sleep;

    ---------------------------------------------------------------------------
    -- This is where the scheduler will initially switch() to.
    ---------------------------------------------------------------------------
    procedure start
    is
    begin
        -- A new context has no suspended switch frame to restore its state.
        -- Keep interrupts masked until interruptReturn restores the initial
        -- RFLAGS together with CS/RSP through IRETQ.
        PerCPUData.resumeHandoff (Interrupt_State.Initial_Context);
        --  A context's first dispatch (docs/boot-timeline.md): the first of
        --  a process is when its first instruction runs.
        if Boot_Timeline.Recording then
            Boot_Timeline.Note_Event (Natural (PerCPUData.getCurrentPID),
                                      Boot_Timeline.First_Run);
        end if;
        -- println ("Process.start: releasing proctab lock");
        Spinlocks.exitCriticalSection (lock);
        -- Return to interruptReturn.
    end start;

    procedure aarch64ProcessStart is
    begin
        start;
    end aarch64ProcessStart;

    ---------------------------------------------------------------------------
    -- switch
    -- Save the outer critical section's restoration policy on this context's
    -- stack. numCLI remains CPU-local: Process.lock is handed across the
    -- switch with interrupts disabled. All callers use that same handoff.
    ---------------------------------------------------------------------------
    procedure switch (oldProc : in System.Address; newProc : in System.Address)
    is
        procedure switchRegisters (oldContext, newContext : System.Address)
            with Import => True, Convention => C,
                 External_Name => "asm_switch_to";
        saved : constant Interrupt_State.Context := PerCPUData.captureHandoff;
    begin
        switchRegisters (oldProc, newProc);

        -- Re-read GS after resumption: the task may have migrated. Using the
        -- old CPU's address here would corrupt another CPU's lock state.
        PerCPUData.resumeHandoff (saved);
    end switch;

    ---------------------------------------------------------------------------
    -- createFirstProcess
    -- The first process (called init in other systems) just makes syscalls to
    --  start running the first executable from disk.
    ---------------------------------------------------------------------------
    procedure createFirstProcess
    is
        initAddr : System.Address;
        initSize : Storage_Count;

        InitImageTooBigException : exception;
        allocation : Page_Allocation_Result;

        pid          : ProcessID;
        imageFrame : Process_Frames.Process_Frame;
    begin
        Process_Arch.Get_First_Process_Image (initAddr, initSize);
        if initSize > Virtmem.PAGE_SIZE then
            raise InitImageTooBigException with "Init image is too big to fit in one page.";
        end if;

        -- @TODO put the stack way up on top of lower-half like a real process.
        pid := create (procStart   => To_Address(0),
                       ppid        => 1,
                       name        => "init            ",
                       procStack   => PROCESS_STACK_TOP_VIRT,
                       stackSize   => INIT_PROCESS_STACK_SIZE,
                       imageFrames => 1,
                       handleLimit => Process_Capabilities.Tables.Default_Limit);

        if pid = NO_PROCESS then
            raise ProcessException with "Insufficient memory for bootstrap process";
        end if;

        -- add page to process, copy the init image to it
        tryAddPage (proc    => proctab(pid),
                 mapTo   => To_Address(0),
                 frame   => imageFrame,
                 result  => allocation,
                 flags   => Virtmem.PG_USERCODE);
        if allocation /= Page_Added then
            discardUnpublished (pid);
            raise ProcessException with "Insufficient memory for bootstrap image";
        end if;

        Kernel_Window.Write (imageFrame, 0, initAddr, initSize);
        x86.invalidateICacheAllIS;

        publish (pid);
        resume (pid);

    end createFirstProcess;

    ---------------------------------------------------------------------------
    -- getParent
    ---------------------------------------------------------------------------
    function getParent (pid : in ProcessID) return ProcessID
    is
    begin
        return proctab(pid).ppid;
    end getParent;

    ---------------------------------------------------------------------------
    -- switchAddressSpace
    ---------------------------------------------------------------------------
    procedure switchAddressSpace (pid : in ProcessID)
    is
    begin
        TLB_Context.Load_Process (Unsigned_64 (rootPhysical (pid)), tagOf (pid));
    end switchAddressSpace;

    procedure restoreAddressSpace (saved : in Unsigned_64)
    is
        package Tags renames Address_Space_Tags;
        tag : constant Tags.Tag := Tags.Tag_Of (saved);
        pid : ProcessID;
    begin
        if not TLB_Context.Enabled or else tag = Tags.Kernel_Tag then
            -- The kernel's tables, or a CPU without tags (each load drops
            -- translations, as it always did).
            if saved = Unsigned_64 (Mem_mgr.kernelRoot) then
                Mem_mgr.switchAddressSpace;
            else
                TLB_Context.Load_Raw (saved);
            end if;
            return;
        end if;
        if tag > TLB_Context.Slot_Tag'Last then
            raise ProcessException with "interrupted CR3 holds no process tag";
        end if;
        pid := ProcessID (tag - TLB_Context.Slot_Tag'First);
        if Tags.Root_Of (saved) /= Unsigned_64 (rootPhysical (pid)) then
            raise ProcessException with "interrupted CR3 is not its PID's page tables";
        end if;
        TLB_Context.Load_Process (Tags.Root_Of (saved), tagOf (pid));
    end restoreAddressSpace;

    ---------------------------------------------------------------------------
    -- killProcess
    ---------------------------------------------------------------------------
    function killProcess (pid : ProcessID;
                          expectedGeneration : Capabilities.Generation := 0)
                          return Boolean is
        accepted : Boolean := False;
    begin
        if pid = NO_PROCESS then return False; end if;
        -- Close admission and request stop in admissionLock -> Process.lock
        -- order. No resources are reclaimed by this caller.
        Spinlocks.enterCriticalSection (admissionLock (pid));
        Spinlocks.enterCriticalSection (lock);
        if proctab(pid).admitted and then threadOf (pid).mode = USER and then
           threadOf (pid).state /= INVALID and then
           (expectedGeneration = 0 or else
            expectedGeneration = generationOf (pid))
        then
            -- A fault in any thread ends the process: stop every thread.
            declare
                t : ThreadID := mainThreadOf (pid);
            begin
                while t /= NO_THREAD loop
                    Process_Lifetime.Request_Stop (threadtab (t).lifetime);
                    t := threadtab (t).nextSibling;
                end loop;
            end;
            wakeReaper;
            IPI.broadcastReschedule;
            accepted := True;
        end if;
        Spinlocks.exitCriticalSection (lock);
        Spinlocks.exitCriticalSection (admissionLock (pid));
        return accepted;
    end killProcess;

    -- Caller holds Process.lock. Every thread of p has stopped and awaits
    -- retirement (a process is reaped only when none of its threads can
    -- still be on a CPU using its address space).
    function allThreadsReapable (p : ProcessID) return Boolean is
        t : ThreadID := mainThreadOf (p);
    begin
        if t = NO_THREAD then
            return False;
        end if;
        while t /= NO_THREAD loop
            if not Process_Lifetime.Can_Reap (threadtab (t).lifetime) then
                return False;
            end if;
            t := threadtab (t).nextSibling;
        end loop;
        return True;
    end allThreadsReapable;

    -- Caller holds Process.lock; t can be reaped. Take it off every
    -- scheduler list. INVALID rejects administrative operations.
    procedure claimThread (t : ThreadID) is
        claimed : Boolean;
    begin
        Process_Lifetime.Claim_Reap (threadtab (t).lifetime, claimed);
        if not claimed then
            raise ProcessException with "Retirement claim lost under process lock";
        end if;
        threadtab (t).state := INVALID;
        Queues.detach (cpuReadyLists(threadtab (t).cpu), t);
        if threadtab (t).rtAdmitted then
            Realtime_Admission.Release (realtimeAdmitted, threadtab (t).rtShare);
            threadtab (t).rtAdmitted := False;
            threadtab (t).rtShare := 0;
        end if;
    end claimThread;

    -- An exited thread of a live process: free it alone.
    procedure reclaimThread (t : ThreadID) is
        finished : Boolean;
    begin
        Wait_Timers.Cancel (t);
        freeGuardedKernelStack (t);
        Spinlocks.enterCriticalSection (lock);
        Process_Lifetime.Finish_Reap (threadtab (t).lifetime, finished);
        if not finished then
            raise ProcessException with "Thread reclamation without retirement claim";
        end if;
        Thread_Table.Release (Natural (t));
        extraThreads := extraThreads - 1;
        Spinlocks.exitCriticalSection (lock);
    end reclaimThread;

    procedure retirementWorker is
        victim : ProcessID;
        victimThread : ThreadID;
        dmaVictim : ProcessID;
    begin
        loop
            -- Free table pages emptied by earlier retirements whose grace
            -- period has passed (outside Process.lock; the table lock only
            -- nests the buddy allocator's lock).
            reclaimTablePages;
            victim := NO_PROCESS;
            victimThread := NO_THREAD;
            Spinlocks.enterCriticalSection (lock);
            for p in ProctabRange loop
                if proctab(p).admitted and then allThreadsReapable (p) then
                    -- Admission was closed before this claim; PID storage
                    -- remains reserved.
                    declare
                        t : ThreadID := mainThreadOf (p);
                    begin
                        while t /= NO_THREAD loop
                            claimThread (t);
                            t := threadtab (t).nextSibling;
                        end loop;
                    end;
                    victim := p;
                    exit;
                end if;
            end loop;
            if victim = NO_PROCESS then
                -- Threads that called THREAD_EXIT in still-live processes.
                for n in 1 .. Thread_Table.High_Water loop
                    if threadtab (ThreadID (n)).exiting and then
                       Process_Lifetime.Can_Reap (threadtab (ThreadID (n)).lifetime)
                    then
                        victimThread := ThreadID (n);
                        claimThread (victimThread);
                        -- Unlink from its process (never the main thread).
                        declare
                            p : constant ProcessID := processOf (victimThread);
                            t : ThreadID := mainThreadOf (p);
                        begin
                            while t /= NO_THREAD loop
                                if threadtab (t).nextSibling = victimThread then
                                    threadtab (t).nextSibling :=
                                      threadtab (victimThread).nextSibling;
                                    exit;
                                end if;
                                t := threadtab (t).nextSibling;
                            end loop;
                            -- Its quota slot was returned at THREAD_EXIT.
                        end;
                        exit;
                    end if;
                end loop;
            end if;
            DMA.Take_Ready (dmaVictim);
            if dmaVictim /= NO_PROCESS then
                Spinlocks.exitCriticalSection (lock);
                Teardown.releaseDMAAllocations (dmaVictim);
                -- A claimed process/thread must still be reclaimed below.
                if victimThread /= NO_THREAD then
                    reclaimThread (victimThread);
                elsif victim /= NO_PROCESS then
                    reclaimProcess (victim);
                end if;
                yield;
            elsif victimThread /= NO_THREAD then
                Spinlocks.exitCriticalSection (lock);
                reclaimThread (victimThread);
                yield;
            elsif victim = NO_PROCESS and then Memory_Objects.Reap_Pending then
                -- Exits' memory-object frames, a chunk per turn between the
                -- processes reclaimed (only this worker queues them, so the
                -- check under this lock loses no wakeup).
                Spinlocks.exitCriticalSection (lock);
                Memory_Objects.Reap_Chunk;
                yield;
            elsif victim = NO_PROCESS then
                -- No polling and no lost wakeup: request/CPU-stop uses this
                -- same process lock to ready the suspended worker.
                threadOf (ReaperPID).state := SUSPENDED;
                Scheduler.enter;
                Spinlocks.exitCriticalSection (lock);
            else
                Spinlocks.exitCriticalSection (lock);
                reclaimProcess (victim);
                -- One chunk of earlier exits' frames between reclamations.
                Memory_Objects.Reap_Chunk;
                yield;
            end if;
        end loop;
    end retirementWorker;

    procedure reclaimProcess (pid : ProcessID) is
        ptPace : Interrupt_Windows.Pace := Interrupt_Windows.Start;
        procedure freePageTableFrame (addr : Virtmem.PhysAddress) is
        begin
            BuddyAllocator.freeFrame (addr);
            Interrupt_Windows.Point (ptPace);
        end freePageTableFrame;
        procedure deleteP4 is new Virtmem.deleteP4 (freePageTableFrame);
        pidReusable, finished : Boolean;
        grantDeferred : Boolean := False;
        -- Memory objects of its creation that the reaper frees after this
        -- (Memory_Objects.Reap_Chunk): their charge is still on its account.
        memoryDeferred : Boolean := False;
        ownedRetired : Natural := 0;
        parent : constant ProcessID := proctab(pid).ppid;
        parentGen : constant Capabilities.Generation :=
            proctab(pid).parentGeneration;
        termination : constant Process_Launch.Termination_Report :=
            proctab(pid).termination;
        -- Captured before Invalidate bumps it for the next occupant.
        lifeGeneration : constant Capabilities.Generation := generationOf (pid);
        exitMsg : Message := NULL_MESSAGE;
        manager : ProcessID := NO_PROCESS;
        exitWakes : Reports.Exit_Wakes;
        -- Kept for the residue check below (the record's field is cleared
        -- when the account closes).
        account : constant Memory_Accounting.Identity := proctab(pid).memoryAccount;

        -- EVENT_CHILD_EXIT: the identity of the life that ended (its
        -- generation captured above), termination kind, exit code.
        procedure setExitReport is
        begin
        if Build.Syscall_Census then
            Syscall_Census.Report_Exit (pid);
        end if;
            exitMsg.tag := (label => IPC_Labels.EVENT_CHILD_EXIT,
                            length => Process_Launch.Child_Exit_Words,
                            protocol => 0, ipc => <>, reserved => 0);
            exitMsg.words(0) := Process_Identities.To_Word (Process_Identities.Encode
              (Process_Identities.Slot (pid),
               Process_Identities.Generation (lifeGeneration)));
            exitMsg.words(1) :=
                Process_Launch.Termination_Kind'Enum_Rep (termination.kind);
            exitMsg.words(2) := termination.code;
        end setExitReport;
    begin
        println ("Process.reclaimProcess: stopped PID" & Integer'Image (Integer (pid)));
        -- Barrier against any remote administrative operation (ALLOC_DMA,
        -- INSTALL_CAPABILITY, ENABLE_IRQ) that passed Closing under
        -- admissionLock before killProcess set Request_Stop (E1 HIGH-2).
        Spinlocks.enterCriticalSection (admissionLock (pid));
        Spinlocks.exitCriticalSection (admissionLock (pid));
        -- Worker owns its own stack and runs on kernel page tables. The
        -- victim's execution presence is zero; cleanup holds no global lock.
        Created_Endpoints.Retire_Process (pid);
        Reports.closeReports (pid);
        -- Its debug sessions (DBG-001), as target or viewer: views go while
        -- its page tables still exist, and their pins with them.
        Debug_Sessions.Process_Ended (pid);
        -- Its VMs (VMM-001): every nested-table pin on its frames goes before
        -- its page tables and frames are freed.
        VM_Objects.Process_Ended (pid);
        --  Unregister IRQ and service registrations. Device vectors
        --  are retired, not freed: the device may still send until the
        --  device manager masks it and releases them.
        --  A level line it still had to acknowledge is opened for the
        --  remaining owners, or masked when none remains (Interrupt_Lines).
        if pid /= NO_PROCESS then
            Interrupt_Lines.Release_Process (Unsigned_64 (pid));
        end if;
        Device_Interrupts.retireProcess (pid);
        -- Its devices' IOMMU domains may be bound again; their mappings go
        -- with its DMA blocks (Process.DMA, unmap then invalidate).
        DMA_Remapping.Release_Owner (Process_Identities.To_Word (identityOf (pid)));
        -- Its platform-pool claims (its devices are unbound) and its pool
        -- mapping records (its address space goes next) (ACPI-POOL-001).
        Platform_Pool.Release_Process (pid);
        Publication_Pages.Clear_Identity (Process_Identities.To_Word (identityOf (pid)));
        Reports.Clear_Manager (pid);

        -- Bump the generation counter to invalidate caps held by others.  A
        -- PID whose generation space is exhausted must never be reused: doing
        -- so would make terminal-generation capabilities valid for the new
        -- process occupying that PID.
        declare
            saturated : Boolean;
        begin
            Process_Table.Invalidate (pid, saturated);
            pidReusable := not saturated;
        end;

        -- A grant mapping pins its backing frames. Retain this dead process's
        -- PID (and therefore its authoritative grant records) until every
        -- borrower has returned.  The address space itself can still be torn
        -- down now; BuddyAllocator defers freeing the pinned data frames.
        Teardown.prepareGrantProtectedTeardown
          (pid         => pid,
           pidReusable => pidReusable,
           deferred    => grantDeferred);

        -- DMA cleanup is deferred until CPU address-space teardown and all
        -- acquired grants have retired, then serviced in bounded worker steps.

        -- The notifications it holds the Wait right of end first (their
        -- waiters return Ended, their charge comes back).
        Notifications.Release_Held (pid);
        -- The endpoints it holds the receive right of end too (its threads
        -- are stopped: nothing can move a right out of its table now), and
        -- their charge comes back (IPC revision 2, S2b).
        Created_Endpoints.Release_Held (pid);
        -- Its memory objects (IPC revision 2, S3a; Process.Memory_Objects):
        -- (1) what its threads had in flight, from where they stopped; (2)
        -- its handles, each counted out; (3) its creations' creator exit.
        -- Before the table and the account go: their refunds go to it.
        Memory_Objects.Release_Held (pid, memoryDeferred);
        -- Release the capability table (every page), before the memory
        -- account closes: the refund goes to it.
        Spinlocks.enterCriticalSection (tableLock (pid));
        Process_Capabilities.Tables.Release_All (proctab(pid).caps);
        Spinlocks.exitCriticalSection (tableLock (pid));
        -- Every endpoint and notification charge came back with its
        -- object's end (the charge follows the handle that ends it). Close
        -- the account: no refund or charge changes it after this, and the
        -- PID's next process starts with its own. One left over is an
        -- object orphaned without that handle, and that is a kernel bug:
        -- the console names it and each orphan, and every headless test
        -- fails on the line (tests/headless/run.sh). A release kernel goes
        -- on: the orphan's id stays taken, nothing else is lost.
        declare
            left : Object_Charges.Held_Counts;
            who : Charges.Payer;
        begin
            Charges.Close (pid, left, who);
            if Object_Charges.Leaked (left) then
                println ("TEARDOWN-CHARGE-LEAK: pid" & pid'Image & " endpoints" &
                         left (Object_Charges.Endpoint_Object)'Image & " notifications" &
                         left (Object_Charges.Notification_Object)'Image);
                Created_Endpoints.Report_Orphans (who);
                Notifications.Report_Orphans (who);
            end if;
        end;
        forgetImageCharge (pid);
        if proctab(pid).memoryAccount /= 0 then
            declare
                closed : Boolean;
            begin
                Memory_Accounting.Close (proctab(pid).memoryAccount, closed);
                if not closed then raise ProcessException with "Account close failed"; end if;
                proctab(pid).memoryAccount := 0;
            end;
        end if;

        if threadOf (pid).mode = USER then
            declare
                -- The frames, taken off the process under the lock.
                retiring : FrameLists.List;
                retiredFrames : Natural := 0;
                pace : Interrupt_Windows.Pace := Interrupt_Windows.Start;
            begin
                -- Physical-mapping admission walks owned-region inventory
                -- (frame nodes reached through region descriptors) under
                -- Owned_Memory's lock: the descriptors go under it together
                -- with the list, so no traversal reaches a node freed below.
                Owned_Memory.Lock;
                retiring := proctab(pid).frames;
                retiredFrames := retiring.length;
                proctab(pid).frames := (head => null, tail => null,
                                        capacity => retiring.capacity, length => 0);
                Owned_Memory.Forget_Exited (pid, ownedRetired);
                Owned_Memory.Unlock;
                -- No lock held now: a large process's frames take
                -- milliseconds to free, so this CPU's interrupts get windows.
                while retiring.length > 0 loop
                    declare
                        F : constant Virtmem.PhysAddress := FrameLists.front (retiring);
                    begin
                        Kernel_Window.Zero (Process_Frames.Make (Unsigned_64 (F)));
                        BuddyAllocator.freeFrame (F);
                    end;
                    FrameLists.popFront (retiring);
                    Interrupt_Windows.Point (pace);
                end loop;
                FrameLists.delete (retiring);
                FrameLists.delete (proctab(pid).frames);
                if ownedRetired /= 0 or else retiredFrames /= 0 then
                    println ("Process.reclaimProcess: owned regions retired" &
                             Natural'Image (ownedRetired) &
                             " frames" & Natural'Image (retiredFrames));
                end if;
            end;

            -- Its boot-image mappings stop counting (Modules): pages whose
            -- last mapping that was go back to the buddy allocator.
            Modules.Forget_Process (pid);
            -- Need to unmap Kernel mem here so when we delete page tables we
            -- only delete the process' page tables.
            Mem_mgr.unmapKernelMemFromProcess (addrtab(pid));
            deleteP4 (addrtab(pid));
            Readiness_Pages.Release (proctab(pid).readinessFrame,
                                     proctab(pid).threadCountFrames);
            proctab(pid).pgTable := NO_PROCESS;
            -- Its shared image's frames (KERN-006): the last process to
            -- map them frees them.
            forgetImageShare (pid);
        end if;

        -- Every thread: withdraw futex waits, then free its kernel stack
        -- (remapping the guard page so the buddy allocator can reuse it).
        declare
            t : ThreadID := mainThreadOf (pid);
        begin
            while t /= NO_THREAD loop
                Wait_Timers.Cancel (t);
                freeGuardedKernelStack (t);
                t := threadtab (t).nextSibling;
            end loop;
        end;

        -- Every page charged to the account has come back by now, unless
        -- grant teardown was deferred (IPC-013 H1, review MC-2: a page a
        -- thread held in a call it never returned from stayed charged, and
        -- the closed account was never reclaimed). Say so if one has not.
        if account /= 0 and then not grantDeferred and then not memoryDeferred then
            declare
                live, inspected : Boolean;
                pages, limitPages : Memory_Accounting.Identity;
            begin
                Memory_Accounting.Inspect (account, live, pages, limitPages, inspected);
                if inspected and then pages /= 0 then
                    println ("Process.reclaimProcess: PID" & Integer'Image (Integer (pid)) &
                             " account still charged" & pages'Image & " pages");
                end if;
            end;
        end if;

        -- Keep the exit report for the parent and the process manager before
        -- the PID can be published: the PID is not reused until both have
        -- read it (docs/ipc-delivery.md). The manager hears of every
        -- retirement, whoever launched the process: it releases what
        -- services hold for it (netstack's channels and scopes).
        setExitReport;
        manager := Reports.Manager;
        Reports.recordExit
          (pid, exitMsg, parent, (if parent = NO_PROCESS then 0 else parentGen),
           manager, generationOf (manager), exitWakes);

        -- Retire before either immediate or grant-deferred PID publication.
        -- No access to proctab(pid) is allowed after publishing the PID free.
        -- Threads other than the main thread are released now; the main
        -- thread goes with the PID.
        Spinlocks.enterCriticalSection (lock);
        declare
            main : constant ThreadID := mainThreadOf (pid);
            t : ThreadID := main;
            following : ThreadID;
        begin
            while t /= NO_THREAD loop
                following := threadtab (t).nextSibling;
                Process_Lifetime.Finish_Reap (threadtab (t).lifetime, finished);
                if not finished then
                    raise ProcessException with "Reclamation without exclusive retirement claim";
                end if;
                if t /= main then
                    Thread_Table.Release (Natural (t));
                    extraThreads := extraThreads - 1;
                end if;
                t := following;
            end loop;
            threadtab (main).nextSibling := NO_THREAD;
            proctab(pid).threadCount := 0;
        end;
        proctab(pid).admitted := False;
        if not grantDeferred and then pidReusable then
            Reports.releaseRetiredPID (pid);
        end if;
        Spinlocks.exitCriticalSection (lock);

        if grantDeferred then
            Teardown.finishGrantProtectedTeardown (pid);
        end if;

        Reports.wakeExit (exitWakes);
    end reclaimProcess;

    ---------------------------------------------------------------------------
    -- recordExit
    ---------------------------------------------------------------------------
    procedure recordExit (pid : ProcessID; code : Process_Launch.Exit_Code) is
    begin
        if pid = NO_PROCESS then return; end if;
        -- killProcess requests stop on every thread under this lock, so the
        -- main thread's state says whether an ending already began.
        Spinlocks.enterCriticalSection (lock);
        if proctab(pid).admitted and then
           not Process_Lifetime.Closing (threadOf (pid).lifetime)
        then
            proctab(pid).termination :=
                (kind => Process_Launch.Exited, code => code);
        end if;
        Spinlocks.exitCriticalSection (lock);
    end recordExit;

    ---------------------------------------------------------------------------
    -- kill
    ---------------------------------------------------------------------------
    procedure kill (pid : in ProcessID)
    is
    begin
        if not killProcess (pid) then
            raise ProcessException with "Self termination request denied";
        end if;

        -- The stop request released the lock, but Scheduler.enter expects it
        -- held (the next process resuming from yield will release it).
        Spinlocks.enterCriticalSection (lock);

        -- Nothing to return to, go back to scheduler.
        Scheduler.enter;

        -- Should never actually get here.
        raise ProcessException with "Somehow returned from scheduler in Process.kill";
    end kill;

    ---------------------------------------------------------------------------
    -- createThread
    ---------------------------------------------------------------------------
    procedure createThread (entryPoint, userStack : System.Address;
                            argument, fsBase, clearTidAddress : Unsigned_64;
                            tid : out ThreadID;
                            slot : out Thread_Slots.Slot)
    is
        USER_LIMIT : constant Unsigned_64 := 16#0000_8000_0000_0000#;
        me   : constant ThreadID := PerCPUData.getCurrentThread;
        pid  : constant ProcessID := processOf (me);
        main : ThreadID;
        n    : Natural;
        ok   : Boolean;

        procedure unreserve is
        begin
            Spinlocks.enterCriticalSection (lock);
            proctab(pid).threadCount := proctab(pid).threadCount - 1;
            Thread_Slots.Give_Back (proctab(pid).threadSlots, slot);
            extraThreads := extraThreads - 1;
            Spinlocks.exitCriticalSection (lock);
        end unreserve;
        slotTaken : Boolean;
    begin
        tid := NO_THREAD;
        slot := Readiness_Publication.Main_Thread_Slot;
        if pid = NO_PROCESS or else threadtab (me).mode /= USER or else
           To_Integer (entryPoint) = 0 or else
           Unsigned_64 (To_Integer (entryPoint)) >= USER_LIMIT or else
           To_Integer (userStack) = 0 or else
           Unsigned_64 (To_Integer (userStack)) > USER_LIMIT or else
           clearTidAddress mod 4 /= 0 or else clearTidAddress >= USER_LIMIT or else
           fsBase >= USER_LIMIT
        then
            return;
        end if;

        -- Reserve quota. The caller executes, so its process cannot be
        -- reaped during this call; it may be killed, which is rechecked.
        Spinlocks.enterCriticalSection (lock);
        -- Its thread-count slot with it: the slots taken are the live
        -- threads, so one is free whenever the limit allows a thread.
        if Process_Lifetime.Closing (threadtab (me).lifetime) or else
           proctab(pid).threadCount >= MAX_THREADS_PER_PROCESS or else
           extraThreads >= MAX_EXTRA_THREADS or else
           Readiness_Pages."=" (proctab(pid).threadCountFrames, Readiness_Pages.No_Count_Frames)
        then
            Spinlocks.exitCriticalSection (lock);
            return;
        end if;
        Thread_Slots.Take (proctab(pid).threadSlots, slot, slotTaken);
        if not slotTaken then
            Spinlocks.exitCriticalSection (lock);
            slot := Readiness_Publication.Main_Thread_Slot;
            return;
        end if;
        proctab(pid).threadCount := proctab(pid).threadCount + 1;
        extraThreads := extraThreads + 1;
        Spinlocks.exitCriticalSection (lock);

        Thread_Table.Allocate (n);
        if n = 0 then
            unreserve;
            return;
        end if;
        tid := ThreadID (n);
        allocGuardedKernelStack (tid, ok);
        if not ok then
            Thread_Table.Release (n);
            unreserve;
            tid := NO_THREAD;
            return;
        end if;

        main := mainThreadOf (pid);
        threadtab (tid).process := pid;
        threadtab (tid).mode := USER;
        threadtab (tid).idle := False;
        threadtab (tid).latency := threadtab (main).latency;
        -- Start on this CPU; an idle CPU may steal it once it has aged.
        threadtab (tid).cpu := PerCPUData.getCPUNumber;
        threadtab (tid).pinned := False;
        threadtab (tid).fsBase := fsBase;
        threadtab (tid).clearTidAddress := clearTidAddress;
        threadtab (tid).state := SUSPENDED;
        -- A slot's line starts from zero for each thread that takes it.
        Readiness_Pages.Clear_Line (proctab(pid).threadCountFrames, slot);
        threadtab (tid).countSlot := slot;
        threadtab (tid).callCounter :=
          Readiness_Pages.Line (proctab(pid).threadCountFrames, slot);
        initializeUserEntry (tid, entryPoint, userStack, argument,
                             Unsigned_64 (slot));

        -- Publish under the lock a kill takes to stop every thread: either
        -- the kill sees this thread, or this sees the kill.
        Spinlocks.enterCriticalSection (lock);
        if Process_Lifetime.Closing (threadtab (me).lifetime) then
            Spinlocks.exitCriticalSection (lock);
            freeGuardedKernelStack (tid);
            Thread_Table.Release (n);
            unreserve;
            tid := NO_THREAD;
            return;
        end if;
        threadtab (tid).nextSibling := threadtab (main).nextSibling;
        threadtab (main).nextSibling := tid;
        ready (tid);
        Spinlocks.exitCriticalSection (lock);
    end createThread;

    ---------------------------------------------------------------------------
    -- exitThread
    ---------------------------------------------------------------------------
    procedure exitThread is
        me  : constant ThreadID := PerCPUData.getCurrentThread;
        pid : constant ProcessID := processOf (me);
        addr : constant Unsigned_64 := threadtab (me).clearTidAddress;
        ok : Boolean;
        ignore : Unsigned_64;
    begin
        if me = mainThreadOf (pid) then
            kill (pid);
        end if;

        -- The process's quota counts its live threads: this one gives its
        -- slot back before its exit word is cleared, so a thread that has
        -- been joined never holds one, whenever the reaper frees it. The
        -- table itself (MAX_EXTRA_THREADS) is returned at reaping, as
        -- before.
        -- Its thread-count slot goes with it (this thread makes no more
        -- system calls); a thread that takes the slot clears the line.
        Spinlocks.enterCriticalSection (lock);
        proctab(pid).threadCount := proctab(pid).threadCount - 1;
        threadtab (me).callCounter := uncountedCalls'Address;
        Thread_Slots.Give_Back (proctab(pid).threadSlots, threadtab (me).countSlot);
        Spinlocks.exitCriticalSection (lock);

        -- Join support: clear the word, then wake whoever waits on it (its
        -- process's private futex table).
        if addr /= 0 then
            User_Memory.Store_Word32 (pid, addr, 0, ok);
            if ok then
                ignore := Private_Futex.wake (pid, addr, Unsigned_64'Last);
            end if;
        end if;
        Notifications.Unbind_Thread_Of (me);
        Created_Endpoints.Clean_Thread (me);

        Spinlocks.enterCriticalSection (lock);
        threadtab (me).exiting := True;
        Process_Lifetime.Request_Stop (threadtab (me).lifetime);
        -- Leaving the CPU makes this thread reapable and wakes the reaper.
        Scheduler.enter;
        raise ProcessException with "Exited thread resumed";
    end exitThread;

    ---------------------------------------------------------------------------
    -- getRunningProcess
    ---------------------------------------------------------------------------
    -- function getRunningProcess return ProcPtr
    -- is
    -- begin
    --     return Proctab(PerCPUData.getCurrentPID)'Access;
    -- end getRunningProcess;

    ---------------------------------------------------------------------------
    -- pageFault
    ---------------------------------------------------------------------------
    -- Called with the address-space lock held and a live caller execution pin.
    -- A sibling may have installed a mapping while this fault waited for the
    -- lock; presence alone does not establish permission to retry the access.
    function faultAccessPermitted
      (pid : ProcessID; addr : System.Address; Write : Boolean) return Boolean
    is
        procedure Read_Entry
          (Table_Frame : Unsigned_64; Index : User_Page_Walk.Table_Index;
           Word : out Unsigned_64)
        is
            Entry_Word : Unsigned_64 with Import, Atomic,
              Address => Virtmem.P2Va (Virtmem.PhysAddress (Table_Frame)) +
                         Storage_Offset (Index * 8);
        begin
            Word := Entry_Word;
        end Read_Entry;
        function Readable is new User_Page_Walk.Readable_Frame (Read_Entry);
        function Writable is new User_Page_Walk.Writable_Frame (Read_Entry);
        Root : constant Unsigned_64 := Unsigned_64
          (rootPhysical (proctab(pid).pgTable));
    begin
        return (if Write then Writable
          (Root, Unsigned_64 (To_Integer (addr)), Unsigned_64 (Virtmem.MAX_PHYS_USABLE))
          else Readable
          (Root, Unsigned_64 (To_Integer (addr)), Unsigned_64 (Virtmem.MAX_PHYS_USABLE))) /= 0;
    end faultAccessPermitted;

    -- Demand-map a 64 KiB cluster of shared read-only ELF frames for pid under
    -- addressSpaceLock (KERN-006 layer 2). Caller holds lockAddressSpace(pid).
    procedure tryMapSharedImageCluster
      (pid      : ProcessID;
       addr     : Unsigned_64;
       Kind     : Image_Share_Policy.Access_Kind;
       Decision : out Image_Share_Policy.Fault_Decision;
       Mapped   : out Boolean)
    is
        use type Image_Shares.Share;
        use type Image_Share_Policy.Fault_Decision;
        procedure mapPage is new Virtmem.mapPage (BuddyAllocator.allocFrame);
        S          : constant Image_Shares.Share := proctab(pid).imageShare;
        Base_VA    : Unsigned_64 := 0;
        First_Page : Image_Shares.Page_Index := 0;
        Count      : Natural := 0;
        Executable : Boolean := False;
        Flags      : Unsigned_64;
        Page_VA    : Unsigned_64;
        OK         : Boolean;
    begin
        Decision := Image_Share_Policy.Outside_Image;
        Mapped := False;
        if S = Image_Shares.No_Share then
            return;
        end if;
        Image_Shares.Fault_Plan
          (S          => S,
           Address    => addr,
           Kind       => Kind,
           Decision   => Decision,
           Base_VA    => Base_VA,
           First_Page => First_Page,
           Count      => Count,
           Executable => Executable);
        if Decision /= Image_Share_Policy.Map_Cluster then
            return;
        end if;
        Flags := (if Executable then Virtmem.PG_USERCODE else Virtmem.PG_USERDATARO);
        for I in 0 .. Count - 1 loop
            Page_VA := Base_VA + Unsigned_64 (I) * Image_Share_Policy.Page_Bytes;
            if Virtmem.tableWalk (Integer_Address (Page_VA),
                                  addrtab(proctab(pid).pgTable),
                                  Allow_Big => True) = 0
            then
                mapPage (Image_Shares.Frame (S, First_Page + I),
                         Integer_Address (Page_VA),
                         Flags, addrtab(proctab(pid).pgTable), OK);
                if not OK then
                    return;
                end if;
            end if;
        end loop;
        Mapped := True;
    end tryMapSharedImageCluster;

    procedure mapSharedImageRange (pid : ProcessID; addr : Unsigned_64;
                                   length : Storage_Count; mapped : out Boolean)
    is
        use type Image_Shares.Share;
        use type Image_Share_Policy.Fault_Decision;
        Page_Size : constant Unsigned_64 := Image_Share_Policy.Page_Bytes;
        Cur, Last : Unsigned_64;
        Decision  : Image_Share_Policy.Fault_Decision;
        Step_OK   : Boolean;
        Any_Hit   : Boolean := False;
    begin
        mapped := False;
        if pid = NO_PROCESS or else length = 0
          or else proctab(pid).pgTable = NO_PROCESS
          or else proctab(pid).imageShare = Image_Shares.No_Share
          or else addr > Unsigned_64'Last - Unsigned_64 (length)
          or else Spinlocks.ownedBy (proctab(pid).addressSpaceLock,
                                     Locks.CPU_ID (PerCPUData.getCPUNumber))
        then
            return;
        end if;
        Cur := addr - (addr mod Page_Size);
        Last := addr + Unsigned_64 (length) - 1;
        lockAddressSpace (pid);
        loop
            if Virtmem.tableWalk (Integer_Address (Cur),
                                  addrtab(proctab(pid).pgTable),
                                  Allow_Big => True) = 0
            then
                tryMapSharedImageCluster
                  (pid      => pid,
                   addr     => Cur,
                   Kind     => Image_Share_Policy.Read_Access,
                   Decision => Decision,
                   Mapped   => Step_OK);
                if Decision = Image_Share_Policy.Map_Cluster and then Step_OK then
                    Any_Hit := True;
                else
                    unlockAddressSpace (pid);
                    return;
                end if;
            end if;
            exit when Last - Cur < Page_Size;
            Cur := Cur + Page_Size;
        end loop;
        unlockAddressSpace (pid);
        mapped := Any_Hit;
    end mapSharedImageRange;

    procedure kernelUserFault (pid : ProcessID; addr : System.Address;
                               Write : Boolean; handled : out Boolean)
    is
        ignore : Process_Frames.Process_Frame;
        result : Page_Allocation_Result;
        use type Page_Admission.Decision;
        use type Image_Share_Policy.Fault_Decision;
        page : constant Integer_Address := To_Integer (addr) and Virtmem.PAGE_MASK;
        imgDecision : Image_Share_Policy.Fault_Decision;
        imgMapped   : Boolean := False;
    begin
        handled := False;
        if pid = NO_PROCESS or else threadOf (pid).mode /= USER or else
           Unsigned_64 (To_Integer (addr)) >= 16#0000_8000_0000_0000# or else
           proctab(pid).pgTable = NO_PROCESS or else
           -- This CPU already changing the address space: a kernel bug.
           Spinlocks.ownedBy (proctab(pid).addressSpaceLock,
                              Locks.CPU_ID (PerCPUData.getCPUNumber))
        then
            return;
        end if;
        -- Demand-zero Owned_Memory fault-in before taking addressSpaceLock
        -- (preserves grantLock -> Registry_Lock -> addressSpaceLock order).
        declare
            use type Owned_Memory.Fault_Decision;
            ownedDec : Owned_Memory.Fault_Decision;
            ownedRes : Page_Allocation_Result;
        begin
            Owned_Memory.Try_Fault_Page
              (PID      => pid,
               Addr     => Unsigned_64 (To_Integer (addr)),
               Write    => Write,
               Execute  => False,
               Decision => ownedDec,
               Result   => ownedRes);
            if ownedDec = Owned_Memory.Mapped then
                handled := True;
                return;
            elsif ownedDec /= Owned_Memory.Outside_Demand then
                handled := False;
                return;
            end if;
        end;
        lockAddressSpace (pid);
        if Virtmem.tableWalk
          (page, addrtab(proctab(pid).pgTable), Allow_Big => True) /= 0 then
            handled := faultAccessPermitted (pid, addr, Write);
        else
            if not Write then
                tryMapSharedImageCluster
                  (pid      => pid,
                   addr     => Unsigned_64 (To_Integer (addr)),
                   Kind     => Image_Share_Policy.Read_Access,
                   Decision => imgDecision,
                   Mapped   => imgMapped);
                if imgDecision = Image_Share_Policy.Map_Cluster then
                    handled := imgMapped;
                    unlockAddressSpace (pid);
                    return;
                end if;
            end if;
            if Page_Admission.Check
              (Unsigned_64 (To_Integer (proctab(pid).stackBottom)),
               Unsigned_64 (To_Integer (proctab(pid).stackTop)),
               Unsigned_64 (To_Integer (proctab(pid).heapStart)),
               Unsigned_64 (To_Integer (proctab(pid).heapEnd)),
               Unsigned_64 (To_Integer (addr)), proctab(pid).frames.length,
               proctab(pid).frames.capacity,
               -- Only the legacy tracking comparison is Natural-bounded. The
               -- authoritative quota stays U64; capacity wins at Natural'Last.
               Natural (Unsigned_64'Min (proctab(pid).quota.maxFrames,
                                        Unsigned_64 (Natural'Last))))
              = Page_Admission.Admitted
            then
                tryAddPage (proc => Proctab(pid), mapTo => To_Address (page),
                            frame => ignore, result => result);
                handled := result = Page_Added;
            end if;
        end if;
        unlockAddressSpace (pid);
    end kernelUserFault;

    --  The runtime discards enumeration names (system.ads), so 'Image
    --  would print a position.
    function Result_Name (result : Page_Allocation_Result) return String is
       (case result is
           when Page_Added                 => "Page_Added",
           when Frame_Tracking_Full        => "Frame_Tracking_Full",
           when Frame_Quota_Full           => "Frame_Quota_Full",
           when Physical_Memory_Exhausted  => "Physical_Memory_Exhausted",
           when Tracking_Storage_Exhausted => "Tracking_Storage_Exhausted",
           when Frame_Ownership_Failed     => "Frame_Ownership_Failed",
           when Page_Table_Exhausted       => "Page_Table_Exhausted",
           when Mapping_Already_Present    => "Mapping_Already_Present");

    procedure pageFault (pid : ProcessID; addr : System.Address; Write : Boolean;
                         Error_Code : Unsigned_64; Execute : Boolean := False)
    is
        ignore : Process_Frames.Process_Frame;
        result : Page_Allocation_Result := Page_Added;
        use type Page_Admission.Decision;
        use type Image_Share_Policy.Fault_Decision;
        admission   : Page_Admission.Decision;
        imgDecision : Image_Share_Policy.Fault_Decision := Image_Share_Policy.Outside_Image;
        imgMapped   : Boolean := False;
        imgKind     : constant Image_Share_Policy.Access_Kind :=
          (if Write then Image_Share_Policy.Write_Access
           elsif Execute then Image_Share_Policy.Execute_Access
           else Image_Share_Policy.Read_Access);
        page : constant Integer_Address := To_Integer (addr) and Virtmem.PAGE_MASK;
    begin
        -- Demand-zero Owned_Memory fault-in before taking addressSpaceLock
        -- (preserves grantLock -> Registry_Lock -> addressSpaceLock order).
        -- Fast-exits in 2 comparisons for addresses outside [16 TiB, 64 TiB).
        declare
            use type Owned_Memory.Fault_Decision;
            ownedDec : Owned_Memory.Fault_Decision;
            ownedRes : Page_Allocation_Result;
        begin
            Owned_Memory.Try_Fault_Page
              (PID      => pid,
               Addr     => Unsigned_64 (To_Integer (addr)),
               Write    => Write,
               Execute  => Execute,
               Decision => ownedDec,
               Result   => ownedRes);
            case ownedDec is
                when Owned_Memory.Mapped =>
                    return;
                when Owned_Memory.Write_Denied =>
                    TextIO.beginPrivate;
                    println ("USER-MEMORY-FAULT: pid" &
                      Integer'Image (Integer (pid)) & " address" &
                      Unsigned_64'Image (Unsigned_64 (To_Integer (addr))) &
                      " kind=write-protection");
                    TextIO.endPrivate;
                    Device_Memory_Diagnostics.Record_Kill
                      (pid, Device_Memory_Publication.Write_Protection,
                       Unsigned_64 (InterruptNumbers.PAGE_FAULT),
                       Unsigned_64 (To_Integer (addr)),
                       Unsigned_64 (To_Integer (lastFaultRIP)));
                    Process_Stops.Report_Exception
                      (Victim     => pid,
                       Vector     => Unsigned_64 (InterruptNumbers.PAGE_FAULT),
                       Error_Code => Error_Code,
                       Address    => Unsigned_64 (To_Integer (addr)),
                       RIP        => Unsigned_64 (To_Integer (lastFaultRIP)),
                       RSP        => Unsigned_64 (To_Integer (lastFaultRSP)));
                    kill (pid);
                    return;
                when Owned_Memory.Execute_Denied =>
                    TextIO.beginPrivate;
                    println ("NXE violation in user process!");
                    TextIO.endPrivate;
                    Device_Memory_Diagnostics.Record_Kill
                      (pid, Device_Memory_Publication.Execute_Protection,
                       Unsigned_64 (InterruptNumbers.PAGE_FAULT),
                       Unsigned_64 (To_Integer (addr)),
                       Unsigned_64 (To_Integer (lastFaultRIP)));
                    Process_Stops.Report_Exception
                      (Victim     => pid,
                       Vector     => Unsigned_64 (InterruptNumbers.PAGE_FAULT),
                       Error_Code => Error_Code,
                       Address    => Unsigned_64 (To_Integer (addr)),
                       RIP        => Unsigned_64 (To_Integer (lastFaultRIP)),
                       RSP        => Unsigned_64 (To_Integer (lastFaultRSP)));
                    kill (pid);
                    return;
                when Owned_Memory.Out_Of_Memory =>
                    println ("PAGE-ALLOCATION-FAILED: " &
                             Result_Name (ownedRes) &
                             " free-frames" & Natural'Image (BuddyAllocator.getFreeFrames));
                    for Holder in ProcessID loop
                        if proctab (Holder).frames.length > 0 then
                            print ("  frames"); print (Natural'Image (proctab (Holder).frames.length));
                            print (" "); println (proctab (Holder).name);
                        end if;
                    end loop;
                    Reports.notifySupervisor
                      (pid => pid, faultLabel => IPC_Labels.EVENT_PROCESS_FAULT,
                       detail0 => 14, detail1 => Unsigned_64 (To_Integer (addr)),
                       detail2 => Unsigned_64 (Page_Allocation_Result'Pos (ownedRes)));
                    Device_Memory_Diagnostics.Record_Kill
                      (pid, Device_Memory_Publication.Out_Of_Memory,
                       Unsigned_64 (InterruptNumbers.PAGE_FAULT),
                       Unsigned_64 (To_Integer (addr)),
                       Unsigned_64 (To_Integer (lastFaultRIP)));
                    Process_Stops.Report_Out_Of_Memory
                      (pid, Unsigned_64 (To_Integer (addr)),
                       Unsigned_64 (To_Integer (lastFaultRIP)),
                       Unsigned_64 (To_Integer (lastFaultRSP)));
                    kill (pid);
                    return;
                when Owned_Memory.Outside_Demand =>
                    null;
            end case;
        end;

        -- Another thread of this process may be faulting on, or growing
        -- the heap over, the same page. Decide and map under the lock.
        lockAddressSpace (pid);

        -- KERN-006 layer 2: RAM-only demand mapping of shared read-only ELF
        -- segments (text/rodata) in 64 KiB aligned clusters. Instruction
        -- fetches (Execute => True) are ONLY ever backed here — never by
        -- Page_Admission's writable data allocator.
        tryMapSharedImageCluster
          (pid      => pid,
           addr     => Unsigned_64 (To_Integer (addr)),
           Kind     => imgKind,
           Decision => imgDecision,
           Mapped   => imgMapped);

        if imgDecision = Image_Share_Policy.Map_Cluster then
            unlockAddressSpace (pid);
            if imgMapped then
                return;
            end if;
            -- Page-table allocation exhausted while wiring shared-image PTEs.
            admission := Page_Admission.Admitted;
            result := Page_Table_Exhausted;
        elsif imgDecision = Image_Share_Policy.Permission_Denied
          or else Execute
        then
            unlockAddressSpace (pid);
            if Write then
                TextIO.beginPrivate;
                println ("USER-MEMORY-FAULT: pid" &
                  Integer'Image (Integer (pid)) & " address" &
                  Unsigned_64'Image (Unsigned_64 (To_Integer (addr))) &
                  " kind=write-protection");
                TextIO.endPrivate;
                Device_Memory_Diagnostics.Record_Kill
                  (pid, Device_Memory_Publication.Write_Protection,
                   Unsigned_64 (InterruptNumbers.PAGE_FAULT),
                   Unsigned_64 (To_Integer (addr)),
                   Unsigned_64 (To_Integer (lastFaultRIP)));
            else
                TextIO.beginPrivate;
                println ("NXE violation in user process!");
                TextIO.endPrivate;
                Device_Memory_Diagnostics.Record_Kill
                  (pid, Device_Memory_Publication.Execute_Protection,
                   Unsigned_64 (InterruptNumbers.PAGE_FAULT),
                   Unsigned_64 (To_Integer (addr)),
                   Unsigned_64 (To_Integer (lastFaultRIP)));
            end if;
            Process_Stops.Report_Exception
              (Victim     => pid,
               Vector     => Unsigned_64 (InterruptNumbers.PAGE_FAULT),
               Error_Code => Error_Code,
               Address    => Unsigned_64 (To_Integer (addr)),
               RIP        => Unsigned_64 (To_Integer (lastFaultRIP)),
               RSP        => Unsigned_64 (To_Integer (lastFaultRSP)));
            kill (pid);
            return;
        else
            admission := Page_Admission.Check
              (Unsigned_64 (To_Integer (proctab(pid).stackBottom)),
               Unsigned_64 (To_Integer (proctab(pid).stackTop)),
               Unsigned_64 (To_Integer (proctab(pid).heapStart)),
               Unsigned_64 (To_Integer (proctab(pid).heapEnd)),
               Unsigned_64 (To_Integer (addr)), proctab(pid).frames.length,
               proctab(pid).frames.capacity,
               Natural (Unsigned_64'Min (proctab(pid).quota.maxFrames,
                                        Unsigned_64 (Natural'Last))));
            if admission = Page_Admission.Admitted and then
               Virtmem.tableWalk
                 (page, addrtab(proctab(pid).pgTable), Allow_Big => True) /= 0
            then
                -- A sibling thread mapped it first. Retry only if every page
                -- table level still permits the original user access.
                if faultAccessPermitted (pid, addr, Write) then
                    unlockAddressSpace (pid);
                    return;
                end if;
                admission := Page_Admission.Outside_Reservation;
            end if;
            if admission = Page_Admission.Admitted then
                tryAddPage (proc => Proctab(pid),
                            mapTo => To_Address (page),
                            frame => ignore, result => result);
            end if;
            unlockAddressSpace (pid);
        end if;

        if admission = Page_Admission.Admitted then
            if result /= Page_Added then
                --  Name the actual failure and who holds memory, so a
                --  per-process limit is not mistaken for exhausted RAM
                --  (MEM-004). Unlocked reads: a diagnostic snapshot only.
                println ("PAGE-ALLOCATION-FAILED: " &
                         Result_Name (result) &
                         " free-frames" & Natural'Image (BuddyAllocator.getFreeFrames));
                for Holder in ProcessID loop
                    if proctab (Holder).frames.length > 0 then
                        print ("  frames"); print (Natural'Image (proctab (Holder).frames.length));
                        print (" "); println (proctab (Holder).name);
                    end if;
                end loop;
                Reports.notifySupervisor
                  (pid => pid, faultLabel => IPC_Labels.EVENT_PROCESS_FAULT,
                   detail0 => 14, detail1 => Unsigned_64 (To_Integer (addr)),
                   detail2 => Unsigned_64 (Page_Allocation_Result'Pos (result)));
                Device_Memory_Diagnostics.Record_Kill
                  (pid, Device_Memory_Publication.Out_Of_Memory, Unsigned_64 (InterruptNumbers.PAGE_FAULT),
                   Unsigned_64 (To_Integer (addr)), Unsigned_64 (To_Integer (lastFaultRIP)));
                Process_Stops.Report_Out_Of_Memory
                  (pid, Unsigned_64 (To_Integer (addr)), Unsigned_64 (To_Integer (lastFaultRIP)),
                   Unsigned_64 (To_Integer (lastFaultRSP)));
                kill (pid);
            end if;
        else
            -- @TODO use a heuristic here to figure out if this was a stack
            -- overflow, or heap over/underflow and signal the process either way.
            -- (something like distance to stackBottom < distance to heapEnd = stack overflow)
            -- Console only (TextIO.beginPrivate): addresses are the
            -- typed report's restricted detail in the ring (LOG-004). The
            -- kernel reads none of the process's memory to report a fault.
            TextIO.beginPrivate;
            println ("USER-MEMORY-FAULT: pid" & Integer'Image (Integer (pid)) &
                     " address" & Unsigned_64'Image (Unsigned_64 (To_Integer (addr))) &
                     " kind=unmapped");
            print ("Process: Illegal memory access at "); print (addr);
            print (" rip "); print (lastFaultRIP);
            print (" rsp "); print (lastFaultRSP);
            print (" pid "); print (Integer(pid));
            print (" stackTop "); print (Proctab(pid).stackTop);
            print (" stackBottom "); print (Proctab(pid).stackBottom);
            print (" heapStart "); print (Proctab(pid).heapStart);
            print (" heapEnd "); println (Proctab(pid).heapEnd);
            TextIO.endPrivate;
            Reports.notifySupervisor (
                pid        => pid,
                faultLabel => IPC_Labels.EVENT_PROCESS_FAULT,
                detail0    => 14,  -- #PF vector
                detail1    => Unsigned_64 (To_Integer (addr)),
                detail2    => 0);
            Device_Memory_Diagnostics.Record_Kill
              (pid, Device_Memory_Publication.Not_Present, Unsigned_64 (InterruptNumbers.PAGE_FAULT),
               Unsigned_64 (To_Integer (addr)), Unsigned_64 (To_Integer (lastFaultRIP)));
            Process_Stops.Report_Exception
              (Victim     => pid,
               Vector     => Unsigned_64 (InterruptNumbers.PAGE_FAULT),
               Error_Code => Error_Code,
               Address    => Unsigned_64 (To_Integer (addr)),
               RIP        => Unsigned_64 (To_Integer (lastFaultRIP)),
               RSP        => Unsigned_64 (To_Integer (lastFaultRSP)));
            kill (pid);
        end if;
    end pageFault;

    ---------------------------------------------------------------------------
    -- enableFPU
    -- Turn on FPU state saving/restoring for this process.
    ---------------------------------------------------------------------------
    procedure enableFPU
    is
        pid : constant ProcessID := PerCPUData.getCurrentPID;
        perCPUAddr : constant System.Address := PerCPUData.getPerCPUDataAddr;
    begin
        -- CR0.TS is cleared once per CPU during boot (kmain) and never set
        -- under eager FPU switching, avoiding a serializing CLTS on every switch.
        -- Record which eagerly-restored state is live for diagnostics.
        setOwner : declare
            cpuData : PerCPUData.PerCPUData with
                Import, Volatile, Address => perCPUAddr;
        begin
            cpuData.fpuOwner := pid;
        end setOwner;
    end enableFPU;

    ---------------------------------------------------------------------------
    -- directSwitch
    -- Direct context switch between two processes, bypassing the scheduler.
    -- Caller MUST hold Process.lock. Target resumes in yield() which
    -- releases Process.lock.
    ---------------------------------------------------------------------------
    procedure directSwitch (fromT : ThreadID; toT : ThreadID)
    is
        perCPUAddr : constant System.Address := PerCPUData.getPerCPUDataAddr;
    begin
        doSwitch : declare
            cpuData : PerCPUData.PerCPUData with
                Import, Volatile, Address => perCPUAddr;
        begin
            -- The IPC fast path bypasses Scheduler.enter, so it must perform
            -- the same eager state transition explicitly.
            if threadtab (fromT).mode = USER then
                case saveWith is
                    when Process_Arch.Use_XSAVEOPT => x86.xsaveopt (threadtab (fromT).fpu);
                    when Process_Arch.Use_XSAVE    => x86.xsave (threadtab (fromT).fpu);
                    when Process_Arch.Use_FXSAVE   => x86.fxsave (threadtab (fromT).fpu);
                end case;
                threadtab (fromT).fsBase := x86.rdfsbase;
            end if;

            -- Update per-CPU state (what scheduler normally does)
            cpuData.currentThread  := toT;
            cpuRunningKey (cpuData.cpuNum) := runKeyOf (toT);
            cpuData.savedKernelRSP := threadtab (toT).kernelStackTop;
            cpuData.tss.rsp0       := threadtab (toT).kernelStackTop;

            -- Switch address space and eagerly restore FPU/FS/GS if user
            if threadtab (toT).mode = USER then
                declare
                    toPID    : constant ProcessID := processOf (toT);
                    Wake_Sib : Integer := -1;
                begin
                    switchAddressSpace (toPID);
                    Domains.Prepare_CPU_Switch (cpuData.cpuNum, toPID, Wake_Sib);
                    if Wake_Sib >= 0 then
                        IPI.sendReschedule (Wake_Sib);
                    end if;
                    cpuData.fpuOwner := toPID;
                    if saveWith = Process_Arch.Use_FXSAVE then
                        x86.fxrstor (threadtab (toT).fpu);
                    else
                        x86.xrstor (threadtab (toT).fpu);
                    end if;
                    x86.wrfsbase (threadtab (toT).fsBase);
                    x86.clearUserGSBase;
                end;
            else
                declare
                    Wake_Sib : Integer := -1;
                begin
                    Domains.Note_CPU_Idle (cpuData.cpuNum, Wake_Sib);
                    if Wake_Sib >= 0 then
                        IPI.sendReschedule (Wake_Sib);
                    end if;
                end;
                cpuData.fpuOwner := NO_PROCESS;
            end if;

            threadtab (toT).state := RUNNING;
            threadtab (toT).readiness := Rescheduled;

            if threadtab (toT).readyTSC /= 0 then
                if Trace.IsEnabled then
                    Trace.ObserveDuration
                        (Trace.EVENT_READY_LATENCY,
                         x86.rdtsc - threadtab (toT).readyTSC);
                end if;
                threadtab (toT).readyTSC := 0;
            end if;

            -- The lock is transferred with the stack. No reaper can observe
            -- Leave_CPU until asm_switch_to has stopped using fromT's stack.
            accountBoundary (fromT, toT, IPC_Handoff);
            noteContextStopped (fromT);
            noteContextStarted (toT);

            -- asm_switch_to saves fromT's RSP and loads toT's RSP.
            -- Target resumes in yield() which releases Process.lock.
            switch (threadtab (fromT).context'Address,
                    threadtab (toT).context);

            -- Resumed: Process.lock is held (by whoever switched back)
        end doSwitch;
    end directSwitch;

    ---------------------------------------------------------------------------
    -- saveUserCPUState
    ---------------------------------------------------------------------------
    procedure saveUserCPUState (tid : ThreadID)
    is
        perCPUAddr : constant System.Address := PerCPUData.getPerCPUDataAddr;
    begin
        if threadtab (tid).mode = USER then
            case saveWith is
                when Process_Arch.Use_XSAVEOPT => x86.xsaveopt (threadtab (tid).fpu);
                when Process_Arch.Use_XSAVE    => x86.xsave (threadtab (tid).fpu);
                when Process_Arch.Use_FXSAVE   => x86.fxsave (threadtab (tid).fpu);
            end case;
            threadtab (tid).fsBase := x86.rdfsbase;
            clearLoadedState : declare
                cpuData : PerCPUData.PerCPUData with
                    Import, Volatile, Address => perCPUAddr;
            begin
                cpuData.fpuOwner := NO_PROCESS;
            end clearLoadedState;
        end if;
    end saveUserCPUState;

    ---------------------------------------------------------------------------
    -- restoreUserCPUState
    ---------------------------------------------------------------------------
    procedure restoreUserCPUState (tid : ThreadID)
    is
    begin
        if threadtab (tid).mode = USER then
            -- FXRSTOR64 raises #NM while CR0.TS is set, so clear TS before
            -- restoring the process' always-valid initial/saved state image.
            enableFPU;
            if saveWith = Process_Arch.Use_FXSAVE then
                x86.fxrstor (threadtab (tid).fpu);
            else
                x86.xrstor (threadtab (tid).fpu);
            end if;
            x86.wrfsbase (threadtab (tid).fsBase);
            -- KERNEL_GS_BASE is swapped in as the user GS base on return to
            -- ring 3. User GS is not supported; zero it via FSGSBASE (IF = 0
            -- under Process.lock, NMI/#DB/#DF save MSR_GS_BASE in istCommon)
            -- so a value written by the previous process cannot leak.
            x86.clearUserGSBase;
        end if;
    end restoreUserCPUState;

    ---------------------------------------------------------------------------
    -- Track which PIDs are in use, allocate new ones.
    ---------------------------------------------------------------------------
    -- PID allocation is the process table's (Id_Ledger, proved).
    function isLive (pid : ProcessID;
                     expectedGeneration : Capabilities.Generation) return Boolean is
    begin
        if pid = NO_PROCESS or else Process_Table.Is_Absent (Process_Table.Lookup (pid)) then
            return False;
        end if;
        return expectedGeneration = generationOf (pid)
          and then proctab (pid).admitted
          and then proctab (pid).mainThread /= NO_THREAD
          and then not Process_Lifetime.Closing (threadtab (proctab (pid).mainThread).lifetime);
    end isLive;

    procedure freezeDomainProcesses (affected : Trust_Domains.Subtree_Mask) is
        here : constant Natural := PerCPUData.getCPUNumber;
        tid  : ThreadID;
    begin
        Spinlocks.enterCriticalSection (lock);
        for pid in ProctabRange loop
            if not Process_Table.Is_Absent (Process_Table.Lookup (pid))
              and then proctab (pid).admitted
              and then affected (proctab (pid).domainSlot)
            then
                proctab (pid).domainFrozen := True;
                tid := proctab (pid).mainThread;
                while tid /= NO_THREAD loop
                    if not threadtab (tid).idle then
                        if threadtab (tid).state = READY then
                            Queues.detach (cpuReadyLists (threadtab (tid).cpu), tid);
                            threadtab (tid).state := SUSPENDED;
                            threadtab (tid).frozenByDomain := True;
                        elsif threadtab (tid).state = RUNNING
                          and then threadtab (tid).cpu /= here
                        then
                            IPI.sendReschedule (threadtab (tid).cpu);
                        end if;
                    end if;
                    tid := threadtab (tid).nextSibling;
                end loop;
            end if;
        end loop;
        Spinlocks.exitCriticalSection (lock);
    end freezeDomainProcesses;

    procedure unfreezeDomainProcesses (target : Trust_Domains.Domain_Slot) is
        use type Trust_Domains.Domain_Slot_Or_None;
        tid : ThreadID;
    begin
        Spinlocks.enterCriticalSection (lock);
        for pid in ProctabRange loop
            if not Process_Table.Is_Absent (Process_Table.Lookup (pid))
              and then proctab (pid).admitted
              and then proctab (pid).domainSlot = target
            then
                proctab (pid).domainFrozen := False;
                tid := proctab (pid).mainThread;
                while tid /= NO_THREAD loop
                    if threadtab (tid).frozenByDomain then
                        threadtab (tid).frozenByDomain := False;
                        if threadtab (tid).state = SUSPENDED
                          and then not Process_Lifetime.Closing (threadtab (tid).lifetime)
                        then
                            ready (tid);
                        end if;
                    end if;
                    tid := threadtab (tid).nextSibling;
                end loop;
            end if;
        end loop;
        Spinlocks.exitCriticalSection (lock);
    end unfreezeDomainProcesses;

    procedure killDomainProcesses (affected : Trust_Domains.Subtree_Mask) is
        Live   : Boolean;
        Gen    : Capabilities.Generation;
        Ignore : Boolean;
    begin
        for pid in ProctabRange loop
            Live := False;
            Gen := 0;
            Spinlocks.enterCriticalSection (lock);
            if not Process_Table.Is_Absent (Process_Table.Lookup (pid))
              and then proctab (pid).admitted
              and then affected (proctab (pid).domainSlot)
            then
                Live := True;
                Gen := generationOf (pid);
            end if;
            Spinlocks.exitCriticalSection (lock);

            if Live then
                Ignore := killProcess (pid, Gen);
            end if;
        end loop;
    end killDomainProcesses;

    package body PIDTracker is
        -- Give pid its main thread. The main thread takes the same number as
        -- its process when that is free (readable diagnostics); otherwise,
        -- because another process's thread holds it, any free thread ID.
        -- Nothing may rely on the numbers matching.
        procedure attachMainThread (pid : ProcessID; ok : out Boolean) is
            tid : Natural := Natural (pid);
        begin
            Thread_Table.Allocate_Specific (tid, ok);
            if not ok then
                Thread_Table.Allocate (tid);
                ok := tid /= 0;
            end if;
            if ok then
                proctab(pid).mainThread := ThreadID (tid);
                threadtab(ThreadID (tid)).process := pid;
            end if;
        end attachMainThread;

        procedure allocPID (pid : out ProcessID) is
            ok : Boolean;
        begin
            Process_Table.Allocate (pid);
            if pid /= NO_PROCESS then
                ensureState (pid, ok);
                if ok then
                    attachMainThread (pid, ok);
                end if;
                if not ok then
                    Process_Table.Release (pid);
                    pid := NO_PROCESS;
                end if;
            end if;
        end allocPID;

        procedure tryAllocSpecificPID (pid : ProcessID; success : out Boolean) is
        begin
            if pid = NO_PROCESS then
                success := False;
                return;
            end if;
            Process_Table.Allocate_Specific (pid, success);
            if success then
                ensureState (pid, success);
                if success then
                    attachMainThread (pid, success);
                end if;
                if not success then
                    Process_Table.Release (pid);
                end if;
            end if;
        end tryAllocSpecificPID;

        procedure allocSpecificPID (pid : in ProcessID) is
            success : Boolean;
        begin
            tryAllocSpecificPID (pid, success);
            if not success then
                raise ProcessException with "Attempted to use specific PID already in use";
            end if;
        end allocSpecificPID;

        procedure freePID (pid : in ProcessID; invalidated : Boolean := False) is
            tid : ThreadID;
        begin
            if pid /= NO_PROCESS then
                tid := proctab(pid).mainThread;
                if tid /= NO_THREAD then
                    Thread_Table.Release (Natural (tid));
                end if;
                Process_Table.Release (pid, Advance => not invalidated);
            end if;
        end freePID;
    end PIDTracker;

    ---------------------------------------------------------------------------
    -- Hot-swap state export & adoption
    ---------------------------------------------------------------------------
    type Ready_Thread_Array is
      array (0 .. Config.MAX_SMP_CPUS - 1) of ThreadID;

    type Process_Hot_Swap_Meta is record
        Ready_Heads   : Ready_Thread_Array := [others => NO_THREAD];
        Ready_Tails   : Ready_Thread_Array := [others => NO_THREAD];
        RT_Admitted   : Realtime_Admission.Total := 0;
        Reaper_PID    : ProcessID := NO_PROCESS;
        Extra_Threads : Natural := 0;
        Frame_Slab    : SlabAllocator.Hot_Swap_Slab;
    end record;

    function Align8 (N : Unsigned_64) return Unsigned_64 is
      (((N + 7) / 8) * 8);

    function Hot_Swap_State_Bytes return Unsigned_64 is
    begin
        return Align8 (Unsigned_64 (Process_Hot_Swap_Meta'Size / 8))
          + Align8 (Process_Table.Hot_Swap_State_Bytes)
          + Align8 (Thread_Table.Hot_Swap_State_Bytes)
          + Align8 (Process_States.Hot_Swap_State_Bytes);
    end Hot_Swap_State_Bytes;

    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64)
    is
        Meta_Sz   : constant Unsigned_64 := Align8 (Unsigned_64 (Process_Hot_Swap_Meta'Size / 8));
        PT_Sz     : constant Unsigned_64 := Align8 (Process_Table.Hot_Swap_State_Bytes);
        TT_Sz     : constant Unsigned_64 := Align8 (Thread_Table.Hot_Swap_State_Bytes);
        ST_Sz     : constant Unsigned_64 := Align8 (Process_States.Hot_Swap_State_Bytes);
        Need      : constant Unsigned_64 := Meta_Sz + PT_Sz + TT_Sz + ST_Sz;
        Sub_W     : Unsigned_64;
        Off       : Storage_Offset := 0;
    begin
        Written := 0;
        if Dest = System.Null_Address or else Max_Bytes < Need then
            return;
        end if;
        declare
            Meta : Process_Hot_Swap_Meta with Import, Address => Dest;
        begin
            for C in cpuReadyLists'Range loop
                Meta.Ready_Heads (C) := cpuReadyLists (C).head;
                Meta.Ready_Tails (C) := cpuReadyLists (C).tail;
            end loop;
            Meta.RT_Admitted   := realtimeAdmitted;
            Meta.Reaper_PID    := ReaperPID;
            Meta.Extra_Threads := extraThreads;
            SlabAllocator.Export_Slab (FrameLists.nodeSlab, Meta.Frame_Slab);
        end;
        Off := Storage_Offset (Meta_Sz);

        Process_Table.Export_Hot_Swap_State
          (Dest + Off, Process_Table.Hot_Swap_State_Bytes, Sub_W);
        if Sub_W = 0 then
            return;
        end if;
        Off := Off + Storage_Offset (PT_Sz);

        Thread_Table.Export_Hot_Swap_State
          (Dest + Off, Thread_Table.Hot_Swap_State_Bytes, Sub_W);
        if Sub_W = 0 then
            return;
        end if;
        Off := Off + Storage_Offset (TT_Sz);

        Process_States.Export_Hot_Swap_State
          (States, Dest + Off, Process_States.Hot_Swap_State_Bytes, Sub_W);
        if Sub_W = 0 then
            return;
        end if;

        Written := Need;
    end Export_Hot_Swap_State;

    procedure Adopt_Hot_Swap_State
      (Src        : System.Address;
       Bytes      : Unsigned_64;
       Idle_Entry : System.Address;
       Wire_User  : not null access procedure (Thr : in out Thread);
       OK         : out Boolean)
    is
        Meta_Sz : constant Unsigned_64 := Align8 (Unsigned_64 (Process_Hot_Swap_Meta'Size / 8));
        PT_Sz   : constant Unsigned_64 := Align8 (Process_Table.Hot_Swap_State_Bytes);
        TT_Sz   : constant Unsigned_64 := Align8 (Thread_Table.Hot_Swap_State_Bytes);
        ST_Sz   : constant Unsigned_64 := Align8 (Process_States.Hot_Swap_State_Bytes);
        Need    : constant Unsigned_64 := Meta_Sz + PT_Sz + TT_Sz + ST_Sz;
        Sub_OK  : Boolean;
        Off     : Storage_Offset := 0;
        use type Process_States.Element_Access;
    begin
        OK := False;
        if Src = System.Null_Address or else Bytes /= Need then
            return;
        end if;

        -- 1. Re-initialize all kernel-local locks and CPU save instruction.
        Spinlocks.Initialize (lock, lockname'Access);
        Spinlocks.Initialize (grantLock, grantLockName'Access);
        Spinlocks.Initialize (processTableLock, processTableLockName'Access);
        Spinlocks.Initialize (threadTableLock, threadTableLockName'Access);
        Spinlocks.Initialize (stateLock);
        for t in ThreadID loop
            Spinlocks.Initialize (ipcLocks (t), ipcLockName'Access);
        end loop;
        for C in cpuReadyLists'Range loop
            Spinlocks.Initialize (cpuReadyLists (C).lock);
        end loop;
        Charges.Setup;
        saveWith := Process_Arch.Detect_FPU_Save;
        TextIO.enableOutputLocking;
        Kernel_Log.Enable_Locking;
        Kernel_Log.Use_Clock (Time.msTicks'Address);

        -- 2. Adopt metadata + slab + Object_Tables + Process_States.
        declare
            Meta : Process_Hot_Swap_Meta with Import, Address => Src;
        begin
            for C in cpuReadyLists'Range loop
                cpuReadyLists (C).head := Meta.Ready_Heads (C);
                cpuReadyLists (C).tail := Meta.Ready_Tails (C);
            end loop;
            realtimeAdmitted := Meta.RT_Admitted;
            ReaperPID        := Meta.Reaper_PID;
            extraThreads     := Meta.Extra_Threads;
            SlabAllocator.Adopt_Slab (FrameLists.nodeSlab, Meta.Frame_Slab);
        end;
        Off := Storage_Offset (Meta_Sz);

        Process_Table.Adopt_Hot_Swap_State
          (Src + Off, Process_Table.Hot_Swap_State_Bytes, Sub_OK);
        if not Sub_OK then
            return;
        end if;
        Off := Off + Storage_Offset (PT_Sz);

        Thread_Table.Adopt_Hot_Swap_State
          (Src + Off, Thread_Table.Hot_Swap_State_Bytes, Sub_OK);
        if not Sub_OK then
            return;
        end if;
        Off := Off + Storage_Offset (TT_Sz);

        Process_States.Adopt_Hot_Swap_State
          (States, Src + Off, Process_States.Hot_Swap_State_Bytes, Sub_OK);
        if not Sub_OK then
            return;
        end if;

        cpuOnline     := [others => False];
        cpuRunningKey := [others => 0];

        -- 3. Re-initialize retained Process_State locks and refresh every live
        --    process's P4[256..511] from Kernel B's kernelP4.
        for pid in ProcessID loop
            declare
                S : constant Process_States.Element_Access :=
                  Process_States.Find (States, pid);
            begin
                if S /= null then
                    Spinlocks.Initialize (S.admission);
                    S.tables := Spinlocks.Unowned_Table_Lock;
                end if;
            end;

            declare
                R : constant Process_Table.Element_Ref := Process_Table.Lookup (pid);
            begin
                if not Process_Table.Is_Absent (R) then
                    Spinlocks.Initialize (R.E.addressSpaceLock, addressSpaceLockName'Access);
                    Spinlocks.Initialize (R.E.privateFutexLock, privateFutexLockName'Access);
                    Spinlocks.Initialize (R.E.listSlotLock, listSlotLockName'Access);
                    if R.E.pgTable /= NO_PROCESS
                      and then Process_States.Find (States, R.E.pgTable) /= null
                    then
                        Mem_mgr.mapKernelMemIntoProcess (addrtab (R.E.pgTable));
                    end if;
                end if;
            end;
        end loop;

        -- 4. Re-install every live thread's guard page in Kernel B's kernelP4,
        --    normalize callCounter, and wire kernel/user continuations.
        for tid in ThreadID loop
            declare
                TR : constant Thread_Table.Element_Ref :=
                  Thread_Table.Lookup (Natural (tid));
            begin
                if not Thread_Table.Is_Absent (TR) and then TR.E.state /= INVALID then
                    if TR.E.guardPage /= 0 then
                        Mem_mgr.createGuardPage (TR.E.guardPage);
                    end if;

                    if TR.E.mode = USER then
                        TR.E.callCounter := uncountedCalls'Address;
                        if TR.E.process /= NO_PROCESS then
                            declare
                                PR : constant Process_Table.Element_Ref :=
                                  Process_Table.Lookup (TR.E.process);
                            begin
                                if not Process_Table.Is_Absent (PR)
                                  and then PR.E.threadCountFrames (0) /= Readiness_Pages.No_Frame
                                then
                                    TR.E.callCounter :=
                                      Readiness_Pages.Line
                                        (PR.E.threadCountFrames, TR.E.countSlot);
                                end if;
                            end;
                        end if;
                        Wire_User (TR.E.all);
                    else
                        TR.E.callCounter := uncountedCalls'Address;
                        declare
                            Entry_Addr : constant System.Address :=
                              (if TR.E.idle then Idle_Entry
                               elsif TR.E.process = ReaperPID then retirementWorker'Address
                               else Idle_Entry);
                        begin
                            TR.E.kernelStack.canary := KSTACK_CANARY;
                            TR.E.kernelStack.interruptFrame := (
                                interruptNumber => 0,
                                rip             => Entry_Addr,
                                rsp             => TR.E.kernelStackTop,
                                rflags          => Process_Arch.Kernel_Flags,
                                cs              => Process_Arch.Kernel_CS,
                                ss              => Process_Arch.Kernel_SS,
                                others          => 0);
                            Process_Arch.Setup_Initial_Switch_Context
                              (TR.E.all, start'Address, interruptReturn'Address);
                        end;
                    end if;
                end if;
            end;
        end loop;

        OK := True;
    end Adopt_Hot_Swap_State;

end Process;
