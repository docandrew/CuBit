-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2020 Jon Andrew
-------------------------------------------------------------------------------
with PerCpuData;
with Hotswap_Quiesce;
with Process;
with Syscall_Census;
with Modules;
with Process_Identities;
with Process.Owned_Memory;
with Owned_Reservation_Policy;
with Owned_Memory_ABI;
with Capabilities;
with Capability_ABI;
with Process_Capabilities;
with Spinlocks;
with Process_Launch;
with Syscall.Admin;
with Syscall.Waits;
with Syscall.Calls;
with TextIO; use TextIO;
with Trace;
with Util;
with x86;
with Build;
with Boot_Timeline;
with Boot_Timeline_Layout;
with Latency_Contract_ABI;
with Thread_ABI;
with Thread_Slots;


package body Syscall is

    pragma Compile_Time_Error
        (SyscallNumber'Pos (SyscallNumber'Last) >= Syscall_Census.Calls,
         "the system call census needs an index per call");

    -- Sbrk_Prepare_Pages removed with SYSCALL_SBRK in S4b.2.

    ---------------------------------------------------------------------------
    -- exit
    ---------------------------------------------------------------------------
    procedure exitp (currentPID : in Process.ProcessID;
                     requestedCode : in Unsigned_64) with SPARK_Mode => Off
    is
    begin
        Process.recordExit
          (currentPID, Process_Launch.To_Exit_Code (requestedCode));
        Process.kill (currentPID);
    end exitp;

    -- SYSCALL_WRITE (12) removed in S4b.3; diagnostics go through logstore
    -- (CAP_TEST_CONSOLE in test builds) and probe kernels use Probe_Request_Label.

    ---------------------------------------------------------------------------
    -- decodeSyscall
    --
    -- The hardware ABI accepts an arbitrary 64-bit value from userspace. Do
    -- not apply Enum_Val or an unchecked conversion to that untrusted value:
    -- a single range check against the contiguous 1 .. 14 lookup table gates
    -- entry to the typed dispatcher (0 is invalid).
    ---------------------------------------------------------------------------
    type Syscall_Lookup is array (Unsigned_64 range 1 .. 14) of SyscallNumber;
    Decode_Table : constant Syscall_Lookup :=
        (Endpoint_ABI.Call_Number         => SYSCALL_CALL,
         Endpoint_ABI.Send_Number         => SYSCALL_SEND,
         Endpoint_ABI.Reply_Recv_Number   => SYSCALL_REPLY_RECV,
         Notification_ABI.Wait_System_Call => SYSCALL_WAIT_ONE,
         Notification_ABI.Wake_System_Call => SYSCALL_WAKE,
         6  => SYSCALL_CLOSE_HANDLE,
         7  => SYSCALL_EXIT,
         8  => SYSCALL_YIELD,
         9  => SYSCALL_THREAD_CREATE,
         10 => SYSCALL_THREAD_EXIT,
         11 => SYSCALL_RESERVE_OWNED_REGION,
         12 => SYSCALL_CHANGE_OWNED_RANGE,
         13 => SYSCALL_RELEASE_OWNED_REGION,
         14 => SYSCALL_SET_LATENCY_CONTRACT);

    procedure decodeSyscall (raw    : in Unsigned_64;
                             number : out SyscallNumber;
                             valid  : out Boolean) with SPARK_Mode => On
    is
    begin
        if raw in Decode_Table'Range then
            number := Decode_Table (raw);
            valid := True;
        else
            number := SYSCALL_EXIT;
            valid := False;
        end if;
    end decodeSyscall;


    -- The CAP_SCHEDULING a handle names in pid's table (a snapshot taken
    -- under its mailbox lock), or the null capability. A reservation is
    -- admitted against it, so it is bound to pid in the same critical
    -- section (IPC-013 H1, review MC-1): moved on, it would admit a second
    -- reservation for one grant. Bound even when admission then refuses.
    function schedulingAuthority (pid : Process.ProcessID; handle : Unsigned_64)
                                  return Capabilities.Capability
      with SPARK_Mode => Off
    is
        found : Process_Capabilities.Found;
    begin
        Spinlocks.enterCriticalSection (Process.tableLock (pid));
        Process_Capabilities.Bind
          (Process.proctab(pid).caps, handle, Capabilities.CAP_SCHEDULING,
           Capabilities.NO_RIGHTS, found);
        Spinlocks.exitCriticalSection (Process.tableLock (pid));
        return (if found.OK then found.Cap else Capabilities.NULL_CAPABILITY);
    end schedulingAuthority;

    ---------------------------------------------------------------------------
    -- syscallHandler — thin dispatcher
    -- We get parameters passed here using the SysV ABI
    ---------------------------------------------------------------------------
    function syscallHandler (arg0,   -- rdi
                             arg1,   -- rsi
                             arg2,   -- rdx
                             arg3,   -- rcx
                             arg4,   -- r8
                             arg5,   -- r9
                             syscallNumRaw : in Unsigned_64;  -- first on stack
                             arg6 : in Unsigned_64)           -- second on stack
                             return Unsigned_64
    is
        -- The calling thread, read once: it is the same thread throughout
        -- the call, but not on the same CPU. An interrupt window (spawn,
        -- sbrk, owned-memory changes: Interrupt_Windows) or a block may
        -- move it to another CPU, so no per-CPU data may be read through an
        -- overlay taken at entry: after a move, that CPU runs another
        -- thread (an sbrk locked one process's address space and unlocked
        -- another's, and the kernel stopped on "Spinlock release without
        -- CPU ownership").
        caller : constant Process.ThreadID := PerCPUData.getCurrentThread;

        retval     : Unsigned_64 := 0;
        traceActive : constant Boolean := Trace.IsEnabled;
        startTSC   : Unsigned_64 := 0;
        syscallNum : SyscallNumber;
        validSyscall : Boolean;
        -- Boot timeline (docs/boot-timeline.md): a blocking call's kind and
        -- start, while the boot window records.
        waitKind   : Boot_Timeline_Layout.Wait_Kind := Boot_Timeline_Layout.No_Wait;
        waitStart  : Unsigned_64 := 0;
        -- Captured before dispatch: a blocked thread may resume on another
        -- CPU.
        waitPID    : Process.ProcessID := Process.NO_PROCESS;
    begin
        -- Hot-swap syscall-entry barrier: rewind RIP -= 2 and yield out before
        -- executing any syscall logic if a live kernel cutover is quiescing.
        if Hotswap_Quiesce.Barrier_Active then
            if Hotswap_Quiesce.Rewind_If_Barred (caller, syscallNumRaw) then
                return syscallNumRaw;
            end if;
        end if;
        Hotswap_Quiesce.Enter_Syscall (caller);

        -- The thread's own line in its process's thread-count pages
        -- (Readiness_Publication; only this thread writes it).
        declare
            calls : Unsigned_64 with Import, Volatile,
                Address => Process.threadtab (caller).callCounter;
        begin
            calls := calls + 1;
        end;
        if traceActive then
            startTSC := x86.rdtsc;
            Trace.Emit (Trace.EVENT_SYSCALL_ENTER, syscallNumRaw, arg0);
        end if;

        decodeSyscall (syscallNumRaw, syscallNum, validSyscall);
        if Build.Syscall_Census and then validSyscall then
            Syscall_Census.Note (Process.processOf (caller),
                                 SyscallNumber'Pos (syscallNum), syscallNumRaw);
        end if;
        if not validSyscall then
            if Build.Syscall_Census then
                Syscall_Census.Note_Unknown (Process.processOf (caller), syscallNumRaw);
            end if;
            print ("Unknown syscall: "); printd (syscallNumRaw);
            print (" from PID: "); println (Process.processOf (caller));
            if traceActive then
                Trace.ObserveDuration (Trace.EVENT_SYSCALL_TIME,
                                       x86.rdtsc - startTSC);
            end if;
            Process.serviceReschedule;
            Process.checkTermination;
            Hotswap_Quiesce.Leave_Syscall (caller);
            return Capability_ABI.No_Such_Call;
        end if;

        if Boot_Timeline.Recording then
            case syscallNum is
                -- Entering a receive: the first one after registration is
                -- the process's Ready (its request loop).
                when SYSCALL_REPLY_RECV =>
                    if arg3 /= 0
                      or else arg0 = Endpoint_ABI.Reply_Current_In_Registers
                      or else arg0 = Endpoint_ABI.No_Reply_In_Registers
                    then
                        Boot_Timeline.Note_Event
                          (Natural (Process.processOf (caller)),
                           Boot_Timeline.Received);
                        if Boot_Timeline.Tracks_Startup_Wait
                             (Natural (Process.processOf (caller)))
                        then
                            waitKind := Boot_Timeline_Layout.Receive;
                        end if;
                    end if;
                when SYSCALL_WAIT_ONE =>
                    if arg0 = Notification_ABI.Endpoint_Activity then
                        Boot_Timeline.Note_Event
                          (Natural (Process.processOf (caller)),
                           Boot_Timeline.Received);
                        if Boot_Timeline.Tracks_Startup_Wait
                             (Natural (Process.processOf (caller)))
                        then
                            waitKind := Boot_Timeline_Layout.Receive;
                        end if;
                    elsif arg0 = Notification_ABI.Timer then
                        waitKind := Boot_Timeline_Layout.Sleep;
                    elsif Boot_Timeline.Tracks_Startup_Wait
                            (Natural (Process.processOf (caller)))
                    then
                        waitKind := Boot_Timeline_Layout.Futex;
                    end if;
                when others =>
                    null;
            end case;
            if Boot_Timeline_Layout."/=" (waitKind, Boot_Timeline_Layout.No_Wait) then
                waitPID := Process.processOf (caller);
                waitStart := Boot_Timeline.Now;
            end if;
        end if;

        case syscallNum is
            when SYSCALL_EXIT =>
                exitp (Process.processOf (caller), arg0);

            -- arg0 entry, arg1 stack pointer, arg2 argument (RDI), arg3 FS
            -- base, arg4 word cleared and futex-woken at exit (0: none).
            -- Returns the thread ID and its thread-count slot (also its
            -- RSI at entry) as Thread_ABI.Created, or Thread_ABI.Refused.
            when SYSCALL_THREAD_CREATE =>
                declare
                    tid : Process.ThreadID;
                    slot : Thread_Slots.Slot;
                begin
                    Process.createThread
                      (entryPoint      => Util.numToAddr (arg0),
                       userStack       => Util.numToAddr (arg1),
                       argument        => arg2,
                       fsBase          => arg3,
                       clearTidAddress => arg4,
                       tid             => tid,
                       slot            => slot);
                    retval := (if Process."=" (tid, Process.NO_THREAD)
                               then Thread_ABI.Refused
                               else Thread_ABI.Created (Unsigned_64 (tid), slot));
                end;

            when SYSCALL_THREAD_EXIT =>
                Process.exitThread;

            -- SYSCALL_SBRK (8) removed in S4b.2; owned memory is the sole allocation API.

            -- Owned memory (Process.Owned_Memory, ABI-002): three calls,
            -- no flags. Reserve: arg0 page-aligned bytes, arg1 the base's
            -- alignment (0: a page); the base, or a refusal word
            -- (Owned_Memory_ABI, MEM-007: Too_Large above the kernel's
            -- largest region, Owned_Reservation_Policy).
            when SYSCALL_RESERVE_OWNED_REGION =>
                declare
                    Why : Owned_Memory_ABI.Refusal;
                begin
                    Process.Owned_Memory.Reserve
                      (Process.processOf (caller), arg0, arg1, retval, Why);
                    if retval = 0 then
                        retval := Owned_Memory_ABI.Refusal_Word (Why);
                    end if;
                end;

            -- arg0 address, arg1 bytes (a page range of one region), arg2
            -- the operation (Owned_Reservation_Policy.Range_Operation:
            -- 0 commit, 1 decommit, 2 inaccessible, 3 read-only, 4
            -- read/write). Done, or a refusal word (Owned_Memory_ABI).
            when SYSCALL_CHANGE_OWNED_RANGE =>
                declare
                    Operation : Owned_Reservation_Policy.Range_Operation;
                    Known, Changed : Boolean := False;
                    Why : Owned_Memory_ABI.Refusal := Owned_Memory_ABI.Invalid_Operation;
                begin
                    Owned_Reservation_Policy.Decode (arg2, Operation, Known);
                    if Known then
                        Process.Owned_Memory.Change_Range
                          (Process.processOf (caller), arg0, arg1,
                           Operation, Changed, Why);
                    end if;
                    retval := (if Changed then Owned_Memory_ABI.Done
                               else Owned_Memory_ABI.Refusal_Word (Why));
                end;

            when SYSCALL_RELEASE_OWNED_REGION =>
                -- The caller's own memory: an owned region (exact base and
                -- capacity), or else its read-only view of boot-image pages
                -- (Modules.Release_View), whose pages go back to the buddy
                -- allocator with their last mapping. One release call,
                -- whatever backs the range, until the boot-module handle
                -- takes the view's release (BOOT-013).
                declare
                    Released : Boolean;
                    Why : Owned_Memory_ABI.Refusal;
                begin
                    Process.Owned_Memory.Release
                      (Process.processOf (caller), arg0, arg1, Released, Why);
                    if not Released and then Owned_Memory_ABI."=" (Why, Owned_Memory_ABI.No_Region) then
                        Modules.Release_View
                          (Process.processOf (caller), arg0, arg1, Released);
                    end if;
                    retval := (if Released then Owned_Memory_ABI.Done
                               else Owned_Memory_ABI.Refusal_Word (Why));
                end;

            -- Give the CPU to any other ready thread; the caller is re-queued
            -- behind its peers and runs again when next picked.
            when SYSCALL_YIELD =>
                Process.yield;
                retval := 0;

            when SYSCALL_CLOSE_HANDLE =>
                Admin.handleCloseHandle (
                    Process.processOf (caller), arg0, retval);

            -- IPC revision 2 (Notification_ABI): arg0 the kind, arg1 the
            -- object, then the expected value and deadline, or the count.
            when SYSCALL_WAIT_ONE =>
                Waits.handleWait (arg0, arg1, arg2, arg3, retval);

            when SYSCALL_WAKE =>
                Waits.handleWake (arg0, arg1, arg2, retval);

            -- The meetings (Endpoint_ABI): Call, Send, ReplyRecv.
            when SYSCALL_CALL =>
                Calls.handleCall (
                    Process.processOf (caller),
                    arg0, arg1, arg2, arg3, arg4, arg5, arg6, retval);

            when SYSCALL_SEND =>
                Calls.handleSend (
                    Process.processOf (caller), arg0, arg1, arg2, arg3, retval);

            when SYSCALL_REPLY_RECV =>
                Calls.handleReplyRecv (
                    Process.processOf (caller),
                    arg0, arg1, arg2, arg3, arg4, arg5, arg6, retval);

            when SYSCALL_SET_LATENCY_CONTRACT =>
                -- The calling thread's scheduler contract, validated at the
                -- syscall boundary.
                if arg0 > Unsigned_64 (Process.LatencyClass'Pos (
                   Process.LatencyClass'Last)) or else
                   arg1 > Unsigned_64 (Unsigned_32'Last) or else
                   arg2 > Unsigned_64 (Unsigned_32'Last) or else
                   arg3 > Unsigned_64 (Unsigned_32'Last)
                then
                    retval := Unsigned_64'Last;
                elsif arg1 /= 0 and then arg2 > arg1 then
                    retval := Unsigned_64'Last;
                elsif not Latency_Contract_ABI.Defined (arg3) then
                    -- A flag this kernel does not know.
                    retval := Unsigned_64'Last;
                else
                    -- REALTIME and INTERACTIVE are enforced: admitted only
                    -- with a covering CAP_SCHEDULING and within the
                    -- system's real-time share (Process.reserveRealtime);
                    -- an INTERACTIVE budget pays for the urgent turns its
                    -- holder lends (docs/scheduler.md §4). The other
                    -- classes need no authority and give up a reservation.
                    declare
                        use type Process.LatencyClass;
                        class : constant Process.LatencyClass :=
                          Process.LatencyClass'Val (Natural (arg0));
                        granted : Boolean := True;
                    begin
                        if class in Process.LATENCY_REALTIME | Process.LATENCY_INTERACTIVE then
                            -- arg4 names the CAP_SCHEDULING relied on.
                            Process.reserveRealtime
                              (caller,
                               authority => schedulingAuthority
                                 (Process.processOf (caller), arg4),
                               budgetUs => Unsigned_32 (arg2),
                               periodUs => Unsigned_32 (arg1),
                               granted  => granted);
                        else
                            Process.releaseReservation (caller);
                        end if;
                        if granted then
                            Process.setLatencyContract (
                                tid      => caller,
                                class    => class,
                                periodUs => Unsigned_32 (arg1),
                                budgetUs => Unsigned_32 (arg2),
                                flags    => Unsigned_32 (arg3));
                            retval := 0;
                        else
                            retval := Unsigned_64'Last;
                        end if;
                    end;
                end if;

        end case;

        if Boot_Timeline_Layout."/=" (waitKind, Boot_Timeline_Layout.No_Wait) then
            declare
                pid : constant Process.ProcessID := waitPID;
            begin
                Boot_Timeline.Note_Wait
                  (Slot    => Natural (pid),
                   Waiter  => Process_Identities.To_Word (Process.identityOf (pid)),
                   Kind    => waitKind,
                   Label   => 0,
                   Target  => Boot_Timeline_Layout.No_Identity,
                   Started => waitStart);
            end;
        end if;
        if traceActive then
            Trace.ObserveDuration (Trace.EVENT_SYSCALL_TIME,
                                   x86.rdtsc - startTSC);
        end if;
        Process.serviceReschedule;
        Process.checkTermination;
        if Trace.IsEnabled then
            Trace.Emit (Trace.EVENT_SYSCALL_RETURN, syscallNumRaw, 0);
        end if;
        Hotswap_Quiesce.Leave_Syscall (caller);
        return retval;
    end syscallHandler;


end Syscall;
