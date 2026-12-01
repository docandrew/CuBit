-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2020 Jon Andrew
--
-- @summary
-- SPARK syscall entry point
-------------------------------------------------------------------------------
with Interfaces; use Interfaces;

with Boot_Timeline_Layout;
with Endpoint_ABI;
with Notification_ABI;

package Syscall with
    SPARK_Mode => On
is

    ---------------------------------------------------------------------------
    -- System Calls
    ---------------------------------------------------------------------------
    type SyscallNumber is (
        SYSCALL_EXIT,
        SYSCALL_SET_LATENCY_CONTRACT,
        SYSCALL_THREAD_CREATE,
        SYSCALL_THREAD_EXIT,
        SYSCALL_YIELD,
        SYSCALL_CLOSE_HANDLE,
        SYSCALL_RESERVE_OWNED_REGION,
        SYSCALL_CHANGE_OWNED_RANGE,
        SYSCALL_RELEASE_OWNED_REGION,
        SYSCALL_WAIT_ONE,
        SYSCALL_WAKE,
        SYSCALL_CALL,
        SYSCALL_SEND,
        SYSCALL_REPLY_RECV)
    with Size => Unsigned_64'Size;

    for SyscallNumber use (
        SYSCALL_EXIT                 => 0,
        -- 7 (KILL) retired in S4b.1 (CAP_PROCESS Call); 8 (SBRK) removed in S4b.2; never reused.
        -- 126 (INSTALL_LAUNCH_ARGUMENTS) retired in M3; never reused.
        SYSCALL_YIELD                => 118,
        -- 12 (WRITE) removed in S4b.3 (logstore + CAP_TEST_CONSOLE); never reused.
        -- Retired in S4b.1 (CAP_DEVICE_MEM / CAP_IOPORT / CAP_IRQ Calls):
        -- 29 (MAPFB), 30-33 & 36-37 (INP/OUTP 8/16/32), 73 (RESUME),
        -- 75 (ENABLE_IRQ), 130-132 (ALLOCATE/RELEASE/READ_DEVICE_VECTOR).
        -- Retired in E8 (moved to capability Calls): 84 (INSPECT_CAPABILITY),
        -- 135 (PUBLISH), 143 (DERIVE_CAPABILITY), 2000 (REGISTER_DRIVER).
        SYSCALL_CLOSE_HANDLE          => 137,
        -- Retired in E9: 138 (INSTALL_CAPABILITY, replaced by bootstrap meeting)
        -- and 149 (WAIT, folded into WAIT_ONE 150).
        -- IPC revision 2 (Notification_ABI): Wait on one object (a
        -- notification, private futex word, timer, or endpoint activity) and Wake it.
        SYSCALL_WAIT_ONE => Notification_ABI.Wait_System_Call,
        SYSCALL_WAKE     => Notification_ABI.Wake_System_Call,
        -- The meetings at an endpoint (IPC revision 2, S2; Endpoint_ABI).
        -- They retire, never to be reused: 18 (REPLY), 48 (REPLY_WAIT), 51
        -- (MOVE_REPLY_CAPABILITY), 52 (REPLY_AND_CONSUME_REPLY_CAPABILITY),
        -- 128 (CALL_VIA_ENDPOINT_CAPABILITY), 129 (SEND_VIA_ENDPOINT_
        -- CAPABILITY), 139 (REPLY_WITH_CAPABILITY, then H1's
        -- REPLY_WITH_HANDLES), 140 (CALL_OFFERING_CAPABILITY, then H1's
        -- CALL_WITH_HANDLES), 142 (REPLY_SAVED_WITH_CAPABILITY). 150 and
        -- 151 are S1's.
        SYSCALL_CALL       => Endpoint_ABI.Call_Number,
        SYSCALL_SEND       => Endpoint_ABI.Send_Number,
        SYSCALL_REPLY_RECV => Endpoint_ABI.Reply_Recv_Number,
        -- Owned memory, one region API (ABI-002, Process.Owned_Memory):
        -- reserve a region, one operation on a range of it, release it.
        -- Retired, never reused: 115 (ALLOCATE), 116 (RELEASE), 117
        -- (PROTECT), 123 (RESERVE), 124 (COMMIT_PREFIX), 125 (RELEASE
        -- RESERVATION). 145 is the SCI port's.
        SYSCALL_RESERVE_OWNED_REGION => 146,
        SYSCALL_CHANGE_OWNED_RANGE   => 147,
        SYSCALL_RELEASE_OWNED_REGION => 148,
        -- 42 (SUBMIT_VIA_ENDPOINT_CAPABILITY) retired in E6; never reused.
        -- Retired in S4b.4 (CAP_PROCESS / CAP_DEVICE_MEM Calls):
        -- 60 (SPAWN), 70 (MAP_DEVICE), 74 (ALLOC_DMA), 76 (MAP_INTO).
        SYSCALL_SET_LATENCY_CONTRACT => 81,
        -- Threads (docs/threads.md); 84 (INSPECT) retired in E8, 93 (FUTEX_WAKE) in E5.
        -- Retired in M2 (shared-memory grants replaced by CAP_MEMORY):
        -- 102, 103, 106, 108, 109, 110, 111, 112, 122.
        SYSCALL_THREAD_CREATE        => 90,
        SYSCALL_THREAD_EXIT          => 91);

    ---------------------------------------------------------------------------
    -- syscallHandler
    --
    -- This is called from syscall_entry.asm after switching to the running
    --  process' kernel stack
    ---------------------------------------------------------------------------
    function syscallHandler (arg0,
                             arg1,
                             arg2,
                             arg3,
                             arg4,
                             arg5,
                             syscallNumRaw,
                             arg6 : in Unsigned_64) return Unsigned_64
        with SPARK_Mode => Off, -- effectful dispatch, process/VM/hardware state
             Export => True, Convention => C, External_Name => "syscallHandler";

    ---------------------------------------------------------------------------
    -- syscallReturn is in syscall_entry.asm
    ---------------------------------------------------------------------------
    procedure syscallReturn (retVal : in Unsigned_64)
        with Import => True, Convention => C, External_Name => "syscallReturn";

end Syscall;
