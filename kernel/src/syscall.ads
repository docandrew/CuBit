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
    -- System Calls (contiguous 1 .. 14; 0 is invalid so a zeroed RAX never
    -- invokes a system call)
    ---------------------------------------------------------------------------
    type SyscallNumber is (
        -- 1 .. 6: IPC
        SYSCALL_CALL,
        SYSCALL_SEND,
        SYSCALL_REPLY_RECV,
        SYSCALL_WAIT_ONE,
        SYSCALL_WAKE,
        SYSCALL_CLOSE_HANDLE,
        -- 7 .. 10: Process & Thread Lifecycle
        SYSCALL_EXIT,
        SYSCALL_YIELD,
        SYSCALL_THREAD_CREATE,
        SYSCALL_THREAD_EXIT,
        -- 11 .. 13: Self Owned Memory
        SYSCALL_RESERVE_OWNED_REGION,
        SYSCALL_CHANGE_OWNED_RANGE,
        SYSCALL_RELEASE_OWNED_REGION,
        -- 14: RT Scheduling
        SYSCALL_SET_LATENCY_CONTRACT)
    with Size => Unsigned_64'Size;

    for SyscallNumber use (
        -- 1 .. 6: IPC
        SYSCALL_CALL                 => Endpoint_ABI.Call_Number,
        SYSCALL_SEND                 => Endpoint_ABI.Send_Number,
        SYSCALL_REPLY_RECV           => Endpoint_ABI.Reply_Recv_Number,
        SYSCALL_WAIT_ONE             => Notification_ABI.Wait_System_Call,
        SYSCALL_WAKE                 => Notification_ABI.Wake_System_Call,
        SYSCALL_CLOSE_HANDLE         => 6,
        -- 7 .. 10: Process & Thread Lifecycle
        SYSCALL_EXIT                 => 7,
        SYSCALL_YIELD                => 8,
        SYSCALL_THREAD_CREATE        => 9,
        SYSCALL_THREAD_EXIT          => 10,
        -- 11 .. 13: Self Owned Memory
        SYSCALL_RESERVE_OWNED_REGION => 11,
        SYSCALL_CHANGE_OWNED_RANGE   => 12,
        SYSCALL_RELEASE_OWNED_REGION => 13,
        -- 14: RT Scheduling
        SYSCALL_SET_LATENCY_CONTRACT => 14);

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
