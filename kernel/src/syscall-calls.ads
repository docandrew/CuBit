-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- CALL, SEND and REPLY_RECV (IPC revision 2, S2; Endpoint_ABI): the
-- meetings at an endpoint, decoded from their registers.
--
-- @description
-- They replace eight synchronous calls (tests/removed-abi/removed-calls.txt
-- lists them) and WAIT's Messages, Requests and Offered forms. A CALL on a
-- handle that is not a live endpoint is resolved as a kernel object
-- (Kernel_Object_Calls), as the call it replaced did.
-------------------------------------------------------------------------------
with Process;

package Syscall.Calls with
    SPARK_Mode => Off
is

    -- CALL: arg0 the handle, arg1 the Message, arg2 a Transfer_List or 0,
    -- arg3 the deadline (Endpoint_ABI).
    procedure handleCall (callerPID : Process.ProcessID;
                          arg0, arg1, arg2, arg3 : Unsigned_64;
                          retval : out Unsigned_64);

    -- SEND: the same registers, one way.
    procedure handleSend (callerPID : Process.ProcessID;
                          arg0, arg1, arg2, arg3 : Unsigned_64;
                          retval : out Unsigned_64);

    -- REPLY_RECV: arg0 whom the reply answers, arg1 the reply, arg2 its
    -- Transfer_List or 0, arg3 where the next request goes or 0, arg4 the
    -- receive's Transfer_List or 0, arg5 the deadline, arg6 the Flags.
    procedure handleReplyRecv (callerPID : Process.ProcessID;
                               arg0, arg1, arg2, arg3, arg4, arg5, arg6 : Unsigned_64;
                               retval : out Unsigned_64);

    -- A deadline of Endpoint_ABI's (microseconds on the user monotonic
    -- clock, whose epoch is msTicks') on the kernel's millisecond clock
    -- (Time.msTicks, which call and receive deadlines expire on): rounded
    -- up, so a wait never ends before its deadline; Now is 0 and Forever
    -- Unsigned_64'Last.
    function msDeadline (deadlineUs : Unsigned_64) return Unsigned_64;

end Syscall.Calls;
