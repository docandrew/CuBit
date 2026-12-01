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

    -- CALL: arg0 the handle, arg1 the Message (or tag in register mode),
    -- arg2 a Transfer_List, 0, or Endpoint_ABI.Call_In_Registers (1),
    -- arg3 the deadline (or words(0) in register mode; arg4..arg6 words(1..3)).
    procedure handleCall (callerPID : Process.ProcessID;
                          arg0, arg1, arg2, arg3, arg4, arg5, arg6 : Unsigned_64;
                          retval : out Unsigned_64);

    -- SEND: the same registers, one way.
    procedure handleSend (callerPID : Process.ProcessID;
                          arg0, arg1, arg2, arg3 : Unsigned_64;
                          retval : out Unsigned_64);

    -- REPLY_RECV (155): arg0 reply target (No_Reply, Reply_Current,
    -- Save_Current, or saved CAP_REPLY handle), arg1 reply msg or 0,
    -- arg2 reply Transfer_List or 0, arg3 receive CAP_ENDPOINT_RECV handle
    -- or 0, arg4 receive msg or 0, arg5 receive Transfer_List or 0,
    -- arg6 deadline (Now, Forever, or absolute monotonic microseconds).
    procedure handleReplyRecv (callerPID : Process.ProcessID;
                               arg0, arg1, arg2, arg3, arg4, arg5, arg6 : Unsigned_64;
                               retval : out Unsigned_64);

end Syscall.Calls;
