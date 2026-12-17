-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2020 Jon Andrew
--
-- Syscall privileged/management handlers: capabilities, port I/O,
-- process management, system configuration.
-------------------------------------------------------------------------------
with Capabilities;
with Process;

package Syscall.Admin with
    SPARK_Mode => Off
is

    -- Port I/O Call on CAP_IOPORT (S4b.1): opLabel is Port_In/Out_{8,16,32}_Label,
    -- arg0 = port, arg1 = value (Out), cap = caller's CAP_IOPORT capability.
    procedure handlePortIO (callerPID : Process.ProcessID;
                            cap       : Capabilities.Capability;
                            opLabel   : Unsigned_32;
                            arg0, arg1 : Unsigned_64;
                            retval    : out Unsigned_64);


    -- Capability inspection Call on own CAP_PROCESS (E8, Capability_ABI.Inspect_Label):
    -- handle = handle in caller's table, outAddr = address of Capability_ABI.Inspection.
    procedure inspectCap (callerPID : Process.ProcessID;
                          handle, outAddr : Unsigned_64;
                          retval    : out Unsigned_64);

    -- Capability derivation Call on own CAP_PROCESS (E8, Capability_ABI.Derive_Label):
    -- derivAddr = address of Capability_ABI.Derivation.
    procedure deriveCap (callerPID : Process.ProcessID;
                         derivAddr : Unsigned_64;
                         retval    : out Unsigned_64);

    -- Platform-pool declaration / member insertion Call on CAP_DEVICE_MEM with
    -- PLATFORM_POOL_TAG (E8, Platform_Pool_ABI.Pool_Call_Label).
    procedure callPlatformPool (callerPID : Process.ProcessID;
                                pool      : Capabilities.Capability;
                                derivAddr : Unsigned_64;
                                retval    : out Unsigned_64);

    -- Role-authority Calls on CAP_NOTIFICATION (E8, System_Publications):
    -- Publish_Label, Map_Logstore_Label, Publish_Role_Label.
    procedure callRoleAuthority (callerPID : Process.ProcessID;
                                 handle    : Unsigned_64;
                                 authority : Capabilities.Capability;
                                 request   : Process.Message;
                                 reply     : out Process.Message;
                                 handled   : out Boolean);

    -- CLOSE_HANDLE: arg0 = a handle in the caller's table. 0, or a refusal.
    procedure handleCloseHandle (callerPID : Process.ProcessID;
                                 arg0      : Unsigned_64;
                                 retval    : out Unsigned_64);

    -- Device vectors (docs/msi-interrupts.md), invoked as Calls on CAP_IRQ
    -- (S4b.1, Interrupt_Binding_ABI):
    procedure handleAllocateDeviceVectors
      (callerPID      : Process.ProcessID;
       arg0, arg1, arg2, arg3, arg4 : Unsigned_64;
       allocationWord : out Unsigned_64;
       ownerHandle    : out Unsigned_64;
       retval         : out Unsigned_64);

    -- SYSCALL_RELEASE_DEVICE_VECTORS: arg0 = a block's first vector, after
    -- the caller has masked it at the device. Withdraws the owner's CAP_IRQ
    -- if the owner still lives. Returns 0, or -1.
    procedure handleReleaseDeviceVectors
      (callerPID : Process.ProcessID;
       arg0, arg1 : Unsigned_64;
       retval    : out Unsigned_64);

    -- SYSCALL_READ_DEVICE_VECTOR: arg0 = vector, arg1 =
    -- Device_Vector_ABI.Read_Field. Returns the field, or -1.
    procedure handleReadDeviceVector
      (callerPID  : Process.ProcessID;
       arg0, arg1, arg2 : Unsigned_64;
       retval     : out Unsigned_64);

    procedure handleBindMSIDevice
      (callerPID      : Process.ProcessID;
       arg0, arg1, arg2, arg3, arg4 : Unsigned_64;
       doorbellPhys   : out Unsigned_64;
       eventBase      : out Unsigned_64;
       needsCustom    : out Unsigned_64;
       retval         : out Unsigned_64);

    -- RESUME: arg0 = target identity, arg1 = a process handle with
    -- RIGHT_EXECUTE for it, arg2 = most frames (0: unlimited), arg3 = CPU
    -- quota (low 32 bits, µs) and period (high 32 bits; 0: unlimited),
    -- arg4 = granted System_Publications mask (0: none), arg5 = 1 to pass
    -- the child's own self-recv handle in RSI for CAP_MEMORY launch-envelope
    -- bootstrap (IPC rev 2, M3; 0: raw resume with RSI = 0).
    procedure handleResume (callerPID : Process.ProcessID;
                            arg0, arg1, arg2, arg3, arg4, arg5 : Unsigned_64;
                            retval    : out Unsigned_64);

    -- SYSCALL_ENABLE_IRQ: a legacy I/O APIC/PIC line (Interrupt_Line_ABI.
    -- Line_Vector) only; message-signaled devices take allocated device
    -- vectors. arg0 = vector, arg1 = owner identity, arg2 = the route word
    -- (Interrupt_Line_ABI.Route_Word: CPU, trigger, polarity). arg3 = a
    -- process handle with RIGHT_GRANT for the owner, arg4 = a CAP_IRQ handle
    -- (RIGHT_GRANT) whose range holds the line. Returns an
    -- Interrupt_Line_ABI.Route_Outcome word (0 = Routed).
    -- The owner form (arg2 = Interrupt_Line_ABI.Route_Acknowledge): the
    -- line's owner has cleared its source; a level line held masked since
    -- its last delivery is unmasked once no owner is still waiting. arg0 =
    -- the vector, arg4 = the caller's CAP_IRQ (RIGHT_READ) naming exactly
    -- that line, arg1 = arg3 = 0. Returns Acknowledged_Word (the line's
    -- delivery count) or a Route_Outcome word.
    procedure handleEnableIrq (callerPID  : Process.ProcessID;
                               arg0, arg1, arg2, arg3, arg4 : Unsigned_64;
                               retval     : out Unsigned_64);

    -- KILL: arg0 = target identity, arg1 = a process handle with
    -- RIGHT_WRITE for it.
    procedure handleKill (callerPID : Process.ProcessID;
                          arg0, arg1 : Unsigned_64;
                          retval    : out Unsigned_64);

end Syscall.Admin;
