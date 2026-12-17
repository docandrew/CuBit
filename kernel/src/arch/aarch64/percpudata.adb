-------------------------------------------------------------------------------
-- CuBitOS
-- AArch64 Per-CPU Data Region (stored in TPIDR_EL1)
-------------------------------------------------------------------------------
with Ada.Unchecked_Conversion;
with System.Machine_Code; use System.Machine_Code;

with Spinlocks;
with x86;

package body PerCPUData with
    Refined_State => (Running_Context => allSecStacks)
is
    -- Per-CPU secondary stacks placed in .bss so AArch64 does not rely on
    -- x86 fixed bootstrap stack addresses.
    allSecStacks : array (0 .. Config.MAX_CPUS - 1) of aliased
      System.Secondary_Stack.SS_Stack (0);

    ---------------------------------------------------------------------------
    -- setup
    ---------------------------------------------------------------------------
    procedure setup (cpuNum         : in Natural;
                     cpuData        : in out PerCPUData;
                     cpuDataAddr    : in System.Address;
                     gdtAddr        : in System.Address;
                     gdtPointerAddr : in System.Address;
                     tssAddr        : in System.Address)
    is
        pragma Unreferenced (gdtAddr, gdtPointerAddr, tssAddr);
    begin
        cpuData.cpuNum           := cpuNum;
        cpuData.currentThread    := Process.NO_THREAD;
        cpuData.savedProcessRSP  := System.Null_Address;
        cpuData.savedKernelRSP   := System.Null_Address;
        cpuData.oldContext       := System.Null_Address;
        cpuData.currentContext   := System.Null_Address;
        cpuData.schedulerContext := System.Null_Address;
        cpuData.exclusion        := Interrupt_State.Initial_State;
        cpuData.nmiCount         := 0;
        cpuData.nmiInProgress    := False;
        cpuData.needReschedule   := False;
        cpuData.fpuOwner         := Process.NO_PROCESS;

        Asm ("msr tpidr_el1, %0" & ASCII.LF & ASCII.HT & "isb",
             Inputs   => System.Address'Asm_Input ("r", cpuDataAddr),
             Clobber  => "memory",
             Volatile => True);
    end setup;

    ---------------------------------------------------------------------------
    -- getPerCPUDataAddr
    ---------------------------------------------------------------------------
    function getPerCPUDataAddr return System.Address is
        ret : System.Address;
    begin
        Asm ("mrs %0, tpidr_el1",
             Outputs  => System.Address'Asm_Output ("=r", ret),
             Volatile => True);
        return ret;
    end getPerCPUDataAddr;

    ---------------------------------------------------------------------------
    -- getCPUNumber
    ---------------------------------------------------------------------------
    function getCPUNumber return Natural is
        perCPUAddr : constant System.Address := getPerCPUDataAddr;
    begin
        getCPUContext : declare
            cpuData : PerCPUData with
                Import, Volatile, Address => perCPUAddr;
        begin
            return cpuData.cpuNum;
        end getCPUContext;
    end getCPUNumber;

    ---------------------------------------------------------------------------
    -- getCurrentPID
    ---------------------------------------------------------------------------
    function getCurrentPID return Process.ProcessID is
        perCPUAddr : constant System.Address := getPerCPUDataAddr;
    begin
        getCPUContext : declare
            cpuData : PerCPUData with
                Import, Volatile, Address => perCPUAddr;
        begin
            return Process.processOf (cpuData.currentThread);
        end getCPUContext;
    end getCurrentPID;

    ---------------------------------------------------------------------------
    -- getCurrentThread
    ---------------------------------------------------------------------------
    function getCurrentThread return Process.ThreadID is
        perCPUAddr : constant System.Address := getPerCPUDataAddr;
    begin
        getCPUContext : declare
            cpuData : PerCPUData with
                Import, Volatile, Address => perCPUAddr;
        begin
            return cpuData.currentThread;
        end getCPUContext;
    end getCurrentThread;

    ---------------------------------------------------------------------------
    -- intsEnabled / numCLI
    ---------------------------------------------------------------------------
    function intsEnabled return Boolean is
        perCPUAddr : constant System.Address := getPerCPUDataAddr;
    begin
        getCPUContext : declare
            cpuData : PerCPUData with
                Import, Volatile, Address => perCPUAddr;
        begin
            return Interrupt_State.Restores_Interrupts (cpuData.exclusion);
        end getCPUContext;
    end intsEnabled;

    function numCLI return Integer is
        perCPUAddr : constant System.Address := getPerCPUDataAddr;
    begin
        getCPUContext : declare
            cpuData : PerCPUData with
                Import, Volatile, Address => perCPUAddr;
        begin
            return Interrupt_State.Depth (cpuData.exclusion);
        end getCPUContext;
    end numCLI;

    ---------------------------------------------------------------------------
    -- pushCLI / popCLI
    ---------------------------------------------------------------------------
    procedure pushCLI is
        priorFlags : x86.RFlags;
        status     : Interrupt_State.Result;
        state      : Interrupt_State.State;
        use type Interrupt_State.Result;
    begin
        priorFlags := x86.getFlags;
        if priorFlags.interrupt then
            x86.cli;
        end if;
        declare
            cpuData : PerCPUData with
                Import, Volatile, Address => getPerCPUDataAddr;
        begin
            state := cpuData.exclusion;
            Interrupt_State.Enter (state, priorFlags.interrupt, status);
            if status /= Interrupt_State.Success then
                raise InterruptException with "Invalid interrupt exclusion entry";
            end if;
            cpuData.exclusion := state;
        end;
    end pushCLI;

    procedure popCLI is
        priorFlags : x86.RFlags;
        perCPUAddr : constant System.Address := getPerCPUDataAddr;
        state      : Interrupt_State.State;
        status     : Interrupt_State.Result;
        enable     : Boolean;
        use type Interrupt_State.Result;
    begin
        declare
            cpuData : PerCPUData with
                Import, Volatile, Address => perCPUAddr;
        begin
            priorFlags := x86.getFlags;

            state := cpuData.exclusion;
            Interrupt_State.Leave (state, priorFlags.interrupt, enable, status);
            if status /= Interrupt_State.Success then
                raise InterruptException with "Invalid interrupt exclusion release";
            end if;
            cpuData.exclusion := state;
            if enable then
                x86.sti;
            end if;
        end;
    end popCLI;

    ---------------------------------------------------------------------------
    -- Scheduler lock handoff validation
    ---------------------------------------------------------------------------
    function captureHandoff return Interrupt_State.Context is
        cpuData  : PerCPUData with
            Import, Volatile, Address => getPerCPUDataAddr;
        state    : constant Interrupt_State.State := cpuData.exclusion;
        ownsLock : constant Boolean :=
            Spinlocks.ownedBy (Process.lock, cpuData.cpuNum);
    begin
        if not Interrupt_State.Can_Handoff (state, x86.getFlags.interrupt, ownsLock) then
            raise InterruptException with "Invalid context handoff: IF/depth/Process.lock";
        end if;
        return Interrupt_State.Capture (state);
    end captureHandoff;

    procedure resumeHandoff (saved : Interrupt_State.Context) is
        cpuData  : PerCPUData with
            Import, Volatile, Address => getPerCPUDataAddr;
        state    : Interrupt_State.State := cpuData.exclusion;
        ownsLock : constant Boolean :=
            Spinlocks.ownedBy (Process.lock, cpuData.cpuNum);
    begin
        if not Interrupt_State.Can_Handoff (state, x86.getFlags.interrupt, ownsLock) then
            raise InterruptException with "Invalid context resumption: IF/depth/Process.lock";
        end if;
        Interrupt_State.Resume (state, saved);
        cpuData.exclusion := state;
    end resumeHandoff;

    ---------------------------------------------------------------------------
    -- getSecondaryStack
    ---------------------------------------------------------------------------
    function getSecondaryStack return SS_Stack_Ptr is
        function toPtr is new Ada.Unchecked_Conversion (System.Address, SS_Stack_Ptr);
        perCPUAddr : constant System.Address := getPerCPUDataAddr;
    begin
        if perCPUAddr = System.Null_Address then
            raise SecondaryStackNotAvailable
                with "Attempted secondary stack use before per-CPU data is initialized";
        end if;

        getPerCPU : declare
            perCPU : PerCPUData
                with Import, Volatile, Address => perCPUAddr;
        begin
            return toPtr (allSecStacks (perCPU.cpuNum)'Address);
        end getPerCPU;
    end getSecondaryStack;

end PerCPUData;
