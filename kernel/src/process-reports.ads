-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2021 Jon Andrew
--
-- @summary
-- Exit reports, fault reports, and control signals (IPC revision 2, E3):
-- kept on Kernel_Reports and per-process control slots, signalled through
-- badged notifications (Process.Notifications.Signal_Kernel) and drained
-- via CAP_PROCESS Calls (Process_Event_ABI).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Capabilities;

package Process.Reports is

    -- pid's exit report, kept for its parent and for the process manager
    -- (their lives as given). Call recordExit before releaseRetiredPID so the
    -- PID stays held until read, and wakeExit after locks are released.
    type Exit_Wakes is private;

    procedure recordExit
      (pid : ProcessID; msg : Message;
       parent : ProcessID; parentGeneration : Capabilities.Generation;
       manager : ProcessID; managerGeneration : Capabilities.Generation;
       wakes : out Exit_Wakes);

    procedure wakeExit (wakes : Exit_Wakes);

    -- A retired, invalidated pid goes back to the allocator once no report
    -- about it is unread; until then its release waits for the last read.
    procedure releaseRetiredPID (pid : ProcessID);

    ---------------------------------------------------------------------------
    -- notifySupervisor
    -- Send a non-blocking fault event to the supervisor of the given process.
    -- Safe to call before acquiring Process.lock (respects lock ordering).
    ---------------------------------------------------------------------------
    procedure notifySupervisor (pid        : ProcessID;
                                faultLabel : Unsigned_32;
                                detail0    : Unsigned_64;
                                detail1    : Unsigned_64;
                                detail2    : Unsigned_64);

    -- Open/close pid's exit/fault reports and control state at process
    -- publication and reclamation. reportLock is a leaf.
    procedure openReports (pid : ProcessID);
    procedure closeReports (pid : ProcessID);

    -- The process manager receiving system-wide exit reports.
    procedure Set_Manager (pid : ProcessID);
    procedure Clear_Manager (pid : ProcessID);
    function Manager return ProcessID;
    -- Wake the process manager's report notification immediately (e.g., when a
    -- service or driver publishes its role via Publish_Role_Label) so parked
    -- launches and late introductions resume without waiting on poll timers.
    procedure Wake_Manager;

    -- Kernel_Object_Calls: handle Process_Event_ABI Calls on CAP_PROCESS.
    procedure Call
      (Caller  : ProcessID;
       Cap     : Capabilities.Capability;
       Request : Message;
       Reply   : out Message;
       Handled : out Boolean);

    -- Hot-swap state snapshot (SEC_PROCESS_REPORTS).
    function Hot_Swap_State_Bytes return Unsigned_64;
    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64);
    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean);

private
    type Exit_Wakes is record
        Parent          : ProcessID := NO_PROCESS;
        Wake_Parent     : Boolean   := False;
        Parent_Bound    : Boolean   := False;
        Parent_Id       : Unsigned_32 := 0;
        Parent_Gen      : Unsigned_32 := 0;
        Parent_Badge    : Unsigned_64 := 0;
        Manager         : ProcessID := NO_PROCESS;
        Wake_Manager    : Boolean   := False;
        Manager_Bound   : Boolean   := False;
        Manager_Id      : Unsigned_32 := 0;
        Manager_Gen     : Unsigned_32 := 0;
        Manager_Badge   : Unsigned_64 := 0;
    end record;
end Process.Reports;
