-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2021 Jon Andrew
--
-- @summary
-- Process.Reports - exit/fault reports and per-process control delivery
-- (IPC revision 2, E3).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Capability_ABI;
with IPC_Labels;
with Kernel_Reports;
with Process.Created_Endpoints;
with Process.Notifications;
with Process_Event_ABI;
with Process_Identities;
with Readiness_Pages;
with Readiness_Publication;
with Spinlocks;

package body Process.Reports is

    package PE renames Process_Event_ABI;
    package Notif renames Notifications;

    -- Exit/fault reports and per-process controls. reportLock is a leaf; it is
    -- always dropped before signalling a notification or ringing a doorbell.
    reportLock : Spinlocks.spinlock;
    reports    : Kernel_Reports.Table;

    type Control_Slots is array (IPC_Labels.Control_Kind) of Boolean;
    type Control_Senders is array (IPC_Labels.Control_Kind) of Unsigned_64;

    type Control_Record is record
        Open       : Boolean         := False;
        Generation : Unsigned_64     := 0;
        Pending    : Control_Slots   := [others => False];
        Senders    : Control_Senders := [others => 0];
        Target     : Notif.Target       := Notif.Unbound_Target;
    end record;

    controls      : array (ProcessID) of Control_Record;
    reportTargets : array (ProcessID) of Notif.Target := [others => Notif.Unbound_Target];
    managerPID    : ProcessID := NO_PROCESS with Volatile;

    procedure Set_Manager (pid : ProcessID) is
    begin
        managerPID := pid;
    end Set_Manager;

    procedure Clear_Manager (pid : ProcessID) is
    begin
        if managerPID = pid then
            managerPID := NO_PROCESS;
        end if;
    end Clear_Manager;

    function Manager return ProcessID is (managerPID);

    ---------------------------------------------------------------------------
    -- Wake helper (called ONLY after reportLock is released)
    ---------------------------------------------------------------------------
    procedure wakeRecipient (pid : ProcessID; target : Notif.Target) is
    begin
        if target.Bound then
            if pid /= NO_PROCESS and then proctab (pid).readinessFrame /= 0 then
                Readiness_Pages.Note (proctab (pid).readinessFrame, Readiness_Publication.Events);
            end if;
            Notif.Signal_Kernel (target, From_IRQ => False);
        elsif pid /= NO_PROCESS then
            Created_Endpoints.Wake_Process_Event (pid);
        end if;
    end wakeRecipient;

    procedure Wake_Manager is
        pid    : ProcessID;
        target : Notif.Target := Notif.Unbound_Target;
    begin
        Spinlocks.enterCriticalSection (reportLock);
        pid := managerPID;
        if pid /= NO_PROCESS then
            target := reportTargets (pid);
        end if;
        Spinlocks.exitCriticalSection (reportLock);
        if pid /= NO_PROCESS then
            wakeRecipient (pid, target);
        end if;
    end Wake_Manager;

    ---------------------------------------------------------------------------
    -- Exit and fault reports (Kernel_Reports)
    ---------------------------------------------------------------------------
    function toReport (msg : Message) return Kernel_Reports.Report is
      (Label   => msg.tag.label,
       Length  => Kernel_Reports.Word_Count'Min
                    (Natural (msg.tag.length), Kernel_Reports.Report_Words),
       Words   => [msg.words (0), msg.words (1), msg.words (2), msg.words (3)],
       Further => 0);

    function toMessage (value : Kernel_Reports.Report) return Message is
      (tag => (label => value.Label, length => Unsigned_8 (value.Length),
               protocol => 0, ipc => <>, reserved => value.Further),
       authorityTag => 0,
       words => [value.Words (0), value.Words (1), value.Words (2), value.Words (3)],
       senderDomain => <>);

    procedure freeReleasedPID (pid : Kernel_Reports.Process) is
    begin
        if pid /= Kernel_Reports.No_Process then
            PIDTracker.freePID (ProcessID (pid), invalidated => True);
        end if;
    end freeReleasedPID;

    procedure releaseRetiredPID (pid : ProcessID) is
        freeNow : Boolean;
    begin
        Spinlocks.enterCriticalSection (reportLock);
        Kernel_Reports.Request_Free (reports, Kernel_Reports.Process (pid), freeNow);
        Spinlocks.exitCriticalSection (reportLock);
        if freeNow then
            PIDTracker.freePID (pid, invalidated => True);
        end if;
    end releaseRetiredPID;

    procedure putReport
      (subject    : ProcessID;
       kind       : Kernel_Reports.Report_Kind;
       recipient  : ProcessID;
       generation : Capabilities.Generation;
       msg        : Message;
       kept       : out Boolean;
       target     : out Notif.Target)
    is
    begin
        kept := False;
        target := Notif.Unbound_Target;
        if subject = NO_PROCESS or else recipient = NO_PROCESS then
            return;
        end if;
        Spinlocks.enterCriticalSection (reportLock);
        if kind not in Kernel_Reports.Exit_Kind or else
           not reports.Subjects (Kernel_Reports.Process (subject)).Reports (kind).Unread
        then
            Kernel_Reports.Put
              (reports, Kernel_Reports.Process (subject), kind,
               (Id => Kernel_Reports.Process (recipient),
                Generation => Unsigned_64 (generation)),
               toReport (msg), kept);
            if kept then
                target := reportTargets (recipient);
            end if;
        end if;
        Spinlocks.exitCriticalSection (reportLock);
    end putReport;

    procedure recordExit
      (pid : ProcessID; msg : Message;
       parent : ProcessID; parentGeneration : Capabilities.Generation;
       manager : ProcessID; managerGeneration : Capabilities.Generation;
       wakes : out Exit_Wakes)
    is
        keptParent, keptManager : Boolean := False;
        parentTarget, managerTarget : Notif.Target := Notif.Unbound_Target;
    begin
        if parentGeneration /= 0 then
            putReport (pid, Kernel_Reports.Exit_To_Parent, parent, parentGeneration,
                       msg, keptParent, parentTarget);
        end if;
        if manager /= parent and then manager /= pid then
            putReport (pid, Kernel_Reports.Exit_To_Manager, manager, managerGeneration,
                       msg, keptManager, managerTarget);
        end if;
        wakes :=
          (Parent        => parent,
           Wake_Parent   => keptParent,
           Parent_Bound  => parentTarget.Bound,
           Parent_Id     => parentTarget.Id,
           Parent_Gen    => parentTarget.Gen,
           Parent_Badge  => parentTarget.Badge,
           Manager       => manager,
           Wake_Manager  => keptManager,
           Manager_Bound => managerTarget.Bound,
           Manager_Id    => managerTarget.Id,
           Manager_Gen   => managerTarget.Gen,
           Manager_Badge => managerTarget.Badge);
    end recordExit;

    procedure wakeExit (wakes : Exit_Wakes) is
    begin
        if wakes.Wake_Parent then
            wakeRecipient (wakes.Parent,
              (Bound => wakes.Parent_Bound, Id => wakes.Parent_Id,
               Gen => wakes.Parent_Gen, Badge => wakes.Parent_Badge));
        end if;
        if wakes.Wake_Manager then
            wakeRecipient (wakes.Manager,
              (Bound => wakes.Manager_Bound, Id => wakes.Manager_Id,
               Gen => wakes.Manager_Gen, Badge => wakes.Manager_Badge));
        end if;
    end wakeExit;

    procedure openReports (pid : ProcessID) is
    begin
        Spinlocks.enterCriticalSection (reportLock);
        Kernel_Reports.Open
          (reports, Kernel_Reports.Process (pid), Unsigned_64 (generationOf (pid)));
        reportTargets (pid) := Notif.Unbound_Target;
        controls (pid) :=
          (Open       => True,
           Generation => Unsigned_64 (generationOf (pid)),
           Pending    => [others => False],
           Senders    => [others => 0],
           Target     => Notif.Unbound_Target);
        Spinlocks.exitCriticalSection (reportLock);
    end openReports;

    procedure closeReports (pid : ProcessID) is
        released : Kernel_Reports.Process;
    begin
        Spinlocks.enterCriticalSection (reportLock);
        reportTargets (pid) := Notif.Unbound_Target;
        controls (pid) := (others => <>);
        Spinlocks.exitCriticalSection (reportLock);
        loop
            Spinlocks.enterCriticalSection (reportLock);
            Kernel_Reports.Close (reports, Kernel_Reports.Process (pid), released);
            Spinlocks.exitCriticalSection (reportLock);
            exit when released = Kernel_Reports.No_Process;
            freeReleasedPID (released);
        end loop;
    end closeReports;

    procedure notifySupervisor (pid        : ProcessID;
                                faultLabel : Unsigned_32;
                                detail0    : Unsigned_64;
                                detail1    : Unsigned_64;
                                detail2    : Unsigned_64)
    is
        svpid    : constant ProcessID := proctab(pid).svpid;
        faultMsg : Message := NULL_MESSAGE;
        kept     : Boolean := False;
        target   : Notif.Target := Notif.Unbound_Target;
    begin
        if svpid = NO_PROCESS then
            return;
        end if;

        faultMsg.tag := (label  => faultLabel,
                         length => 4,
                         protocol => 0, ipc => <>,
                         reserved => 0);
        faultMsg.words (0) := Process_Identities.To_Word (identityOf (pid));
        faultMsg.words (1) := detail0;
        faultMsg.words (2) := detail1;
        faultMsg.words (3) := detail2;

        putReport (pid, Kernel_Reports.Fault_To_Supervisor, svpid,
                   generationOf (svpid), faultMsg, kept, target);
        if kept then
            wakeRecipient (svpid, target);
        end if;
    end notifySupervisor;

    ---------------------------------------------------------------------------
    -- CAP_PROCESS Calls (Process_Event_ABI)
    ---------------------------------------------------------------------------
    function coversSelf (Cap : Capabilities.Capability; Caller : ProcessID) return Boolean is
      (Cap.object.ref = 0
       or else (Cap.object.ref = Unsigned_64 (Caller)
                and then Cap.gen = generationOf (Caller)));

    function coversTarget
      (Cap : Capabilities.Capability; Target : ProcessID) return Boolean is
      (Cap.rights (Capabilities.RIGHT_WRITE)
       and then (Cap.object.ref = 0
                 or else (Cap.object.ref = Unsigned_64 (Target)
                          and then Cap.gen = generationOf (Target))));

    function anyControlPending (C : Control_Record) return Boolean is
      (for some K in IPC_Labels.Control_Kind => C.Pending (K));

    procedure Call
      (Caller  : ProcessID;
       Cap     : Capabilities.Capability;
       Request : Message;
       Reply   : out Message;
       Handled : out Boolean)
    is
        procedure Answer (O : PE.Outcome; W1, W2 : Unsigned_64 := 0) is
        begin
            Reply :=
              (tag          => (label => Request.tag.label, length => 4, protocol => 0,
                                ipc => Capability_ABI.No_IPC_Flags, reserved => 0),
               authorityTag => 0,
               words        => [PE.Outcome_Word (O), W1, W2, 0],
               senderDomain => <>);
        end Answer;
    begin
        Reply := NULL_MESSAGE;
        Handled := True;
        case Unsigned_64 (Request.tag.label) is
            when PE.Send_Control_Label =>
                declare
                    kind      : IPC_Labels.Control_Kind := IPC_Labels.Control_Kind'First;
                    known     : Boolean := False;
                    targetPID : ProcessID;
                    accepted  : Boolean := False;
                    targetNotif : Notif.Target := Notif.Unbound_Target;
                begin
                    for candidate in IPC_Labels.Control_Kind loop
                        if Request.words (1) = IPC_Labels.Control_Kind'Enum_Rep (candidate) then
                            kind := candidate;
                            known := True;
                        end if;
                    end loop;
                    if not known then
                        Answer (PE.Refused);
                        return;
                    end if;
                    targetPID := processOfIdentity (Process_Identities.From_Word (Request.words (0)));
                    if targetPID = NO_PROCESS or else threadOf (targetPID).state = INVALID then
                        Answer (PE.Target_Gone);
                        return;
                    end if;
                    --  Authorized when Caller is Target's live kernel parent
                    --  (calling on its own CAP_PROCESS) OR Cap covers Target
                    --  with RIGHT_WRITE.
                    if not ((coversSelf (Cap, Caller)
                             and then proctab (targetPID).ppid = Caller
                             and then proctab (targetPID).parentGeneration = generationOf (Caller))
                            or else coversTarget (Cap, targetPID))
                    then
                        Answer (PE.Refused);
                        return;
                    end if;
                    declare
                        senderWord : constant Unsigned_64 :=
                          Process_Identities.To_Word (identityOf (Caller));
                        targetGen  : constant Unsigned_64 := Unsigned_64 (generationOf (targetPID));
                    begin
                        Spinlocks.enterCriticalSection (reportLock);
                        if controls (targetPID).Open
                          and then controls (targetPID).Generation = targetGen
                        then
                            controls (targetPID).Pending (kind) := True;
                            controls (targetPID).Senders (kind) := senderWord;
                            targetNotif := controls (targetPID).Target;
                            accepted := True;
                        end if;
                        Spinlocks.exitCriticalSection (reportLock);
                    end;
                    if not accepted then
                        Answer (PE.Target_Gone);
                        return;
                    end if;
                    wakeRecipient (targetPID, targetNotif);
                    Answer (PE.Ok);
                end;

            when PE.Take_Control_Label =>
                if not coversSelf (Cap, Caller) then
                    Answer (PE.Refused);
                    return;
                end if;
                declare
                    found      : Boolean := False;
                    kindWord   : Unsigned_64 := 0;
                    senderWord : Unsigned_64 := 0;
                    --  Deliver Interrupt and Reload before Stop when several
                    --  controls were queued before the target read them.
                    Order : constant array (1 .. 3) of IPC_Labels.Control_Kind :=
                      [IPC_Labels.Control_Interrupt,
                       IPC_Labels.Control_Reload,
                       IPC_Labels.Control_Stop];
                begin
                    Spinlocks.enterCriticalSection (reportLock);
                    if controls (Caller).Open then
                        for K of Order loop
                            if controls (Caller).Pending (K) then
                                controls (Caller).Pending (K) := False;
                                kindWord := IPC_Labels.Control_Kind'Enum_Rep (K);
                                senderWord := controls (Caller).Senders (K);
                                controls (Caller).Senders (K) := 0;
                                found := True;
                                exit;
                            end if;
                        end loop;
                    end if;
                    Spinlocks.exitCriticalSection (reportLock);
                    Reply :=
                      (tag          => (label => Request.tag.label, length => 4, protocol => 0,
                                        ipc => Capability_ABI.No_IPC_Flags, reserved => 0),
                       authorityTag => 0,
                       words        => [(if found then 1 else 0), kindWord, senderWord, 0],
                       senderDomain => <>);
                end;

            when PE.Bind_Control_Notification_Label =>
                if not coversSelf (Cap, Caller) then
                    Answer (PE.Refused);
                    return;
                end if;
                declare
                    Handle : constant Unsigned_64 := Request.words (0);
                    Target : Notif.Target := Notif.Unbound_Target;
                    Was_Pending : Boolean := False;
                begin
                    if Handle /= Capability_ABI.No_Handle then
                        Target := Notif.Resolve_Wake (Caller, Handle);
                        if not Target.Bound then
                            Answer (PE.Bad_Notification);
                            return;
                        end if;
                    end if;
                    Spinlocks.enterCriticalSection (reportLock);
                    if controls (Caller).Open then
                        controls (Caller).Target := Target;
                        Was_Pending := Target.Bound and then anyControlPending (controls (Caller));
                    end if;
                    Spinlocks.exitCriticalSection (reportLock);
                    if Was_Pending then
                        Notif.Signal_Kernel (Target, From_IRQ => False);
                    end if;
                    Answer (PE.Ok);
                end;

            when PE.Bind_Reports_Notification_Label =>
                if not coversSelf (Cap, Caller) then
                    Answer (PE.Refused);
                    return;
                end if;
                declare
                    Handle : constant Unsigned_64 := Request.words (0);
                    Target : Notif.Target := Notif.Unbound_Target;
                    Was_Pending : Boolean := False;
                begin
                    if Handle /= Capability_ABI.No_Handle then
                        Target := Notif.Resolve_Wake (Caller, Handle);
                        if not Target.Bound then
                            Answer (PE.Bad_Notification);
                            return;
                        end if;
                    end if;
                    Spinlocks.enterCriticalSection (reportLock);
                    reportTargets (Caller) := Target;
                    Was_Pending := Target.Bound and then
                      Kernel_Reports.Unread_For (reports, Kernel_Reports.Process (Caller));
                    Spinlocks.exitCriticalSection (reportLock);
                    if Was_Pending then
                        Notif.Signal_Kernel (Target, From_IRQ => False);
                    end if;
                    Answer (PE.Ok);
                end;

            when PE.Take_Next_Report_Label =>
                if not coversSelf (Cap, Caller) then
                    Answer (PE.Refused);
                    return;
                end if;
                declare
                    value    : Kernel_Reports.Report;
                    found    : Boolean := False;
                    released : Kernel_Reports.Process := Kernel_Reports.No_Process;
                begin
                    Spinlocks.enterCriticalSection (reportLock);
                    Kernel_Reports.Take
                      (reports, Kernel_Reports.Process (Caller), value, found, released);
                    Spinlocks.exitCriticalSection (reportLock);
                    freeReleasedPID (released);
                    if found then
                        Reply := toMessage (value);
                    else
                        Reply := NULL_MESSAGE;
                    end if;
                end;

            when others =>
                Handled := False;
        end case;
    end Call;

    type Controls_Array is array (ProcessID) of Control_Record;
    type Targets_Array is array (ProcessID) of Notif.Target;

    type Reports_Wire is record
        W_Reports     : Kernel_Reports.Table;
        W_Controls    : Controls_Array;
        W_Targets     : Targets_Array;
        W_Manager_PID : ProcessID;
    end record;

    function Hot_Swap_State_Bytes return Unsigned_64 is
      (Unsigned_64 (Reports_Wire'Size / System.Storage_Unit));

    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64)
    is
        Need : constant Unsigned_64 := Hot_Swap_State_Bytes;
    begin
        Written := 0;
        if Dest = System.Null_Address or else Max_Bytes < Need then
            return;
        end if;
        declare
            Wire : Reports_Wire with Import, Address => Dest;
        begin
            Wire.W_Reports := reports;
            for P in ProcessID loop
                Wire.W_Controls (P) := controls (P);
                Wire.W_Targets (P)  := reportTargets (P);
            end loop;
            Wire.W_Manager_PID := managerPID;
        end;
        Written := Need;
    end Export_Hot_Swap_State;

    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean)
    is
    begin
        OK := False;
        if Src = System.Null_Address or else Bytes /= Hot_Swap_State_Bytes then
            return;
        end if;
        Spinlocks.Initialize (reportLock);
        declare
            Wire : Reports_Wire with Import, Address => Src;
        begin
            reports := Wire.W_Reports;
            for P in ProcessID loop
                controls (P)      := Wire.W_Controls (P);
                reportTargets (P) := Wire.W_Targets (P);
            end loop;
            managerPID := Wire.W_Manager_PID;
        end;
        OK := True;
    end Adopt_Hot_Swap_State;

end Process.Reports;
