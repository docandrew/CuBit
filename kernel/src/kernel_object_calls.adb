pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with Build;
with Capabilities;
with Process_Capabilities;
with Process.User_Memory;
with Process.Map_Probe;
with Debug_Register_Probe;
with Clock_Stall_Probe;
with Kernel_Upgrade;
with Platform_Power;
with Firmware_Snapshot_Export;
with Trace_Object;
with Boot_Timeline_Marks;
with Process_List_Object;
with Test_Console_Object;
with Debug_Sessions;
with Debug_ABI;
with VM_Objects;
with Spinlocks;
with Notification_ABI;
with Memory_Object_ABI;
with Process.Notifications;
with Process.Created_Endpoints;
with Process.Domains;
with Endpoint_ABI;
with Process.Memory_Objects;
with Process.Reports;
with Capability_ABI;
with Interrupt_Binding_ABI;
with Interrupt_Line_ABI;
with Interrupt_Lines;
with Device_Vector_ABI;
with Device_Interrupts;
with Platform_Pool_ABI;
with Syscall.Admin;
with Syscall.Memory;
with Syscall.Processes;

package body Kernel_Object_Calls is
    use type Capabilities.CapabilityType;

    procedure Call_IRQ (Caller  : Process.ProcessID;
                        Handle  : Unsigned_64;
                        Cap     : Capabilities.Capability;
                        Request : Process.Message;
                        Reply   : out Process.Message)
    is
        package IB renames Interrupt_Binding_ABI;
        package LA renames Interrupt_Line_ABI;
        package VA renames Device_Vector_ABI;
        procedure Answer (O : IB.Outcome; W1 : Unsigned_64 := 0) is
        begin
            Reply :=
              (tag          => (label => Request.tag.label, length => 4, protocol => 0,
                                ipc => Capability_ABI.No_IPC_Flags, reserved => 0),
               authorityTag => 0,
               words        => [IB.Outcome_Word (O), W1, 0, 0],
               senderDomain => <>);
        end Answer;
        procedure Answer_Words (W0 : Unsigned_64; W1 : Unsigned_64 := 0;
                                W2 : Unsigned_64 := 0; W3 : Unsigned_64 := 0) is
        begin
            Reply :=
              (tag          => (label => Request.tag.label, length => 4, protocol => 0,
                                ipc => Capability_ABI.No_IPC_Flags, reserved => 0),
               authorityTag => 0,
               words        => [W0, W1, W2, W3],
               senderDomain => <>);
        end Answer_Words;
    begin
        case Unsigned_64 (Request.tag.label) is
            when IB.Route_Line_Label =>
                declare
                    Status : Unsigned_64;
                begin
                    Syscall.Admin.handleEnableIrq
                      (Caller, Request.words (0), Request.words (1),
                       Request.words (2), Request.words (3), Handle, Status);
                    Answer_Words (Status);
                end;
                return;
            when IB.Allocate_Vectors_Label =>
                declare
                    Alloc_Word, Owner_Handle, Status : Unsigned_64;
                    Count : constant Unsigned_64 := Request.words (1) and 16#FFFF_FFFF#;
                    CPU   : constant Unsigned_64 := Shift_Right (Request.words (1), 32);
                begin
                    Syscall.Admin.handleAllocateDeviceVectors
                      (Caller, Request.words (0), Count, Request.words (2), CPU, Handle,
                       Alloc_Word, Owner_Handle, Status);
                    Answer_Words (Status, Alloc_Word, Owner_Handle);
                end;
                return;
            when IB.Release_Vectors_Label =>
                declare
                    Status : Unsigned_64;
                begin
                    Syscall.Admin.handleReleaseDeviceVectors
                      (Caller, Request.words (0), Handle, Status);
                    Answer_Words (Status);
                end;
                return;
            when IB.Read_Vector_Label =>
                declare
                    Value : Unsigned_64;
                begin
                    Syscall.Admin.handleReadDeviceVector
                      (Caller, Request.words (0), Request.words (1), Handle, Value);
                    Answer_Words (Value);
                end;
                return;
            when IB.Bind_MSI_Device_Label =>
                declare
                    Doorbell, Ev_Base, Needs_Custom, Status : Unsigned_64;
                begin
                    Syscall.Admin.handleBindMSIDevice
                      (Caller, Request.words (0), Request.words (1),
                       Request.words (2), Request.words (3), Handle,
                       Doorbell, Ev_Base, Needs_Custom, Status);
                    Answer_Words (Status, Doorbell, Ev_Base, Needs_Custom);
                end;
                return;
            when others =>
                null;
        end case;
        if not Cap.rights (Capabilities.RIGHT_READ) or else Cap.object.param = 0 then
            Answer (IB.Not_Allowed);
            return;
        end if;
        case Unsigned_64 (Request.tag.label) is
            when IB.Bind_Notification_Label =>
                declare
                    Offset : constant Unsigned_64 := Request.words (0);
                    Handle : constant Unsigned_64 := Request.words (1);
                    Vec    : Unsigned_64;
                    Target : Process.Notifications.Target := Process.Notifications.Unbound_Target;
                    Accepted, Was_Pending : Boolean := False;
                begin
                    if Offset >= Cap.object.param then
                        Answer (IB.Bad_Offset);
                        return;
                    end if;
                    if Cap.object.ref > Unsigned_64'Last - Offset then
                        Answer (IB.Bad_Offset);
                        return;
                    end if;
                    Vec := Cap.object.ref + Offset;
                    if Handle /= Capability_ABI.No_Handle then
                        Target := Process.Notifications.Resolve_Wake (Caller, Handle);
                        if not Target.Bound then
                            Answer (IB.Bad_Notification);
                            return;
                        end if;
                    end if;
                    if Vec in Unsigned_64 (LA.Line_Vector'First) .. Unsigned_64 (LA.Line_Vector'Last)
                      and then Cap.object.param = 1
                    then
                        Interrupt_Lines.Bind_Notification
                          (Vector      => LA.Line_Vector (Vec),
                           Owner       => Unsigned_64 (Caller),
                           Target      => (Bound => Target.Bound, Id => Target.Id,
                                           Gen => Target.Gen, Badge => Target.Badge),
                           Accepted    => Accepted,
                           Was_Pending => Was_Pending);
                    elsif Vec in Unsigned_64 (VA.First_Vector) .. Unsigned_64 (VA.Last_Vector) then
                        Device_Interrupts.bindNotification
                          (v          => VA.Device_Vector (Vec),
                           owner      => Caller,
                           target     => Target,
                           accepted   => Accepted,
                           wasPending => Was_Pending);
                    else
                        Answer (IB.Not_Allowed);
                        return;
                    end if;
                    if not Accepted then
                        Answer (IB.Not_Owner);
                        return;
                    end if;
                    if Was_Pending then
                        Process.Notifications.Signal_Kernel (Target, From_IRQ => False);
                    end if;
                    Answer (IB.Ok);
                end;
            when IB.Acknowledge_Label =>
                if Cap.object.param /= 1 or else
                   Cap.object.ref not in Unsigned_64 (LA.Line_Vector'First) ..
                                         Unsigned_64 (LA.Line_Vector'Last)
                then
                    Answer (IB.Not_Allowed);
                    return;
                end if;
                declare
                    Accepted  : Boolean;
                    Delivered : LA.Delivery_Count;
                begin
                    Interrupt_Lines.Acknowledge
                      (LA.Line_Vector (Cap.object.ref), Unsigned_64 (Caller),
                       Accepted, Delivered);
                    if Accepted then
                        Answer (IB.Ok, Delivered);
                    else
                        Answer (IB.Not_Owner);
                    end if;
                end;
            when others =>
                Answer (IB.Refused);
        end case;
    end Call_IRQ;

    procedure Call (Caller  : Process.ProcessID;
                    Handle  : Unsigned_64;
                    Request : Process.Message;
                    Reply   : out Process.Message;
                    Result  : out Outcome)
    is
        Found : Process_Capabilities.Found;
    begin
        Reply := Process.NULL_MESSAGE;
        Result := Not_A_Kernel_Object;
        -- A snapshot of the entry, under the caller's mailbox lock (as every
        -- handle lookup): kind, generation, rights.
        Spinlocks.enterCriticalSection (Process.tableLock (Caller));
        Found := Process_Capabilities.Find_Any (Process.proctab (Caller).caps, Handle);
        -- A debug view maps the target's frames into the caller: the
        -- session's handle is bound to it from then on (IPC-013 H1, review
        -- HC-2), in the lookup's critical section, so it never moves on to a
        -- second viewer while the first keeps its views.
        if Found.OK and then Debug_Sessions.Is_Debug_Kind (Found.Cap.capType)
          and then Unsigned_64 (Request.tag.label) =
                   Debug_ABI.Label_Of (Debug_ABI.Map_View)
        then
            Process_Capabilities.Bind
              (Process.proctab (Caller).caps, Handle, Found.Cap.capType,
               Capabilities.NO_RIGHTS, Found);
        end if;
        Spinlocks.exitCriticalSection (Process.tableLock (Caller));
        if not Found.OK then
            return;
        end if;
        case Found.Cap.capType is
            when Capabilities.CAP_PLATFORM_POWER =>
                Platform_Power.Call
                  (Writable => Found.Cap.rights (Capabilities.RIGHT_WRITE),
                   Request  => Request,
                   Reply    => Reply);
                Result := Answered;
            when Capabilities.CAP_FIRMWARE_SNAPSHOT =>
                Firmware_Snapshot_Export.Call
                  (Caller   => Caller,
                   Readable => Found.Cap.rights (Capabilities.RIGHT_READ),
                   Request  => Request,
                   Reply    => Reply);
                Result := Answered;
            -- A notification handle answers boot timeline marks and
            -- role-authority operations (publish, logstore map, role publish).
            when Capabilities.CAP_NOTIFICATION =>
                if Boot_Timeline_Marks.Is_Mark (Request) then
                    Boot_Timeline_Marks.Call (Caller, Found.Cap, Request, Reply);
                    Result := Answered;
                else
                    declare
                        Handled : Boolean;
                    begin
                        Syscall.Admin.callRoleAuthority
                          (Caller, Handle, Found.Cap, Request, Reply, Handled);
                        if Handled then
                            Result := Answered;
                        end if;
                    end;
                end if;
            when Capabilities.CAP_PROCESS_LIST =>
                Process_List_Object.Call
                  (Caller   => Caller,
                   Readable => Found.Cap.rights (Capabilities.RIGHT_READ),
                   Request  => Request,
                   Reply    => Reply);
                Result := Answered;
            when Capabilities.CAP_TRACE =>
                Trace_Object.Call
                  (Writable => Found.Cap.rights (Capabilities.RIGHT_WRITE),
                   Request  => Request,
                   Reply    => Reply);
                Result := Answered;
            -- A target's Control mints and revokes debug sessions
            -- (DBG-001); any other label on it is not this path's.
            when Capabilities.CAP_PROCESS =>
                -- A process's own handle creates notifications charged to
                -- it (Notification_ABI.Create).
                if Unsigned_64 (Request.tag.label) = Notification_ABI.Create_Label then
                    Process.Notifications.Create_Call (Caller, Found.Cap, Request, Reply);
                    Result := Answered;
                    return;
                end if;
                -- And endpoints (IPC revision 2, S2b; Endpoint_ABI.Create).
                if Unsigned_64 (Request.tag.label) = Endpoint_ABI.Create_Label then
                    Process.Created_Endpoints.Create_Call (Caller, Found.Cap, Request, Reply);
                    Result := Answered;
                    return;
                end if;
                -- And memory objects (Memory_Object_ABI.Create / Wrap_Owned).
                if Unsigned_64 (Request.tag.label) in
                     Memory_Object_ABI.Create_Label | Memory_Object_ABI.Wrap_Owned_Label
                then
                    Process.Memory_Objects.Create_Call (Caller, Found.Cap, Request, Reply);
                    Result := Answered;
                    return;
                end if;
                -- Capability inspection & derivation on the caller's own
                -- CAP_PROCESS (E8, Capability_ABI.Inspect_Label / Derive_Label).
                if Request.tag.label = Capability_ABI.Inspect_Label then
                    declare
                        Status : Unsigned_64;
                    begin
                        if Found.Cap.object.ref /= Unsigned_64 (Caller) then
                            Status := Capability_ABI.Refusal_Word (Capability_ABI.Not_Permitted);
                        else
                            Syscall.Admin.inspectCap
                              (Caller, Request.words (0), Request.words (1), Status);
                        end if;
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 4,
                                            protocol => 0, ipc => Capability_ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [Status, 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                        return;
                    end;
                end if;
                if Request.tag.label = Capability_ABI.Derive_Label then
                    declare
                        Status : Unsigned_64;
                    begin
                        if Found.Cap.object.ref /= Unsigned_64 (Caller) then
                            Status := Capability_ABI.Refusal_Word (Capability_ABI.Not_Permitted);
                        else
                            Syscall.Admin.deriveCap (Caller, Request.words (0), Status);
                        end if;
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 4,
                                            protocol => 0, ipc => Capability_ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [Status, 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                        return;
                    end;
                end if;
                if Request.tag.label = Capability_ABI.Kill_Process_Label then
                    declare
                        Status : Unsigned_64;
                    begin
                        Syscall.Admin.handleKill (Caller, Request.words (0), Handle, Status);
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 4,
                                            protocol => 0, ipc => Capability_ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [Status, 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                        return;
                    end;
                end if;
                if Request.tag.label = Capability_ABI.Resume_Process_Label then
                    declare
                        Status : Unsigned_64;
                        Flag_Bits : constant Unsigned_64 :=
                          Capability_ABI.Resume_Envelope_Bit
                          or Capability_ABI.Resume_Owned_Execute_Bit;
                        Pubs   : constant Unsigned_64 :=
                          Request.words (3) and not Flag_Bits;
                        Flags  : constant Unsigned_64 :=
                          (if (Request.words (3) and Capability_ABI.Resume_Envelope_Bit) /= 0
                           then 1 else 0)
                          or (if (Request.words (3) and Capability_ABI.Resume_Owned_Execute_Bit) /= 0
                              then 2 else 0);
                    begin
                        Syscall.Admin.handleResume
                          (Caller, Request.words (0), Handle, Request.words (1),
                           Request.words (2), Pubs, Flags, Status);
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 4,
                                            protocol => 0, ipc => Capability_ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [Status, 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                        return;
                    end;
                end if;
                if Request.tag.label = Capability_ABI.Spawn_Process_Label then
                    declare
                        Status : Unsigned_64;
                    begin
                        Syscall.Processes.handleSpawn
                          (Caller, Handle, Request.words (0), Request.words (1), Status);
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 4,
                                            protocol => 0, ipc => Capability_ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [Status, 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                        return;
                    end;
                end if;
                if Request.tag.label = Capability_ABI.Allocate_DMA_Label then
                    declare
                        package ABI renames Capability_ABI;
                        Req    : aliased ABI.DMA_Request := [others => 0];
                        Copied : Boolean;
                        Status : Unsigned_64 := Unsigned_64'Last;
                    begin
                        Process.User_Memory.Copy
                          (Caller, Request.words (0), Req'Address,
                           ABI.DMA_Request_Bytes, Copied);
                        if Copied then
                            Syscall.Memory.handleAllocDma
                              (Caller,
                               Req (ABI.DMA_Target), Req (ABI.DMA_Order),
                               Req (ABI.DMA_Virtual), Req (ABI.DMA_Mode),
                               Req (ABI.DMA_Ceiling), Handle,
                               Req (ABI.DMA_Config_Ports), Status);
                        end if;
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 4,
                                            protocol => 0, ipc => ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [Status, 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                        return;
                    end;
                end if;
                if Request.tag.label = Capability_ABI.Map_Into_Label then
                    declare
                        package ABI renames Capability_ABI;
                        Req    : aliased ABI.Map_Into_Request := [others => 0];
                        Copied : Boolean;
                        Status : Unsigned_64 := Unsigned_64'Last;
                    begin
                        Process.User_Memory.Copy
                          (Caller, Request.words (0), Req'Address,
                           ABI.Map_Into_Request_Bytes, Copied);
                        if Copied then
                            Syscall.Memory.handleMapInto
                              (Caller,
                               Req (ABI.Map_Target), Req (ABI.Map_Source),
                               Req (ABI.Map_Virtual), Req (ABI.Map_Pages),
                               Req (ABI.Map_Kind), Handle,
                               Req (ABI.Map_Device_Mem), Status);
                        end if;
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 4,
                                            protocol => 0, ipc => ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [Status, 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                        return;
                    end;
                end if;
                if Request.tag.label = Capability_ABI.Release_Quiesced_DMA_Label then
                    declare
                        Status : Unsigned_64 := Unsigned_64'Last;
                    begin
                        Syscall.Memory.handleReleaseQuiescedDma
                          (Caller, Request.words (0), Handle, Status);
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 4,
                                            protocol => 0, ipc => Capability_ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [Status, 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                        return;
                    end;
                end if;
                if (Build.Kernel_Map_Probe
                    or else Build.Debug_Register_Probe
                    or else Build.Clock_Stall_Probe)
                  and then Request.tag.label = Capability_ABI.Probe_Request_Label
                  and then Found.Cap.object.ref = Unsigned_64 (Caller)
                then
                    declare
                        Chunk_Size : constant := 256;
                        Chunk  : String (1 .. Chunk_Size);
                        Len    : constant Natural :=
                          Natural (Unsigned_64'Min (Request.words (1), Chunk_Size));
                        Copied : Boolean := False;
                        Probed : Boolean := False;
                    begin
                        if Len > 0 then
                            Process.User_Memory.Copy
                              (Caller, Request.words (0), Chunk'Address,
                               Storage_Count (Len), Copied);
                            if Copied then
                                if Build.Kernel_Map_Probe then
                                    Process.Map_Probe.Handle_Request
                                      (Caller, Chunk (1 .. Len), Probed);
                                end if;
                                if Build.Debug_Register_Probe and then not Probed then
                                    Debug_Register_Probe.Handle_Request
                                      (Caller, Chunk (1 .. Len), Probed);
                                end if;
                                if Build.Clock_Stall_Probe and then not Probed then
                                    Clock_Stall_Probe.Handle_Request
                                      (Caller, Chunk (1 .. Len), Probed);
                                end if;
                            end if;
                        end if;
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 1,
                                            protocol => 0, ipc => Capability_ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [(if Copied then Unsigned_64 (Len) else 0), 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                        return;
                    end;
                end if;
                -- Process lifecycle & control Calls (Process_Event_ABI, E3).
                declare
                    Ours : Boolean;
                begin
                    Process.Reports.Call (Caller, Found.Cap, Request, Reply, Ours);
                    if Ours then
                        Result := Answered;
                        return;
                    end if;
                    Debug_Sessions.Control_Call (Caller, Found.Cap, Request, Reply, Ours);
                    if Ours then
                        Result := Answered;
                    end if;
                end;
            when Capabilities.CAP_DEBUG_OBSERVE | Capabilities.CAP_DEBUG_PAUSE |
                 Capabilities.CAP_DEBUG_MODIFY | Capabilities.CAP_DEBUG_INSTRUMENT =>
                Debug_Sessions.Call (Caller, Found.Cap, Request, Reply);
                Result := Answered;
            -- Virtual machines (VMM-001, VM_ABI): the creation authority,
            -- a VM and a vCPU.
            when Capabilities.CAP_VM_CREATE | Capabilities.CAP_VM |
                 Capabilities.CAP_VCPU =>
                VM_Objects.Call (Caller, Found.Cap, Request, Reply);
                Result := Answered;
            when Capabilities.CAP_ENDPOINT_RECV =>
                Process.Created_Endpoints.Object_Call (Caller, Found.Cap, Request, Reply);
                Result := Answered;
            when Capabilities.CAP_NOTIFICATION_OBJECT =>
                Process.Notifications.Call (Caller, Handle, Found.Cap, Request, Reply);
                Result := Answered;
            when Capabilities.CAP_MEMORY =>
                Process.Memory_Objects.Call (Caller, Handle, Found.Cap, Request, Reply);
                Result := Answered;
            when Capabilities.CAP_DOMAIN =>
                Process.Domains.Call (Caller, Found.Cap, Request, Reply);
                Result := Answered;
            when Capabilities.CAP_KERNEL_UPGRADE =>
                Kernel_Upgrade.Call
                  (Caller   => Caller,
                   Readable => Found.Cap.rights (Capabilities.RIGHT_READ),
                   Writable => Found.Cap.rights (Capabilities.RIGHT_WRITE),
                   Request  => Request,
                   Reply    => Reply);
                Result := Answered;
            when Capabilities.CAP_TEST_CONSOLE =>
                Test_Console_Object.Call
                  (Caller   => Caller,
                   Writable => Found.Cap.rights (Capabilities.RIGHT_WRITE),
                   Request  => Request,
                   Reply    => Reply);
                Result := Answered;
            when Capabilities.CAP_DEVICE_MEM =>
                if Found.Cap.authorityTag = Capabilities.PLATFORM_POOL_TAG
                  and then Request.tag.label = Platform_Pool_ABI.Pool_Call_Label
                then
                    declare
                        Status : Unsigned_64;
                    begin
                        Syscall.Admin.callPlatformPool
                          (Caller, Found.Cap, Request.words (0), Status);
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 4,
                                            protocol => 0, ipc => Capability_ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [Status, 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                    end;
                elsif Request.tag.label = Capability_ABI.Map_Framebuffer_Label then
                    declare
                        Status : Unsigned_64;
                    begin
                        Syscall.Memory.handleMapFB (Caller, Handle, Status);
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 4,
                                            protocol => 0, ipc => Capability_ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [Status, 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                    end;
                elsif Request.tag.label = Capability_ABI.Map_Device_Label then
                    declare
                        Status : Unsigned_64;
                        Pages  : constant Unsigned_64 := Request.words (2) and 16#FFFF_FFFF#;
                        Flags  : constant Unsigned_64 := Shift_Right (Request.words (2), 32);
                    begin
                        Syscall.Memory.handleMapDevice
                          (Caller, Request.words (0), Request.words (1),
                           Pages, Flags, Handle, Request.words (3), Status);
                        Reply :=
                          (tag          => (label    => Request.tag.label, length => 4,
                                            protocol => 0, ipc => Capability_ABI.No_IPC_Flags,
                                            reserved => 0),
                           authorityTag => 0,
                           words        => [Status, 0, 0, 0],
                           senderDomain => <>);
                        Result := Answered;
                    end;
                end if;
            when Capabilities.CAP_IOPORT =>
                declare
                    Status : Unsigned_64;
                begin
                    Syscall.Admin.handlePortIO
                      (Caller, Found.Cap, Request.tag.label,
                       Request.words (0), Request.words (1), Status);
                    Reply :=
                      (tag          => (label    => Request.tag.label, length => 4,
                                        protocol => 0, ipc => Capability_ABI.No_IPC_Flags,
                                        reserved => 0),
                       authorityTag => 0,
                       words        => [Status, 0, 0, 0],
                       senderDomain => <>);
                    Result := Answered;
                end;
            when Capabilities.CAP_IRQ =>
                Call_IRQ (Caller, Handle, Found.Cap, Request, Reply);
                Result := Answered;
            when others =>
                null;
        end case;
    end Call;
end Kernel_Object_Calls;
