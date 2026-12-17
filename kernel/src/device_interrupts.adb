-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- Message-signaled device interrupts - implementation
-------------------------------------------------------------------------------
with acpi;
with Config;
with CPU_Topology;
with CPU_Topology.Boot;
with Device_Vectors;
with Kernel_Arch;
with PerCPUData;
with Process_Identities;
with Spinlocks;

package body Device_Interrupts with
    SPARK_Mode => Off
is
    use type Device_Vectors.Allocation_Status;
    use type Device_Vectors.Release_Status;
    use type Device_Vectors.Owner_Key;
    use type Device_Vectors.Vector_State;

    table : Device_Vectors.Vector_Table := Device_Vectors.EMPTY_TABLE;
    targets : array (Vector) of Process.Notifications.Target :=
      (others => Process.Notifications.Unbound_Target);
    pending : array (Vector) of Boolean := (others => False);

    lock : Spinlocks.Spinlock;

    -- Each CPU counts only its own row, with interrupts off: no atomics.
    subtype Counting_CPU is Natural range 0 .. Config.MAX_SMP_CPUS - 1;
    type Vector_Counts is array (Vector) of Unsigned_64;
    counts : array (Counting_CPU) of Vector_Counts :=
      (others => (others => 0));
    strays : array (Counting_CPU) of Unsigned_64 := (others => 0);

    procedure enter is
    begin
        Spinlocks.enterCriticalSection (lock);
    end enter;

    procedure leave is
    begin
        Spinlocks.exitCriticalSection (lock);
    end leave;

    function keyOf (pid : Process.ProcessID) return Device_Vectors.Owner_Key is
      (Device_Vectors.Owner_Key
         (Process_Identities.To_Word (Process.identityOf (pid))));

    ---------------------------------------------------------------------------
    -- allocate
    ---------------------------------------------------------------------------
    procedure allocate (owner       : Process.ProcessID;
                        count       : Block_Size;
                        cpu         : Natural;
                        head        : out Vector;
                        destination : out Device_Vector_ABI.Destination_ID;
                        outcome     : out Allocation_Outcome)
    is
        status : Device_Vectors.Allocation_Status;
    begin
        head := Vector'First;
        destination := 0;
        if cpu >= acpi.numCPUs or else
           cpu >= CPU_Topology.Count (CPU_Topology.Boot.CPUs)
        then
            outcome := Invalid_CPU;
            return;
        end if;
        destination := Device_Vector_ABI.Destination_ID
          (CPU_Topology.Destination (CPU_Topology.Boot.CPUs, cpu));

        enter;
        Device_Vectors.Allocate (table, keyOf (owner), count, head, status);
        if status = Device_Vectors.Allocated then
            for offset in 0 .. count - 1 loop
                targets (head + offset) := Process.Notifications.Unbound_Target;
                pending (head + offset) := False;
            end loop;
        end if;
        leave;

        if status = Device_Vectors.Allocated then
            for offset in 0 .. count - 1 loop
                Kernel_Arch.Enable_Device_Vector (head + offset, cpu);
            end loop;
        end if;

        outcome := (if status = Device_Vectors.Allocated then Allocated
                    else Vectors_Exhausted);
    end allocate;

    ---------------------------------------------------------------------------
    -- release
    ---------------------------------------------------------------------------
    procedure release (head     : Vector;
                       count    : out Block_Size;
                       owner    : out Unsigned_64;
                       released : out Boolean)
    is
        status : Device_Vectors.Release_Status;
    begin
        enter;
        count := table (head).Count;
        owner := Unsigned_64 (table (head).Owner);
        Device_Vectors.Release (table, head, status);
        if status = Device_Vectors.Released then
            for offset in 0 .. count - 1 loop
                targets (head + offset) := Process.Notifications.Unbound_Target;
                pending (head + offset) := False;
            end loop;
        end if;
        leave;
        released := status = Device_Vectors.Released;
        if released then
            for offset in 0 .. count - 1 loop
                Kernel_Arch.Disable_Device_Vector (head + offset);
            end loop;
        else
            count := 1;
            owner := 0;
        end if;
    end release;

    ---------------------------------------------------------------------------
    -- bindMSIDevice
    ---------------------------------------------------------------------------
    procedure bindMSIDevice (head         : Vector;
                             count        : Block_Size;
                             requesterID  : Unsigned_16;
                             cpu          : Natural;
                             doorbellPhys : out Unsigned_64;
                             eventBase    : out Unsigned_32;
                             needsCustom  : out Boolean;
                             boundOK      : out Boolean)
    is
        validBlock : Boolean := False;
    begin
        doorbellPhys := 0;
        eventBase := 0;
        needsCustom := False;
        boundOK := False;

        if cpu >= acpi.numCPUs or else
           cpu >= CPU_Topology.Count (CPU_Topology.Boot.CPUs)
        then
            return;
        end if;

        enter;
        validBlock :=
          table (head).State = Device_Vectors.Bound
          and then table (head).Head = head
          and then table (head).Count = count
          and then count - 1 <= Vector'Last - head;
        leave;

        if not validBlock then
            return;
        end if;

        Kernel_Arch.Bind_Device_MSI
          (Head          => head,
           Count         => count,
           Requester_ID  => requesterID,
           Target_CPU    => cpu,
           Doorbell_Phys => doorbellPhys,
           Event_Base    => eventBase,
           Needs_Custom  => needsCustom,
           Success       => boundOK);
    end bindMSIDevice;

    ---------------------------------------------------------------------------
    -- retireProcess
    ---------------------------------------------------------------------------
    procedure retireProcess (pid : Process.ProcessID) is
        key : constant Device_Vectors.Owner_Key := keyOf (pid);
    begin
        if key = Device_Vectors.NO_OWNER then
            return;
        end if;
        enter;
        for v in Vector loop
            if table (v).Owner = key then
                targets (v) := Process.Notifications.Unbound_Target;
                pending (v) := False;
            end if;
        end loop;
        Device_Vectors.Retire (table, key);
        leave;
    end retireProcess;

    ---------------------------------------------------------------------------
    -- bindNotification
    ---------------------------------------------------------------------------
    procedure bindNotification
      (v          : Vector;
       owner      : Process.ProcessID;
       target     : Process.Notifications.Target;
       accepted   : out Boolean;
       wasPending : out Boolean)
    is
        key : constant Device_Vectors.Owner_Key := keyOf (owner);
    begin
        accepted := False;
        wasPending := False;
        if key = Device_Vectors.NO_OWNER then
            return;
        end if;
        enter;
        if Device_Vectors.Recipient (table, v) = key then
            targets (v) := target;
            wasPending := pending (v) and then target.Bound;
            pending (v) := False;
            accepted := True;
        end if;
        leave;
    end bindNotification;

    ---------------------------------------------------------------------------
    -- deliver
    ---------------------------------------------------------------------------
    procedure deliver (v : Vector) is
        cpu : constant Natural := PerCPUData.getCPUNumber;
        key : Device_Vectors.Owner_Key;
        toSignal : Process.Notifications.Target := Process.Notifications.Unbound_Target;
    begin
        enter;
        key := Device_Vectors.Recipient (table, v);
        if key /= Device_Vectors.NO_OWNER then
            if targets (v).Bound then
                toSignal := targets (v);
            else
                pending (v) := True;
            end if;
        end if;
        leave;
        if cpu in Counting_CPU then
            counts (cpu)(v) := counts (cpu)(v) + 1;
            if key = Device_Vectors.NO_OWNER then
                strays (cpu) := strays (cpu) + 1;
            end if;
        end if;
        if toSignal.Bound then
            Process.Notifications.Signal_Kernel (toSignal, From_IRQ => True);
        end if;
    end deliver;

    ---------------------------------------------------------------------------
    -- Visibility
    ---------------------------------------------------------------------------
    function interruptCount (v : Vector) return Unsigned_64 is
        total : Unsigned_64 := 0;
    begin
        for c in Counting_CPU loop
            total := total + counts (c)(v);
        end loop;
        return total;
    end interruptCount;

    function ownerIdentity (v : Vector) return Unsigned_64 is
      (Unsigned_64 (table (v).Owner));

    function binding (v : Vector) return Device_Vector_ABI.Vector_Binding is
      (case table (v).State is
         when Device_Vectors.Free    => Device_Vector_ABI.Unbound,
         when Device_Vectors.Bound   => Device_Vector_ABI.Bound,
         when Device_Vectors.Retired => Device_Vector_ABI.Retired);

    function strayCount return Unsigned_64 is
        total : Unsigned_64 := 0;
    begin
        for c in Counting_CPU loop
            total := total + strays (c);
        end loop;
        return total;
    end strayCount;

    type Target_Array is array (Vector) of Process.Notifications.Target;
    type Pending_Array is array (Vector) of Boolean;
    type Count_Matrix is array (Counting_CPU) of Vector_Counts;
    type Stray_Array is array (Counting_CPU) of Unsigned_64;

    type Device_Vectors_Wire is record
        Vec_Table   : Device_Vectors.Vector_Table;
        Vec_Targets : Target_Array;
        Vec_Pending : Pending_Array;
        Vec_Counts  : Count_Matrix;
        Vec_Strays  : Stray_Array;
    end record;

    function Hot_Swap_State_Bytes return Unsigned_64 is
      (Unsigned_64 (Device_Vectors_Wire'Size / System.Storage_Unit));

    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64)
    is
        use type System.Address;
        Need : constant Unsigned_64 := Hot_Swap_State_Bytes;
    begin
        Written := 0;
        if Dest = System.Null_Address or else Max_Bytes < Need then
            return;
        end if;
        declare
            Wire : Device_Vectors_Wire with Import, Address => Dest;
        begin
            Wire.Vec_Table   := table;
            for V in Vector loop
                Wire.Vec_Targets (V) := targets (V);
                Wire.Vec_Pending (V) := pending (V);
            end loop;
            for C in Counting_CPU loop
                Wire.Vec_Counts (C) := counts (C);
                Wire.Vec_Strays (C) := strays (C);
            end loop;
        end;
        Written := Need;
    end Export_Hot_Swap_State;

    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean)
    is
        use type System.Address;
    begin
        OK := False;
        if Src = System.Null_Address or else Bytes /= Hot_Swap_State_Bytes then
            return;
        end if;
        Spinlocks.Initialize (lock);
        declare
            Wire : Device_Vectors_Wire with Import, Address => Src;
        begin
            table := Wire.Vec_Table;
            for V in Vector loop
                targets (V) := Wire.Vec_Targets (V);
                pending (V) := Wire.Vec_Pending (V);
            end loop;
            for C in Counting_CPU loop
                counts (C) := Wire.Vec_Counts (C);
                strays (C) := Wire.Vec_Strays (C);
            end loop;
        end;
        OK := True;
    end Adopt_Hot_Swap_State;
end Device_Interrupts;
