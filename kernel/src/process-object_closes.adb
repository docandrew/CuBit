pragma Ada_2022;
with Process_Capabilities;
with Process.Created_Endpoints;
with Process.Memory_Objects;
with Process.Notifications;

package body Process.Object_Closes is

    use type Capabilities.CapabilityType;

    procedure Close_Handle (holder : ProcessID; word : Unsigned_64; result : out Unsigned_64) is
        kind : Capabilities.CapabilityType := Capabilities.CAP_NULL;
        removed : Capabilities.Capability;
    begin
        -- The kind, to choose the arm; each arm looks the handle up again
        -- under its own locks.
        Spinlocks.enterCriticalSection (tableLock (holder));
        declare
            found : constant Process_Capabilities.Found :=
              Process_Capabilities.Find_Any (proctab (holder).caps, word);
        begin
            if found.OK then
                kind := found.Cap.capType;
            end if;
        end;
        Spinlocks.exitCriticalSection (tableLock (holder));
        case kind is
            when Capabilities.CAP_ENDPOINT_RECV =>
                Created_Endpoints.Close_Handle (holder, word, result);
            when Capabilities.CAP_NOTIFICATION_OBJECT =>
                Notifications.Close_Handle (holder, word, result);
            when Capabilities.CAP_REPLY =>
                Created_Endpoints.Close_Saved_Reply (holder, word, result);
            when others =>
                -- A memory handle is counted out in the drop's hold (and
                -- any other kind just goes); a release's frames are freed
                -- after the lock.
                Spinlocks.enterCriticalSection (tableLock (holder));
                Process_Capabilities.Close (proctab (holder).caps, word, removed, result);
                if result = 0 and then removed.capType = Capabilities.CAP_MEMORY then
                    Memory_Objects.Closed_Locked (holder, word, removed);
                end if;
                Spinlocks.exitCriticalSection (tableLock (holder));
                if result = 0 and then removed.capType = Capabilities.CAP_MEMORY then
                    Memory_Objects.Drain (holder);
                end if;
        end case;
    end Close_Handle;

    procedure Closed_Locked (pid : ProcessID; word : Unsigned_64;
                             cap : Capabilities.Capability;
                             F : in out Followup) is
    begin
        if cap.capType = Capabilities.CAP_MEMORY then
            Memory_Objects.Closed_Locked (pid, word, cap);
            F := (Pid => pid, Drain => True);
        end if;
    end Closed_Locked;

    procedure Finish (F : Followup) is
    begin
        if F.Drain then
            Memory_Objects.Drain (F.Pid);
        end if;
    end Finish;

end Process.Object_Closes;
