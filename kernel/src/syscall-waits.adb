pragma Ada_2022;
with Clock_Publication;
with Notification_ABI;
with PerCPUData;
with Process;
with Process.Created_Endpoints;
with Process.Notifications;
with Process.Private_Futex;
with Process.User_Memory;
with Process.Wait_Timers;
with Time;

package body Syscall.Waits is

    package NA renames Notification_ABI;

    procedure handleWait (arg0, arg1, arg2, arg3 : Unsigned_64; retval : out Unsigned_64) is
        deltaTicks : Unsigned_64 := 0;
        passed : Boolean := False;
    begin
        if arg0 = NA.Notification then
            retval := Process.Notifications.wait (arg1, Clock_Publication.Microseconds (arg3));
        elsif arg0 = NA.Private_Word then
            if arg3 /= NA.Now and then arg3 /= NA.Forever then
                Process.Wait_Timers.Deadline_Of
                  (Clock_Publication.Microseconds (arg3), deltaTicks, passed);
            end if;
            retval := Process.Private_Futex.wait
              (address    => arg1,
               expected   => arg2,
               timed      => arg3 /= NA.Forever,
               passed     => arg3 = NA.Now or else passed,
               deltaTicks => deltaTicks);
        elsif arg0 = NA.Timer then
            declare
                nowUs : Unsigned_64;
                available : Boolean;
            begin
                Time.Read_User_Monotonic (nowUs, available);
                if available and then arg3 > nowUs then
                    Process.sleep (Time.Duration (arg3 - nowUs));
                end if;
                retval := 0;
            end;
        elsif arg0 = NA.Endpoint_Activity then
            declare
                caller : constant Process.ProcessID := PerCPUData.getCurrentPID;
                msg    : Process.Message;
                ok     : Boolean;
            begin
                if arg2 /= 0 and then not Process.User_Memory.Message_Writable (caller, arg2) then
                    retval := NA.Activity_Closed;
                    return;
                end if;
                Process.Created_Endpoints.Wait_Activity
                  (Clock_Publication.Microseconds (arg3), arg2 /= 0, msg, retval);
                if retval = Process.Created_Endpoints.Activity_Event then
                    Process.User_Memory.Write_Message (caller, arg2, msg, ok);
                    if not ok then
                        retval := NA.Activity_Closed;
                    end if;
                end if;
            end;
        else
            retval := NA.Bad_Argument;
        end if;
    end handleWait;

    procedure handleWake (arg0, arg1, arg2 : Unsigned_64; retval : out Unsigned_64) is
    begin
        if arg0 = NA.Notification then
            retval := Process.Notifications.wake
              (arg1, urgent => (arg2 and NA.Wake_Urgent) /= 0);
        elsif arg0 = NA.Private_Word then
            retval := Process.Private_Futex.wake (PerCPUData.getCurrentPID, arg1, arg2);
        else
            retval := NA.Bad_Argument;
        end if;
    end handleWake;

end Syscall.Waits;
