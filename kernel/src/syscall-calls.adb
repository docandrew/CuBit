-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- CALL, SEND and REPLY_RECV (IPC revision 2, S2).
-------------------------------------------------------------------------------
pragma Ada_2022;

with Ada.Unchecked_Conversion;
with System;

with Boot_Timeline;
with Boot_Timeline_Layout;
with Capabilities;
with Capability_ABI;
with Capability_Transfer;
with Endpoint_ABI;
with IPC_Labels;
with Kernel_Object_Calls;
with PerCPUData;
with Process.IPC;
with Process.User_Memory;
with Process_Capabilities;
with Process_Identities;
with Spinlocks;
with Syscall.Admin;
with Syscall.Handle_Lists;
with Syscall.Lookups;
with Transfer_Bundles;

package body Syscall.Calls is
    use type System.Address;
    use type Process.MessageTag;
    use type Capabilities.CapabilityType;

    package ABI renames Capability_ABI;
    package EP renames Endpoint_ABI;

    reterr : constant Unsigned_64 := Unsigned_64'Last;

    function tagToU64 is new Ada.Unchecked_Conversion
        (Process.MessageTag, Unsigned_64);

    function msDeadline (deadlineUs : Unsigned_64) return Unsigned_64 is
    begin
        if deadlineUs = EP.Forever then
            return Unsigned_64'Last;
        elsif deadlineUs = EP.Now then
            return 0;
        end if;
        -- The user monotonic clock is on msTicks' epoch (Time.Read_User_
        -- Monotonic, CuBit.Monotonic): a microsecond U is millisecond U /
        -- 1000, rounded up so a wait never ends before its deadline.
        return deadlineUs / 1_000 + (if deadlineUs mod 1_000 = 0 then 0 else 1);
    end msDeadline;

    ---------------------------------------------------------------------------
    -- A call without handles (the IPC fast path)
    ---------------------------------------------------------------------------
    procedure callPlain (callerPID : Process.ProcessID;
                         arg0, arg1, deadlineMs : Unsigned_64;
                         oneWay : Boolean;
                         retval : out Unsigned_64)
    is
        localMsg : Process.Message;
        replyTag : Process.MessageTag;
        ok       : Boolean;
        me       : constant Process.ThreadID := PerCPUData.getCurrentThread;
    begin
        -- arg1 is a user pointer: read and written through
        -- Process.User_Memory, never dereferenced; the reply's destination
        -- is checked before the call is made.
        if not Process.User_Memory.Message_Writable (callerPID, arg1) then
            retval := reterr;
            return;
        end if;
        Process.User_Memory.Read_Message (callerPID, arg1, localMsg, ok);
        if not ok then
            retval := reterr;
            return;
        end if;
        declare
            Recording : constant Boolean := Boot_Timeline.Recording;
            Started   : constant Unsigned_64 :=
              (if Recording then Boot_Timeline.Now else 0);
            -- The callee as the capability named it when the call began.
            Named     : constant Process_Capabilities.Found :=
              (if Recording
               then Syscall.Lookups.findOwn
                      (callerPID, arg0, Capabilities.CAP_ENDPOINT, Capabilities.NO_RIGHTS)
               else (OK => False, Why => ABI.Invalid_Handle));
            Callee    : constant Unsigned_64 :=
              (if Named.OK then Named.Cap.object.ref else 0);
            Target    : constant Unsigned_64 :=
              (if Recording and then Callee in 1 .. Unsigned_64 (Process.ProctabRange'Last)
               then Process_Identities.To_Word (Process.identityOf (Process.ProcessID (Callee)))
               else Boot_Timeline_Layout.No_Identity);
        begin
            replyTag := Process.IPC.capCall
              (handle => arg0, msg => localMsg, deadlineMs => deadlineMs, oneWay => oneWay);
            -- The endpoint path refuses every handle that is not a live
            -- endpoint, with no effect. Only then is it resolved as a
            -- kernel object (ABI-002): the endpoint fast path is unchanged.
            if replyTag = Process.NULL_TAG and then not oneWay
              and then Process.threadtab (me).callRefusal = 0
            then
                declare
                    Reply   : Process.Message;
                    Outcome : Kernel_Object_Calls.Outcome;
                    use type Kernel_Object_Calls.Outcome;
                begin
                    Kernel_Object_Calls.Call (callerPID, arg0, localMsg, Reply, Outcome);
                    if Outcome = Kernel_Object_Calls.Answered then
                        Process.User_Memory.Write_Message (callerPID, arg1, Reply, ok);
                        retval := (if ok then tagToU64 (Reply.tag) else reterr);
                        return;
                    end if;
                end;
            end if;
            if Recording then
                Boot_Timeline.Note_Wait
                  (Slot    => Natural (callerPID),
                   Waiter  => Process_Identities.To_Word (Process.identityOf (callerPID)),
                   Kind    => Boot_Timeline_Layout.Call,
                   Label   => localMsg.tag.label,
                   Target  => Target,
                   Started => Started);
            end if;
        end;
        if oneWay then
            Process.threadtab (me).replyMsg := Process.NULL_MESSAGE;
            retval := (if Unsigned_64 (replyTag.label) = EP.Taken then EP.Taken
                       elsif replyTag.label = IPC_Labels.REPLY_TIMEOUT then EP.Send_Timed_Out
                       else EP.Not_Delivered);
            return;
        end if;
        Process.User_Memory.Write_Message
          (callerPID, arg1, Process.threadtab (me).replyMsg, ok);
        Process.threadtab (me).replyMsg := Process.NULL_MESSAGE;
        retval := (if ok then tagToU64 (replyTag) else reterr);
    end callPlain;

    ---------------------------------------------------------------------------
    -- A call or Send carrying a Transfer_List (IPC-013 H1)
    ---------------------------------------------------------------------------
    procedure callListed_In (callerPID : Process.ProcessID;
                             arg0, arg1, arg2, deadlineMs : Unsigned_64;
                             oneWay : Boolean;
                             list   : in out Syscall.Handle_Lists.List;
                             retval : out Unsigned_64)
    is
        me         : constant Process.ThreadID := PerCPUData.getCurrentThread;
        localMsg   : Process.Message;
        replyTag   : Process.MessageTag;
        refusal    : Unsigned_64;
        refused    : Capability_Transfer.Handle_Count;
        words      : Capability_Transfer.Word_Array;
        replyCount : Capability_Transfer.Handle_Count;
        answered   : Boolean;
        met        : Boolean;
        ok         : Boolean;
        written    : Boolean;
    begin
        retval := (if oneWay then EP.Not_Delivered else tagToU64 (Process.NULL_TAG));
        if not Process.User_Memory.Message_Writable (callerPID, arg1)
          or else not Process.User_Memory.Writable_Range
                        (callerPID, arg2, ABI.Transfer_List_Bytes)
        then
            return;
        end if;
        Process.User_Memory.Read_Message (callerPID, arg1, localMsg, ok);
        if not ok then
            return;
        end if;
        Syscall.Handle_Lists.Read (callerPID, arg2, list, refusal, refused);
        if refusal /= 0 then
            Syscall.Handle_Lists.Write_Results
              (callerPID, arg2, 0, [others => 0], refused, refusal,
               ABI.Not_Answered, written);
            return;
        end if;
        -- Device memory sent to the server is a claim on the platform pool
        -- for it, recorded before the meeting moves the handles.
        declare
            callee : constant Process_Capabilities.Found :=
              Syscall.Lookups.findOwn
                (callerPID, arg0, Capabilities.CAP_ENDPOINT, Capabilities.NO_RIGHTS);
        begin
            -- No room for the claim: the call is not made (CAPACITY).
            if callee.OK
              and then callee.Cap.object.ref in 1 .. Unsigned_64 (Process.ProctabRange'Last)
              and then not Syscall.Handle_Lists.Claim
                             (callerPID, Process.ProcessID (callee.Cap.object.ref), list)
            then
                Syscall.Handle_Lists.Write_Results
                  (callerPID, arg2, 0, [others => 0], 0,
                   ABI.Refusal_Word (ABI.Table_Full), ABI.Not_Answered, written);
                return;
            end if;
        end;
        replyTag := Process.IPC.capCallWithHandles
          (handle     => arg0,
           msg        => localMsg,
           deadlineMs => deadlineMs,
           oneWay     => oneWay,
           entries    => list.Entries'Address,
           count      => list.Count,
           capacity   => list.Capacity,
           words      => words,
           replyCount => replyCount,
           answered   => answered,
           met        => met,
           refusal    => refusal,
           refusedAt  => refused);
        if oneWay then
            Process.threadtab (me).replyMsg := Process.NULL_MESSAGE;
            Syscall.Handle_Lists.Write_Results
              (callerPID, arg2, 0, words, refused,
               (if met then 0 elsif refusal /= 0 then refusal
                else ABI.Refusal_Word (ABI.Target_Gone)),
               ABI.Not_Answered, written);
            retval := (if met then EP.Taken
                       elsif replyTag.label = IPC_Labels.REPLY_TIMEOUT then EP.Send_Timed_Out
                       else EP.Not_Delivered);
            return;
        end if;
        if refusal /= 0 then
            -- Refused before or at the meeting: every handle is where it
            -- was.
            Syscall.Handle_Lists.Write_Results
              (callerPID, arg2, 0, words, refused, refusal, ABI.Not_Answered, written);
            return;
        end if;
        if not answered then
            -- Not delivered: nothing moved, nothing arrived (review MC-3).
            Syscall.Handle_Lists.Write_Results
              (callerPID, arg2, 0, words, 0,
               ABI.Refusal_Word (ABI.Target_Gone), ABI.Not_Answered, written);
            return;
        end if;
        -- Delivered: Refusal_Code says Not_Accepted when the call never met
        -- its receiver (its deadline passed while it waited: its handles are
        -- the caller's, under their words), 0 when they went or there were
        -- none.
        Syscall.Handle_Lists.Write_Results
          (callerPID, arg2, replyCount, words, 0,
           (if met or else list.Count = 0 then 0
            else ABI.Refusal_Word (ABI.Not_Accepted)),
           ABI.Answered, written);
        Process.User_Memory.Write_Message
          (callerPID, arg1, Process.threadtab (me).replyMsg, ok);
        Process.threadtab (me).replyMsg := Process.NULL_MESSAGE;
        retval := (if ok and then written then tagToU64 (replyTag) else reterr);
    end callListed_In;

    procedure callListed (callerPID : Process.ProcessID;
                          arg0, arg1, arg2, deadlineMs : Unsigned_64;
                          oneWay : Boolean;
                          retval : out Unsigned_64)
    is
        me   : constant Process.ThreadID := PerCPUData.getCurrentThread;
        page : System.Address;
    begin
        Transfer_Bundles.Allocate (Process.proctab(callerPID).memoryAccount, page);
        if page = System.Null_Address then
            retval := (if oneWay then EP.Not_Delivered else tagToU64 (Process.NULL_TAG));
            return;
        end if;
        -- The thread holds the page while it is in the call: if its process
        -- ends meanwhile, retireMailboxes returns it (review MC-2).
        Spinlocks.enterCriticalSection (Process.mailtab(callerPID).lock);
        Process.threadtab (me).callList := page;
        Spinlocks.exitCriticalSection (Process.mailtab(callerPID).lock);
        declare
            list : Syscall.Handle_Lists.List with Import, Address => page;
        begin
            callListed_In (callerPID, arg0, arg1, arg2, deadlineMs, oneWay, list, retval);
        end;
        Spinlocks.enterCriticalSection (Process.mailtab(callerPID).lock);
        Process.threadtab (me).callList := System.Null_Address;
        Spinlocks.exitCriticalSection (Process.mailtab(callerPID).lock);
        Transfer_Bundles.Release (page);
    end callListed;

    procedure handleCall (callerPID : Process.ProcessID;
                          arg0, arg1, arg2, arg3 : Unsigned_64;
                          retval : out Unsigned_64) is
    begin
        if arg2 = 0 then
            callPlain (callerPID, arg0, arg1, msDeadline (arg3), False, retval);
        else
            callListed (callerPID, arg0, arg1, arg2, msDeadline (arg3), False, retval);
        end if;
    end handleCall;

    procedure handleSend (callerPID : Process.ProcessID;
                          arg0, arg1, arg2, arg3 : Unsigned_64;
                          retval : out Unsigned_64) is
    begin
        if arg2 = 0 then
            callPlain (callerPID, arg0, arg1, msDeadline (arg3), True, retval);
        else
            callListed (callerPID, arg0, arg1, arg2, msDeadline (arg3), True, retval);
        end if;
    end handleSend;

    ---------------------------------------------------------------------------
    -- REPLY_RECV
    ---------------------------------------------------------------------------
    function identityWord (pid : Process.ProcessID) return Unsigned_64 is
      (if pid = Process.NO_PROCESS then 0
       else Process_Identities.To_Word (Process.identityOf (pid)));

    -- The current reply authority set aside as a handle (Save_Current).
    -- The thread's reply slot is its process's mailbox lock's; the table
    -- its table lock's.
    procedure saveCurrent (callerPID : Process.ProcessID; retval : out Unsigned_64) is
        me : constant Process.ThreadID := PerCPUData.getCurrentThread;
    begin
        Spinlocks.enterCriticalSection (Process.mailtab(callerPID).lock);
        Spinlocks.enterCriticalSection (Process.tableLock (callerPID));
        if Process.threadtab (me).replyCap.capType /= Capabilities.CAP_REPLY then
            retval := ABI.Refusal_Word (ABI.Invalid_Argument);
        else
            Process_Capabilities.Insert
              (Process.proctab(callerPID).caps, Process.threadtab (me).replyCap, retval);
            if ABI.Is_Handle_Word (retval) then
                Process.threadtab (me).replyCap := Capabilities.NULL_CAPABILITY;
            end if;
        end if;
        Spinlocks.exitCriticalSection (Process.tableLock (callerPID));
        Spinlocks.exitCriticalSection (Process.mailtab(callerPID).lock);
    end saveCurrent;

    -- A reply carrying a Transfer_List (in a page: a list is kilobytes).
    procedure replyListed_In (callerPID : Process.ProcessID;
                              target, replyAt, listAt : Unsigned_64;
                              saved  : Boolean;
                              list   : in out Syscall.Handle_Lists.List;
                              retval : out Unsigned_64)
    is
        replyMsg  : Process.Message;
        refusal   : Unsigned_64;
        refused   : Capability_Transfer.Handle_Count;
        targetPID : Process.ProcessID;
        targetTID : Process.ThreadID;
        ok        : Boolean;
        written   : Boolean;
        found     : Process_Capabilities.Found;
    begin
        retval := ABI.Refusal_Word (ABI.Invalid_Argument);
        if not Process.User_Memory.Writable_Range (callerPID, listAt, ABI.Transfer_List_Bytes) then
            return;
        end if;
        Process.User_Memory.Read_Message (callerPID, replyAt, replyMsg, ok);
        if not ok then
            return;
        end if;
        Syscall.Handle_Lists.Read (callerPID, listAt, list, refusal, refused);
        if refusal /= 0 then
            Syscall.Handle_Lists.Write_Results
              (callerPID, listAt, 0, [others => 0], refused, refusal,
               ABI.Not_Answered, written);
            retval := refusal;
            return;
        end if;
        -- Device memory given in the reply is a claim on the platform pool,
        -- recorded before the handles move (Platform_Pool).
        if saved then
            Spinlocks.enterCriticalSection (Process.tableLock (callerPID));
            found := Process_Capabilities.Find_Any (Process.proctab(callerPID).caps, target);
            Spinlocks.exitCriticalSection (Process.tableLock (callerPID));
            Process.IPC.replyTargetOf
              ((if found.OK then found.Cap else Capabilities.NULL_CAPABILITY),
               targetPID, targetTID);
        else
            targetPID := Process.processOfIdentity (Process_Identities.From_Word (target));
        end if;
        if not Syscall.Handle_Lists.Claim (callerPID, targetPID, list) then
            retval := ABI.Refusal_Word (ABI.Table_Full);
            Syscall.Handle_Lists.Write_Results
              (callerPID, listAt, 0, [others => 0], 0, retval, ABI.Not_Answered, written);
            return;
        end if;
        -- The kernel stamps the reply's authority tag (the first handle).
        replyMsg.authorityTag := 0;
        if saved then
            retval := Process.IPC.replySavedWithHandles
              (target, replyMsg, list.Entries, list.Count, refused);
        else
            retval := Process.IPC.replyWithHandles
              (targetPID, replyMsg, list.Entries, list.Count, refused);
        end if;
        Syscall.Handle_Lists.Write_Results
          (callerPID, listAt, 0, [others => 0], refused,
           (if ABI.Is_Handle_Word (retval) then 0 else retval),
           ABI.Not_Answered, written);
    end replyListed_In;

    procedure replyListed (callerPID : Process.ProcessID;
                           target, replyAt, listAt : Unsigned_64;
                           saved  : Boolean;
                           retval : out Unsigned_64)
    is
        page : System.Address;
    begin
        Transfer_Bundles.Allocate (Process.proctab(callerPID).memoryAccount, page);
        if page = System.Null_Address then
            retval := ABI.Refusal_Word (ABI.Out_Of_Memory);
            return;
        end if;
        declare
            list : Syscall.Handle_Lists.List with Import, Address => page;
        begin
            replyListed_In (callerPID, target, replyAt, listAt, saved, list, retval);
        end;
        Transfer_Bundles.Release (page);
    end replyListed;

    -- A receive that declares no capacity gives back what the thread holds
    -- reserved (S2 review): a reservation is the thread's only while its
    -- receives declare one. No lock when it holds none. (A call that takes
    -- nothing back leaves it: a server that also calls down keeps the
    -- reservation its receives use.)
    procedure releaseHeld is
        held : Boolean;
        why  : Unsigned_64;
    begin
        if Process.threadtab (PerCPUData.getCurrentThread).heldSlots > 0 then
            Process.IPC.holdSlots (0, held, why);
        end if;
    end releaseHeld;

    -- The receive's capacity: its list's Take_Capacity (0 without a list),
    -- and the thread's receive page, allocated on its first receive that
    -- takes handles and kept (charged to its process) until it exits.
    procedure receiveCapacity (callerPID : Process.ProcessID; listAt : Unsigned_64;
                               capacity : out Capability_Transfer.Handle_Count;
                               ok : out Boolean)
    is
        me : constant Process.ThreadID := PerCPUData.getCurrentThread;
        header : aliased ABI.Transfer_Header := [others => 0];
        page : System.Address;
    begin
        capacity := 0;
        ok := True;
        if listAt = 0 then
            releaseHeld;
            return;
        end if;
        -- Only the header is read now; the results and words are written
        -- through the checked copier when handles came (writeReceived).
        Process.User_Memory.Copy
          (callerPID, listAt, header'Address, ABI.Transfer_Header_Bytes, ok);
        if not ok or else header (ABI.Take_Capacity) > ABI.Max_Message_Handles
          or else header (ABI.Sent_Count) /= 0
          or else ABI.Takes_Unsupported (header)
        then
            ok := False;
            return;
        end if;
        capacity := Capability_Transfer.Handle_Count (header (ABI.Take_Capacity));
        if capacity = 0 then
            releaseHeld;
            return;
        end if;
        if Process.threadtab (me).recvPage = System.Null_Address then
            Transfer_Bundles.Allocate (Process.proctab(callerPID).memoryAccount, page);
            if page = System.Null_Address then
                ok := False;
                return;
            end if;
            Spinlocks.enterCriticalSection (Process.mailtab(callerPID).lock);
            Process.threadtab (me).recvPage := page;
            Spinlocks.exitCriticalSection (Process.mailtab(callerPID).lock);
        end if;
        -- The slots its handles go into, set aside before it blocks (review
        -- N4); nothing to do on a steady receive that declares the same.
        -- When its table cannot set that many aside (its limit, its memory)
        -- the receive still happens, taking what the thread already holds:
        -- a call bringing more is refused to its sender (Not_Accepted), as
        -- one past the declared capacity is, so a server short of room
        -- keeps serving calls without handles.
        if capacity > 0 then
            declare
                held : Boolean;
                why  : Unsigned_64;
            begin
                Process.IPC.holdSlots (capacity, held, why);
                if not held then
                    -- Stable: only meetings with this thread's receive
                    -- change it, and it is not receiving yet.
                    capacity := Process.threadtab (me).heldSlots;
                end if;
            end;
        end if;
    end receiveCapacity;

    -- The handles a receive took: their words into its list (nothing is
    -- written when none came: the caller zeroes Received_Count, and the
    -- common receive costs no copy).
    procedure writeReceived (callerPID : Process.ProcessID; listAt : Unsigned_64;
                             count : Capability_Transfer.Handle_Count;
                             written : out Boolean) is
        me : constant Process.ThreadID := PerCPUData.getCurrentThread;
        words : Capability_Transfer.Word_Array := [others => 0];
    begin
        written := True;
        if listAt = 0 or else count = 0 then
            return;
        end if;
        if count > 0 then
            declare
                R : Transfer_Bundles.Reply_Page
                  with Import, Address => Process.threadtab (me).recvPage;
            begin
                for K in 1 .. count loop
                    words (K) := Process_Capabilities.Tables.To_Word (R.Handles (K));
                end loop;
            end;
        end if;
        Syscall.Handle_Lists.Write_Results
          (callerPID, listAt, count, words, 0, 0, ABI.Not_Answered, written);
    end writeReceived;

    -- A request was taken but could not be written to the receiver (its
    -- message or its list; another thread unmapped the buffer after the
    -- receive's check): the handles it brought are closed in the receiver's
    -- table, so none is stranded there, and the sender is answered or the
    -- loss recorded (Process.IPC.endUndelivered). S2 reviews.
    procedure undelivered (callerPID : Process.ProcessID; from : Process.ProcessID;
                           count : Capability_Transfer.Handle_Count) is
        me : constant Process.ThreadID := PerCPUData.getCurrentThread;
        closedResult : Unsigned_64;
    begin
        if count > 0 then
            declare
                R : Transfer_Bundles.Reply_Page
                  with Import, Address => Process.threadtab (me).recvPage;
            begin
                for K in 1 .. count loop
                    Syscall.Admin.handleCloseHandle
                      (callerPID, Process_Capabilities.Tables.To_Word (R.Handles (K)), closedResult);
                end loop;
            end;
        end if;
        Process.IPC.endUndelivered (from, Natural (count));
    end undelivered;

    procedure handleReplyRecv (callerPID : Process.ProcessID;
                               arg0, arg1, arg2, arg3, arg4, arg5, arg6 : Unsigned_64;
                               retval : out Unsigned_64)
    is
        me          : constant Process.ThreadID := PerCPUData.getCurrentThread;
        listed      : Boolean;
        saved       : constant Boolean := (arg6 and EP.Saved_Reply) /= 0;
        serviceOnly : constant Boolean := (arg6 and EP.Requests_Only) /= 0;
        deadlineMs  : constant Unsigned_64 := msDeadline (arg5);
        receiving   : constant Boolean := arg3 /= 0;
        replying    : constant Boolean := arg0 /= 0;
        replyMsg    : Process.Message;
        msg         : Process.Message;
        from        : Process.ProcessID;
        received    : Boolean;
        count       : Capability_Transfer.Handle_Count := 0;
        capacity    : Capability_Transfer.Handle_Count;
        ok          : Boolean;
    begin
        retval := Endpoint_ABI.Nothing;
        if (arg6 and not Unsigned_64 (EP.Known_Flags)) /= 0
          or else (serviceOnly and then arg5 /= EP.Now)
        then
            retval := EP.Refused;
            return;
        end if;
        if (arg6 and EP.Save_Current) /= 0 then
            if replying or else receiving then
                retval := EP.Refused;
            else
                saveCurrent (callerPID, retval);
            end if;
            return;
        end if;
        -- Everything a receive writes is checked before anything is
        -- consumed: a request is taken only when it can be delivered.
        if receiving then
            if not Process.User_Memory.Message_Writable (callerPID, arg3) then
                retval := EP.Refused;
                return;
            end if;
            receiveCapacity (callerPID, arg4, capacity, ok);
            if not ok then
                retval := EP.Refused;
                return;
            end if;
        else
            capacity := 0;
        end if;

        -- The reply.
        if replying then
            if arg2 /= 0 then
                replyListed (callerPID, arg0, arg1, arg2, saved, retval);
            else
                Process.User_Memory.Read_Message (callerPID, arg1, replyMsg, ok);
                if not ok then
                    retval := EP.Refused;
                    return;
                end if;
                if saved then
                    retval := Process.IPC.replyCap (handle => arg0, msg => replyMsg);
                elsif receiving and then not serviceOnly and then deadlineMs = Unsigned_64'Last
                then
                    -- The fused reply and receive (IPC-003's direct switch).
                    Process.IPC.replyWait
                      (replyTo  => Process.processOfIdentity (Process_Identities.From_Word (arg0)),
                       replyMsg => replyMsg, capacity => capacity,
                       page     => Process.threadtab (me).recvPage,
                       from => from, msg => msg, count => count, received => received);
                    Process.User_Memory.Write_Message (callerPID, arg3, msg, ok);
                    if received then
                        writeReceived (callerPID, arg4, count, listed);
                        ok := ok and then listed;
                        if not ok then
                            undelivered (callerPID, from, count);
                        end if;
                    end if;
                    retval := (if not received then Endpoint_ABI.Nothing
                               elsif ok then identityWord (from) else EP.Refused);
                    return;
                else
                    retval := Process.IPC.reply
                      (replyTo => Process.processOfIdentity (Process_Identities.From_Word (arg0)),
                       msg     => replyMsg);
                end if;
            end if;
        end if;
        if not receiving then
            return;
        end if;

        -- The receive.
        Process.IPC.receiveRequest
          (serviceOnly => serviceOnly, deadlineMs => deadlineMs, capacity => capacity,
           page => Process.threadtab (me).recvPage,
           from => from, msg => msg, received => received, count => count);
        if received then
            Process.User_Memory.Write_Message (callerPID, arg3, msg, ok);
            writeReceived (callerPID, arg4, count, listed);
            ok := ok and then listed;
            if not ok then
                -- Taken, but the buffer (message or list) went after the
                -- check above: nothing stranded, nothing silent (S2 reviews).
                undelivered (callerPID, from, count);
            end if;
            retval := (if ok then identityWord (from) else EP.Refused);
        else
            -- Nothing came: the request is the null message (the runtime
            -- does not clear it first, so a receive stays a bare call).
            Process.User_Memory.Write_Message (callerPID, arg3, Process.NULL_MESSAGE, ok);
            writeReceived (callerPID, arg4, 0, listed);
            retval := Endpoint_ABI.Nothing;
        end if;
    end handleReplyRecv;

end Syscall.Calls;
